/*
 * Native ARC port of OCaml's otherlibs/str/strstubs.c (the backtracking
 * NFA regex engine behind Str).
 *
 * Upstream uses the runtime's caml headers, CAMLparam local roots, and
 * caml_alloc/caml_stat_alloc.  This port uses the ARC runtime directly:
 * values are untagged/tagged with number/integer, blocks are allocated
 * with arc_alloc, and results are retained per the owned-result ABI.
 * Failure paths raise Invalid_argument / Failure through the runtime's
 * predef-exception construction (ocamlcc_set_exn) instead of
 * caml_invalid_argument / caml_failwith.  The no-match return is a fresh
 * zero-length block (upstream returns the canonical empty atom; Str only
 * tests it with Array.length = 0). */
#include "arc.h"

#include <ctype.h>
#include <stdlib.h>
#include <string.h>

typedef int64_t value;
typedef int64_t intnat;
typedef uint64_t uintnat;

extern const void *ocamlcc_global_Failure;
extern const void *ocamlcc_global_Invalid_argument;

static value integer(int64_t n) { return (value)(((uint64_t)n << 1) | 1); }
static intnat number(value v) { return (intnat)(v >> 1); }

static value field(value v, intnat i)
{
    return ((const value *)(uintptr_t)v)[i];
}

static const unsigned char * str_val(value v)
{
    return (const unsigned char *)(uintptr_t)v;
}

#define Byte_u(s, i) (((unsigned char *)(uintptr_t)(s))[i])
#define Byte(s, i) Byte_u(s, i)

static uintnat wosize(value v)
{
    const ArcHeader *hdr = (const ArcHeader *)(uintptr_t)v - 1;
    return (uintnat)(hdr->byte_size / 8);
}

static intnat string_length(value v)
{
    /* ARC strings follow the upstream convention: byte_size includes the
       trailing NUL and the logical length lives in reserved. */
    const ArcHeader *hdr = (const ArcHeader *)(uintptr_t)v - 1;
    return (intnat)hdr->reserved;
}

static value alloc_block(uintnat n)
{
    return (value)(uintptr_t)arc_alloc(0u, (uint16_t)n, n * 8u);
}

static value alloc_string_of(const char *s, size_t len)
{
    char *p = (char *)(uintptr_t)arc_alloc_bytes(len);
    memcpy(p, s, len);
    return (value)(uintptr_t)p;
}

static void stub_raise(value global, const char *msg)
{
    int64_t *blk = (int64_t *)(uintptr_t)arc_alloc(0u, 2u, 16u);
    blk[0] = (int64_t)(uintptr_t)global;
    blk[1] = (int64_t)(uintptr_t)alloc_string_of(msg, strlen(msg));
    ocamlcc_set_exn((int64_t)(uintptr_t)blk);
}

#define stub_failwith(msg) \
    stub_raise((value)(uintptr_t)ocamlcc_global_Failure, msg)
#define stub_invalid_argument(msg) \
    stub_raise((value)(uintptr_t)ocamlcc_global_Invalid_argument, msg)

/* The backtracking NFA interpreter */

union backtrack_point {
  struct {
    value * pc;                 /* with low bit set */
    unsigned char * txt;
  } pos;
  struct {
    unsigned char ** loc;       /* with low bit clear */
    unsigned char * val;
  } undo;
};

#define Set_tag(p) ((value *) ((intnat)(p) | 1))
#define Clear_tag(p) ((value *) ((intnat)(p) & ~1))
#define Tag_is_set(p) ((intnat)(p) & 1)

#define BACKTRACK_STACK_BLOCK_SIZE 200

struct backtrack_stack {
  struct backtrack_stack * previous;
  union backtrack_point point[BACKTRACK_STACK_BLOCK_SIZE];
};

#define Opcode(x) ((x) & 0xFF)
#define Arg(x) ((uintnat)(x) >> 8)
#define SignedArg(x) ((intnat)(x) >> 8)

enum {
  CHAR,       /* match a single character */
  CHARNORM,   /* match a single character, after normalization */
  STRING,     /* match a character string */
  STRINGNORM, /* match a character string, after normalization */
  CHARCLASS,  /* match a character class */
  BOL,        /* match at beginning of line */
  EOL,        /* match at end of line */
  WORDBOUNDARY, /* match on a word boundary */
  BEGGROUP,   /* record the beginning of a group */
  ENDGROUP,   /* record the end of a group */
  REFGROUP,   /* match a previously matched group */
  ACCEPT,     /* report success */
  SIMPLEOPT,  /* match a character class 0 or 1 times */
  SIMPLESTAR, /* match a character class 0, 1 or several times */
  SIMPLEPLUS, /* match a character class 1 or several times */
  GOTO,       /* unconditional branch */
  PUSHBACK,   /* record a backtrack point --
                 where to jump in case of failure */
  SETMARK,    /* remember current position in given register # */
  CHECKPROGRESS /* backtrack if no progress was made w.r.t. reg # */
};

/* Accessors in a compiled regexp */
#define Prog(re) field(re, 0)
#define Cpool(re) field(re, 1)
#define Normtable(re) field(re, 2)
#define Numgroups(re) number(field(re, 3))
#define Numregisters(re) number(field(re, 4))
#define Startchars(re) number(field(re, 5))

/* Record positions of matched groups */
#define DEFAULT_NUM_GROUPS 10
struct re_group {
  unsigned char * start;
  unsigned char * end;
};

/* Record positions reached during matching; used to check progress
   in repeated matching of a regexp. */
#define NUM_REGISTERS 64
typedef unsigned char * progress_registers[NUM_REGISTERS];

/* Free a chained list of backtracking stacks */
static void free_backtrack_stack(struct backtrack_stack * stack)
{
  struct backtrack_stack * prevstack;
  while ((prevstack = stack->previous) != NULL) {
    free(stack);
    stack = prevstack;
  }
}

/* Membership in a bit vector representing a set of booleans */
#define In_bitset(s,i,tmp) (tmp = (i), ((s)[tmp >> 3] >> (tmp & 7)) & 1)

/* Determine if a character is a word constituent */
/* PR#4874: word constituent = letter, digit, underscore. */

static const unsigned char re_word_letters[32] = {
  0x00, 0x00, 0x00, 0x00,       /* 0x00-0x1F: none */
  0x00, 0x00, 0xFF, 0x03,       /* 0x20-0x3F: digits 0-9 */
  0xFE, 0xFF, 0xFF, 0x87,       /* 0x40-0x5F: A to Z, _ */
  0xFE, 0xFF, 0xFF, 0x07,       /* 0x60-0x7F: a to z */
  0x00, 0x00, 0x00, 0x00,       /* 0x80-0x9F: none */
  0x00, 0x00, 0x00, 0x00,       /* 0xA0-0xBF: none */
  0xFF, 0xFF, 0x7F, 0xFF,       /* 0xC0-0xDF: Latin-1 accented uppercase */
  0xFF, 0xFF, 0x7F, 0xFF        /* 0xE0-0xFF: Latin-1 accented lowercase */
};

#define Is_word_letter(c) ((re_word_letters[(c) >> 3] >> ((c) & 7)) & 1)

/* Allocate an integer array containing the positions of the matched groups.
   Beginning of group #N is at 2N, end is at 2N+1.
   Take position = -1 when group wasn't matched. */

static value re_alloc_groups(value re, const unsigned char * starttxt,
                             struct re_group * groups)
{
  value res;
  int n = Numgroups(re);
  const struct re_group * group;

  res = alloc_block(n * 2);
  for (int i = 0; i < n; i++) {
    group = &(groups[i]);
    if (group->start == NULL || group->end == NULL) {
      ((value *)(uintptr_t)res)[i * 2] = integer(-1);
      ((value *)(uintptr_t)res)[i * 2 + 1] = integer(-1);
    } else {
      ((value *)(uintptr_t)res)[i * 2] = integer(group->start - starttxt);
      ((value *)(uintptr_t)res)[i * 2 + 1] = integer(group->end - starttxt);
    }
  }
  return res;
}

/* The bytecode interpreter for the NFA.
   Return array of matched groups on success, 0 on failure. */

static value re_match(value re,
                      const unsigned char * starttxt,
                      register unsigned char * txt,
                      register const unsigned char * endtxt,
                      int accept_partial_match)
{
  /* Fields of [re] */
  value cpool;
  value normtable;
  int numgroups;
  /* Currently-executing instruction */
  register volatile value * pc;
  intnat instr;
  unsigned char c;
  /* Backtracking */
  struct backtrack_stack initial_stack;
  struct backtrack_stack * stack;
  union backtrack_point * sp;
  union backtrack_point back;
  /* Checking for progress */
  progress_registers re_register;
  /* Recording matched groups */
  struct re_group default_groups[DEFAULT_NUM_GROUPS];
  struct re_group * groups;
  /* Final matching info */
  value result;

  numgroups = Numgroups(re);
  if (numgroups <= DEFAULT_NUM_GROUPS)
    groups = default_groups;
  else
    groups = malloc(sizeof(struct re_group) * numgroups);

  { int i;
    struct re_group * p;
    unsigned char ** q;
    for (p = &groups[1], i = numgroups; i > 1; i--, p++)
      p->start = p->end = NULL;
    for (q = &re_register[0], i = Numregisters(re); i > 0; i--, q++)
      *q = NULL;
  }

  pc = (value *)(uintptr_t)Prog(re);
  initial_stack.previous = NULL;
  stack = &initial_stack;
  sp = stack->point;
  cpool = Cpool(re);
  normtable = Normtable(re);
  groups[0].start = txt;

  while (1) {
    instr = number(*pc++);
    switch (Opcode(instr)) {
    case CHAR:
      if (txt == endtxt) goto prefix_match;
      if (*txt != Arg(instr)) goto backtrack;
      txt++;
      break;
    case CHARNORM:
      if (txt == endtxt) goto prefix_match;
      if (Byte_u(normtable, *txt) != Arg(instr)) goto backtrack;
      txt++;
      break;
    case STRING: {
      const unsigned char * s = str_val(field(cpool, Arg(instr)));
      while ((c = *s++) != 0) {
        if (txt == endtxt) goto prefix_match;
        if (c != *txt) goto backtrack;
        txt++;
      }
      break;
    }
    case STRINGNORM: {
      const unsigned char * s = str_val(field(cpool, Arg(instr)));
      while ((c = *s++) != 0) {
        if (txt == endtxt) goto prefix_match;
        if (c != Byte_u(normtable, *txt)) goto backtrack;
        txt++;
      }
      break;
    }
    case CHARCLASS:
      if (txt == endtxt) goto prefix_match;
      if (! In_bitset(str_val(field(cpool, Arg(instr))), *txt, c))
        goto backtrack;
      txt++;
      break;
    case BOL:
      if (txt > starttxt && txt[-1] != '\n') goto backtrack;
      break;
    case EOL:
      if (txt < endtxt && *txt != '\n') goto backtrack;
      break;
    case WORDBOUNDARY:
      /* At beginning and end of text: no
         At beginning of text: OK if current char is a letter
         At end of text: OK if previous char is a letter
         Otherwise:
           OK if previous char is a letter and current char not a letter
           or previous char is not a letter and current char is a letter */
      if (txt == starttxt) {
        if (txt == endtxt) goto prefix_match;
        if (Is_word_letter(txt[0])) break;
        goto backtrack;
      } else if (txt == endtxt) {
        if (Is_word_letter(txt[-1])) break;
        goto backtrack;
      } else {
        if (Is_word_letter(txt[-1]) != Is_word_letter(txt[0])) break;
        goto backtrack;
      }
    case BEGGROUP: {
      int group_no = Arg(instr);
      struct re_group * group = &(groups[group_no]);
      back.undo.loc = &(group->start);
      back.undo.val = group->start;
      group->start = txt;
      goto push;
    }
    case ENDGROUP: {
      int group_no = Arg(instr);
      struct re_group * group = &(groups[group_no]);
      back.undo.loc = &(group->end);
      back.undo.val = group->end;
      group->end = txt;
      goto push;
    }
    case REFGROUP: {
      int group_no = Arg(instr);
      struct re_group * group = &(groups[group_no]);
      if (group->start == NULL || group->end == NULL) goto backtrack;
      for (unsigned char *s = group->start; s < group->end; s++) {
        if (txt == endtxt) goto prefix_match;
        if (*s != *txt) goto backtrack;
        txt++;
      }
      break;
    }
    case ACCEPT:
      goto accept;
    case SIMPLEOPT: {
      const unsigned char *set = str_val(field(cpool, Arg(instr)));
      if (txt < endtxt && In_bitset(set, *txt, c)) txt++;
      break;
    }
    case SIMPLESTAR: {
      const unsigned char *set = str_val(field(cpool, Arg(instr)));
      while (txt < endtxt && In_bitset(set, *txt, c))
        txt++;
      break;
    }
    case SIMPLEPLUS: {
      const unsigned char *set = str_val(field(cpool, Arg(instr)));
      if (txt == endtxt) goto prefix_match;
      if (! In_bitset(set, *txt, c)) goto backtrack;
      txt++;
      while (txt < endtxt && In_bitset(set, *txt, c))
        txt++;
      break;
    }
    case GOTO:
      pc = pc + SignedArg(instr);
      break;
    case PUSHBACK:
      back.pos.pc = Set_tag(pc + SignedArg(instr));
      back.pos.txt = txt;
      goto push;
    case SETMARK: {
      int reg_no = Arg(instr);
      unsigned char ** reg = &(re_register[reg_no]);
      back.undo.loc = reg;
      back.undo.val = *reg;
      *reg = txt;
      goto push;
    }
    case CHECKPROGRESS: {
      int reg_no = Arg(instr);
      if (re_register[reg_no] == txt)
        goto backtrack;
      break;
    }
    default:
      stub_failwith("impossible case in re_match");
      return integer(0);
    }
    /* Continue with next instruction */
    continue;

  push:
    /* Push an item on the backtrack stack and continue with next instr */
    if (sp == stack->point + BACKTRACK_STACK_BLOCK_SIZE) {
      struct backtrack_stack * newstack =
        malloc(sizeof(struct backtrack_stack));
      newstack->previous = stack;
      stack = newstack;
      sp = stack->point;
    }
    *sp = back;
    sp++;
    continue;

  prefix_match:
    /* We get here when matching failed because the end of text
       was encountered. */
    if (accept_partial_match) goto accept;

  backtrack:
    /* We get here when matching fails.  Backtrack to most recent saved
       program point, undoing variable assignments on the way. */
    while (1) {
      if (sp == stack->point) {
        struct backtrack_stack * prevstack = stack->previous;
        if (prevstack == NULL) goto reject;
        free(stack);
        stack = prevstack;
        sp = stack->point + BACKTRACK_STACK_BLOCK_SIZE;
      }
      sp--;
      if (Tag_is_set(sp->pos.pc)) {
        pc = Clear_tag(sp->pos.pc);
        txt = sp->pos.txt;
        break;
      } else {
        *(sp->undo.loc) = sp->undo.val;
      }
    }
    continue;
  }

 accept:
  /* We get here when the regexp was successfully matched */
  free_backtrack_stack(stack);
  groups[0].end = txt;
  result = re_alloc_groups(re, starttxt, groups);
  if (groups != default_groups) free(groups);
  return result;

 reject:
  /* We get here when the regexp was not matched */
  if (groups != default_groups) free(groups);
  return 0;
}

/* String matching and searching.  All functions return the empty array
   on failure, and an array of positions on success. */

static value empty_array;

static value match_result(value res)
{
    if (res == 0) {
        if (empty_array == 0)
            empty_array = alloc_block(0);
        return empty_array;
    }
    arc_retain_val(res);
    return res;
}

value re_string_match(value re, value str, value pos)
{
  const unsigned char * starttxt = str_val(str);
  const unsigned char * txt = &Byte_u(str, number(pos));
  const unsigned char * endtxt = &Byte_u(str, string_length(str));
  value res;

  if (txt < starttxt || txt > endtxt)
    stub_invalid_argument("Str.string_match");
  res = re_match(re, starttxt, (unsigned char *)(uintptr_t)txt, endtxt, 0);
  return match_result(res);
}

value re_partial_match(value re, value str, value pos)
{
  const unsigned char * starttxt = str_val(str);
  const unsigned char * txt = &Byte_u(str, number(pos));
  const unsigned char * endtxt = &Byte_u(str, string_length(str));
  value res;

  if (txt < starttxt || txt > endtxt)
    stub_invalid_argument("Str.string_partial_match");
  res = re_match(re, starttxt, (unsigned char *)(uintptr_t)txt, endtxt, 1);
  return match_result(res);
}

value re_search_forward(value re, value str, value startpos)
{
  const unsigned char * starttxt = str_val(str);
  const unsigned char * endtxt = &Byte_u(str, string_length(str));
  unsigned char * txt = (unsigned char *)(uintptr_t)&Byte_u(str, number(startpos));
  value res;

  if (txt < starttxt || txt > endtxt)
    stub_invalid_argument("Str.search_forward");
  while (1) {
    res = re_match(re, starttxt, txt, endtxt, 0);
    if (res != 0) break;
    /* Move on to the next character position */
    if (txt >= endtxt) break;
    txt++;
  }
  return match_result(res);
}

value re_search_backward(value re, value str, value startpos)
{
  const unsigned char * starttxt = str_val(str);
  const unsigned char * endtxt = &Byte_u(str, string_length(str));
  unsigned char * txt = (unsigned char *)(uintptr_t)&Byte_u(str, number(startpos));
  value res;

  if (txt < starttxt || txt > endtxt)
    stub_invalid_argument("Str.search_backward");
  while (1) {
    res = re_match(re, starttxt, txt, endtxt, 0);
    if (res != 0) break;
    /* Move back to the previous character position */
    if (txt <= starttxt) break;
    txt--;
  }
  return match_result(res);
}

/* Replacement */

value re_replacement_text(value repl, value groups, value orig)
{
  uintnat start, end, len, n;
  const char * p;
  char * q;
  int c;

  len = 0;
  p = (const char *)(uintptr_t)str_val(repl);
  n = string_length(repl);
  while (n > 0) {
    c = *p++; n--;
    if(c != '\\')
      len++;
    else {
      if (n == 0) stub_failwith("Str.replace: illegal backslash sequence");
      c = *p++; n--;
      switch (c) {
      case '\\':
        len++; break;
      case '0': case '1': case '2': case '3': case '4':
      case '5': case '6': case '7': case '8': case '9':
        c -= '0';
        if ((uintnat)(c*2) >= wosize(groups))
          stub_failwith("Str.replace: reference to unmatched group");
        start = number(field(groups, c*2));
        end = number(field(groups, c*2 + 1));
        if (start == (uintnat) -1)
          stub_failwith("Str.replace: reference to unmatched group");
        len += end - start;
        break;
      default:
        len += 2; break;
      }
    }
  }
  value res = (value)(uintptr_t)arc_alloc_bytes(len);
  p = (const char *)(uintptr_t)str_val(repl);
  q = (char *)(uintptr_t)str_val(res);
  n = string_length(repl);
  while (n > 0) {
    c = *p++; n--;
    if(c != '\\')
      *q++ = c;
    else {
      c = *p++; n--;
      switch (c) {
      case '\\':
        *q++ = '\\'; break;
      case '0': case '1': case '2': case '3': case '4':
      case '5': case '6': case '7': case '8': case '9':
        c -= '0';
        start = number(field(groups, c*2));
        end = number(field(groups, c*2 + 1));
        len = end - start;
        memmove (q, &Byte(orig, start), len);
        q += len;
        break;
      default:
        *q++ = '\\'; *q++ = c; break;
      }
    }
  }
  arc_retain_val(res);
  return res;
}
