/**************************************************************************/
/*  Copyright © 2010-     Markus Mottl                                    */
/*  Copyright © 2007-2010 Jane Street Holding, LLC                        */
/*  Copyright © 2005-2007 Christian Szegedy                               */
/*                                                                        */
/*  Permission is hereby granted, free of charge, to any person           */
/*  obtaining a copy of this software and associated documentation files  */
/*  (the "Software"), to deal in the Software without restriction,        */
/*  including without limitation the rights to use, copy, modify, merge,  */
/*  publish, distribute, sublicense, and/or sell copies of the Software,  */
/*  and to permit persons to whom the Software is furnished to do so,     */
/*  subject to the following conditions:                                  */
/*                                                                        */
/*  The above copyright notice and this permission notice shall be        */
/*  included in all copies or substantial portions of the Software.       */
/*                                                                        */
/*  THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND,       */
/*  EXPRESS OR IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES       */
/*  OF MERCHANTABILITY, FITNESS FOR A PARTICULAR PURPOSE AND              */
/*  NONINFRINGEMENT. IN NO EVENT SHALL THE AUTHORS OR COPYRIGHT HOLDERS   */
/*  BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER LIABILITY, WHETHER IN AN    */
/*  ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING FROM, OUT OF OR IN     */
/*  CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS IN THE      */
/*  SOFTWARE.                                                             */
/**************************************************************************/

#include <limits.h>
#include <stdio.h>
#include <string.h>

/* Native ARC port of sqlite3_stubs.c (upstream binds libsqlite3 through
 * the upstream runtime: custom blocks with GC finalizers, caml_callback,
 * global roots, named values, and the runtime-system lock).
 *
 * ARC adaptations:
 * - ARC owns the native wrappers. The application closes SQLite resources
 *   explicitly with db_close and finalize. A statement retains its database
 *   and SQL for prepare_tail and recompile, including after finalize.
 * - OCaml closures held long-term (user SQL functions, collations) are
 *   retained manually with arc_retain_val instead of global roots.
 * - User-function callbacks call ocamlcc_apply1 on the retained closure.
 * - The upstream runtime-system lock (WITH_RUNTIME_RELEASED) is a
 *   no-op: ARC per-object refcounting needs no global lock.
 * - Unboxed-int externals in upstream sqlite3.ml are boxed here. */
#include "arc.h"

#include <stdatomic.h>
#include <stdarg.h>
#include <stdlib.h>

#include <sqlite3.h>

/* macOS's SDK sqlite3.h does not expose the load-extension API even
   though the system library exports it. */
SQLITE_API int sqlite3_enable_load_extension(sqlite3 *db, int onoff);

#if __GNUC__ >= 3
#if !defined(__FreeBSD__) && !defined(__NetBSD__) && !defined(__DragonFly) &&  \
    !__APPLE__
#define __unused __attribute__((unused))
#endif
#else
#define __unused
#endif

/* Apple's system libsqlite3 does not export the load-extension API. */
#define SQLITE3_DISABLE_LOADABLE_EXTENSIONS 1
#if SQLITE_VERSION_NUMBER >= 3003007 && !SQLITE3_DISABLE_LOADABLE_EXTENSIONS
#define SQLITE_HAS_ENABLE_LOAD_EXTENSION
#endif

#if SQLITE_VERSION_NUMBER >= 3003009
#define my_sqlite3_prepare sqlite3_prepare_v2
#else
#define my_sqlite3_prepare sqlite3_prepare
#endif

#if SQLITE_VERSION_NUMBER >= 3005000
#define SQLITE_HAS_OPEN_V2
#endif

#if SQLITE_VERSION_NUMBER >= 3007014
#define my_sqlite3_close sqlite3_close_v2
#else
#define my_sqlite3_close sqlite3_close
#endif

#if SQLITE_VERSION_NUMBER >= 3006000
#define SQLITE_HAS_OPEN_MUTEX_PARAMS
#endif

#if SQLITE_VERSION_NUMBER >= 3006018
#define SQLITE_HAS_OPEN_CACHE_PARAMS
#endif

#ifndef _WIN32
#include <pthread.h>
#else
#include <windows.h>
typedef DWORD pthread_key_t;

static void destroy_user_exception(void *user_exc_);

static int pthread_key_create(pthread_key_t *key, void (*destructor)(void *)) {
  CAMLassert(destructor == &destroy_user_exception);
  *key = TlsAlloc();
  if (*key == TLS_OUT_OF_INDEXES)
    return GetLastError();
  else
    return 0;
}

static inline void *pthread_getspecific(pthread_key_t key) {
  return TlsGetValue(key);
}

static int pthread_setspecific(pthread_key_t key, void *value) {
  void *old = TlsGetValue(key);
  if (old)
    destroy_user_exception(old);
  return TlsSetValue(key, value);
}
#endif


typedef int64_t value;
typedef uint64_t uintnat;
typedef int64_t intnat;

extern const void *ocamlcc_global_Failure;
extern const void *ocamlcc_global_Not_found;
extern const void *ocamlcc_global_Invalid_argument;

static value integer(int64_t n) { return (value)(((uint64_t)n << 1) | 1); }
static intnat number(value v) { return (intnat)(v >> 1); }
static value Val_bool(int b) { return integer(b != 0); }
static int Bool_val(value v) { return number(v) != 0; }

static value field(value v, intnat i)
{
    return ((const value *)(uintptr_t)v)[i];
}

static const char *string_val(value v)
{
    return (const char *)(uintptr_t)v;
}

static uintnat wosize(value v)
{
    const ArcHeader *hdr = (const ArcHeader *)(uintptr_t)v - 1;
    return (uintnat)(hdr->byte_size / 8);
}

static intnat caml_string_length(value v)
{
    const ArcHeader *hdr = (const ArcHeader *)(uintptr_t)v - 1;
    return (intnat)hdr->reserved;
}

static value caml_copy_string(const char *s)
{
    size_t len = strlen(s);
    char *p = (char *)(uintptr_t)arc_alloc_bytes(len);
    memcpy(p, s, len);
    return (value)(uintptr_t)p;
}

static value caml_copy_double(double d)
{
    double *p = (double *)(uintptr_t)arc_alloc((uint16_t)ARC_TAG_FLOAT, 0u, 8u);
    *p = d;
    return (value)(uintptr_t)p;
}

static value caml_alloc_2(value a, value b)
{
    int64_t *blk = (int64_t *)(uintptr_t)arc_alloc(0u, 2u, 16u);
    blk[0] = a;
    blk[1] = b;
    return (value)(uintptr_t)blk;
}

/* upstream caml_alloc_n(n): fields must be initialized before use
   (arc_alloc does not zero them). */
static value caml_alloc_n(intnat n)
{
    int64_t *blk = (int64_t *)(uintptr_t)arc_alloc(0u, (uint16_t)n,
                                                  (uint32_t)(n * 8));
    for (intnat i = 0; i < n; i++)
        blk[i] = integer(0);
    return (value)(uintptr_t)blk;
}

#define Field(v, i) ((value *)(uintptr_t)(v))[i]
#define Store_field(b, i, v)                                              \
    do { arc_retain_val(v); ((int64_t *)(uintptr_t)(b))[i] = (v); } while (0)
#define Int_val(v) ((int)number(v))
#define Long_val(v) ((intnat)number(v))
#define Val_int(v) integer(v)
#define Val_long(v) integer(v)
#define Val_none integer(0)
#define caml_alloc_some(v)                                                  \
    ({ value *blk = (value *)(uintptr_t)arc_alloc(0u, 1u, 8u);             \
       arc_retain_val(v); blk[0] = (v); (value)(uintptr_t)blk; })
#define Bool_val(v) Bool_val(v)
#define Val_unit integer(0)
#define Atom(x) integer(0)
#define Is_none(x) ((x) == Val_none)
#define Is_some(x) ((x) != Val_none)
#define String_val(v) string_val(v)
#define caml_stat_alloc malloc
#define caml_stat_free free

static value ocamlcc_boxed_int64(int64_t x)
{
    return (value)(uintptr_t)ocamlcc_alloc_custom(ARC_CUSTOM_INT64,
                                                  (uint64_t)x);
}


/* ---- upstream value accessors ---- */
#define Double_val(v) (*(double *)(uintptr_t)(v))
#define Int64_val(v) (*(int64_t *)(uintptr_t)(v))
#define Int32_val(v) ((int32_t)(intnat)field(v, 0))
#define Is_long(v) (((uint64_t)(v) & 1) != 0)
#define Tag_val(v) ((((const ArcHeader *)(uintptr_t)(v)) - 1)->tag)
#define Wosize_val(v) wosize(v)

static value caml_raise_not_found_stub_result;

static void caml_raise_not_found(void)
{
    int64_t *blk = (int64_t *)(uintptr_t)arc_alloc(0u, 2u, 16u);
    blk[0] = (int64_t)(uintptr_t)ocamlcc_global_Not_found;
    blk[1] = integer(0);
    ocamlcc_set_exn((int64_t)(uintptr_t)blk);
}

static value caml_alloc_initialized_string(intnat len, const char *s)
{
    char *p = (char *)(uintptr_t)arc_alloc_bytes(len);
    if (len)
        memcpy(p, s, len);
    return (value)(uintptr_t)p;
}

static value caml_alloc_tagged(intnat n, uint16_t tag)
{
    int64_t *blk = (int64_t *)(uintptr_t)arc_alloc(tag, (uint16_t)n,
                                                  (uint32_t)(n * 8));
    for (intnat i = 0; i < n; i++)
        blk[i] = integer(0);
    return (value)(uintptr_t)blk;
}

static value caml_copy_int32(int32_t x)
{
    return (value)(uintptr_t)ocamlcc_alloc_custom(ARC_CUSTOM_INT32,
                                                  (uint64_t)(uint32_t)x);
}


#define Abstract_tag 251u
#define Data_abstract_val(v) ((void *)(uintptr_t)(v))
#define caml_failwith(msg) \
  stub_raise((value)(uintptr_t)ocamlcc_global_Failure, msg)

static void stub_raise(value tag, const char *msg)
{
    int64_t *blk = (int64_t *)(uintptr_t)arc_alloc(0u, 2u, 16u);
    blk[0] = (int64_t)(uintptr_t)tag;
    blk[1] = (int64_t)(uintptr_t)caml_copy_string(msg);
    ocamlcc_set_exn((int64_t)(uintptr_t)blk);
}

/* Utility definitions */

static inline value Val_string_option(const char *str) {
  if (str == NULL)
    return Val_none;
  value some = caml_alloc_n(1);
  Field(some, 0) = caml_copy_string(str);
  return some;
}

#define WITH_RUNTIME_RELEASED(stmt) stmt

/* Type definitions */

typedef struct user_function {
  value v_fun;
  struct user_function *next;
} user_function;

typedef struct user_collation {
  value v_fun;
  struct user_collation *next;
} user_collation;

typedef struct db_wrap {
  sqlite3 *db;
  int rc;
  _Atomic(int) ref_count;
  user_function *user_functions;
  user_collation *user_collations;
} db_wrap;

typedef struct stmt_wrap {
  sqlite3_stmt *stmt;
  const char *tail;
  int sql_len;
  char sql[];
} stmt_wrap;

/* Handling of exceptions in user-defined SQL-functions */

/* For propagating exceptions from user-defined SQL-functions */
static pthread_key_t user_exception_key;

typedef struct user_exception {
  value exn;
} user_exception;

static inline void create_user_exception(value v_exn) {
  user_exception *user_exn = malloc(sizeof(user_exception));
  user_exn->exn = v_exn;
  arc_retain_val(user_exn->exn);
  pthread_setspecific(user_exception_key, user_exn);
}

static inline void destroy_user_exception(void *user_exc_) {
  user_exception *user_exn = user_exc_;
  arc_release_val(user_exn->exn);
  free(user_exn);
}

static inline void maybe_raise_user_exception(int rc) {
  if (rc == SQLITE_ERROR) {
    user_exception *user_exn = pthread_getspecific(user_exception_key);

    if (user_exn != NULL) {
      value v_exn = user_exn->exn;
      arc_retain_val(v_exn);
      destroy_user_exception(user_exn);
      pthread_setspecific(user_exception_key, NULL);
      /* ARC: installing the exception in the exn slot is enough; the
         generated call site unwinds right after this stub returns. */
      ocamlcc_set_exn((int64_t)(uintptr_t)v_exn);
      arc_release_val(v_exn);
      return;
    }
  }
}

/* Abstract blocks contain unscanned C data. The statement pair owns its
   wrapper and a reference to the database wrapper. */
#define Sqlite3_val(x) ((db_wrap *)Data_abstract_val(x))
#define Sqlite3_stmtw_val(x) ((stmt_wrap *)Data_abstract_val(Field(x, 0)))
#define Sqlite3_stmt_db(x) Field(x, 1)

/* Exceptions */

static value ocaml_sqlite3_InternalError;
static value ocaml_sqlite3_Error;
static value ocaml_sqlite3_RangeError;

static inline void raise_with_two_args(value v_tag, value v_arg1,
                                       value v_arg2) {
  value v_exn = caml_alloc_n(3);
  Store_field(v_exn, 0, v_tag);
  Store_field(v_exn, 1, v_arg1);
  Store_field(v_exn, 2, v_arg2);
  ocamlcc_set_exn((int64_t)(uintptr_t)v_exn);
}

static inline void raise_sqlite3_InternalError(char *msg);


static inline void caml_raise_with_string(value tag, const char *msg) {
  value text = caml_copy_string(msg);
  value *blk = (value *)(uintptr_t)arc_alloc(0u, 2u, 16u);
  Store_field((value)(uintptr_t)blk, 0, tag);
  blk[1] = text;
  ocamlcc_set_exn((int64_t)(uintptr_t)blk);
}

static inline void raise_sqlite3_InternalError(char *msg) {
  caml_raise_with_string(ocaml_sqlite3_InternalError, msg);
}

static inline void range_check(int v, int max) {
  if (v < 0 || v >= max)
    raise_with_two_args(ocaml_sqlite3_RangeError, Val_int(v), Val_int(max));
}

 static void raise_sqlite3_Error(const char *fmt,
                                                   ...) ;

static void raise_sqlite3_Error(const char *fmt, ...) {
  char buf[1024];
  va_list args;

  va_start(args, fmt);
  vsnprintf(buf, sizeof buf, fmt, args);
  va_end(args);

  caml_raise_with_string(ocaml_sqlite3_Error, buf);
}

static void raise_sqlite3_misuse_db(db_wrap *dbw, const char *fmt, ...) {
  char buf[1024];
  va_list args;

  dbw->rc = SQLITE_MISUSE;

  va_start(args, fmt);
  vsnprintf(buf, sizeof buf, fmt, args);
  va_end(args);

  raise_sqlite3_Error("%s", buf);
}

static inline void raise_sqlite3_current(sqlite3 *db, const char *loc) {
  const char *what = sqlite3_errmsg(db);
  if (!what)
    what = "<No error>";
  raise_sqlite3_Error("Sqlite3.%s: %s", loc, what);
}

static inline void check_db(db_wrap *dbw, const char *loc) {
  if (!dbw->db)
    raise_sqlite3_misuse_db(dbw, "Sqlite3.%s called with closed database", loc);
}

static void raise_sqlite3_misuse_stmt(const char *fmt, ...) {
  char buf[1024];
  va_list args;

  va_start(args, fmt);
  vsnprintf(buf, sizeof buf, fmt, args);
  va_end(args);

  caml_raise_with_string(ocaml_sqlite3_Error, buf);
}

static inline void check_stmt(stmt_wrap *stw, char *loc) {
  if (stw->stmt == NULL)
    raise_sqlite3_misuse_stmt("Sqlite3.%s called with finalized stmt", loc);
}

static inline stmt_wrap *safe_get_stmtw(char *loc, value v_stmt) {
  stmt_wrap *stmtw = Sqlite3_stmtw_val(v_stmt);
  check_stmt(stmtw, loc);
  return stmtw;
}

/* Initialization */

value ocaml_sqlite3_init(value internal_error, value error, value range_error) {
  /* Each exception argument has a payload. Its first field is the constructor. */
  ocaml_sqlite3_InternalError = Field(internal_error, 0);
  ocaml_sqlite3_Error = Field(error, 0);
  ocaml_sqlite3_RangeError = Field(range_error, 0);
  arc_retain_val(ocaml_sqlite3_InternalError);
  arc_retain_val(ocaml_sqlite3_Error);
  arc_retain_val(ocaml_sqlite3_RangeError);
  pthread_key_create(&user_exception_key, destroy_user_exception);
  return Val_unit;
}

value ocaml_sqlite3_cleanup(value __unused v_unit) {
  pthread_setspecific(user_exception_key, NULL);
  return Val_unit;
}

/* Conversion from return values */

static inline value Val_rc(int rc) {
  value v_res;
  if (rc >= 0) {
    if (rc <= 26)
      return Val_int(rc);
    if (rc == 100 || rc == 101)
      return Val_int(rc - 73);
  }
  v_res = caml_alloc_n(1);
  Field(v_res, 0) = Val_int(rc);
  return v_res;
}

/* Copying rows */

static inline value copy_string_option_array(const char **strs, int len) {
  if (!len)
    return Atom(0);
  else {
    int i;
    value v_res;

    v_res = caml_alloc_n(len);

    for (i = 0; i < len; ++i) {
      const char *str = strs[i];
      if (str == NULL)
        Field(v_res, i) = Val_none;
      else
        Store_field(v_res, i, caml_alloc_some(caml_copy_string(str)));
    }

    { arc_retain_val(v_res); return v_res; }
  }
}

static inline value copy_not_null_string_array(const char **strs, int len) {
  if (!len)
    return Atom(0);
  else {
    int i;
    value v_res;

    v_res = caml_alloc_n(len);

    for (i = 0; i < len; ++i) {
      const char *str = strs[i];
      if (str == NULL) {
        v_res = (value)NULL;
        break;
      } else
        Store_field(v_res, i, caml_copy_string(str));
    }

    { arc_retain_val(v_res); return v_res; }
  }
}

static inline value safe_copy_header_strings(const char **strs, int len) {
  value v_res = copy_not_null_string_array(strs, len);
  if (v_res == (value)NULL)
    raise_sqlite3_Error("Null element in header");
  return v_res;
}

/* Databases */

/* sqlite3_close_v2 can defer the actual close until the last statement
   is finalized. Retained callbacks must live at least that long. */
static void release_db_user(db_wrap *dbw) {
  if (atomic_fetch_sub(&dbw->ref_count, 1) == 1) {
    user_function *link, *next;
    for (link = dbw->user_functions; link != NULL; link = next) {
      arc_release_val(link->v_fun);
      next = link->next;
      free(link);
    }
    dbw->user_functions = NULL;
    user_collation *link_c, *next_c;
    for (link_c = dbw->user_collations; link_c != NULL; link_c = next_c) {
      arc_release_val(link_c->v_fun);
      next_c = link_c->next;
      free(link_c);
    }
    dbw->user_collations = NULL;
  }
}


#ifdef SQLITE_HAS_OPEN_V2
static inline int get_open_flags(value v_mode, value v_uri, value v_memory,
                                 value v_mutex, value v_cache) {
  int flags;
  switch (Int_val(v_mode)) {
  case 0:
    flags = (SQLITE_OPEN_READWRITE | SQLITE_OPEN_CREATE);
    break;
  case 1:
    flags = SQLITE_OPEN_READWRITE;
    break;
  default:
    flags = SQLITE_OPEN_READONLY;
    break;
  }
  if (Bool_val(v_uri))
    flags |= SQLITE_OPEN_URI;
  if (Bool_val(v_memory))
    flags |= SQLITE_OPEN_MEMORY;
  switch (Int_val(v_mutex)) {
  case 0:
    break;
#ifdef SQLITE_HAS_OPEN_MUTEX_PARAMS
  case 1:
    flags |= SQLITE_OPEN_NOMUTEX;
    break;
  default:
    flags |= SQLITE_OPEN_FULLMUTEX;
    break;
#else
  default:
    caml_failwith(
        "SQLite3 version < 3.6.0 does not support mutex parameters for open");
#endif
  }
  switch (Int_val(v_cache)) {
  case 0:
    break;
#ifdef SQLITE_HAS_OPEN_CACHE_PARAMS
  case 1:
    flags |= SQLITE_OPEN_SHAREDCACHE;
    break;
  default:
    flags |= SQLITE_OPEN_PRIVATECACHE;
    break;
#else
  default:
    caml_failwith(
        "SQLite3 version < 3.6.18 does not support cache parameters for open");
#endif
  }
  return flags;
}
#endif

value ocaml_sqlite3_version(value __unused v_dummy) {
  return Val_int(sqlite3_libversion_number());
}

value ocaml_sqlite3_version_info(value __unused v_dummy) {
  return caml_copy_string(sqlite3_libversion());
}

value ocaml_sqlite3_open(value v_mode, value v_uri, value v_memory,
                                 value v_mutex, value v_cache, value v_vfs_opt,
                                 value v_file) {
  sqlite3 *db;
  int res;
#ifdef SQLITE_HAS_OPEN_V2
  int flags = get_open_flags(v_mode, v_uri, v_memory, v_mutex, v_cache);
  char *vfs;
#endif
  int file_len = caml_string_length(v_file) + 1;
  char *file;

#ifdef SQLITE_HAS_OPEN_V2
  if (Is_none(v_vfs_opt))
    vfs = NULL;
  else {
    value v_vfs = Field(v_vfs_opt, 0);
    int vfs_len = caml_string_length(v_vfs) + 1;
    vfs = malloc(vfs_len);
    memcpy(vfs, String_val(v_vfs), vfs_len);
  }
#else
  if (Int_val(v_mode) || Bool_val(v_uri) || Bool_val(v_memory) ||
      Int_val(v_mutex) || Int_val(v_cache))
    caml_failwith("SQLite3 version < 3.5 does not support open flags");
  if (Is_some(v_vfs_opt))
    caml_failwith("SQLite3 version < 3.5 does not support VFS modules");
#endif

  file = malloc(file_len);
  memcpy(file, String_val(v_file), file_len);

#ifdef SQLITE_HAS_OPEN_V2
  res = sqlite3_open_v2(file, &db, flags, vfs);
  free(vfs);
#else
  res = sqlite3_open(file, &db);
#endif
  free(file);

  if (res) {
    char msg[1024];
    if (db) {
      /* Can't use the return value of `sqlite3_errmsg()` after closing the
       * database. */
      snprintf(msg, sizeof msg, "%s", sqlite3_errmsg(db));
      my_sqlite3_close(db);
    } else {
      strcpy(msg, "<unknown_error>");
    }
    raise_sqlite3_Error("error opening database: %s", msg);
    return Val_unit;
  }
  if (!db) {
    raise_sqlite3_InternalError("open returned neither a database nor an error");
    return Val_unit;
  }
  db_wrap *dbw = arc_alloc(Abstract_tag, 0, sizeof(*dbw));
  dbw->db = db;
  dbw->rc = SQLITE_OK;
  atomic_init(&dbw->ref_count, 1);
  dbw->user_functions = NULL;
  dbw->user_collations = NULL;
  return (value)(uintptr_t)dbw;
}

value ocaml_sqlite3_open_bc(value *argv, int __unused argn) {
  return ocaml_sqlite3_open(argv[0], argv[1], argv[2], argv[3], argv[4], argv[5],
                           argv[6]);
}

value ocaml_sqlite3_close(value v_db) {
  int ret;
  db_wrap *dbw = Sqlite3_val(v_db);
  if (!dbw->db) {
    check_db(dbw, "close");
    return Val_unit;
  }
  WITH_RUNTIME_RELEASED(ret = my_sqlite3_close(dbw->db));
  if (ret == SQLITE_OK) {
    dbw->db = NULL;
    release_db_user(dbw);
  }
  return Val_bool(ret == SQLITE_OK);
}

#ifdef SQLITE_HAS_ENABLE_LOAD_EXTENSION
value ocaml_sqlite3_enable_load_extension(value v_db, value v_onoff) {
  int ret;
  int onoff = Bool_val(v_onoff);
  db_wrap *dbw = Sqlite3_val(v_db);
  WITH_RUNTIME_RELEASED(ret = sqlite3_enable_load_extension(dbw->db, onoff));
  { arc_retain_val(Val_bool(ret == SQLITE_OK)); return Val_bool(ret == SQLITE_OK); }
}
#else
value ocaml_sqlite3_enable_load_extension(value __unused v_db,
                                                  value __unused v_onoff) {
  caml_failwith("enable_load_extension: unsupported");
}
#endif

/* Informational functions */

value ocaml_sqlite3_errcode(value v_db) {
  db_wrap *dbw = Sqlite3_val(v_db);
  check_db(dbw, "errcode");
  return Val_rc(sqlite3_errcode(dbw->db));
}

value ocaml_sqlite3_extended_errcode_int(value v_db) {
  db_wrap *dbw = Sqlite3_val(v_db);
  check_db(dbw, "extended_errcode");
  return Val_int(sqlite3_extended_errcode(dbw->db));
}

value ocaml_sqlite3_errmsg(value v_db) {
  db_wrap *dbw = Sqlite3_val(v_db);
  check_db(dbw, "errmsg");
  return caml_copy_string(sqlite3_errmsg(dbw->db));
}

int64_t ocaml_sqlite3_last_insert_rowid(value v_db) {
  db_wrap *dbw = Sqlite3_val(v_db);
  check_db(dbw, "last_insert_rowid");
  return sqlite3_last_insert_rowid(dbw->db);
}

value ocaml_sqlite3_last_insert_rowid_bc(value v_db) {
  return ocamlcc_boxed_int64(ocaml_sqlite3_last_insert_rowid(v_db));
}

/* Execution and callbacks */

typedef struct callback_with_exn {
  value *cbp;
  value *exn;
} callback_with_exn;

static inline int exec_callback(void *cbx_, int num_columns, char **row,
                                char **header) {
  callback_with_exn *cbx = cbx_;
  value v_row, v_header;


  v_row = copy_string_option_array((const char **)row, num_columns);

  v_header = safe_copy_header_strings((const char **)header, num_columns);

  {
    (void)ocamlcc_apply2(*cbx->cbp, v_row, v_header);
    value exn = ocamlcc_get_exn();
    if (exn != 0) {
      ocamlcc_set_exn(0);
      *cbx->exn = exn;
      return 1;
    }
  }


  return 0;
}

value ocaml_sqlite3_exec(value v_db, value v_maybe_cb, value v_sql) {
  value v_cb = 0, v_exn = 0;
  callback_with_exn cbx;
  db_wrap *dbw = Sqlite3_val(v_db);
  int len = caml_string_length(v_sql) + 1;
  char *sql;
  int rc;
  sqlite3_callback cb = NULL;

  check_db(dbw, "exec");
  sql = malloc(len);
  memcpy(sql, String_val(v_sql), len);
  cbx.cbp = &v_cb;
  cbx.exn = &v_exn;

  if (Is_some(v_maybe_cb)) {
    v_cb = Field(v_maybe_cb, 0);
    cb = exec_callback;
  }

  WITH_RUNTIME_RELEASED({
    rc = sqlite3_exec(dbw->db, sql, cb, (void *)&cbx, NULL);
    free(sql);
  });

  if (rc == SQLITE_ABORT) {
    ocamlcc_set_exn((int64_t)(uintptr_t)*cbx.exn);
    return Val_rc(rc);
  }
  maybe_raise_user_exception(rc);

  return Val_rc(rc);
}

static inline int exec_callback_no_headers(void *cbx_, int num_columns,
                                           char **row, char __unused **header) {
  callback_with_exn *cbx = cbx_;
  value v_row, v_ret;


  v_row = copy_string_option_array((const char **)row, num_columns);
  {
    v_ret = ocamlcc_apply1(*cbx->cbp, v_row);
    value exn = ocamlcc_get_exn();
    if (exn != 0) {
      ocamlcc_set_exn(0);
      *cbx->exn = exn;
      return 1;
    }
  }


  return 0;
}

value ocaml_sqlite3_exec_no_headers(value v_db, value v_cb,
                                            value v_sql) {
  value v_exn = 0;
  callback_with_exn cbx;
  db_wrap *dbw = Sqlite3_val(v_db);
  int len = caml_string_length(v_sql) + 1;
  char *sql;
  int rc;

  check_db(dbw, "exec_no_headers");
  sql = malloc(len);
  memcpy(sql, String_val(v_sql), len);
  cbx.cbp = &v_cb;
  cbx.exn = &v_exn;

  WITH_RUNTIME_RELEASED({
    rc = sqlite3_exec(dbw->db, sql, exec_callback_no_headers, (void *)&cbx,
                      NULL);
    free(sql);
  });

  if (rc == SQLITE_ABORT) {
    ocamlcc_set_exn((int64_t)(uintptr_t)*cbx.exn);
    return Val_rc(rc);
  }
  maybe_raise_user_exception(rc);

  return Val_rc(rc);
}

static inline int exec_not_null_callback(void *cbx_, int num_columns,
                                         char **row, char **header) {
  callback_with_exn *cbx = cbx_;
  value v_row, v_header;


  v_row = copy_not_null_string_array((const char **)row, num_columns);

  if (v_row == (value)NULL) {
    return 1;
  }

  v_header = safe_copy_header_strings((const char **)header, num_columns);

  {
    (void)ocamlcc_apply2(*cbx->cbp, v_row, v_header);
    value exn = ocamlcc_get_exn();
    if (exn != 0) {
      ocamlcc_set_exn(0);
      *cbx->exn = exn;
      return 1;
    }
  }


  return 0;
}

value ocaml_sqlite3_exec_not_null(value v_db, value v_cb, value v_sql) {
  value v_exn = 0;
  callback_with_exn cbx;
  db_wrap *dbw = Sqlite3_val(v_db);
  int len = caml_string_length(v_sql) + 1;
  char *sql;
  int rc;

  check_db(dbw, "exec_not_null");
  sql = malloc(len);
  memcpy(sql, String_val(v_sql), len);
  cbx.cbp = &v_cb;
  cbx.exn = &v_exn;

  WITH_RUNTIME_RELEASED({
    rc = sqlite3_exec(dbw->db, sql, exec_not_null_callback, (void *)&cbx, NULL);
    free(sql);
  });

  if (rc == SQLITE_ABORT) {
    if (*cbx.exn != 0)
      ocamlcc_set_exn((int64_t)(uintptr_t)*cbx.exn);
    else
      raise_sqlite3_Error("Null element in row");
  }
  maybe_raise_user_exception(rc);

  return Val_rc(rc);
}

static inline int exec_not_null_no_headers_callback(void *cbx_, int num_columns,
                                                    char **row,
                                                    char __unused **header) {
  callback_with_exn *cbx = cbx_;
  value v_row, v_ret;


  v_row = copy_not_null_string_array((const char **)row, num_columns);
  if (v_row == (value)NULL) {
    return 1;
  }

  {
    v_ret = ocamlcc_apply1(*cbx->cbp, v_row);
    value exn = ocamlcc_get_exn();
    if (exn != 0) {
      ocamlcc_set_exn(0);
      *cbx->exn = exn;
      return 1;
    }
  }


  return 0;
}

value ocaml_sqlite3_exec_not_null_no_headers(value v_db, value v_cb,
                                                     value v_sql) {
  value v_exn = 0;
  callback_with_exn cbx;
  db_wrap *dbw = Sqlite3_val(v_db);
  int len = caml_string_length(v_sql) + 1;
  char *sql;
  int rc;

  check_db(dbw, "exec_not_null_no_headers");
  sql = malloc(len);
  memcpy(sql, String_val(v_sql), len);
  cbx.cbp = &v_cb;
  cbx.exn = &v_exn;

  WITH_RUNTIME_RELEASED({
    rc = sqlite3_exec(dbw->db, sql, exec_not_null_no_headers_callback,
                      (void *)&cbx, NULL);
    free(sql);
  });

  if (rc == SQLITE_ABORT) {
    if (*cbx.exn != 0)
      ocamlcc_set_exn((int64_t)(uintptr_t)*cbx.exn);
    else
      raise_sqlite3_Error("Null element in row");
  }
  maybe_raise_user_exception(rc);

  return Val_rc(rc);
}

/* Statements */

static value prepare_it(value v_db, const char *sql, intnat sql_len,
                        const char *loc) {
  db_wrap *dbw = Sqlite3_val(v_db);
  if (!dbw->db) {
    check_db(dbw, loc);
    return Val_unit;
  }
  if (sql_len < 0 || sql_len > INT_MAX) {
    raise_sqlite3_Error("Sqlite3.%s: SQL too long", loc);
    return Val_unit;
  }
  stmt_wrap *stmtw = arc_alloc(Abstract_tag, 0, sizeof(*stmtw) + sql_len + 1);
  memcpy(stmtw->sql, sql, sql_len);
  stmtw->sql[sql_len] = '\0';
  stmtw->sql_len = (int)sql_len;
  int rc;
  WITH_RUNTIME_RELEASED(rc = my_sqlite3_prepare(dbw->db, stmtw->sql,
      stmtw->sql_len, &stmtw->stmt, &stmtw->tail));
  if (rc != SQLITE_OK || !stmtw->stmt) {
    arc_release(stmtw);
    if (rc != SQLITE_OK)
      raise_sqlite3_current(dbw->db, loc);
    else
      raise_sqlite3_Error("No code compiled from %s", sql);
    return Val_unit;
  }
  atomic_fetch_add(&dbw->ref_count, 1);
  arc_retain_val(v_db);
  return caml_alloc_2((value)(uintptr_t)stmtw, v_db);
}

value ocaml_sqlite3_stmt_finalize(value v_stmt) {
  stmt_wrap *stmtw = safe_get_stmtw("finalize", v_stmt);
  if (!stmtw->stmt)
    return Val_unit;
  int rc;
  WITH_RUNTIME_RELEASED(rc = sqlite3_finalize(stmtw->stmt));
  stmtw->stmt = NULL;
  release_db_user(Sqlite3_val(Sqlite3_stmt_db(v_stmt)));
  return Val_rc(rc);
}

value ocaml_sqlite3_stmt_reset(value v_stmt) {
  sqlite3_stmt *stmt = safe_get_stmtw("reset", v_stmt)->stmt;
  int rc;
  WITH_RUNTIME_RELEASED(rc = sqlite3_reset(stmt));
  return Val_rc(rc);
}

value ocaml_sqlite3_prepare(value v_db, value v_sql) {
  return prepare_it(v_db, String_val(v_sql), caml_string_length(v_sql), "prepare");
}

value ocaml_sqlite3_prepare_tail(value v_stmt) {
  char *loc = "prepare_tail";
  stmt_wrap *stmtw = Sqlite3_stmtw_val(v_stmt);
  if (stmtw->tail && *(stmtw->tail)) {
    int tail_len = stmtw->sql_len - (stmtw->tail - stmtw->sql);
    value stmt = prepare_it(Sqlite3_stmt_db(v_stmt), stmtw->tail, tail_len, loc);
    if (stmt == Val_unit)
      return Val_unit;
    value some = caml_alloc_some(stmt);
    arc_release_val(stmt);
    return some;
  }
  return Val_none;
}

value ocaml_sqlite3_recompile(value v_stmt) {
  stmt_wrap *stmtw = Sqlite3_stmtw_val(v_stmt);
  db_wrap *dbw = Sqlite3_val(Sqlite3_stmt_db(v_stmt));
  if (!dbw->db) {
    check_db(dbw, "recompile");
    return Val_unit;
  }
  if (stmtw->stmt) {
    sqlite3_finalize(stmtw->stmt);
    release_db_user(dbw);
  }
  stmtw->stmt = NULL;
  int rc = my_sqlite3_prepare(dbw->db, stmtw->sql, stmtw->sql_len,
                              &stmtw->stmt, &stmtw->tail);
  if (rc == SQLITE_OK && stmtw->stmt)
    atomic_fetch_add(&dbw->ref_count, 1);
  else {
    if (rc != SQLITE_OK)
      raise_sqlite3_current(dbw->db, "recompile");
    else
      raise_sqlite3_Error("No code recompiled from %s", stmtw->sql);
  }
  return Val_unit;
}

/* bind_parameter_count */

intnat ocaml_sqlite3_bind_parameter_count(value v_stmt) {
  sqlite3_stmt *stmt = safe_get_stmtw("bind_parameter_count", v_stmt)->stmt;
  return sqlite3_bind_parameter_count(stmt);
}

value ocaml_sqlite3_bind_parameter_count_bc(value v_stmt) {
  return Val_int(ocaml_sqlite3_bind_parameter_count(v_stmt));
}

/* bind_parameter_name */

value ocaml_sqlite3_bind_parameter_name(value v_stmt, intnat pos) {
  sqlite3_stmt *stmt = safe_get_stmtw("bind_parameter_name", v_stmt)->stmt;
  range_check(pos - 1, sqlite3_bind_parameter_count(stmt));
  return Val_string_option(sqlite3_bind_parameter_name(stmt, pos));
}

value ocaml_sqlite3_bind_parameter_name_bc(value v_stmt, value v_pos) {
  return ocaml_sqlite3_bind_parameter_name(v_stmt, Int_val(v_pos));
}

/* bind_parameter_index */

intnat ocaml_sqlite3_bind_parameter_index(value v_stmt, value v_name) {
  sqlite3_stmt *stmt = safe_get_stmtw("bind_parameter_index", v_stmt)->stmt;
  const char *parm_name = String_val(v_name);
  int index = sqlite3_bind_parameter_index(stmt, parm_name);
  if (!index)
    caml_raise_not_found();
  return index;
}

value ocaml_sqlite3_bind_parameter_index_bc(value v_stmt,
                                                    value v_name) {
  return Val_int(ocaml_sqlite3_bind_parameter_index(v_stmt, v_name));
}

/* bind_blob */

value ocaml_sqlite3_bind_blob(value v_stmt, intnat pos, value v_str) {
  sqlite3_stmt *stmt = safe_get_stmtw("bind_blob", v_stmt)->stmt;
  range_check(pos - 1, sqlite3_bind_parameter_count(stmt));
  return Val_rc(sqlite3_bind_blob(stmt, pos, String_val(v_str),
                                  caml_string_length(v_str), SQLITE_TRANSIENT));
}

value ocaml_sqlite3_bind_blob_bc(value v_stmt, value v_pos,
                                         value v_str) {
  return ocaml_sqlite3_bind_blob(v_stmt, Int_val(v_pos), v_str);
}

/* bind_double */

value ocaml_sqlite3_bind_double(value v_stmt, intnat pos, double n) {
  sqlite3_stmt *stmt = safe_get_stmtw("bind_double", v_stmt)->stmt;
  range_check(pos - 1, sqlite3_bind_parameter_count(stmt));
  return Val_rc(sqlite3_bind_double(stmt, pos, n));
}

value ocaml_sqlite3_bind_double_bc(value v_stmt, value v_pos,
                                           value v_n) {
  return ocaml_sqlite3_bind_double(v_stmt, Int_val(v_pos), Double_val(v_n));
}

/* `bind_int32` */

value ocaml_sqlite3_bind_int32(value v_stmt, intnat pos, int32_t n) {
  sqlite3_stmt *stmt = safe_get_stmtw("bind_int32", v_stmt)->stmt;
  range_check(pos - 1, sqlite3_bind_parameter_count(stmt));
  return Val_rc(sqlite3_bind_int(stmt, pos, n));
}

value ocaml_sqlite3_bind_int32_bc(value v_stmt, value v_pos,
                                          value v_n) {
  return ocaml_sqlite3_bind_int32(v_stmt, Int_val(v_pos), Int32_val(v_n));
}

/* `bind_int64` */

value ocaml_sqlite3_bind_int64(value v_stmt, intnat pos, int64_t n) {
  sqlite3_stmt *stmt = safe_get_stmtw("bind_int64", v_stmt)->stmt;
  range_check(pos - 1, sqlite3_bind_parameter_count(stmt));
  return Val_rc(sqlite3_bind_int64(stmt, pos, n));
}

value ocaml_sqlite3_bind_int64_bc(value v_stmt, value v_pos,
                                          value v_n) {
  return ocaml_sqlite3_bind_int64(v_stmt, Int_val(v_pos), Int64_val(v_n));
}

/* bind_text */

value ocaml_sqlite3_bind_text(value v_stmt, intnat pos, value v_str) {
  sqlite3_stmt *stmt = safe_get_stmtw("bind_text", v_stmt)->stmt;
  range_check(pos - 1, sqlite3_bind_parameter_count(stmt));
  return Val_rc(sqlite3_bind_text(stmt, pos, String_val(v_str),
                                  caml_string_length(v_str), SQLITE_TRANSIENT));
}

value ocaml_sqlite3_bind_text_bc(value v_stmt, value v_pos,
                                         value v_str) {
  return ocaml_sqlite3_bind_text(v_stmt, Int_val(v_pos), v_str);
}

/* bind */

value ocaml_sqlite3_bind(value v_stmt, intnat pos, value v_data) {
  sqlite3_stmt *stmt = safe_get_stmtw("bind", v_stmt)->stmt;
  range_check(pos - 1, sqlite3_bind_parameter_count(stmt));
  if (Is_long(v_data)) {
    switch (Int_val(v_data)) {
    case 1:
      return Val_rc(sqlite3_bind_null(stmt, pos));
    default:
      return Val_rc(SQLITE_ERROR);
    }
  } else {
    value v_field = Field(v_data, 0);
    switch (Tag_val(v_data)) {
    case 0:
      return Val_rc(sqlite3_bind_int64(stmt, pos, Int64_val(v_field)));
    case 1:
      return Val_rc(sqlite3_bind_double(stmt, pos, Double_val(v_field)));
    case 2:
      return Val_rc(sqlite3_bind_text(stmt, pos, String_val(v_field),
                                      caml_string_length(v_field),
                                      SQLITE_TRANSIENT));
    case 3:
      return Val_rc(sqlite3_bind_blob(stmt, pos, String_val(v_field),
                                      caml_string_length(v_field),
                                      SQLITE_TRANSIENT));
    }
  }
  return Val_rc(SQLITE_ERROR);
}

value ocaml_sqlite3_bind_bc(value v_stmt, value v_pos, value v_data) {
  return ocaml_sqlite3_bind(v_stmt, Int_val(v_pos), v_data);
}

/* clear_bindings */

value ocaml_sqlite3_clear_bindings(value v_stmt) {
  sqlite3_stmt *stmt = safe_get_stmtw("clear_bindings", v_stmt)->stmt;
  return Val_rc(sqlite3_clear_bindings(stmt));
}

value ocaml_sqlite3_column_name(value v_stmt, intnat pos) {
  sqlite3_stmt *stmt = safe_get_stmtw("column_name", v_stmt)->stmt;
  range_check(pos, sqlite3_column_count(stmt));
  return caml_copy_string(sqlite3_column_name(stmt, pos));
}

value ocaml_sqlite3_column_name_bc(value v_stmt, value v_pos) {
  value v_arr = 0, v_tmp = 0;
  return ocaml_sqlite3_column_name(v_stmt, Int_val(v_pos));
}

value ocaml_sqlite3_column_decltype(value v_stmt, intnat pos) {
  sqlite3_stmt *stmt = safe_get_stmtw("column_decltype", v_stmt)->stmt;
  range_check(pos, sqlite3_column_count(stmt));
  return Val_string_option(sqlite3_column_decltype(stmt, pos));
}

value ocaml_sqlite3_column_decltype_bc(value v_stmt, value v_pos) {
  value v_arr = 0, v_tmp = 0;
  return ocaml_sqlite3_column_decltype(v_stmt, Int_val(v_pos));
}

value ocaml_sqlite3_step(value v_stmt) {
  sqlite3_stmt *stmt = safe_get_stmtw("step", v_stmt)->stmt;
  int rc;
  WITH_RUNTIME_RELEASED(rc = sqlite3_step(stmt));
  return Val_rc(rc);
}

/* data_count */

intnat ocaml_sqlite3_data_count(value v_stmt) {
  sqlite3_stmt *stmt = safe_get_stmtw("data_count", v_stmt)->stmt;
  return sqlite3_data_count(stmt);
}

value ocaml_sqlite3_data_count_bc(value v_stmt) {
  return Val_int(ocaml_sqlite3_data_count(v_stmt));
}

/* column_count */

intnat ocaml_sqlite3_column_count(value v_stmt) {
  sqlite3_stmt *stmt = safe_get_stmtw("column_count", v_stmt)->stmt;
  return sqlite3_column_count(stmt);
}

value ocaml_sqlite3_column_count_bc(value v_stmt) {
  return Val_int(ocaml_sqlite3_column_count(v_stmt));
}

/* column_is_null */

value ocaml_sqlite3_column_is_null(value v_stmt, intnat pos) {
  sqlite3_stmt *stmt = safe_get_stmtw("column_is_null", v_stmt)->stmt;
  range_check(pos, sqlite3_column_count(stmt));
  return Val_bool(sqlite3_column_type(stmt, pos) == SQLITE_NULL);
}

value ocaml_sqlite3_column_is_null_bc(value v_stmt, value v_pos) {
  value v_arr = 0, v_tmp = 0;
  return ocaml_sqlite3_column_is_null(v_stmt, Int_val(v_pos));
}

/* Column getters transfer fresh ARC allocations to the caller. The
   sqlite3_column_* buffers themselves are borrowed until the next step. */
/* column_blob */

value ocaml_sqlite3_column_blob(value v_stmt, intnat pos) {
  int len;
  value v_str;
  sqlite3_stmt *stmt = safe_get_stmtw("column_blob", v_stmt)->stmt;
  range_check(pos, sqlite3_column_count(stmt));
  len = sqlite3_column_bytes(stmt, pos);
  v_str = caml_alloc_initialized_string(len, sqlite3_column_blob(stmt, pos));
  return v_str;
}

value ocaml_sqlite3_column_blob_bc(value v_stmt, value v_pos) {
  value v_arr = 0, v_tmp = 0;
  return ocaml_sqlite3_column_blob(v_stmt, Int_val(v_pos));
}

/* column_double */

double ocaml_sqlite3_column_double(value v_stmt, intnat pos) {
  sqlite3_stmt *stmt = safe_get_stmtw("column_double", v_stmt)->stmt;
  range_check(pos, sqlite3_column_count(stmt));
  return sqlite3_column_double(stmt, pos);
}

value ocaml_sqlite3_column_double_bc(value v_stmt, value v_pos) {
  value v_arr = 0, v_tmp = 0;
  return caml_copy_double(ocaml_sqlite3_column_double(v_stmt, Int_val(v_pos)));
}

/* `column_int32` */

int32_t ocaml_sqlite3_column_int32(value v_stmt, intnat pos) {
  sqlite3_stmt *stmt = safe_get_stmtw("column_int32", v_stmt)->stmt;
  range_check(pos, sqlite3_column_count(stmt));
  return sqlite3_column_int(stmt, pos);
}

value ocaml_sqlite3_column_int32_bc(value v_stmt, value v_pos) {
  value v_arr = 0, v_tmp = 0;
  return caml_copy_int32(ocaml_sqlite3_column_int32(v_stmt, Int_val(v_pos)));
}

/* `column_int64` */

int64_t ocaml_sqlite3_column_int64(value v_stmt, intnat pos) {
  sqlite3_stmt *stmt = safe_get_stmtw("column_int64", v_stmt)->stmt;
  range_check(pos, sqlite3_column_count(stmt));
  return sqlite3_column_int64(stmt, pos);
}

value ocaml_sqlite3_column_int64_bc(value v_stmt, value v_pos) {
  value v_arr = 0, v_tmp = 0;
  return ocamlcc_boxed_int64(ocaml_sqlite3_column_int64(v_stmt, Int_val(v_pos)));
}

/* column_text */

value ocaml_sqlite3_column_text(value v_stmt, intnat pos) {
  int len;
  value v_str;
  sqlite3_stmt *stmt = safe_get_stmtw("column_text", v_stmt)->stmt;
  range_check(pos, sqlite3_column_count(stmt));
  len = sqlite3_column_bytes(stmt, pos);
  v_str = caml_alloc_initialized_string(len,
                                        (char *)sqlite3_column_text(stmt, pos));
  return v_str;
}

value ocaml_sqlite3_column_text_bc(value v_stmt, value v_pos) {
  value v_arr = 0, v_tmp = 0;
  return ocaml_sqlite3_column_text(v_stmt, Int_val(v_pos));
}

/* column */

value ocaml_sqlite3_column(value v_stmt, intnat pos) {
  value v_res;
  value v_tmp = 0;
  sqlite3_stmt *stmt = safe_get_stmtw("column", v_stmt)->stmt;
  int len;
  range_check(pos, sqlite3_column_count(stmt));
  switch (sqlite3_column_type(stmt, pos)) {
  case SQLITE_INTEGER:
    v_tmp = ocamlcc_boxed_int64(sqlite3_column_int64(stmt, pos));
    v_res = caml_alloc_n(1);
    Field(v_res, 0) = v_tmp;
    break;
  case SQLITE_FLOAT:
    v_tmp = caml_copy_double(sqlite3_column_double(stmt, pos));
    v_res = caml_alloc_tagged(1, 1);
    Field(v_res, 0) = v_tmp;
    break;
  case SQLITE3_TEXT:
    len = sqlite3_column_bytes(stmt, pos);
    v_tmp = caml_alloc_initialized_string(
        len, (char *)sqlite3_column_text(stmt, pos));
    v_res = caml_alloc_tagged(1, 2);
    Field(v_res, 0) = v_tmp;
    break;
  case SQLITE_BLOB:
    len = sqlite3_column_bytes(stmt, pos);
    v_tmp = caml_alloc_initialized_string(len, sqlite3_column_blob(stmt, pos));
    v_res = caml_alloc_tagged(1, 3);
    Field(v_res, 0) = v_tmp;
    break;
  case SQLITE_NULL:
    v_res = Val_int(1);
    break;
  default:
    v_res = Val_int(0);
  }
  return v_res;
}

value ocaml_sqlite3_column_bc(value v_stmt, value v_pos) {
  return ocaml_sqlite3_column(v_stmt, Int_val(v_pos));
}

intnat ocaml_sqlite3_sleep(intnat duration) {
  intnat res;
  WITH_RUNTIME_RELEASED(res = sqlite3_sleep(duration));
  return res;
}

value ocaml_sqlite3_sleep_bc(value v_duration) {
  return Val_int(ocaml_sqlite3_sleep(Int_val(v_duration)));
}

/* User-defined functions */

static inline value ocaml_sqlite3_wrap_values(int argc, sqlite3_value **args) {
  if (argc <= 0 || args == NULL)
    return Atom(0);
  else {
    int i, len;
    value v_res;
    value v_arr = 0, v_tmp = 0;
    v_arr = caml_alloc_n(argc);
    for (i = 0; i < argc; ++i) {
      sqlite3_value *arg = args[i];
      switch (sqlite3_value_type(arg)) {
      case SQLITE_INTEGER:
        v_tmp = ocamlcc_boxed_int64(sqlite3_value_int64(arg));
        v_res = caml_alloc_n(1);
        Field(v_res, 0) = v_tmp;
        break;
      case SQLITE_FLOAT:
        v_tmp = caml_copy_double(sqlite3_value_double(arg));
        v_res = caml_alloc_tagged(1, 1);
        Field(v_res, 0) = v_tmp;
        break;
      case SQLITE3_TEXT:
        len = sqlite3_value_bytes(arg);
        v_tmp =
            caml_alloc_initialized_string(len, (char *)sqlite3_value_text(arg));
        v_res = caml_alloc_tagged(1, 2);
        Field(v_res, 0) = v_tmp;
        break;
      case SQLITE_BLOB:
        len = sqlite3_value_bytes(arg);
        v_tmp = caml_alloc_initialized_string(len, sqlite3_value_blob(arg));
        v_res = caml_alloc_tagged(1, 3);
        Field(v_res, 0) = v_tmp;
        break;
      case SQLITE_NULL:
        v_res = Val_int(1);
        break;
      default:
        v_res = Val_none;
      }
      Store_field(v_arr, i, v_res);
    }
    { arc_retain_val(v_arr); return v_arr; }
  }
}

static inline void exception_result_slot(sqlite3_context *ctx) {
  value v_exn = ocamlcc_get_exn();
  ocamlcc_set_exn(0);
  create_user_exception(v_exn);
  arc_release_val(v_exn); /* create_user_exception retained its own copy */
  sqlite3_result_error(ctx, "OCaml callback raised an exception", -1);
}

static inline void set_sqlite3_result(sqlite3_context *ctx, value v_res) {
  if (Is_long(v_res))
    sqlite3_result_null(ctx);
  else {
    value v = Field(v_res, 0);
    switch (Tag_val(v_res)) {
    case 0:
      sqlite3_result_int64(ctx, Int64_val(v));
      break;
    case 1:
      sqlite3_result_double(ctx, Double_val(v));
      break;
    case 2:
      sqlite3_result_text(ctx, String_val(v), caml_string_length(v),
                          SQLITE_TRANSIENT);
      break;
    case 3:
      sqlite3_result_blob(ctx, String_val(v), caml_string_length(v),
                          SQLITE_TRANSIENT);
      break;
    default:
      sqlite3_result_error(ctx, "unknown value returned by callback", -1);
    }
  }
}

static void ocaml_sqlite3_user_function(sqlite3_context *ctx, int argc,
                                       sqlite3_value **argv) {
  user_function *data = sqlite3_user_data(ctx);
  value v_args, v_res;
  v_args = ocaml_sqlite3_wrap_values(argc, argv);
  v_res = ocamlcc_apply1(Field(data->v_fun, 1), v_args);
  if (ocamlcc_get_exn() != 0)
    exception_result_slot(ctx);
  else
    set_sqlite3_result(ctx, v_res);
}

typedef struct agg_ctx {
  int initialized;
  value v_acc;
} agg_ctx;

#define MK_USER_FUNCTION_STEP_INVERSE(NAME, GET_FUN)                           \
  static void ocaml_sqlite3_user_function_##NAME(                               \
      sqlite3_context *ctx, int argc, sqlite3_value **argv) {                  \
    value v_args, v_res;                                                       \
    user_function *data = sqlite3_user_data(ctx);                              \
    agg_ctx *actx = sqlite3_aggregate_context(ctx, sizeof(agg_ctx));           \
    if (!actx->initialized) {                                                  \
      actx->v_acc = Field(data->v_fun, 1);                                     \
      arc_retain_val(actx->v_acc);                                             \
      actx->initialized = 1;                                                   \
    }                                                                          \
    v_args = ocaml_sqlite3_wrap_values(argc, argv);                             \
    {                                                                          \
      value args = caml_alloc_2(actx->v_acc, v_args);                          \
      v_res = ocamlcc_apply1(GET_FUN, args);                                   \
      if (ocamlcc_get_exn() != 0)                                              \
        exception_result_slot(ctx);                                            \
      else {                                                                   \
        arc_release_val(actx->v_acc);                                          \
        actx->v_acc = v_res;                                                   \
        arc_retain_val(v_res);                                                 \
      }                                                                        \
    }                                                                          \
  }

#define MK_USER_FUNCTION_VALUE_FINAL(NAME, GET_FUN, REMOVE_ROOT)               \
  static void ocaml_sqlite3_user_function_##NAME(sqlite3_context *ctx) {        \
    user_function *data = sqlite3_user_data(ctx);                              \
    agg_ctx *actx = sqlite3_aggregate_context(ctx, sizeof(agg_ctx));           \
    value v_res;                                                               \
    if (!actx->initialized) {                                                  \
      v_res = ocamlcc_apply1(GET_FUN, Field(data->v_fun, 1));                  \
      if (ocamlcc_get_exn() != 0)                                              \
        exception_result_slot(ctx);                                            \
      else                                                                     \
        set_sqlite3_result(ctx, v_res);                                        \
      if (0)                                                                   \
      set_sqlite3_result(ctx, v_res);                                          \
    } else {                                                                   \
      v_res = ocamlcc_apply1(GET_FUN, actx->v_acc);                            \
      if (ocamlcc_get_exn() != 0)                                              \
        exception_result_slot(ctx);                                            \
      else                                                                     \
        set_sqlite3_result(ctx, v_res);                                        \
      if (0)                                                                   \
      set_sqlite3_result(ctx, v_res);                                          \
      REMOVE_ROOT;                                                             \
    }                                                                          \
  }

MK_USER_FUNCTION_STEP_INVERSE(step, Field(data->v_fun, 2))

#if SQLITE_VERSION_NUMBER >= 3025000
MK_USER_FUNCTION_STEP_INVERSE(inverse, Field(Field(data->v_fun, 3), 0))
MK_USER_FUNCTION_VALUE_FINAL(value, Field(Field(data->v_fun, 4), 0), )
#endif

MK_USER_FUNCTION_VALUE_FINAL(final, Field(data->v_fun, 5),
                             arc_release_val(actx->v_acc))

static inline void unregister_user_function(db_wrap *db_data, value v_name) {
  user_function *prev = NULL, *link = db_data->user_functions;
  const char *name = String_val(v_name);

  while (link != NULL) {
    if (strcmp(String_val(Field(link->v_fun, 0)), name) == 0) {
      if (prev == NULL)
        db_data->user_functions = link->next;
      else
        prev->next = link->next;
      arc_release_val(link->v_fun);
      free(link);
      break;
    }
    prev = link;
    link = link->next;
  }
}

static inline user_function *register_user_function(db_wrap *db_data,
                                                    value v_cell) {
  /* Assume parameters are already protected */
  user_function *link = malloc(sizeof *link);
  link->v_fun = v_cell;
  link->next = db_data->user_functions;
  arc_retain_val(link->v_fun);
  db_data->user_functions = link;
  return link;
}

static inline user_function *
register_scalar_user_function(db_wrap *db_data, value v_name, value v_fun) {
  /* Assume parameters are already protected */
  value v_cell = caml_alloc_n(2);
  Field(v_cell, 0) = v_name;
  Field(v_cell, 1) = v_fun;
  return register_user_function(db_data, v_cell);
}

static inline user_function *
register_aggregate_user_function(db_wrap *db_data, value v_name, value v_init,
                                 value v_step, value v_inverse, value v_value,
                                 value v_final) {
  /* Assume parameters are already protected */
  value v_cell = caml_alloc_n(6);
  Field(v_cell, 0) = v_name;
  Field(v_cell, 1) = v_init;
  Field(v_cell, 2) = v_step;
  Field(v_cell, 3) = v_inverse;
  Field(v_cell, 4) = v_value;
  Field(v_cell, 5) = v_final;
  return register_user_function(db_data, v_cell);
}

value ocaml_sqlite3_create_function(value v_db, value v_name,
                                            intnat n_args, value v_fun) {
  user_function *param;
  int rc;
  int name_len = caml_string_length(v_name) + 1;
  char *name = malloc(name_len);
  db_wrap *dbw = Sqlite3_val(v_db);
  check_db(dbw, "create_function");
  memcpy(name, String_val(v_name), name_len);
  param = register_scalar_user_function(dbw, v_name, v_fun);
  WITH_RUNTIME_RELEASED(
      rc = sqlite3_create_function(dbw->db, name, n_args, SQLITE_UTF8, param,
                                   ocaml_sqlite3_user_function, NULL, NULL));
  free(name);
  if (rc != SQLITE_OK) {
    unregister_user_function(dbw, v_name);
    raise_sqlite3_current(dbw->db, "create_function");
  }
  { arc_retain_val(Val_unit); return Val_unit; }
}

value ocaml_sqlite3_create_function_bc(value v_db, value v_name,
                                               value v_n_args, value v_fun) {
  return ocaml_sqlite3_create_function(v_db, v_name, Int_val(v_n_args), v_fun);
}

value ocaml_sqlite3_create_aggregate_function(
    value v_db, value v_name, intnat n_args, value v_init, value v_stepfn,
    value v_inversefn, value v_valuefn, value v_finalfn) {
  user_function *param;
  int rc;
  int name_len = caml_string_length(v_name) + 1;
  char *name = malloc(name_len);
  db_wrap *dbw = Sqlite3_val(v_db);
  check_db(dbw, "create_aggregate_function");
  memcpy(name, String_val(v_name), name_len);
  param = register_aggregate_user_function(dbw, v_name, v_init, v_stepfn,
                                           v_inversefn, v_valuefn, v_finalfn);
#if SQLITE_VERSION_NUMBER >= 3025000
  int has_value = Is_some(v_valuefn);
  int has_inverse = Is_some(v_inversefn);
  WITH_RUNTIME_RELEASED(
      rc = sqlite3_create_window_function(
          dbw->db, name, n_args, SQLITE_UTF8, param,
          ocaml_sqlite3_user_function_step, ocaml_sqlite3_user_function_final,
          has_value ? ocaml_sqlite3_user_function_value : NULL,
          has_inverse ? ocaml_sqlite3_user_function_inverse : NULL,
          NULL));
#else
  WITH_RUNTIME_RELEASED(
      rc = sqlite3_create_function(dbw->db, name, n_args, SQLITE_UTF8, param,
                                   NULL, ocaml_sqlite3_user_function_step,
                                   ocaml_sqlite3_user_function_final));
#endif
  free(name);
  if (rc != SQLITE_OK) {
    unregister_user_function(dbw, v_name);
    raise_sqlite3_current(dbw->db, "create_aggregate_function");
  }
  { arc_retain_val(Val_unit); return Val_unit; }
}

value ocaml_sqlite3_create_aggregate_function_bc(value *argv,
                                                         int __unused argn) {
  return ocaml_sqlite3_create_aggregate_function(
      argv[0], argv[1], Int_val(argv[2]), argv[3], argv[4], argv[5], argv[6],
      argv[7]);
}

value ocaml_sqlite3_delete_function(value v_db, value v_name) {
  int rc;
  int name_len = caml_string_length(v_name) + 1;
  char *name = malloc(name_len);
  db_wrap *dbw = Sqlite3_val(v_db);
  check_db(dbw, "delete_function");
  memcpy(name, String_val(v_name), name_len);
  WITH_RUNTIME_RELEASED(rc = sqlite3_create_function(dbw->db, name, 0,
                                                     SQLITE_UTF8, NULL, NULL,
                                                     NULL, NULL));
  free(name);
  if (rc != SQLITE_OK)
    raise_sqlite3_current(dbw->db, "delete_function");
  unregister_user_function(dbw, v_name);
  { arc_retain_val(Val_unit); return Val_unit; }
}

/* User defined collations */

static inline void unregister_user_collation(db_wrap *db_data, value v_name) {
  user_collation *prev = NULL, *link = db_data->user_collations;
  const char *name = String_val(v_name);

  while (link != NULL) {
    if (strcmp(String_val(Field(link->v_fun, 0)), name) == 0) {
      if (prev == NULL)
        db_data->user_collations = link->next;
      else
        prev->next = link->next;
      arc_release_val(link->v_fun);
      free(link);
      break;
    }
    prev = link;
    link = link->next;
  }
}

static inline user_collation *
register_user_collation(db_wrap *db_data, value v_name, value v_fun) {
  user_collation *link;
  value v_cell = caml_alloc_n(2);
  Field(v_cell, 0) = v_name;
  Field(v_cell, 1) = v_fun;

  /* Assume parameters are already protected */
  link = malloc(sizeof *link);
  link->v_fun = v_cell;
  link->next = db_data->user_collations;
  arc_retain_val(link->v_fun);
  db_data->user_collations = link;
  return link;
}

int ocaml_sqlite3_user_collation(void *ctx, int nLeft, const void *zLeft,
                                int nRight, const void *zRight) {
  user_collation *data = ctx;
  value v_res, v_left, v_right;
  int v_return;
  v_left = caml_alloc_initialized_string(nLeft, zLeft);
  v_right = caml_alloc_initialized_string(nRight, zRight);
  {
    value args = caml_alloc_2(v_left, v_right);
    v_res = ocamlcc_apply1(Field(data->v_fun, 1), args);
    if (ocamlcc_get_exn() != 0) {
      ocamlcc_set_exn(0);
      return 0;
    }
    v_return = Int_val(v_res);
    return v_return;
  }
}

value ocaml_sqlite3_create_collation(value v_db, value v_name,
                                             value v_fun) {
  user_collation *param;
  int rc;
  int name_len = caml_string_length(v_name) + 1;
  char *name = malloc(name_len);
  db_wrap *dbw = Sqlite3_val(v_db);
  check_db(dbw, "create_collation");
  memcpy(name, String_val(v_name), name_len);
  param = register_user_collation(dbw, v_name, v_fun);
  WITH_RUNTIME_RELEASED(
      rc = sqlite3_create_collation(dbw->db, name, SQLITE_UTF8, param,
                                    ocaml_sqlite3_user_collation));
  free(name);
  if (rc != SQLITE_OK) {
    unregister_user_collation(dbw, v_name);
    raise_sqlite3_current(dbw->db, "create_collation");
  }
  { arc_retain_val(Val_unit); return Val_unit; }
}

value ocaml_sqlite3_delete_collation(value v_db, value v_name) {
  int rc;
  int name_len = caml_string_length(v_name) + 1;
  char *name = malloc(name_len);
  db_wrap *dbw = Sqlite3_val(v_db);
  check_db(dbw, "delete_collation");
  memcpy(name, String_val(v_name), name_len);
  WITH_RUNTIME_RELEASED(
      rc = sqlite3_create_collation(dbw->db, name, SQLITE_UTF8, NULL, NULL));
  free(name);
  if (rc != SQLITE_OK)
    raise_sqlite3_current(dbw->db, "delete_collation");
  unregister_user_collation(dbw, v_name);
  { arc_retain_val(Val_unit); return Val_unit; }
}

value ocaml_sqlite3_busy_timeout(value v_db, intnat ms) {
  int rc;
  db_wrap *dbw = Sqlite3_val(v_db);
  check_db(dbw, "busy_timeout");
  WITH_RUNTIME_RELEASED(rc = sqlite3_busy_timeout(dbw->db, ms));
  if (rc != SQLITE_OK)
    raise_sqlite3_current(dbw->db, "busy_timeout");
  { arc_retain_val(Val_unit); return Val_unit; }
}

value ocaml_sqlite3_busy_timeout_bc(value v_db, value v_ms) {
  return ocaml_sqlite3_busy_timeout(v_db, Int_val(v_ms));
}

intnat ocaml_sqlite3_changes(value v_db) {
  db_wrap *dbw = Sqlite3_val(v_db);
  check_db(dbw, "changes");
  return sqlite3_changes(dbw->db);
}

value ocaml_sqlite3_changes_bc(value v_db) {
  return Val_int(ocaml_sqlite3_changes(v_db));
}

/* Backup functionality */

/* ARC follows the first two words. The native cursor is owned until finish,
   independently of the lifetime of the OCaml handle. */
typedef struct {
  value dst;
  value src;
  sqlite3_backup *handle;
} backup_wrap;

_Static_assert(offsetof(backup_wrap, handle) == 2 * sizeof(value),
               "only the two database fields are scanned");

value ocaml_sqlite3_backup_init(value v_dst, value v_dst_name,
                                value v_src, value v_src_name) {
  db_wrap *dst = Sqlite3_val(v_dst);
  db_wrap *src = Sqlite3_val(v_src);
  if (!dst->db || !src->db) {
    check_db(!dst->db ? dst : src, "backup_init");
    return Val_unit;
  }
  sqlite3_backup *handle = sqlite3_backup_init(
      dst->db, String_val(v_dst_name), src->db, String_val(v_src_name));
  if (!handle) {
    raise_sqlite3_current(dst->db, "backup_init");
    return Val_unit;
  }

  atomic_fetch_add(&dst->ref_count, 1);
  atomic_fetch_add(&src->ref_count, 1);
  backup_wrap *b = arc_alloc(Abstract_tag, 2, sizeof(*b));
  arc_retain_val(v_dst);
  b->dst = v_dst;
  arc_retain_val(v_src);
  b->src = v_src;
  b->handle = handle;
  return (value)(uintptr_t)b;
}

static backup_wrap *get_backup(value v_backup, const char *loc) {
  backup_wrap *b = Data_abstract_val(v_backup);
  if (!b->handle) {
    raise_sqlite3_Error("Sqlite3.%s called with finished backup", loc);
    return NULL;
  }
  return b;
}

value ocaml_sqlite3_backup_step_bc(value v_backup, value v_pagecount) {
  backup_wrap *b = get_backup(v_backup, "backup_step");
  if (!b) return Val_unit;
  int rc = sqlite3_backup_step(b->handle, Int_val(v_pagecount));
  return Val_rc(rc);
}

value ocaml_sqlite3_backup_finish(value v_backup) {
  backup_wrap *b = get_backup(v_backup, "backup_finish");
  if (!b) return Val_unit;
  sqlite3_backup *handle = b->handle;
  b->handle = NULL;
  int rc = sqlite3_backup_finish(handle);
  release_db_user(Sqlite3_val(b->dst));
  release_db_user(Sqlite3_val(b->src));
  return Val_rc(rc);
}

value ocaml_sqlite3_backup_remaining_bc(value v_backup) {
  backup_wrap *b = get_backup(v_backup, "backup_remaining");
  if (!b) return Val_unit;
  return Val_int(sqlite3_backup_remaining(b->handle));
}

value ocaml_sqlite3_backup_pagecount_bc(value v_backup) {
  backup_wrap *b = get_backup(v_backup, "backup_pagecount");
  if (!b) return Val_unit;
  return Val_int(sqlite3_backup_pagecount(b->handle));
}
