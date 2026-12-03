#include "all.h"
extern Target T_arm64;

static void dbgfile(char *path)
{
    (void)path;
}

static void data(Dat *value)
{
    (void)value;
}

static void function(Fn *fn)
{
    Blk *b;
    Ins *i;
    int reloads = 0;

    /* Exercise the allocator with literal copies left after selection.
       Optimizing earlier would replace these copies with their literals. */
    T.abi0(fn);
    fillcfg(fn);
    filluse(fn);
    T.abi1(fn);
    fillcfg(fn);
    filluse(fn);
    T.isel(fn);
    fillcfg(fn);
    filllive(fn);
    fillloop(fn);
    fillcost(fn);
    spill(fn);

    for (b = fn->start; b; b = b->link)
        for (i = b->ins; i < &b->ins[b->nins]; i++)
            if (i->op == Oload && rtype(i->arg[0]) == RSlot)
                reloads++;
    printf("literal pressure fixture uses %d spill reloads\n", reloads);
    if (reloads != 0)
        exit(1);
}

int main(void)
{
    int n;
    FILE *input = tmpfile();
    assert(input);
    T = T_arm64;
    fputs("export function $literal_pressure(l %out) {\n@entry\n", input);
    for (n = 0; n < 28; n++)
        fprintf(input, "    %%c%d =l copy %d\n", n, n + 7);
    fputs("    call $side_effect()\n", input);
    for (n = 0; n < 28; n++)
        fprintf(input, "    storel %%c%d, %%out\n", n);
    fputs("    ret\n}\n", input);
    rewind(input);
    parse(input, "<literal-pressure>", dbgfile, data, function);
    fclose(input);
    return 0;
}
