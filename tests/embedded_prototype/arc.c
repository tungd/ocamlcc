#include "arc.h"

/* A single-threaded arena for the prototype's acyclic two-field blocks. */
struct pair {
    unsigned refs;
    arc_value fields[2];
};

static struct pair arena[8];
static unsigned allocations;
static unsigned retains;
static unsigned live;
static unsigned peak;

arc_value arc_pair(arc_value first, arc_value second)
{
    for (unsigned i = 0; i < sizeof(arena) / sizeof(arena[0]); ++i) {
        if (arena[i].refs == 0) {
            arena[i] = (struct pair){1, {first, second}};
            ++allocations;
            if (++live > peak)
                peak = live;
            return (arc_value)&arena[i];
        }
    }
    __builtin_trap();
}

static struct pair *owned_pair(arc_value value)
{
    struct pair *pair = (struct pair *)value;
    if (pair->refs == 0)
        __builtin_trap();
    return pair;
}

arc_value arc_field(arc_value owner, unsigned field)
{
    return owned_pair(owner)->fields[field];
}

void arc_retain(arc_value value)
{
    if ((value & 1u) == 0) {
        ++owned_pair(value)->refs;
        ++retains;
    }
}

void arc_release(arc_value value)
{
    if ((value & 1u) != 0)
        return;
    struct pair *pair = owned_pair(value);
    if (--pair->refs == 0) {
        --live;
        arc_release(pair->fields[0]);
        arc_release(pair->fields[1]);
    }
}

struct arc_stats arc_measure(void)
{
    return (struct arc_stats){allocations, retains, live, peak, sizeof(arena)};
}
