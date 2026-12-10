#ifdef __APPLE__
#define _DARWIN_C_SOURCE
#else
#define _POSIX_C_SOURCE 200809L
#endif

#include <caml/mlvalues.h>

#if defined(__APPLE__) || defined(__linux__)
#include <inttypes.h>
#include <stdio.h>
#include <sys/resource.h>
#include <time.h>
#ifdef __APPLE__
#include <mach/mach.h>
#else
#include <unistd.h>
#endif

static uint64_t resident_bytes(void)
{
#ifdef __APPLE__
    mach_task_basic_info_data_t info;
    mach_msg_type_number_t count = MACH_TASK_BASIC_INFO_COUNT;
    if (task_info(mach_task_self(), MACH_TASK_BASIC_INFO, (task_info_t)&info, &count) == KERN_SUCCESS)
        return info.resident_size;
#else
    FILE *statm = fopen("/proc/self/statm", "r");
    if (statm != NULL) {
        unsigned long pages, resident;
        int fields = fscanf(statm, "%lu %lu", &pages, &resident);
        fclose(statm);
        long page_size = sysconf(_SC_PAGESIZE);
        if (fields == 2 && page_size > 0)
            return (uint64_t)resident * (uint64_t)page_size;
    }
#endif
    return 0;
}

CAMLprim value ocamlcc_compile_profile(value unit_name, value stage)
{
    struct timespec now = {0};
    struct rusage usage = {0};
    clock_gettime(CLOCK_MONOTONIC, &now);
    getrusage(RUSAGE_SELF, &usage);
    uint64_t ns = (uint64_t)now.tv_sec * UINT64_C(1000000000) + (uint64_t)now.tv_nsec;
    uint64_t peak = (uint64_t)usage.ru_maxrss;
#ifdef __linux__
    peak *= 1024;
#endif
#ifdef OCAMLCC_CAML_ALLOC
    ArcMemoryStats stats = arc_memory_stats();
    int64_t bytes = stats.live_bytes, slabs = stats.active_slabs;
    int64_t slots = stats.local_magazine_slots, roots = stats.cycle_roots;
#else
    int64_t bytes = -1, slabs = -1, slots = -1, roots = -1;
#endif
    fprintf(stderr, "occ-memory\t%s\t%s\t%" PRIu64 "\t%" PRIu64 "\t%" PRIu64
            "\t%" PRId64 "\t%" PRId64 "\t%" PRId64 "\t%" PRId64 "\n",
            String_val(unit_name), String_val(stage), ns, resident_bytes(), peak,
            bytes, slabs, slots, roots);
    return Val_unit;
}
#else
CAMLprim value ocamlcc_compile_profile(value unit_name, value stage)
{
    (void)unit_name;
    (void)stage;
    return Val_unit;
}
#endif
