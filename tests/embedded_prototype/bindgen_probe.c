#include "filter_typed.h"

#include <stddef.h>
#include <stdio.h>

int main(void)
{
    static const struct { int32_t sample; bool active; } trace[] = {
        {-11, false}, {-10, false}, {0, false}, {19, false}, {20, true},
        {19, true}, {0, true}, {-9, true}, {-10, false}, {20, true}, {-11, false},
        {-INT32_C(1073741824), false}, {INT32_C(1073741823), true},
        {-INT32_C(1073741824), false},
    };

    filter_t sensor = NULL;
    bool active = true;

    /* Invalid inputs return clean status codes with zero leaks */
    if (filter_step(&sensor, 0, &active) != OCAMLCC_EMBEDDED_ERR_NULL)
        return 1;
    if (filter_create(INT32_MAX, 10, &sensor) != OCAMLCC_EMBEDDED_ERR_RANGE || sensor != NULL)
        return 1;
    if (filter_create(-10, 20, NULL) != OCAMLCC_EMBEDDED_ERR_NULL)
        return 1;

    /* Create and reject overwriting a non-null handle */
    if (filter_create(-10, 20, &sensor) != OCAMLCC_EMBEDDED_OK || sensor == NULL)
        return 1;
    if (filter_create(0, 10, &sensor) != OCAMLCC_EMBEDDED_ERR_NULL)
        return 1;

    /* Out-of-range sample leaves handle valid */
    if (filter_step(&sensor, INT32_MAX, &active) != OCAMLCC_EMBEDDED_ERR_RANGE)
        return 1;
    if (filter_step(&sensor, 0, NULL) != OCAMLCC_EMBEDDED_ERR_NULL)
        return 1;

    /* 448-sample replay using only the generated typed C API */
    enum { repeats = 32, samples = sizeof(trace) / sizeof(trace[0]) };
    for (unsigned r = 0; r < repeats; ++r) {
        for (unsigned i = 0; i < samples; ++i) {
            if (filter_step(&sensor, trace[i].sample, &active) != OCAMLCC_EMBEDDED_OK ||
                active != trace[i].active) {
                fprintf(stderr, "FAIL bindgen replay sample=%ld\n", (long)trace[i].sample);
                return 1;
            }
        }
    }

    /* Double-destroy is a safe no-op */
    filter_t_destroy(&sensor);
    filter_t_destroy(&sensor);
    if (sensor != NULL || ocamlcc_embedded_measure().live != 0)
        return 1;

    /* Capacity exhaustion returns OCAMLCC_EMBEDDED_ERR_CAPACITY cleanly */
    filter_t handles[8] = {NULL};
    for (unsigned i = 0; i < 7; ++i) {
        if (filter_create(0, 10, &handles[i]) != OCAMLCC_EMBEDDED_OK)
            return 1;
    }
    if (filter_create(0, 10, &handles[7]) != OCAMLCC_EMBEDDED_ERR_CAPACITY || handles[7] != NULL)
        return 1;
    if (filter_step(&handles[0], 10, &active) != OCAMLCC_EMBEDDED_OK || !active)
        return 1;
    for (unsigned i = 0; i < 7; ++i)
        filter_t_destroy(&handles[i]);

    if (ocamlcc_embedded_measure().live != 0)
        return 1;

    printf("Bindgen probe PASS live=0 peak=%u\n", ocamlcc_embedded_measure().peak);
    return 0;
}
