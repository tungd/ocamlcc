#include "filter.h"
#include "filter_generated.h"

#include <stddef.h>

enum { step_slots = 1 };

static bool fits_ocaml_int(int32_t input)
{
    return input >= -INT32_C(1073741824) && input <= INT32_C(1073741823);
}

bool embedded_filter_create(embedded_filter *handle, int32_t low, int32_t high)
{
    if (handle == NULL || *handle != NULL || low >= high ||
        !fits_ocaml_int(low) || !fits_ocaml_int(high) ||
        !ocamlcc_embedded_can_allocate(1 + step_slots))
        return false;

    /* Leave room for the replacement state and its result tuple. */
    *handle = (embedded_filter)ocamlcc_embedded_Filter_create(
        ocamlcc_embedded_int((uint32_t)low), ocamlcc_embedded_int((uint32_t)high));
    return true;
}

bool embedded_filter_step(embedded_filter *handle, int32_t sample, bool *active)
{
    if (handle == NULL || *handle == NULL || active == NULL ||
        !fits_ocaml_int(sample) || !ocamlcc_embedded_can_allocate(step_slots))
        return false;

    ocamlcc_embedded_value result = ocamlcc_embedded_Filter_step((ocamlcc_embedded_value)*handle, ocamlcc_embedded_int((uint32_t)sample));
    ocamlcc_embedded_value next = ocamlcc_embedded_field(result, 0);
    bool reading = ocamlcc_embedded_to_int(ocamlcc_embedded_field(result, 1)) != 0;
    ocamlcc_embedded_retain(next);
    ocamlcc_embedded_release(result);
    *handle = (embedded_filter)next;
    *active = reading;
    return true;
}

void embedded_filter_destroy(embedded_filter *handle)
{
    if (handle != NULL && *handle != NULL) {
        ocamlcc_embedded_value owned = (ocamlcc_embedded_value)*handle;
        *handle = NULL;
        ocamlcc_embedded_release(owned);
    }
}
