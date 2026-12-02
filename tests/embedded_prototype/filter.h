#ifndef EMBEDDED_PROTOTYPE_FILTER_H
#define EMBEDDED_PROTOTYPE_FILTER_H

#include <stdbool.h>
#include <stdint.h>

/* One owner per handle. Initialize it to NULL and pass its address to the
 * API. Calls share a single-threaded arena. Thresholds and samples are
 * signed 31-bit integers. Failed calls leave the handle and output intact. */
typedef struct embedded_filter_state *embedded_filter;

bool embedded_filter_create(embedded_filter *handle, int32_t low, int32_t high);
bool embedded_filter_step(embedded_filter *handle, int32_t sample, bool *active);
void embedded_filter_destroy(embedded_filter *handle);

#endif
