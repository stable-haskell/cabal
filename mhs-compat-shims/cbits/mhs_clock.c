#define _POSIX_C_SOURCE 200809L

#include "mhs_clock.h"
#include <time.h>

int64_t mhs_monotonic_nanoseconds(void)
{
    struct timespec now;
    if (clock_gettime(CLOCK_MONOTONIC, &now) != 0
        || now.tv_sec > (INT64_MAX - now.tv_nsec) / INT64_C(1000000000)) {
        return -1;
    }
    return (int64_t)now.tv_sec * INT64_C(1000000000) + now.tv_nsec;
}
