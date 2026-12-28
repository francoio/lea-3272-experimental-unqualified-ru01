#ifndef LEA_THREAD_PARTITION_H
#define LEA_THREAD_PARTITION_H

#include <stdint.h>

/* Callers supply a nonnegative extent and 0 <= boundary <= workers,
 * with workers > 0. Native dimensions are signed 32-bit integers. */
static inline int lea_thread_boundary(int extent, int boundary, int workers)
{
        return (int)(((uint64_t)extent * (uint64_t)boundary) / (uint64_t)workers);
}

#endif
