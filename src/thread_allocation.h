#ifndef LEA_THREAD_ALLOCATION_H
#define LEA_THREAD_ALLOCATION_H

#include <stdlib.h>
#include "io/native_status.h"

static inline void *lea_thread_calloc(size_t count, size_t width)
{
        size_t bytes;
        if (!lea_size_multiply(count, width, &bytes) || !bytes)
                return NULL;
        return calloc(1, bytes);
}

#endif
