#ifndef LEA_NATIVE_STATUS_H
#define LEA_NATIVE_STATUS_H

#include <stddef.h>
#include <stdio.h>

typedef enum {
    LEA_OK, LEA_INPUT, LEA_SHAPE, LEA_LIMIT, LEA_MEMORY, LEA_SYSTEM,
    LEA_NUMERICAL, LEA_RNG, LEA_THREAD
} LeaError;

typedef struct {
    LeaError category;
    const char *phase;
    char path[1024];
    size_t line, column;
    int code;
} LeaFailure;

typedef struct LeaAllocation LeaAllocation;
typedef struct LeaStream LeaStream;
typedef struct LeaOutput LeaOutput;

typedef enum {
    LEA_RNG_UNUSED, LEA_RNG_ACQUIRED, LEA_RNG_SAVING,
    LEA_RNG_SAVED, LEA_RNG_SAVE_FAILED
} LeaRngState;

typedef struct {
    LeaFailure failure, cleanup_failure;
    LeaAllocation *allocations;
    LeaStream *streams;
    LeaOutput *outputs;
    size_t cleanup_failures;
    LeaRngState rng_state;
    int unwinding;
    int secondary_worker_cancellations;
    int first_secondary_worker_cancellation;
} LeaScope;

int lea_fail(LeaScope *, LeaError, const char *, const char *, size_t, size_t, int);
int lea_size_add(size_t, size_t, size_t *);
int lea_size_multiply(size_t, size_t, size_t *);
int lea_int_extent(LeaScope *, size_t, size_t, const char *);
void *lea_calloc(LeaScope *, size_t, size_t, const char *);
int lea_grow(LeaScope *, void **, size_t, const char *);
void lea_free(LeaScope *, void *);

FILE *lea_open(LeaScope *, const char *, const char *);
FILE *lea_open_output(LeaScope *, const char *, int);
int lea_close(LeaScope *, FILE *);
int lea_write_failed(LeaScope *, const char *, size_t, size_t);

void lea_rng_begin(LeaScope *);
void lea_run(LeaScope *, void (*)(void *), void *);
void lea_raise(const LeaScope *);

#endif
