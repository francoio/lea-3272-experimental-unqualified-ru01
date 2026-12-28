#ifndef LEA_THREAD_LIFECYCLE_H
#define LEA_THREAD_LIFECYCLE_H

#include <pthread.h>
#include <stddef.h>
#include <unistd.h>
#include <R_ext/Utils.h>
#include "io/native_status.h"

typedef enum {
        LEA_THREAD_NOT_STARTED,
        LEA_THREAD_JOINABLE,
        LEA_THREAD_TERMINATED_AND_DISPOSED,
        LEA_THREAD_TERMINATION_AND_DISPOSITION_UNKNOWN
} LeaThreadState;

typedef struct {
        pthread_t handle;
        LeaThreadState state;
        int join_code;
        int cancelled;
} LeaThreadSlot;

typedef enum {
        LEA_THREAD_NO_FAILURE,
        LEA_THREAD_CREATE_FAILED,
        LEA_THREAD_JOIN_FAILED,
        LEA_THREAD_WORKER_CANCELLED
} LeaThreadFailureKind;

typedef struct {
        LeaThreadFailureKind kind;
        int slice;
        int code;
        int secondary_cancellations;
        int first_secondary_cancellation;
} LeaThreadFailure;

/* slots are zero-initialized. The caller owns slots and all callback
 * arguments and keeps them alive throughout the phase. Only this launcher
 * creates and joins these pthreads. Callbacks do not wait on the launcher. */
static inline LeaThreadFailure
lea_thread_run(LeaThreadSlot *slots, int count, void *slices, size_t width,
               void *(*callback)(void *))
{
        unsigned char *args = slices;
        LeaThreadFailure failure = {0};
        int started = 0;

        for (int i = 1; i < count; ++i) {
                LeaThreadSlot *slot = &slots[i];
                int code = pthread_create(&slot->handle, NULL, callback,
                                          args + (size_t)i * width);
                if (code) {
                        failure.kind = LEA_THREAD_CREATE_FAILED;
                        failure.slice = i;
                        failure.code = code;
                        break;
                }
                slot->state = LEA_THREAD_JOINABLE;
                ++started;
        }

        if (failure.kind == LEA_THREAD_NO_FAILURE)
                callback(args);

        int unconfirmed = 0;
        for (int i = 1; i <= started; ++i) {
                LeaThreadSlot *slot = &slots[i];
                void *worker_result;
                slot->join_code = pthread_join(slot->handle, &worker_result);
                if (slot->join_code) {
                        slot->state = LEA_THREAD_TERMINATION_AND_DISPOSITION_UNKNOWN;
                        unconfirmed = 1;
                        if (failure.kind == LEA_THREAD_NO_FAILURE) {
                                failure.kind = LEA_THREAD_JOIN_FAILED;
                                failure.slice = i;
                                failure.code = slot->join_code;
                        }
                } else {
                        slot->state = LEA_THREAD_TERMINATED_AND_DISPOSED;
                        slot->cancelled = worker_result == PTHREAD_CANCELED;
                        if (!slot->cancelled)
                                continue;
                        if (failure.kind == LEA_THREAD_NO_FAILURE) {
                                failure.kind = LEA_THREAD_WORKER_CANCELLED;
                                failure.slice = i;
                        } else {
                                if (!failure.secondary_cancellations)
                                        failure.first_secondary_cancellation = i;
                                ++failure.secondary_cancellations;
                        }
                }
        }

        if (unconfirmed) {
                /* C04: retain all borrows if termination or disposition
                 * is unknown. This hold may block the session indefinitely
                 * and does not guarantee an exported diagnostic. */
                for (;;)
                        pause();
        }

        return failure;
}

/* Local resources have been released. Confirmed failures return through the
 * native scope. Only a successful phase reaches the R interrupt boundary. */
static inline int lea_thread_finish(LeaScope *scope, const char *phase,
                                    LeaThreadFailure failure)
{
        const char *operation;
        switch (failure.kind) {
        case LEA_THREAD_CREATE_FAILED:
                operation = "pthread_create";
                break;
        case LEA_THREAD_JOIN_FAILED:
                operation = "pthread_join";
                break;
        case LEA_THREAD_WORKER_CANCELLED:
                operation = "worker cancelled";
                break;
        case LEA_THREAD_NO_FAILURE:
                R_CheckUserInterrupt();
                return 1;
        default:
                operation = "worker phase";
                break;
        }
        scope->secondary_worker_cancellations = failure.secondary_cancellations;
        scope->first_secondary_worker_cancellation = failure.first_secondary_cancellation;
        return lea_fail(scope, LEA_THREAD, operation, phase, (size_t)failure.slice, 0,
                        failure.code);
}

#endif
