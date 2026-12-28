#include <R.h>
#include <Rinternals.h>
#include <R_ext/Random.h>
#include <errno.h>
#include <limits.h>
#include <stdint.h>
#include <stdlib.h>
#include <string.h>

#include "file_path.h"
#include "native_status.h"

struct LeaAllocation {
    void *data;
    LeaAllocation *next;
};

struct LeaStream {
    FILE *file;
    const char *path;
    int writing;
    LeaStream *next;
};

struct LeaOutput {
    char *path;
    char *staging;
    int existing;
    LeaOutput *next;
};

static void save_failure(LeaFailure *failure, LeaError category, const char *phase,
                         const char *path, size_t line, size_t column, int code)
{
    if (failure->category)
        return;
    failure->category = category;
    failure->phase = phase;
    if (path)
        snprintf(failure->path, sizeof(failure->path), "%s", path);
    failure->line = line;
    failure->column = column;
    failure->code = code;
}

int lea_fail(LeaScope *scope, LeaError category, const char *phase,
             const char *path, size_t line, size_t column, int code)
{
    save_failure(&scope->failure, category, phase, path, line, column, code);
    return 0;
}

static void cleanup_failure(LeaScope *scope, LeaError category, const char *phase,
                            const char *path, int code)
{
    int secondary = scope->failure.category || scope->unwinding;
    if (secondary)
        ++scope->cleanup_failures;
    save_failure(secondary ? &scope->cleanup_failure : &scope->failure,
                 category, phase, path, 0, 0, code);
}

int lea_size_add(size_t a, size_t b, size_t *result)
{
    if (b > SIZE_MAX - a)
        return 0;
    *result = a + b;
    return 1;
}

int lea_size_multiply(size_t a, size_t b, size_t *result)
{
    if (a && b > SIZE_MAX / a)
        return 0;
    *result = a * b;
    return 1;
}

int lea_int_extent(LeaScope *scope, size_t a, size_t b, const char *phase)
{
    size_t elements;
    if (!lea_size_multiply(a, b, &elements) || elements > INT_MAX)
        return lea_fail(scope, LEA_LIMIT, phase, NULL, a, b, 0);
    return 1;
}

void *lea_calloc(LeaScope *scope, size_t count, size_t width, const char *phase)
{
    size_t bytes;
    if (scope->failure.category)
        return NULL;
    if (!lea_size_multiply(count, width, &bytes)) {
        lea_fail(scope, LEA_LIMIT, phase, NULL, count, width, 0);
        return NULL;
    }
    LeaAllocation *entry = malloc(sizeof(*entry));
    if (!entry) {
        lea_fail(scope, LEA_MEMORY, phase, NULL, count, width, errno);
        return NULL;
    }
    entry->data = calloc(bytes ? bytes : 1, 1);
    if (!entry->data) {
        int code = errno;
        free(entry);
        lea_fail(scope, LEA_MEMORY, phase, NULL, count, width, code);
        return NULL;
    }
    entry->next = scope->allocations;
    scope->allocations = entry;
    return entry->data;
}

int lea_grow(LeaScope *scope, void **buffer, size_t bytes, const char *phase)
{
    if (!*buffer) {
        *buffer = lea_calloc(scope, bytes, 1, phase);
        return *buffer != NULL;
    }
    for (LeaAllocation *entry = scope->allocations; entry; entry = entry->next) {
        if (entry->data != *buffer)
            continue;
        void *larger = realloc(entry->data, bytes);
        if (!larger)
            return lea_fail(scope, LEA_MEMORY, phase, NULL, bytes, 1, errno);
        *buffer = entry->data = larger;
        return 1;
    }
    return lea_fail(scope, LEA_INPUT, phase, NULL, 0, 0, 0);
}

void lea_free(LeaScope *scope, void *data)
{
    LeaAllocation **slot = &scope->allocations;
    while (*slot && (*slot)->data != data)
        slot = &(*slot)->next;
    if (*slot) {
        LeaAllocation *entry = *slot;
        *slot = entry->next;
        free(entry->data);
        free(entry);
    }
}

FILE *lea_open(LeaScope *scope, const char *path, const char *mode)
{
    LeaStream *entry = malloc(sizeof(*entry));
    if (!entry) {
        lea_fail(scope, LEA_MEMORY, "allocate stream owner", path, 0, 0, errno);
        return NULL;
    }
    entry->file = lea_fopen(path, mode);
    if (!entry->file) {
        int code = errno;
        free(entry);
        lea_fail(scope, LEA_SYSTEM, "open", path, 0, 0, code);
        return NULL;
    }
    entry->path = path;
    entry->writing = mode[0] == 'w';
    entry->next = scope->streams;
    scope->streams = entry;
    return entry->file;
}

FILE *lea_open_output(LeaScope *scope, const char *path, int replace)
{
    LeaStream *stream = malloc(sizeof(*stream));
    if (!stream) {
        lea_fail(scope, LEA_MEMORY, "allocate output stream owner", path, 0, 0, errno);
        return NULL;
    }
    LeaOutput *output = malloc(sizeof(*output));
    if (!output) {
        int code = errno;
        free(stream);
        lea_fail(scope, LEA_MEMORY, "allocate output owner", path, 0, 0, code);
        return NULL;
    }
    size_t path_bytes;
    if (!lea_size_add(strlen(path), 1, &path_bytes)) {
        free(output);
        free(stream);
        lea_fail(scope, LEA_LIMIT, "size of output path", path, 0, 0, 0);
        return NULL;
    }
    char *owned_path = malloc(path_bytes);
    if (!owned_path) {
        int code = errno;
        free(output);
        free(stream);
        lea_fail(scope, LEA_MEMORY, "allocate output path", path, 0, 0, code);
        return NULL;
    }
    char *staging = NULL;
    FILE *file = NULL;
    int code = 0, close_error = 0, remove_error = 0, existing = 0;
    int stage = replace;
#if !defined(_WIN32) && !defined(__APPLE__) && !defined(__linux__)
    /* No verified replacement or exclusive rename on this platform. */
    stage = 0;
#endif
    if (!stage) {
        file = lea_fopen_exclusive(path, &close_error, &remove_error);
        code = errno;
        if (!file && replace && code == EEXIST)
            existing = 1;
    } else {
        const char *last = strrchr(path, '/');
#ifdef _WIN32
        const char *backslash = strrchr(path, '\\');
        if (backslash && (!last || backslash > last))
            last = backslash;
#endif
        size_t directory = last ? (size_t)(last + 1 - path) : 0;
#ifdef _WIN32
        if (!directory && path[0] && path[1] == ':')
            directory = 2;
#endif
        /* Keep a different leading letter from the final component, even
           when case is ignored or the filesystem supplies a short alias. */
        char first = path[directory] == 'a' || path[directory] == 'A' ? 'b' : 'a';
        size_t capacity;
        if (!lea_size_add(directory, 32, &capacity) || directory > INT_MAX)
            lea_fail(scope, LEA_LIMIT, "size of temporary output path", path, 0, 0, 0);
        else if (!(staging = malloc(capacity)))
            lea_fail(scope, LEA_MEMORY, "allocate temporary output path", path, 0, 0, errno);
        else {
            for (unsigned attempt = 0; attempt < 1024; ++attempt) {
                snprintf(staging, capacity, "%.*s%c-lea-output-%u",
                         (int)directory, path, first, attempt);
                file = lea_fopen_staging(path, staging, &existing, &close_error, &remove_error);
                code = errno;
                if (file || code != EEXIST || close_error || remove_error)
                    break;
            }
        }
    }
    if (!file) {
        free(staging);
        free(owned_path);
        free(output);
        free(stream);
        const char *phase = existing ? "prepare output replacement (use a new destination)" :
                                       "open output exclusively";
        lea_fail(scope, LEA_SYSTEM, phase, path, 0, 0, code);
        if (close_error)
            cleanup_failure(scope, LEA_SYSTEM, "close output descriptor", path, close_error);
        if (remove_error)
            cleanup_failure(scope, LEA_SYSTEM, "remove incomplete output", path, remove_error);
        return NULL;
    }

    memcpy(owned_path, path, path_bytes);
    *stream = (LeaStream){file, owned_path, 1, scope->streams};
    scope->streams = stream;
    *output = (LeaOutput){owned_path, staging, existing, scope->outputs};
    scope->outputs = output;
    if (existing && (code = lea_prepare_output_replacement(path, file, &close_error))) {
        lea_fail(scope, LEA_SYSTEM, "prepare output replacement (cannot guarantee access rights, use a new destination)",
                 path, 0, 0, code);
        if (close_error)
            cleanup_failure(scope, LEA_SYSTEM, "close replacement target", path, close_error);
        return NULL;
    }
    return file;
}

int lea_close(LeaScope *scope, FILE *file)
{
    LeaStream **slot = &scope->streams;
    while (*slot && (*slot)->file != file)
        slot = &(*slot)->next;
    if (!*slot)
        return 0;

    LeaStream *entry = *slot;
    *slot = entry->next;
    int ok = 1;
    if (entry->writing && fflush(file) == EOF) {
        cleanup_failure(scope, LEA_SYSTEM, "flush", entry->path, errno);
        ok = 0;
    }
    if (fclose(file) == EOF) {
        cleanup_failure(scope, LEA_SYSTEM, "close", entry->path, errno);
        ok = 0;
    }
    free(entry);
    return ok;
}

int lea_write_failed(LeaScope *scope, const char *path, size_t line, size_t column)
{
    return lea_fail(scope, LEA_SYSTEM, "write", path, line, column, errno);
}

void lea_rng_begin(LeaScope *scope)
{
    /* A mask and its enclosing fit share one acquisition. */
    if (scope->rng_state != LEA_RNG_UNUSED)
        return;
    GetRNGstate();
    scope->rng_state = LEA_RNG_ACQUIRED;
}

static void save_rng(void *unused)
{
    (void) unused;
    PutRNGstate();
}

typedef struct {
    LeaScope *scope;
    void (*body)(void *);
    void *data;
} LeaRun;

static SEXP run_native(void *data)
{
    LeaRun *run = data;
    run->body(run->data);
    /* Last safe point after computation and writes, while both cleanup
       handlers are live. Do not supersede a pending native failure. */
    if (!run->scope->failure.category)
        R_CheckUserInterrupt();
    return R_NilValue;
}

static void finish_native(void *data, Rboolean jump)
{
    LeaScope *scope = data;
    scope->unwinding |= jump;
    while (scope->streams)
        lea_close(scope, scope->streams->file);
    /* Conditions can leave the operation before local releases are reached. */
    while (scope->allocations)
        lea_free(scope, scope->allocations->data);
    if (scope->rng_state == LEA_RNG_ACQUIRED) {
        scope->rng_state = LEA_RNG_SAVING;
        /* Isolate a failure raised while saving the seed. The enclosing
           R_UnwindProtect resumes the original non-local transfer. */
        if (R_ToplevelExec(save_rng, NULL))
            scope->rng_state = LEA_RNG_SAVED;
        else {
            scope->rng_state = LEA_RNG_SAVE_FAILED;
            cleanup_failure(scope, LEA_RNG, "save RNG state", NULL, 0);
        }
    }
}

static SEXP run_with_native_cleanup(void *data)
{
    LeaRun *run = data;
    return R_UnwindProtect(run_native, run, finish_native, run->scope, NULL);
}

static void finish_outputs(void *data, Rboolean jump)
{
    LeaScope *scope = data;
    scope->unwinding |= jump;
    while (scope->outputs) {
        LeaOutput *output = scope->outputs;
        scope->outputs = output->next;
        int code;
        if (output->staging && !jump && !scope->failure.category) {
            code = lea_publish_output(output->staging, output->path, output->existing);
            if (code)
                lea_fail(scope, LEA_SYSTEM, "replace output", output->path, 0, 0, code);
        }
        if (jump || scope->failure.category) {
            code = lea_remove_output(output->staging ? output->staging : output->path);
            if (code)
                cleanup_failure(scope, LEA_SYSTEM, "remove incomplete output",
                                output->path, code);
        }
        free(output->staging);
        free(output->path);
        free(output);
    }
}

void lea_run(LeaScope *scope, void (*body)(void *), void *data)
{
    LeaRun run = {scope, body, data};
    R_UnwindProtect(run_with_native_cleanup, &run, finish_outputs, scope, NULL);
}

void lea_raise(const LeaScope *scope)
{
    const LeaFailure *first = &scope->failure;
    if (!first->category)
        return;
    const LeaFailure *secondary = &scope->cleanup_failure;
    static const char *const description[] = {
        "", "invalid input", "invalid dimensions", "size limit", "allocation failure",
        "file operation failed", "numerical failure", "RNG finalization failed",
        "thread operation failed"
    };
    char cleanup[512] = "";
    char workers[96] = "";
    if (scope->secondary_worker_cancellations)
        snprintf(workers, sizeof(workers),
                 "; %d secondary worker cancellation(s), first on slice %d",
                 scope->secondary_worker_cancellations, scope->first_secondary_worker_cancellation);
    if (secondary->category)
        snprintf(cleanup, sizeof(cleanup), "; %zu secondary cleanup error(s), first during %s%s%s (code %d)",
                 scope->cleanup_failures, secondary->phase,
                 secondary->path[0] ? " for " : "", secondary->path, secondary->code);
    Rf_error("%s during %s%s%s (line/extent %zu, field/extent %zu, code %d)%s%s",
             description[first->category], first->phase, first->path[0] ? " for " : "",
             first->path, first->line, first->column, first->code,
             workers, cleanup);
}
