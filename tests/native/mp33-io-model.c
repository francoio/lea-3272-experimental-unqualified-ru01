/*
 * Future contained test with mock R entry points. Tests the shared stdio and
 * size code. It does not claim to verify R unwinding or package execution.
 */
#include <assert.h>
#include <errno.h>
#include <limits.h>
#include <setjmp.h>
#include <stdarg.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

static int write_fault, flush_fault, close_fault, read_fault;
static int malloc_fault, calloc_fault, realloc_fault, open_fault;
static int malloc_calls, calloc_calls, realloc_calls, open_calls;
static FILE *read_failed;
static int opened, closed;
static int final_checks;

void R_CheckUserInterrupt(void) { ++final_checks; }

static int fail_at(int *calls, int selected, int code)
{
    ++*calls;
    if (*calls != selected)
        return 0;
    errno = code;
    return 1;
}

static void *model_malloc(size_t size)
{
    return fail_at(&malloc_calls, malloc_fault, ENOMEM) ? NULL : malloc(size);
}

static void *model_calloc(size_t count, size_t width)
{
    return fail_at(&calloc_calls, calloc_fault, ENOMEM) ? NULL : calloc(count, width);
}

static void *model_realloc(void *old, size_t size)
{
    return fail_at(&realloc_calls, realloc_fault, ENOMEM) ? NULL : realloc(old, size);
}

static FILE *model_open(const char *path, const char *mode)
{
    if (fail_at(&open_calls, open_fault, EACCES))
        return NULL;
    FILE *file = fopen(path, mode);
    if (file)
        ++opened;
    return file;
}

static int model_close(FILE *file)
{
    ++closed;
    if (read_failed == file)
        read_failed = NULL;
    int writing_fault = close_fault && closed == close_fault;
    int result = fclose(file);
    if (writing_fault) {
        errno = EIO;
        return EOF;
    }
    return result;
}

static int model_flush(FILE *file)
{
    int result = fflush(file);
    if (flush_fault) {
        errno = EIO;
        return EOF;
    }
    return result;
}

static int model_write(FILE *file, const char *format, ...)
{
    if (write_fault) {
        errno = ENOSPC;
        return -1;
    }
    va_list arguments;
    va_start(arguments, format);
    int result = vfprintf(file, format, arguments);
    va_end(arguments);
    return result;
}

static int model_read(FILE *file)
{
    if (read_fault) {
        read_failed = file;
        errno = EIO;
        return EOF;
    }
    return fgetc(file);
}

static int model_ferror(FILE *file)
{
    return read_failed == file || ferror(file);
}

#define fopen model_open
#define fclose model_close
#define fflush model_flush
#define fprintf model_write
#define fgetc model_read
#define ferror model_ferror
#define malloc model_malloc
#define calloc model_calloc
#define realloc model_realloc
#include "io/native_status.c"
#include "io/native_input.c"
#undef fopen
#undef fclose
#undef fflush
#undef fprintf
#undef fgetc
#undef ferror
#undef malloc
#undef calloc
#undef realloc

void Rf_error(const char *message, ...)
{
    (void)message;
    abort();
}

typedef struct ModelContext {
    jmp_buf jump;
    struct ModelContext *previous;
} ModelContext;

enum { ORIGINAL_CONDITION = 1, RNG_CONDITION = 2 };
static ModelContext *model_context;
static int condition, caught_condition, rng_gets, rng_puts, rng_fault;

static _Noreturn void model_signal(int code)
{
    condition = code;
    longjmp(model_context->jump, 1);
}

void GetRNGstate(void) { ++rng_gets; }
void PutRNGstate(void)
{
    ++rng_puts;
    if (rng_fault)
        model_signal(RNG_CONDITION);
}

Rboolean R_ToplevelExec(void (*run)(void *), void *data)
{
    ModelContext context = {.previous = model_context};
    int saved = condition;
    model_context = &context;
    if (setjmp(context.jump)) {
        caught_condition = condition;
        condition = saved;
        model_context = context.previous;
        return 0;
    }
    run(data);
    model_context = context.previous;
    return 1;
}

SEXP R_UnwindProtect(SEXP (*run)(void *), void *data,
                     void (*finish)(void *, Rboolean), void *owner, SEXP token)
{
    (void)token;
    ModelContext context = {.previous = model_context};
    model_context = &context;
    if (setjmp(context.jump)) {
        int original = condition;
        model_context = context.previous;
        finish(owner, 1);
        model_signal(original);
    }
    SEXP result = run(data);
    model_context = context.previous;
    finish(owner, 0);
    return result;
}

int lea_remove_output(const char *path)
{
    return remove(path) == 0 ? 0 : errno;
}

FILE *lea_fopen_staging(const char *path, const char *staging, int *existing,
                        int *close_error, int *remove_error)
{
    (void)path;
    *existing = 1;
    return lea_fopen_exclusive(staging, close_error, remove_error);
}

int lea_publish_output(const char *from, const char *to, int existing)
{
    assert(existing);
    return rename(from, to) == 0 ? 0 : errno;
}

int lea_prepare_output_replacement(const char *path, FILE *staging, int *close_error)
{
    (void)path;
    (void)staging;
    (void)close_error;
    /* Platform permissions are covered by the installed-package tests. */
    return 0;
}

typedef struct {
    LeaScope scope;
    const char *input, *output;
} Fixture;

static void copy_matrix(void *data)
{
    Fixture *fixture = data;
    int values[4];
    LeaScope *scope = &fixture->scope;
    if (lea_matrix_read(scope, fixture->input, 2, 2, LEA_INTS, values))
        lea_matrix_write(scope, fixture->output, 2, 2, LEA_INTS, values, 1);
}

static void write_fixture(const char *path, const char *contents)
{
    FILE *file = fopen(path, "wb");
    assert(file && fputs(contents, file) != EOF && fclose(file) == 0);
}

static void expect_contents(const char *path, const char *contents)
{
    char bytes[64] = {0};
    FILE *file = fopen(path, "rb");
    assert(file && fread(bytes, 1, sizeof(bytes) - 1, file) == strlen(contents));
    assert(!strcmp(bytes, contents) && fclose(file) == 0);
}

static void check(const char *input, const char *output,
                  const char *error_phase, const char *cleanup_phase)
{
    Fixture fixture = {.input = input, .output = output};
    opened = closed = final_checks = 0;
    malloc_calls = calloc_calls = realloc_calls = open_calls = 0;
    lea_run(&fixture.scope, copy_matrix, &fixture);
    assert(final_checks == (error_phase == NULL));
    assert(opened == closed && !read_failed);
    assert(!fixture.scope.allocations && !fixture.scope.streams && !fixture.scope.outputs);
    if (error_phase) {
        assert(fixture.scope.failure.phase);
        assert(!strcmp(fixture.scope.failure.phase, error_phase));
        expect_contents(output, "previous output\n");
    } else {
        assert(fixture.scope.failure.category == LEA_OK);
        expect_contents(output, "0 1\n2 9\n");
    }
    if (cleanup_phase)
        assert(!strcmp(fixture.scope.cleanup_failure.phase, cleanup_phase));
    else
        assert(fixture.scope.cleanup_failure.category == LEA_OK);
}

static void acquire_two(void *data)
{
    Fixture *fixture = data;
    assert(lea_open(&fixture->scope, fixture->input, "r"));
    assert(!lea_open(&fixture->scope, fixture->input, "r"));
}

static void check_partial_open(const char *input)
{
    Fixture fixture = {.input = input};
    opened = closed = open_calls = 0;
    open_fault = 2;
    lea_run(&fixture.scope, acquire_two, &fixture);
    assert(open_calls == 2 && opened == 1 && closed == 1);
    assert(fixture.scope.failure.code == EACCES && !fixture.scope.streams);
    open_fault = 0;
}

static void interrupt_after_acquisition(void *data)
{
    Fixture *fixture = data;
    assert(lea_calloc(&fixture->scope, 1, sizeof(int), "interrupt fixture"));
    FILE *file = lea_open_output(&fixture->scope, fixture->output, 1);
    assert(file && fputs("unfinished output\n", file) != EOF);
    lea_rng_begin(&fixture->scope);
    lea_rng_begin(&fixture->scope);
    assert(fixture->scope.rng_state == LEA_RNG_ACQUIRED);
    model_signal(ORIGINAL_CONDITION);
}

static void interrupt_run(void *data)
{
    Fixture *fixture = data;
    lea_run(&fixture->scope, interrupt_after_acquisition, fixture);
    abort();
}

static void check_unwind(const char *output)
{
    Fixture fixture = {.output = output};
    opened = closed = 0;
    close_fault = rng_fault = 1;
    assert(!R_ToplevelExec(interrupt_run, &fixture));
    assert(caught_condition == ORIGINAL_CONDITION && rng_gets == 1 && rng_puts == 1);
    assert(fixture.scope.rng_state == LEA_RNG_SAVE_FAILED);
    assert(opened == 1 && closed == 1);
    assert(fixture.scope.unwinding && fixture.scope.failure.category == LEA_OK);
    assert(fixture.scope.cleanup_failures == 2 &&
           !strcmp(fixture.scope.cleanup_failure.phase, "close"));
    assert(!fixture.scope.allocations && !fixture.scope.streams && !fixture.scope.outputs);
    expect_contents(output, "previous output\n");
    close_fault = rng_fault = 0;
}

#include "bituint/calc_bituint.c"
#include "sNMF/criteria.c"

void zeros(double *values, int size)
{
    for (int i = 0; i < size; ++i)
        values[i] = 0;
}

static void check_packed(int width)
{
    enum {n = 3, k = 2};
    const int words = width / SIZEUINT + (width % SIZEUINT != 0);
    bituint *packed = calloc((size_t)n * words, sizeof(*packed));
    double *frequency = calloc((size_t)width * k, sizeof(*frequency));
    double *bx = calloc((size_t)width * k, sizeof(*bx));
    assert(packed && frequency && bx);
    double q[n * k] = {1, 2, 2, 3, 3, 4};
    double bt[k * n] = {1, 2, 3, 2, 3, 4}, lhs[n * k];

    for (int j = 0; j < width; ++j) {
        for (int i = 0; i < n; ++i)
            if ((i + j) % 3 == 0)
                packed[i * words + j / SIZEUINT] |= mask[j % SIZEUINT];
        for (int c = 0; c < k; ++c)
            frequency[j * k + c] = (j + c) % 5;
    }
    LeaScope scope = {0};
    if (!tBtX(&scope, lhs, packed, frequency, k, words, width, n, 1) ||
        !BX(&scope, bx, packed, bt, k, words, width, n, 1))
        abort();

    double loss = 0;
    for (int j = 0; j < width; ++j) {
        for (int i = 0; i < n; ++i) {
            double estimate = 0;
            for (int c = 0; c < k; ++c)
                estimate += q[i * k + c] * frequency[j * k + c];
            double residual = ((j + i) % 3 == 0) - estimate;
            loss += residual * residual;
        }
        for (int c = 0; c < k; ++c) {
            double expected = 0;
            for (int i = 0; i < n; ++i)
                if ((i + j) % 3 == 0)
                    expected += bt[c * n + i];
            assert(bx[j * k + c] == expected);
        }
    }
    for (int c = 0; c < k; ++c)
        for (int i = 0; i < n; ++i) {
            double expected = 0;
            for (int j = 0; j < width; ++j)
                if ((j + i) % 3 == 0)
                    expected += frequency[j * k + c];
            assert(lhs[c * n + i] == expected);
        }
    snmf_param param = {.Q = q, .F = frequency, .X = packed, .n = n,
                        .K = k, .Mc = width, .Mp = words};
    assert(least_square(&param) == loss);
    free(bx);
    free(frequency);
    free(packed);
}

int main(int argc, char **argv)
{
    assert(argc == 1);
    (void)argv;
    size_t result;
    assert(lea_size_add(SIZE_MAX - 1, 1, &result) && result == SIZE_MAX);
    assert(!lea_size_add(SIZE_MAX, 1, &result));
    assert(lea_size_multiply(SIZE_MAX / 2, 2, &result) && result == SIZE_MAX - 1);
    assert(!lea_size_multiply(SIZE_MAX / 2 + 1, 2, &result));
    LeaScope size = {0};
    assert(lea_int_extent(&size, INT_MAX, 1, "boundary"));
    assert(!lea_int_extent(&size, INT_MAX, 2, "boundary"));
    assert(size.failure.category == LEA_LIMIT);

    const char *input = "data.txt", *output = "result.txt";
    write_fixture(output, "previous output\n");
    check("missing-input.txt", output, "open", NULL);
    write_fixture(input, "0 1\n2\n");
    check(input, output, "short matrix record", NULL);
    write_fixture(input, "0 1\n2 9");
    check_partial_open(input);
    calloc_fault = 1;
    check(input, output, "allocate data record", NULL);
    assert(calloc_calls == 1 && opened == 1);
    calloc_fault = 0;
    malloc_fault = 4;
    check(input, output, "allocate output owner", NULL);
    assert(malloc_calls == 4 && opened == 1);
    malloc_fault = 0;
    char long_line[300];
    memset(long_line, ' ', sizeof(long_line));
    memcpy(long_line + sizeof(long_line) - sizeof("0 1\n2 9"), "0 1\n2 9", sizeof("0 1\n2 9"));
    write_fixture(input, long_line);
    realloc_fault = 1;
    check(input, output, "allocate data record", NULL);
    assert(realloc_calls == 1 && opened == 1);
    realloc_fault = 0;
    write_fixture(input, "0 1\n2 9");
    read_fault = 1;
    check(input, output, "read", NULL);
    read_fault = 0;
    write_fault = 1;
    close_fault = 2;
    check(input, output, "write", "close");
    write_fault = close_fault = 0;
    flush_fault = 1;
    check(input, output, "flush", NULL);
    flush_fault = 0;
    close_fault = 2;
    check(input, output, "close", NULL);
    close_fault = 0;
    check_unwind(output);
    check(input, output, NULL, NULL);
    check_packed(SIZEUINT - 1);
    check_packed(SIZEUINT);
    check_packed(SIZEUINT + 1);
    return 0;
}
