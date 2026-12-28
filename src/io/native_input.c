#include <errno.h>
#include <float.h>
#include <limits.h>
#include <math.h>
#include <stdlib.h>
#include <string.h>

#include "native_input.h"

int lea_line_read(LeaScope *scope, FILE *file, const char *path, LeaLine *line)
{
    size_t length = 0;
    int byte;
    errno = 0;
    while ((byte = fgetc(file)) != EOF && byte != '\n') {
        if (byte == 0) {
            lea_fail(scope, LEA_INPUT, "read NUL in data record", path,
                     line->number + 1, length + 1, 0);
            return -1;
        }
        if (length >= INT_MAX - 2) {
            lea_fail(scope, LEA_LIMIT, "size of data record", path,
                     line->number + 1, length + 1, 0);
            return -1;
        }
        if (length + 2 > line->capacity) {
            size_t capacity = 256;
            if (line->capacity &&
                !lea_size_multiply(line->capacity, 2, &capacity)) {
                lea_fail(scope, LEA_LIMIT, "size of data record", path,
                         line->number + 1, length + 1, 0);
                return -1;
            }
            void *text = line->text;
            if (!lea_grow(scope, &text, capacity, "allocate data record"))
                return -1;
            line->text = text;
            line->capacity = capacity;
        }
        line->text[length++] = (char) byte;
        errno = 0;
    }
    if (byte == EOF && ferror(file)) {
        lea_fail(scope, LEA_SYSTEM, "read", path, line->number + 1, length + 1,
                 errno);
        return -1;
    }
    if (byte == EOF && length == 0)
        return 0;
    if (line->number == INT_MAX) {
        lea_fail(scope, LEA_LIMIT, "count data records", path, line->number, 0, 0);
        return -1;
    }
    if (!line->text) {
        line->text = lea_calloc(scope, 256, 1, "allocate data record");
        if (!line->text)
            return -1;
        line->capacity = 256;
    }
    if (length && line->text[length - 1] == '\r')
        --length;
    line->text[length] = '\0';
    line->length = length;
    ++line->number;
    return 1;
}

char *lea_field(char **cursor)
{
    char *begin = *cursor + strspn(*cursor, " \t\r");
    if (!*begin)
        return NULL;
    char *end = begin + strcspn(begin, " \t\r");
    *cursor = *end ? end + 1 : end;
    *end = '\0';
    return begin;
}

int lea_geno_line(LeaScope *scope, const char *path, const LeaLine *line,
                  int width, int ploidy)
{
    if (line->length != (size_t) width)
        return lea_fail(scope, LEA_SHAPE, "GENO width", path, line->number,
                        line->length, width);
    for (size_t j = 0; j < line->length; ++j) {
        int value = line->text[j] - '0';
        if (value != 9 && (value < 0 || value > ploidy))
            return lea_fail(scope, LEA_INPUT, "GENO value", path, line->number,
                            j + 1, value);
    }
    return 1;
}

int lea_shape(LeaScope *scope, const char *path, LeaLayout layout,
              int *rows, int *columns)
{
    LeaLine line = {0};
    int width = 0, rc;
    FILE *file = lea_open(scope, path, "r");
    if (!file)
        return 0;
    while ((rc = lea_line_read(scope, file, path, &line)) == 1) {
        size_t fields = 0;
        if (layout == LEA_GENO) {
            fields = line.length;
            if (!lea_geno_line(scope, path, &line, (int)fields, 9))
                break;
        } else {
            for (char *cursor = line.text; lea_field(&cursor);)
                ++fields;
        }
        if (line.number == 1)
            width = (int) fields;
        if (!width || fields != (size_t)width) {
            lea_fail(scope, LEA_SHAPE, "record width", path, line.number,
                     fields, width);
            break;
        }
    }
    if (rc == 0 && !line.number)
        lea_fail(scope, LEA_SHAPE, "empty input", path, 0, 0, 0);
    lea_close(scope, file);
    lea_free(scope, line.text);
    if (scope->failure.category)
        return 0;
    *rows = (int)line.number;
    *columns = width;
    return 1;
}

static int read_number(LeaScope *scope, const char *path, const char *token,
                       size_t row, size_t col, LeaMatrixType type,
                       void *data, size_t index)
{
    char *end;
    errno = 0;
    double value = strtod(token, &end);
    int code = errno;
    if (end == token || *end || !isfinite(value))
        return lea_fail(scope, LEA_INPUT, "numeric field", path, row, col, code);
    switch (type) {
    case LEA_INTS: {
        /* Preserve the legacy truncation of finite representable dosages. */
        const double integer = trunc(value);
        if (integer < INT_MIN || integer > INT_MAX)
            return lea_fail(scope, LEA_LIMIT, "integer field", path, row, col,
                            code);
        ((int *)data)[index] = (int)integer;
        break;
    }
    case LEA_FLOATS:
        if (value < -FLT_MAX || value > FLT_MAX)
            return lea_fail(scope, LEA_LIMIT, "single precision field", path,
                            row, col, code);
        ((float *)data)[index] = (float)value;
        break;
    case LEA_DOUBLES:
        ((double *)data)[index] = value;
        break;
    }
    return 1;
}

int lea_matrix_read(LeaScope *scope, const char *path, int rows, int columns,
                    LeaMatrixType type, void *data)
{
    if (rows <= 0 || columns <= 0 || !data)
        return lea_fail(scope, LEA_SHAPE, "matrix input", path, 0, 0, 0);
    if (!lea_int_extent(scope, rows, columns, "matrix input"))
        return 0;
    FILE *file = lea_open(scope, path, "r");
    if (!file)
        return 0;
    LeaLine line = {0};
    int rc;
    while ((rc = lea_line_read(scope, file, path, &line)) == 1) {
        if (line.number > (size_t)rows) {
            lea_fail(scope, LEA_SHAPE, "extra matrix record", path, line.number,
                     0, rows);
            break;
        }
        char *cursor = line.text;
        size_t j = 0;
        for (char *token = lea_field(&cursor); token; token = lea_field(&cursor)) {
            if (j == (size_t)columns) {
                lea_fail(scope, LEA_SHAPE, "extra matrix field", path,
                         line.number, j + 1, columns);
                break;
            }
            if (!read_number(scope, path, token, line.number, j + 1, type, data,
                             (line.number - 1) * (size_t)columns + j))
                break;
            ++j;
        }
        if (scope->failure.category)
            break;
        if (j != (size_t)columns) {
            lea_fail(scope, LEA_SHAPE, "short matrix record", path, line.number,
                     j, columns);
            break;
        }
    }
    if (rc == 0 && line.number != (size_t)rows)
        lea_fail(scope, LEA_SHAPE, "incomplete matrix", path, line.number, 0, rows);
    lea_close(scope, file);
    lea_free(scope, line.text);
    return !scope->failure.category;
}

int lea_matrix_write(LeaScope *scope, const char *path, int rows, int columns,
                     LeaMatrixType type, const void *data, int replace)
{
    if (rows <= 0 || columns <= 0 || !data)
        return lea_fail(scope, LEA_SHAPE, "matrix output", path, 0, 0, 0);
    if (!lea_int_extent(scope, rows, columns, "matrix output"))
        return 0;
    FILE *file = lea_open_output(scope, path, replace);
    if (!file)
        return 0;
    for (int i = 0; i < rows && !scope->failure.category; ++i) {
        for (int j = 0; j < columns; ++j) {
            size_t k = (size_t)i * columns + j;
            const char separator = j + 1 == columns ? '\n' : ' ';
            int rc;
            if (type == LEA_INTS)
                rc = fprintf(file, "%d%c", ((const int *)data)[k], separator);
            else {
                double value = type == LEA_FLOATS ? ((const float *)data)[k] :
                    ((const double *)data)[k];
                rc = fprintf(file, "%G%c", value, separator);
            }
            if (rc < 0) {
                lea_write_failed(scope, path, (size_t)i + 1, (size_t)j + 1);
                break;
            }
        }
    }
    lea_close(scope, file);
    return !scope->failure.category;
}
