#ifndef LEA_NATIVE_INPUT_H
#define LEA_NATIVE_INPUT_H

#include "native_status.h"

typedef enum { LEA_FIELDS, LEA_GENO } LeaLayout;
typedef enum { LEA_INTS, LEA_FLOATS, LEA_DOUBLES } LeaMatrixType;

typedef struct {
    char *text;
    size_t capacity, length, number;
} LeaLine;

/* A line returns 1, clean EOF returns 0, and a read failure returns -1. */
int lea_line_read(LeaScope *, FILE *, const char *, LeaLine *);
char *lea_field(char **);
int lea_shape(LeaScope *, const char *, LeaLayout, int *, int *);
int lea_matrix_read(LeaScope *, const char *, int, int, LeaMatrixType, void *);
int lea_geno_line(LeaScope *, const char *, const LeaLine *, int, int);
int lea_matrix_write(LeaScope *, const char *, int, int, LeaMatrixType,
                     const void *, int);

#endif
