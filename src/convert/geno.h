/**
 * @addtogroup geno
 * @ingroup convert
 * @{
 * @file geno.h
 *
 * @brief functions to read/write files in the geno format.
 * 
 * The functions to count the number of line (nb_lines) and
 * the number of columns (nb_cols_geno) of a file in the 
 * geno format are in io/io_tools.h
 */

#ifndef LEA_CONVERT_GENO_H
#define LEA_CONVERT_GENO_H

#include "../io/native_status.h"

typedef enum {
    LEA_GENO_TO_LFMM, LEA_LFMM_TO_GENO, LEA_PED_TO_GENO, LEA_PED_TO_LFMM
} LeaConversion;

void lea_convert_matrix(const char *, const char *, int *, int *, LeaConversion);
int lea_read_ped(LeaScope *, const char *, int, int, int *);

#endif
