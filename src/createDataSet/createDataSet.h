/**
 * @addtogroup createDataSet
 * @ingroup createDataSet
 * @{
 * @file createDataSet.h
 *
 * @brief function to create a data set with masked genotypes.
 * A masked genotype is just a genotype replaced with a missing
 * value. The input and ouput formats are the geno format.
 */

#ifndef CREATEDATASET_H
#define CREATEDATASET_H

/**
 * create a data set with e percents of masked genotypes 
 *
 * In practice, it reads the input file, and replace each genotype
 * with a 9 with probability e.
 *
 * @param[in] input_file	input file name
 * @param[in] seed		seed for randomization
 * @param[in] e 		percentage of masked data in [0,1]
 * @param[in] output_file	output file name
 */
#include "../io/native_status.h"

int createDataSet(LeaScope *, char *, long long, double, char *, int);

#endif                          // CREATEDATASET_H

/** @} */
