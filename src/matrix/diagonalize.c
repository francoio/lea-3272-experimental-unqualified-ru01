/*
    matrix, file: diagonalize.c
    Copyright (C) 2012 Eric Frichot

    This program is free software: you can redistribute it and/or modify
    it under the terms of the GNU General Public License as published by
    the free Software Foundation, either version 3 of the License, or
    (at your option) any later version.

    This program is distributed in the hope that it will be useful,
    but WITHOUT ANY WARRANTY; without even the implied warranty of
    MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
    GNU General Public License for more details.

    You should have received a copy of the GNU General Public License
    along with this program.  If not, see <http://www.gnu.org/licenses/>.
*/
#include <R.h>
#include <R_ext/Lapack.h>

#include<stdio.h>
#include<stdlib.h>
#include<math.h>
#include "diagonalize.h"




#include "../io/io_data_double.h"

#ifndef La_INT
#define La_INT int
#endif

int diagonalize(LeaScope *scope, double *cov, int N, int K,
                double *val, double *vect)
{
    if (N <= 0 || K <= 0 || K > N)
        return lea_fail(scope, LEA_SHAPE, "LAPACK spectrum", NULL, N, K, 0);
    if (!lea_int_extent(scope, N, N, "LAPACK covariance") ||
        !lea_int_extent(scope, 26, N, "LAPACK spectral workspace"))
        return 0;
    const La_INT n = N, il = N - K + 1, iu = N;
    const La_INT lwork = 26 * N, liwork = 10 * N;
    La_INT *support = lea_calloc(scope, 2 * N, sizeof(*support), "LAPACK support");
    La_INT *iwork = lea_calloc(scope, 10 * N, sizeof(*iwork), "LAPACK integer workspace");
    double *work = lea_calloc(scope, 26 * N, sizeof(*work), "LAPACK workspace");
    double *eigenvalues = lea_calloc(scope, N, sizeof(*eigenvalues), "LAPACK eigenvalues");
    double *eigenvectors = lea_calloc(scope, (size_t)N * N, sizeof(*eigenvectors),
                                      "LAPACK eigenvectors");
    if (!support || !iwork || !work || !eigenvalues || !eigenvectors)
        return 0;

    for (int i = 0; i < N * N; ++i) {
        if (!R_FINITE(cov[i]))
            return lea_fail(scope, LEA_NUMERICAL, "PCA covariance", NULL,
                            (size_t)i / N + 1, (size_t)i % N + 1, 0);
    }

    const double abstol = 1e-10, vl = 0.0, vu = 0.0;
    La_INT count = 0, info = 0;
    F77_CALL(dsyevr)("V", "I", "U", &n, cov, &n, &vl, &vu, &il, &iu, &abstol,
                     &count, eigenvalues, eigenvectors, &n, support, work, &lwork,
                     iwork, &liwork, &info FCONE FCONE FCONE);
    if (info || count != K)
        return lea_fail(scope, LEA_NUMERICAL, "LAPACK dsyevr", NULL, N,
                        count < 0 ? 0 : (size_t)count, (int)info);

    for (int k = 0; k < K; ++k) {
        int source = K - k - 1;
        double value = eigenvalues[source];
        if (!R_FINITE(value))
            return lea_fail(scope, LEA_NUMERICAL, "LAPACK eigenvalue", NULL, k + 1, 0, 0);
        val[k] = value < 0 && fabs(value) < 1e-10 ? 0 : value;
        for (int i = 0; i < N; ++i) {
            double coefficient = eigenvectors[source * N + i];
            if (!R_FINITE(coefficient))
                return lea_fail(scope, LEA_NUMERICAL, "LAPACK eigenvector", NULL,
                                i + 1, k + 1, 0);
            vect[i * K + k] = coefficient;
        }
    }
    lea_free(scope, eigenvectors);
    lea_free(scope, eigenvalues);
    lea_free(scope, work);
    lea_free(scope, iwork);
    lea_free(scope, support);
    return 1;
}
