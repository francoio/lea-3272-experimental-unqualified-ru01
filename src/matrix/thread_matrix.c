/*
    sNMF, file: thread_matrix.c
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

#ifndef WIN32

#include "../thread_allocation.h"
#include "../thread_lifecycle.h"
#include <stdlib.h>
#include <stdio.h>
#include "thread_matrix.h"
#include <string.h>
#include <math.h>
#include <time.h>
#include <float.h>

// thread_fct_matrix

int thread_fct_matrix(LeaScope *scope, double *A, double *B, double *C, int K, int M, int N,
                       double alpha, int num_thrd, void *(*fct)(void *))
{
        if (num_thrd <= 0)
                return lea_fail(scope, LEA_INPUT, "sNMF matrix thread count", NULL, 0, 0, 0);
        R_CheckUserInterrupt();

        LeaThreadSlot *slots = lea_thread_calloc((size_t)num_thrd, sizeof(*slots));
        multithreading_matrix *slices = lea_thread_calloc((size_t)num_thrd, sizeof(*slices));
        if (!slots || !slices) {
                free(slots);
                free(slices);
                return lea_fail(scope, LEA_MEMORY, "sNMF matrix thread arguments",
                                NULL, (size_t)num_thrd, 0, 0);
        }

        for (int i = 0; i < num_thrd; ++i) {
                slices[i] = (multithreading_matrix){
                        .A = A, .B = B, .C = C, .K = K, .N = N, .M = M,
                        .alpha = alpha, .slice = i, .num_thrd = num_thrd
                };
        }

        LeaThreadFailure failure = lea_thread_run(slots, num_thrd, slices, sizeof(*slices), fct);

        free(slices);
        free(slots);
        return lea_thread_finish(scope, "sNMF matrix", failure);
}

#endif
