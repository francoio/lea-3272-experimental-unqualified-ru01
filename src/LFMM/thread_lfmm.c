/*
    LFMM, file: thread_lfmm.c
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
#include "thread_lfmm.h"
#include <string.h>
#include <math.h>
#include <time.h>
#include <float.h>

// thread_fct_lfmm

int thread_fct_lfmm(LeaScope *scope, float *R, double *A, double *B, double *C, double *m,
                     double *inv_cov, double *L, int J, int K, int N, int M,
                     double *alpha, double alpha_R, int num_thrd, int mode,
                     void *(*fct)(void *))
{
        if (num_thrd <= 0)
                return lea_fail(scope, LEA_INPUT, "LFMM thread count", NULL, 0, 0, 0);
        R_CheckUserInterrupt();

        LeaThreadSlot *slots = lea_thread_calloc((size_t)num_thrd, sizeof(*slots));
        multithreading_lfmm *slices = lea_thread_calloc((size_t)num_thrd, sizeof(*slices));

        /* Only the conditional mean uses a per-slice workspace. */
        size_t work_length = m ? (size_t)(mode ? M : N) : 0;
        size_t work_items;
        double *work = NULL;
        if (work_length && lea_size_multiply((size_t)num_thrd, work_length, &work_items))
                work = lea_thread_calloc(work_items, sizeof(*work));
        if (!slots || !slices || (work_length && !work)) {
                free(slots);
                free(slices);
                free(work);
                return lea_fail(scope, LEA_MEMORY, "LFMM thread arguments",
                                NULL, (size_t)num_thrd, 0, 0);
        }

        for (int i = 0; i < num_thrd; ++i) {
                slices[i] = (multithreading_lfmm){
                        .R = R, .A = A, .B = B, .C = C, .m = m,
                        .inv_cov = inv_cov, .L = L, .J = J, .N = N, .M = M,
                        .K = K, .mode = mode, .alpha = alpha, .alpha_R = alpha_R,
                        .slice = i, .num_thrd = num_thrd
                };
                if (work)
                        slices[i].work = work + (size_t)i * work_length;
        }

        LeaThreadFailure failure = lea_thread_run(slots, num_thrd, slices, sizeof(*slices), fct);

        free(work);
        free(slices);
        free(slots);
        return lea_thread_finish(scope, "LFMM", failure);
}

#endif
