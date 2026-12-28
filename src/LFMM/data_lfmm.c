/*
   LFMM, file: data_lfmm.c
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

#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <math.h>
#include "data_lfmm.h"
#include "error_lfmm.h"
#include "register_lfmm.h"
#include "../io/file_path.h"
#include "lfmm_algo.h"
#include "../matrix/cholesky.h"
#include "../matrix/inverse.h"
#include "../matrix/rand.h"
#include "../matrix/matrix.h"
#include "../io/io_tools.h"
#include "../io/io_data_double.h"
#include "../stats/gamma_distribution.h"

#ifndef WIN32
#include "thread_var.h"
#include "thread_lfmm.h"
#include "slice_lfmm.h"
#endif

// rand_matrix

int rand_matrix(LeaScope *scope, double *A, double *m_A, double *inv_cov_A, double alpha_R,
                 int K, int N, int num_thrd)
{
        /* Keep the established serial draw kernel for every CPU setting. */
        (void)num_thrd;
        int i, k, kp;
        double *mu;
        double *y;
        // allocate memory
        double *L = lea_calloc(scope, (size_t)K * K, sizeof(*L), "LFMM Cholesky workspace");
        if (!L)
                return 0;

        // cholesky of inv_cov_U
        cholesky(inv_cov_A, K, L);
        for (int idx = 0; idx < K * K; ++idx)
                if (!R_FINITE(L[idx]))
                        return lea_fail(scope, LEA_NUMERICAL, "LFMM Cholesky", NULL,
                                        (size_t)idx / K + 1, (size_t)idx % K + 1, 0);

        // allocate memory
        mu = lea_calloc(scope, K, sizeof(*mu), "LFMM normal mean");
        y = lea_calloc(scope, K, sizeof(*y), "LFMM normal draw");
        double *draw = lea_calloc(scope, K, sizeof(*draw), "LFMM normal workspace");
        if (!mu || !y || !draw)
                return 0;
        for (i = 0; i < N; i++) {
                for (k = 0; k < K; k++) {
                        // inv_cov_A %*% m_A
                        mu[k] = 0;
                        for (kp = 0; kp < K; kp++) {
                                mu[k] +=
                                    inv_cov_A[k * K + kp] * m_A[kp * N +
                                                                i];
                        }
                        // times alpha_R
                        mu[k] *= alpha_R;
                }
                // rand A
                mvn_rand_work(mu, L, K, y, draw);
                for (k = 0; k < K; k++) {
                        A[k * N + i] = y[k];
                }
        }
        // free memory
        lea_free(scope, draw);
        lea_free(scope, mu);
        lea_free(scope, y);
        // free memory
        lea_free(scope, L);
        return 1;
}

// create_inv_cov

int create_inv_cov(LeaScope *scope, double *inv_cov, double *alpha, double alpha_R,
                    double *A, int K, int M, int num_thrd)
{
        int k1, k2, j;
        // allocate memory
        double *tmp2 = lea_calloc(scope, (size_t)K * K, sizeof(*tmp2), "LFMM covariance");
        if (!tmp2)
                return 0;

#ifndef WIN32
        // multi-threaded non windows version
        if (num_thrd > 1) {
                if (!thread_fct_lfmm(scope, NULL, A, NULL, NULL, NULL, tmp2, NULL,
                                     0, K, 0, M, alpha, alpha_R, num_thrd, 0,
                                     slice_inv_cov))
                        return 0;
                // uni-threaded or windows version
        } else {
#endif
                // calculate cov = alphaR A %*% t(A) + diag(alpha)

                for (k1 = 0; k1 < K; k1++) {
                        for (k2 = 0; k2 < k1; k2++) {
                                tmp2[k1 * K + k2] = 0;
                                for (j = 0; j < M; j++)
                                        tmp2[k1 * K + k2] +=
                                            (A[k1 * M + j] * A[k2 * M + j]);
                                tmp2[k1 * K + k2] *= alpha_R;
                                tmp2[k2 * K + k1] = tmp2[k1 * K + k2];
                        }
                        tmp2[k1 * (K + 1)] = 0;
                        for (j = 0; j < M; j++)
                                tmp2[k1 * (K + 1)] +=
                                    (A[k1 * M + j] * A[k1 * M + j]);
                        tmp2[k1 * (K + 1)] *= alpha_R;
                        tmp2[k1 * (K + 1)] += alpha[k1];
                }
#ifndef WIN32
        }
#endif
        // inverse  
        if (K == 1) {
                if (!R_FINITE(tmp2[0]) || !tmp2[0])
                        return lea_fail(scope, LEA_NUMERICAL, "LFMM scalar covariance", NULL,
                                        1, 1, 0);
                inv_cov[0] = 1 / tmp2[0];
        } else if (!fast_inverse(scope, tmp2, K, inv_cov))
                return 0;
        // free memory
        lea_free(scope, tmp2);
        return 1;
}

// create_m

int create_m(LeaScope *scope, double *A, float *R, double *B, double *C, double *m,
              int M, int N, int J, int K, int num_thrd, int mode)
{
        int i, j, k, d;
        double *tmp_i;

        // init m with zeros
        if (!mode)
                zeros(m, K * M);

#ifndef WIN32
        // multi-threaded non windows version
        if (num_thrd > 1)
                return thread_fct_lfmm(scope, R, A, B, C, m, NULL, NULL,
                                       J, K, N, M, NULL, 0, num_thrd, mode, slice_m);
        if (num_thrd == 1) {
                multithreading_lfmm slice = {.R = R, .A = A, .B = B, .C = C, .m = m,
                                             .J = J, .N = N, .M = M, .K = K,
                                             .mode = mode, .num_thrd = 1, .slice = 0};
                double *work = lea_calloc(scope, mode ? M : N, sizeof(*work),
                                          "LFMM mean workspace");
                if (!work)
                        return 0;
                slice_m_work(&slice, work);
                lea_free(scope, work);
                return 1;
        }
        {
#endif
                // uni-threaded or windows version
                // allocate memory 
                tmp_i = lea_calloc(scope, M, sizeof(*tmp_i), "LFMM mean workspace");
                if (!tmp_i)
                        return 0;

                for (i = 0; i < N; i++) {
                        // calculate tmp_i = R - B'C
                        for (j = 0; j < M; j++)
                                tmp_i[j] = (double)(R[i * M + j]);
                        for (d = 0; d < J; d++) {
                                for (j = 0; j < M; j++)
                                        tmp_i[j] -= B[d * N + i] * C[d * M + j];
                        }
                        // calculate tmp_i * A'
                        if (mode) {
                                for (k = 0; k < K; k++) {
                                        m[k * N + i] = 0;
                                        for (j = 0; j < M; j++)
                                                m[k * N + i] +=
                                                    A[k * M + j] * tmp_i[j];
                                }
                        } else {
                                for (k = 0; k < K; k++) {
                                        for (j = 0; j < M; j++)
                                                m[k * M + j] +=
                                                    A[k * N + i] * tmp_i[j];
                                }
                        }
                }
                // free memory
                lea_free(scope, tmp_i);
#ifndef WIN32
        }
#endif
        return 1;
}

// quantiles

void quantiles(double *dist, double *prob, int n, int p, double *res)
{
        int *index = (int *) calloc(n , sizeof(int));
        int j, jm, jp;

        sort_index(dist, index, n);
        for (j = 0; j < p; j++) {
                jm = floor(n * prob[j]);
                jp = ceil(n * prob[j]);
                res[j] = (dist[index[jm]] + dist[index[jp]]) / 2;
        }

        free(index);
}

// lambda

double lambda(double *p, int n)
{
        //  qchisq(.5, df=1)/ median(qchisq(p.values, df=1))
        // double dot5 = 0.4549364;
        double *qchisq = (double *) calloc(41 , sizeof(double));
        int i;
        double *pp = (double *) calloc(41 ,sizeof(double));
        double *q = (double *) calloc(41 , sizeof(double));
        double *dist = (double *) calloc(n , sizeof(double));
        double res;

        pp[0] = 0.5;
        for (i = 1; i < 41; i++)
                pp[i] = pp[i - 1] + 0.01;

        for (i = 0; i < n; i++)
                dist[i] = p[i] * p[i];

        quantiles(dist, pp, n, 41, q);
        print_data_double(q, 1, 41);

        for (i = 0; i < 41; i++) {
                qchisq[i] = q[i] / quantile_Gamma_Distribution(pp[i], .5);
        }

        res = median(qchisq, 41);

        free(qchisq);
        free(pp);
        free(q);
        free(dist);

        return res;
}

// pvalue_qvalue

void pvalue_qvalue(double *pvalues, double *qvalues, int n)
{
        int *index = (int *) calloc(n , sizeof(int));
        int i;

        // sort pvalue table
        sort_index(pvalues, index, n);

        for (i = 0; i < n; i++) {
                qvalues[index[i]] = pvalues[index[i]]
                    * (double)(n) / (double)(i + 1);
                if (qvalues[index[i]] > 1.0)
                        qvalues[index[i]] = 1.0;
        }
        free(index);
}

// zscore_calc

void zscore_calc(double *zscore, double *sum, double *sum2, int n, int cur,
                 int D)
{
        int i;
        double var;

        for (i = n; i < D * n; i++) {
                // calculate var beta
                var =
                    ((sum2[i] - sum[i] * sum[i] / (double)cur) / (double)(cur -
                                                                          1));

                // calculate zscore beta
                zscore[(i - n)] = (sum[i]) / (sqrt(var) * (double)cur);
        }

}

// update_sum

void update_sum(double *beta, double *sum, int n)
{
        int i;

        for (i = 0; i < n; i++)
                sum[i] += beta[i];
}

// update_sum2

void update_sum2(double *beta, double *sum2, int n)
{
        int i;

        for (i = 0; i < n; i++)
                sum2[i] += (beta[i] * beta[i]);
}

// update_deviance

void update_deviance(double *deviance, int cur, double var, double thrd_m)
{
        double mean = thrd_m / var;

        *deviance = ((double)(cur - 1) * (*deviance) + mean) / (double)cur;
}

// update_mean

void update_mean(double *beta, double *mean, int n, int cur)
{
        int i;

        for (i = 0; i < n; i++)
                mean[i] = ((double)(cur - 1) * mean[i] + beta[i]) / (double)cur;
}

// modify_C

void modify_C(double *C, int N, int nD, double *Cpp, int d, int all)
{
        int i, nd;

        if (all) {
                for (i = 0; i < N; i++)
                        Cpp[i] = 1.0;
                for (i = 0; i < N; i++)
                        for (nd = 0; nd < nD; nd++)
                                Cpp[(nd + 1) * (N) + i] = C[i * nD + nd];

        } else {
                for (i = 0; i < N; i++)
                        Cpp[i] = 1.0;
                for (i = 0; i < N; i++)
                        Cpp[N + i] = C[i * nD + d];
        }
}

// write_DIC

void write_DIC(char *file_data, double deviance, double DIC)
{
        FILE *file = NULL;

        file = fopen_write(file_data);

        fprintf(file, "Deviance DIC\n");
        fprintf(file, "%G %G\n", deviance, DIC);
        fclose(file);
}

// write_zscore_double

int lfmm_output_name(char *path, size_t prefix_length, int all, int covariate,
                     int K, int dic)
{
        char *suffix = path + prefix_length;
        int length;
        if (all && dic)
                length = snprintf(suffix, LFMM_SUFFIX_CAPACITY, "_a.%d.dic", K);
        else
                length = snprintf(suffix, LFMM_SUFFIX_CAPACITY, "_%c%d.%d.%s",
                                  all ? 'a' : 's', covariate, K,
                                  dic ? "dic" : "zscore");
        return length >= 0 && (size_t) length < LFMM_SUFFIX_CAPACITY &&
                lea_path_fits(path);
}

int write_zscore_double(LeaScope *scope, char *dic_file, char *zscore_file,
                        size_t prefix_length, int M, double *zscore,
                        int D, int all, int nd, int K, int N, double dev, double DIC)
{
        if (!lfmm_output_name(dic_file, prefix_length, all, nd + 1, K, 1))
                return lea_fail(scope, LEA_LIMIT, "LFMM DIC filename", dic_file, 0, 0, 0);
        FILE *dic = lea_open_output(scope, dic_file, 0);
        if (!dic)
                return 0;
        if (fprintf(dic, "K\t\t\t%d\nD\t\t\t%d\n", K, D) < 0 ||
            (K ? fprintf(dic, "Deviance\t\t%10.10G\nDIC\t\t\t%10.10G\n", dev, DIC) :
                 fprintf(dic, "Deviance\t\tNa\nDIC\t\t\tNa\n")) < 0)
                return lea_write_failed(scope, dic_file, 0, 0);
        if (!all && !lea_close(scope, dic))
                return 0;

        for (int d = 0; d < D; ++d) {
                int covariate = all ? d + 1 : nd + 1;
                if (!lfmm_output_name(zscore_file, prefix_length, all, covariate, K, 0))
                        return lea_fail(scope, LEA_LIMIT, "LFMM z-score filename",
                                        zscore_file, 0, 0, 0);
                FILE *file = lea_open_output(scope, zscore_file, 0);
                if (!file)
                        return 0;
                for (int j = 0; j < M; ++j) {
                        double score = zscore[(size_t)d * M + j];
                        double pvalue = (double)zscore2pvalue_student(fabs(score), N - D);
                        if (fprintf(file, "%3.6G %3.6G %3.6G\n", score,
                                    (double)(-log10(pvalue)), pvalue) < 0)
                                return lea_write_failed(scope, zscore_file,
                                                        (size_t)j + 1, 0);
                }
                if (!lea_close(scope, file))
                        return 0;
        }
        return !all || lea_close(scope, dic);
}

// var_data

int var_data(LFMM_param param, LFMM_GS_param GS_param, double *result)
{
        double mean, mean2, tmp1, tmp2, tmp;
        int i, j, d, k;
        int N = param->n;
        int M = param->L;
        int K = param->K;
        int D = param->mD;
        /*
           thrd_var(R,U,V,C,beta,K,D,M,N,num_thrd,(void (*)(void *))slice_mean,0,&mean,0);
           mean /= N*M;
         */
#ifndef WIN32
        if (param->num_thrd > 1) {
                if (!thrd_var(param, GS_param, slice_var, &mean, &mean2))
                        return 0;
        } else {
#endif
                mean = 0.0;
                mean2 = 0.0;
                for (i = 0; i < N; i++) {
                        for (j = 0; j < M; j++) {
                                tmp1 = 0.0;
                                for (d = 0; d < D; d++)
                                        tmp1 +=
                                            param->mC[d * N +
                                                      i] * param->beta[d * M +
                                                                       j];
                                tmp2 = 0.0;
                                for (k = 0; k < K; k++)
                                        tmp2 +=
                                            param->U[k * N +
                                                     i] * param->V[k * M + j];
                                tmp =
                                    ((double)(param->dat[i * M + j]) - tmp1 -
                                     tmp2);
                                mean += tmp;    //(double)(R[i*M+j])-tmp1-tmp2)
                                mean2 += tmp * tmp;     //((double)(R[i*M+j])-tmp1-tmp2)*
                                // ((double)(R[i*M+j])-tmp1-tmp2);
                        }
                }
#ifndef WIN32
        }
#endif

        GS_param->thrd_m2 = mean2;

        *result = (mean2 - mean * mean / (N * M)) / (N * M - 1);
        return 1;
}

// var_data_inputation
/*
double var_data_inputation(float *R, int *I, double *U, double *V, double *C, 
	double *beta, int N, int M, int K, int D, double *thrd_m2, int num_thrd)
{
	double mean, mean2, tmp1, tmp2, tmp;
	int i, j, d, k;

# ifndef WIN32
	if (num_thrd > 1) {
		thrd_var(R, U, V, C, beta, K, D, M, N, num_thrd, (void (*)(void *))slice_var, 0, &mean,
				&mean2);
	} else {
# endif
		mean = 0.0;
		mean2 = 0.0;
		for (i = 0; i < N; i++) {
			for (j = 0; j < M; j++) {
				tmp1 = 0.0;
				for (d = 0; d < D; d++)
					tmp1 += C[i * D + d] * beta[d * M + j];
				tmp2 = 0.0;
				for (k = 0; k < K; k++)
					tmp2 += U[k * N + i] * V[k * M + j];
				tmp = ((double)(R[i * M + j]) - tmp1 - tmp2);
				if (!I[i * M + j])	
					R[i * M + j] = (float)(tmp1 + tmp2);
				mean += tmp;     //(double)(R[i*M+j])-tmp1-tmp2)
				mean2 += tmp * tmp;  	//((double)(R[i*M+j])-tmp1-tmp2)*
				// ((double)(R[i*M+j])-tmp1-tmp2);
			}
		}
# ifndef WIN32
	}
# endif

	*thrd_m2 = mean2;

	return (mean2 - mean * mean / (N * M)) / (N * M - 1);
}
*/

// inputation

void inputation_lfmm(float *R, double *U, double *V, double *C, double *beta,
                     int *I, int N, int M, int K, int D)
{
        int i, j, k, d;
        double tmp1, tmp2;

        // for each data in R
        for (i = 0; i < N; i++) {
                for (j = 0; j < M; j++) {
                        // if missing data
                        if (!I[i * M + j]) {
                                // U V + C beta
                                tmp1 = 0.0;
                                for (d = 0; d < D; d++)
                                        tmp1 += C[i * D + d] * beta[d * M + j];
                                tmp2 = 0.0;
                                for (k = 0; k < K; k++)
                                        tmp2 += U[k * N + i] * V[k * M + j];
                                // imput
                                R[i * M + j] = (float)(tmp1 + tmp2);
                        }
                }
        }
}

// inputation_freq

void inputation_freq(float *R, int *I, int N, int M)
{
        int i, j, nb;
        double freq;

        // for each data in R
        for (j = 0; j < M; j++) {
                freq = 0.0;
                nb = 0;
                for (i = 0; i < N; i++) {
                        if (I[i * M + j]) {
                                freq += R[i * M + j];
                                nb++;
                        }
                }
                if (nb) 
                    freq /= nb;
                for (i = 0; i < N; i++) {
                        if (!I[i * M + j]) {
                                R[i * M + j] = rand_binary(freq)
                                    + rand_binary(freq);
                        }
                }
        }
}
