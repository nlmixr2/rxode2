#ifndef R_NO_REMAP
#define R_NO_REMAP
#endif
#define USE_FC_LEN_T
#include <math.h>
#include "blas.h"

/*
   LINPACK dgbfa/dgbsl on a band matrix in LINPACK band storage, 0-based and
   column major: A(i,j) is abd[(i - j + ml + mu) + j * lda], lda >= 2ml + mu + 1,
   with the first ml rows left for the fill-in of the factorization.
*/

/* LU factorization with partial pivoting; info = 0, or k + 1 when U(k,k) = 0 */
void dgbfa0(double *abd, int lda, int n, int ml, int mu, int *ipvt, int *info) {
  int m = ml + mu, i, j, k, l, lm, mm, ju, jz, i0, j0, j1;
  double t;
  *info = 0;
  /* zero the fill-in columns */
  j0 = mu + 1;
  j1 = (n < m + 1 ? n : m + 1) - 2;
  for (jz = j0; jz <= j1; jz++) {
    i0 = m - jz;
    for (i = i0; i < ml; i++) abd[i + jz * lda] = 0.0;
  }
  jz = j1;
  ju = -1;
  for (k = 0; k < n - 1; k++) {
    /* zero the next fill-in column */
    jz++;
    if (jz < n) {
      for (i = 0; i < ml; i++) abd[i + jz * lda] = 0.0;
    }
    /* find the pivot */
    lm = ml < n - 1 - k ? ml : n - 1 - k;
    l = m;
    for (i = 1; i <= lm; i++) {
      if (fabs(abd[m + i + k * lda]) > fabs(abd[l + k * lda])) l = m + i;
    }
    ipvt[k] = l + k - m;
    if (abd[l + k * lda] == 0.0) {
      *info = k + 1;
      continue;
    }
    if (l != m) {
      t = abd[l + k * lda];
      abd[l + k * lda] = abd[m + k * lda];
      abd[m + k * lda] = t;
    }
    /* multipliers */
    t = -1.0 / abd[m + k * lda];
    for (i = 1; i <= lm; i++) abd[m + i + k * lda] *= t;
    /* row elimination with column indexing */
    j = ju > mu + ipvt[k] ? ju : mu + ipvt[k];
    ju = j < n - 1 ? j : n - 1;
    mm = m;
    for (j = k + 1; j <= ju; j++) {
      l--;
      mm--;
      t = abd[l + j * lda];
      if (l != mm) {
        abd[l + j * lda] = abd[mm + j * lda];
        abd[mm + j * lda] = t;
      }
      for (i = 1; i <= lm; i++) abd[mm + i + j * lda] += t * abd[m + i + k * lda];
    }
  }
  ipvt[n - 1] = n - 1;
  if (abd[m + (n - 1) * lda] == 0.0) *info = n;
}

/* solve A x = b with the factors from dgbfa0; b is overwritten by x */
void dgbsl0(double *abd, int lda, int n, int ml, int mu, int *ipvt, double *b) {
  int m = mu + ml, k, l, la, lb, lm, i;
  double t;
  /* L y = b */
  if (ml != 0) {
    for (k = 0; k < n - 1; k++) {
      lm = ml < n - 1 - k ? ml : n - 1 - k;
      l = ipvt[k];
      t = b[l];
      if (l != k) {
        b[l] = b[k];
        b[k] = t;
      }
      for (i = 1; i <= lm; i++) b[k + i] += t * abd[m + i + k * lda];
    }
  }
  /* U x = y */
  for (k = n - 1; k >= 0; k--) {
    b[k] /= abd[m + k * lda];
    lm = (k < m ? k : m);
    la = m - lm;
    lb = k - lm;
    t = -b[k];
    for (i = 0; i < lm; i++) b[lb + i] += t * abd[la + i + k * lda];
  }
}

/* U^T y = b on the factors from dgbfa0 */
static void dgbslUT(double *abd, int lda, int n, int m, double *b) {
  for (int k = 0; k < n; k++) {
    int lm = (k < m ? k : m), la = m - lm, lb = k - lm;
    double t = 0.0;
    for (int i = 0; i < lm; i++) t += abd[la + i + k * lda] * b[lb + i];
    b[k] = (b[k] - t) / abd[m + k * lda];
  }
}

/* L^T x = y on the factors from dgbfa0, undoing the row interchanges */
static void dgbslLT(double *abd, int lda, int n, int ml, int m, int *ipvt, double *b) {
  for (int k = n - 2; k >= 0; k--) {
    int lm = ml < n - 1 - k ? ml : n - 1 - k, l = ipvt[k];
    double t = 0.0;
    for (int i = 1; i <= lm; i++) t += abd[m + i + k * lda] * b[k + i];
    b[k] += t;
    t = b[l];
    b[l] = b[k];
    b[k] = t;
  }
}

/* solve A^T x = b with the factors from dgbfa0 (LINPACK dgbsl, job != 0); b is
   overwritten by x */
void dgbslT0(double *abd, int lda, int n, int ml, int mu, int *ipvt, double *b) {
  dgbslUT(abd, lda, n, ml + mu, b);
  if (ml != 0) dgbslLT(abd, lda, n, ml, ml + mu, ipvt, b);
}

/* weighted max-norm of a band matrix, as fnorm0 for a full one */
double bnorm0(double *abd, int lda, int n, int ml, int mu, double *w) {
  double an = 0.0;
  for (int i = 0; i < n; i++) {
    double sum = 0.0;
    int j1 = i - ml > 0 ? i - ml : 0;
    int j2 = i + mu < n - 1 ? i + mu : n - 1;
    for (int j = j1; j <= j2; j++) {
      sum += fabs(abd[(i - j + ml + mu) + j * lda]) / w[j];
    }
    an = fmax(an, sum * w[i]);
  }
  return an;
}
