/*--------------------------------*-C-*---------------------------------*
 * File:
 *	fftn.c
 *
 *	multivariate complex Fourier transform, computed in place
 *	using mixed-radix Fast Fourier Transform algorithm.
 *
 *	Fortran code by:
 *	    RC Singleton, Stanford Research Institute, Sept. 1968
 *		NIST Guide to Available Math Software.
 *		Source for module FFT from package GO.
 *		Retrieved from NETLIB on Wed Jul  5 11:50:07 1995.
 *	translated by f2c (version 19950721) and with lots of cleanup
 *	to make it resemble C by:
 *	    MJ Olesen, Queen's University at Kingston, 1995-97
 */
/*{{{ Copyright: */
/*
 * Copyright(c)1995,97 Mark Olesen <olesen@me.QueensU.CA>
 *		Queen's Univ at Kingston (Canada)
 *
 * Permission to use, copy, modify, and distribute this software for
 * any purpose without fee is hereby granted, provided that this
 * entire notice is included in all copies of any software which is
 * or includes a copy or modification of this software and in all
 * copies of the supporting documentation for such software.
 *
 * THIS SOFTWARE IS BEING PROVIDED "AS IS", WITHOUT ANY EXPRESS OR
 * IMPLIED WARRANTY.  IN PARTICULAR, NEITHER THE AUTHOR NOR QUEEN'S
 * UNIVERSITY AT KINGSTON MAKES ANY REPRESENTATION OR WARRANTY OF ANY
 * KIND CONCERNING THE MERCHANTABILITY OF THIS SOFTWARE OR ITS
 * FITNESS FOR ANY PARTICULAR PURPOSE.
 *
 * All of which is to say that you can do what you like with this
 * source code provided you don't try to sell it as your own and you
 * include an unaltered copy of this message (including the
 * copyright).
 *
 * It is also implicitly understood that bug fixes and improvements
 * should make their way back to the general Internet community so
 * that everyone benefits.
 *----------------------------------------------------------------------*/
/*}}}*/
/*{{{ notes: */
/*
 * Public:
 *	fftn / fftnf / fftnl
 *	(these are documented in the header file)
 *
 * Private:
 *	fftradix / fftradixf
 *
 * ----------------------------------------------------------------------*
 * char *fftradix (REAL Re[], REAL Im[], size_t total_elements,
 *   size_t dim_length, size_t next_dim_stride, int iSign,
 *   ptrdiff_t factors[], int factors_count, int nsquarefactors,
 *   size_t work_count, size_t trig_count, size_t perms_count);
 *
 * Re and Im hold the real and imaginary components of the data, and
 * return the resulting real and imaginary Fourier coefficients.
 * Multidimensional data *must* be allocated contiguously.  There is
 * no limit on the number of dimensions.
 *
 *
 * Although there is no limit on the number of dimensions, fftradix()
 * must be called once for each dimension, but the calls may be in
 * any order.
 *
 * total_elements = the total number of complex data values
 * dim_length  = the dimension of the current variable
 * next_dim_stride/dim_length = the spacing of consecutive data values while indexing
 *	the current variable
 * iSign - see above documentation
 *
 * example:
 * tri-variate transform with Re[n1][n2][n3], Im[n1][n2][n3]
 *
 *	fftradix (Re, Im, n1*n2*n3, n1,       n1, 1, maxf, maxp);
 *	fftradix (Re, Im, n1*n2*n3, n2,    n1*n2, 1, maxf, maxp);
 *	fftradix (Re, Im, n1*n2*n3, n3, n1*n2*n3, 1, maxf, maxp);
 *
 * single-variate transform,
 *    total_elements = N = next_dim_stride = (number of complex data values),
 *
 *	fftradix (Re, Im, n, n, n, 1, maxf, maxp);
 *
 * The data can also be stored in a single array with alternating
 * real and imaginary parts, the magnitude of iSign is changed to 2
 * to give correct indexing increment, and data[0] and data[1] used
 * to pass the initial addresses for the sequences of real and
 * imaginary values,
 *
 * example:
 *	REAL data[2*total_elements];
 *	fftradix (&data[0], &data[1], total_elements, dim_length, next_dim_stride, 2, maxf, maxp);
 *
 * for temporary allocation:
 *
 * MAXFACTORS	>= the maximum prime factor of dim_length
 * MAXPERM	>= the number of prime factors of dim_length.  In addition,
 *	if the square-free portion K of dim_length has two or more prime
 *	factors, then MAXPERM >= (K-1)
 *
 * storage in FACTOR for a maximum of 15 prime factors of dim_length. if
 * dim_length has more than one square-free factor, the product of the
 * square-free factors must be <= 210 array storage for maximum prime
 * factor of 23 the following two constants should agree with the
 * array dimensions.
 * ----------------------------------------------------------------------*/
/*}}}*/
/*{{{ Revisions: */
/*
 * 26 July 95	John Beale
 *	- added maxf and maxp as parameters to fftradix()
 *
 * 28 July 95	Mark Olesen <olesen@me.QueensU.CA>
 *	- cleaned-up the Fortran 66 goto spaghetti, only 3 labels remain.
 *
 *	- added fft_free() to provide some measure of control over
 *	  allocation/deallocation.
 *
 *	- added fftn() wrapper for multidimensional FFTs
 *
 *	- use -DFFT_NOFLOAT or -DFFT_NODOUBLE to avoid compiling that
 *	  precision. Note suffix `f' on the function names indicates
 *	  float precision.
 *
 *	- revised documentation
 *
 * 31 July 95	Mark Olesen <olesen@me.QueensU.CA>
 *	- added GNU Public License
 *	- more cleanup
 *	- define SUN_BROKEN_REALLOC to use malloc() instead of realloc()
 *	  on the first pass through, apparently needed for old libc
 *	- removed #error directive in favour of some code that simply
 *	  won't compile (generate an error that way)
 *
 * 1 Aug 95	Mark Olesen <olesen@me.QueensU.CA>
 *	- define FFT_RADIX4 to only have radix 2, radix 4 transforms
 *	- made fftradix /fftradixf () static scope, just use fftn()
 *	  instead.  If you have good ideas about fixing the factors
 *	  in fftn() please do so.
 *
 * 8 Jan 95	mj olesen <olesen@me.QueensU.CA>
 *	- fixed typo's, including one that broke scaling for scaling by
 *	  total number of matrix elements or the square root of same
 *	- removed unnecessary casts from allocations
 *
 * 10 Dec 96	mj olesen <olesen@me.QueensU.CA>
 *	- changes defines to compile *without* float support by default,
 *	  use -DFFT_FLOAT to enable.
 *	- shifted some variables to local scope	(better hints for optimizer)
 *	- added Michael Steffens <Michael.Steffens@mbox.muk.uni-hannover.de>
 *	  Fortran 90 module
 *	- made it simpler to pass dimensions for 1D FFT.
 *
 * 23 Feb 97	Mark Olesen <olesen@me.QueensU.CA>
 *	- removed the GNU Public License (see 21 July 1995 entry),
 *	  which should make it clear why I have the right to do so.
 *	- Added copyright notice and submitted to netlib
 *	- Moved documentation for the public functions to the header
 *	  files where is will always be available.
 *
 * 11 Nov 97    Robin Williams <rjrw@ast.leeds.ac.uk>
 *      - fixed all temporaries to double precision using REALFIX,
 *        following suggestion from Scott Wurcer
 * ----------------------------------------------------------------------*/
/*}}}*/
#ifndef _FFTN_C
#define _FFTN_C
/* we use CPP to re-include this same file for double/float cases */

#include <stdlib.h>
#include <limits.h>
#include <complex.h>
#include <tgmath.h>
#include "fftn.h"

/*{{{ defines/constants */
#ifndef M_PI
# define M_PI	3.14159265358979323846264338327950288
#endif

#define FFT_CONCAT(x, y) FFT_CONCAT_(x, y)
#define FFT_CONCAT_(x, y) x ## y /* second call forces arg expansion */

#ifndef SIN60
# define SIN60	0.86602540378443865	/* sin(60 deg) */
# define COS72	0.30901699437494742	/* cos(72 deg) */
# define SIN72	0.95105651629515357	/* sin(72 deg) */
#endif
/*}}}*/

/*
 * use macros to access the Real/Imaginary parts so that it's possible
 * to substitute different macros if a complex struct is used
 */
#define Re_Data(i)	Re[i]
#define Im_Data(i)	Im[i]

char *calc_workspace(
  size_t ndim, const ptrdiff_t dims[], size_t *total_elements,
  size_t *work_count, size_t *perms_count
)
{
  if (!ndim)
    return "must supply non-zero ndims";
  if (!dims)
    return "must supply non-NULL dims";
  /*
   * tally the number of elements in the data array
   * and determine the number of dimensions
   */
  *total_elements = 1;
  size_t i;
  for (i = 0; i < ndim; i++) {
    if (dims[i] <= 0) goto Dimension_Error;
    *total_elements *= dims[i];
  }
  /* determine maximum number of factors and permutations */
  if (dims != NULL) {
    size_t i;
    for (*work_count = *perms_count = 1, i = 0; i < ndim; i++) {
      if (dims[i] > *work_count) *work_count = dims[i];
      if (dims[i] > *perms_count) *perms_count = dims[i];
    }
  } else {
    *work_count = *perms_count = *total_elements;
  }
  return NULL;
  Dimension_Error:
  return "dimension error";
}

static ptrdiff_t MAX_J = 1 << ((FFT_NFACTOR/2) - 2);
/* return error or NULL */
char *
factorise(
  ptrdiff_t dim_length,
  int *factors_count, int *nsquarefactors,
  ptrdiff_t *factor, ptrdiff_t bufsiz,
  ptrdiff_t *max_factor, ptrdiff_t *unpaired_factors_product
)
{
#define MAYBE_PUSH(val) \
    do { \
      if (factor && *factors_count >= bufsiz) return "factorise exceeded buffer"; \
      if (max_factor && *max_factor < (val)) *max_factor = (val); \
      if (factor) factor[*factors_count] = (val); \
      *factors_count += 1; \
    } while (0)
#define UNPAIRED_PUSH(val) \
    do { \
      if (unpaired_count >= FFT_NFACTOR) return "factorise exceeded buffer"; \
      if (max_factor && *max_factor < (val)) *max_factor = (val); \
      unpaired_factors[unpaired_count++] = (val); \
    } while (0)
  if (dim_length < 1) return "can't factorise < 1";
  *factors_count = 0;
  *nsquarefactors = 0;
  if (max_factor) *max_factor = 0;
  if (dim_length < 6) {
    MAYBE_PUSH(dim_length);
    if (unpaired_factors_product) *unpaired_factors_product = dim_length;
    return(NULL);
  }
  while ((dim_length & 0xF) == 0) {	/* paired factors of 4 */
    MAYBE_PUSH(4);
    dim_length >>= 4;
  }
  int unpaired_count = 0;
  ptrdiff_t j, unpaired_factors[FFT_NFACTOR];
  for (j = 2; j >= 1; j--)
    if ((dim_length & ((1 << j)-1)) == 0) {
      UNPAIRED_PUSH(1 << j);
      dim_length >>= j;
    }
  for (j = 3; j < MAX_J && j * j <= dim_length; j += 2) {
    while ((dim_length % j) == 0) {
      dim_length /= j;
      if ((dim_length % j) == 0) {
        dim_length /= j;
        MAYBE_PUSH(j);
      } else { /* last one */
        UNPAIRED_PUSH(j);
        break;
      }
    }
  }
  if (dim_length > 1) /* if j^2 exceeded, dim_length was prime */
    UNPAIRED_PUSH(dim_length);
  *nsquarefactors = *factors_count;
  if (unpaired_factors_product) {
    *unpaired_factors_product = 1;
    for (j = 0; j < unpaired_count; j++)
      *unpaired_factors_product *= unpaired_factors[j];
  }
  if (factor) {
    for (j = 0; j < unpaired_count; j++)
      MAYBE_PUSH(unpaired_factors[j]);
    for (j = *nsquarefactors; j > 0; j--)
      MAYBE_PUSH(factor[j - 1]);
  } else
    *factors_count += *nsquarefactors + unpaired_count;
  return NULL;
#undef MAYBE_PUSH
#undef UNPAIRED_PUSH
}

#define FFTN     FFT_CONCAT(fftn, FFT_SUFFIX)     /* maybe trailing [fl] */
#define FFTRADIX FFT_CONCAT(fftradix, FFT_SUFFIX) /* maybe trailing [fl] */
#define FFT_MAX_SPECIAL_FACTOR 5

#define REAL_SWAP(a, b) \
  do { REALFIX tmp = a; a = b; b = tmp; } while (0)

/*{{{ defines for re-including long double precision */
#ifdef FFT_LDOUBLE
# undef REAL
# undef FFT_SUFFIX
# define FFT_SUFFIX l
# define REAL		long double
# include "fftn.c"			/* include this file again */
#endif
/*}}}*/

/*{{{ defines for re-including double precision */
#ifdef FFT_DOUBLE
# undef REAL
# undef FFT_SUFFIX
# define FFT_SUFFIX
# define REAL		double
# include "fftn.c"			/* include this file again */
#endif
/*}}}*/

/*{{{ defines for re-including float precision */
#ifdef FFT_FLOAT
# undef REAL
# undef FFT_SUFFIX
# define FFT_SUFFIX f
# define REAL		float
# include "fftn.c"			/* include this file again */
#endif
/*}}}*/
#else	/* _FFTN_C */

/*----------------------------------------------------------------------*/
/*
 * singleton's mixed radix routine
 */
static char *
FFTRADIX(
  REAL Re[],
  REAL Im[],
  size_t total_elements,
  size_t dim_length,
  size_t next_dim_stride,
  int iSign,
  ptrdiff_t factors[],
  int factors_count,
  int nsquarefactors,
  size_t work_count,
  size_t trig_count,
  size_t perms_count)
{
#ifndef FFTRADIX_RETURN
#define FFTRADIX_RETURN(v) \
  do { \
    if (Tmp) free(Tmp); \
    if (Cos) free(Cos); \
    if (Sin) free(Sin); \
    if (perms) free(perms); \
    return v; \
  } while (0)
#endif
  if (dim_length < 2)
    return NULL;

#ifndef FFTRADIX_MALLOC
#define FFTRADIX_MALLOC(t, p, n) \
  t *p = malloc(sizeof(t) * n);
#endif
  FFTRADIX_MALLOC(CPLXFIX, Tmp, work_count); /* temp space for complex data */
  FFTRADIX_MALLOC(REALFIX, Cos, trig_count); /* Cosine values */
  FFTRADIX_MALLOC(REALFIX, Sin, trig_count); /* Sine values */
  FFTRADIX_MALLOC(ptrdiff_t, perms, perms_count);
#undef FFTRADIX_MALLOC
  if (!Tmp || !Cos || !Sin || !perms) FFTRADIX_RETURN("insufficient memory");

#ifndef FFT_RADIX4
  REALFIX s60 = SIN60;		/* sin(60 deg) */
  REALFIX s72 = SIN72;		/* sin(72 deg) */
  REALFIX c72 = COS72;		/* cos(72 deg) */
#endif
  REALFIX pi2 = M_PI;		/* use PI first, 2 PI later */

  /*
   * Function Body
   */
  size_t inc = iSign;
  if (iSign < 0) {
#ifndef FFT_RADIX4
    s60 = -s60;
    s72 = -s72;
#endif
    pi2 = -pi2;
    inc = -inc;		/* absolute value */
  }

  /* adjust for strange increments */
  size_t end_offset = inc * total_elements;
  size_t next_dim_offset = inc * next_dim_stride;
  size_t stage_stride = next_dim_offset;

  int unpaired_factors_count = factors_count - (nsquarefactors << 1);
  size_t max_index = end_offset - inc;
  size_t dim_stride = next_dim_offset / dim_length;
  REALFIX radf = pi2 * (REALFIX) dim_stride;
  pi2 *= 2.0;			/* use 2 PI from here on */

  int i_factor = 0;
  size_t cached_radix = 0;
  /* compute fourier transform */
  for (;; i_factor++) {
    REALFIX sd = radf / (REALFIX) stage_stride;
    REALFIX cd = sin (sd);
    cd *= 2.0 * cd;
    sd = sin (sd + sd);
    size_t kk = 0;

    switch (factors[i_factor]) {
      case 2:
        /* transform for factor of 2 (including rotation factor) */
        stage_stride /= 2;
        for (; kk < dim_stride; kk -= max_index)
          for (; kk < max_index; kk += 2 * stage_stride) {
            size_t k2 = kk + stage_stride;
            REALFIX atmp = Re_Data (k2);
            REALFIX btmp = Im_Data (k2);
            Re_Data (k2) = Re_Data (kk) - atmp;
            Im_Data (k2) = Im_Data (kk) - btmp;
            Re_Data (kk) += atmp;
            Im_Data (kk) += btmp;
          }
        if (kk > stage_stride-1)
          goto Permute_Results;	/* exit infinite loop */
        size_t k1 = stage_stride;
        for (; kk < (dim_stride << 1);
             k1 += inc << 1, kk = (k1 - stage_stride) / 2 + dim_stride) {
          size_t k2;
          REALFIX c1 = 1.0 - cd;
          REALFIX s1 = sd;
          do {
            do {
              for (; kk < end_offset - 1; kk += 2 * stage_stride) {
                k2 = kk + stage_stride;
                REALFIX atmp = Re_Data (kk) - Re_Data (k2);
                REALFIX btmp = Im_Data (kk) - Im_Data (k2);
                Re_Data (kk) += Re_Data (k2);
                Im_Data (kk) += Im_Data (k2);
                Re_Data (k2) = c1 * atmp - s1 * btmp;
                Im_Data (k2) = s1 * atmp + c1 * btmp;
              }
              k2 = kk - end_offset;
              c1 = -c1;
              kk = k1 - k2;
            } while (kk > k2);
            REALFIX tmp = c1 - (cd * c1 + sd * s1);
            s1 = sd * c1 - cd * s1 + s1;
            c1 = 2.0 - (tmp * tmp + s1 * s1);
            s1 *= c1;
            c1 *= tmp;
            kk += dim_stride;
          } while (kk < k2);
        }
        break;

      case 4: {		/* transform for factor of 4 */
        size_t ispan = stage_stride;
        stage_stride /= 4;

        CPLXFIX wd = -cd + I * sd;
        for (; kk < dim_stride; kk -= stage_stride - inc) {
          CPLXFIX w1 = 1.0, w2 = 1.0, w3 = 1.0;
          for (; kk < stage_stride; kk -= end_offset - dim_stride) {
            for (; kk < end_offset; kk += 4 * stage_stride) {
              size_t k1 = kk + stage_stride;
              size_t k2 = k1 + stage_stride;
              size_t k3 = k2 + stage_stride;
              CPLXFIX x0 = Re_Data (kk) + I * Im_Data (kk);
              CPLXFIX x1 = Re_Data (k1) + I * Im_Data (k1);
              CPLXFIX x2 = Re_Data (k2) + I * Im_Data (k2);
              CPLXFIX x3 = Re_Data (k3) + I * Im_Data (k3);
              CPLXFIX kp = x0 + x2;
              CPLXFIX km = x0 - x2;
              CPLXFIX jp = x1 + x3;
              CPLXFIX jm = x1 - x3;
              CPLXFIX dc = kp + jp;
              Re_Data (kk) = creal(dc);
              Im_Data (kk) = cimag(dc);
              jp = kp - jp;
              CPLXFIX i_jm = (iSign < 0 ? -I : I) * jm;
              kp = km + i_jm;
              km -= i_jm;
              CPLXFIX r1 = kp * w1;
              CPLXFIX r2 = jp * w2;
              CPLXFIX r3 = km * w3;
              Re_Data (k1) = creal(r1);
              Im_Data (k1) = cimag(r1);
              Re_Data (k2) = creal(r2);
              Im_Data (k2) = cimag(r2);
              Re_Data (k3) = creal(r3);
              Im_Data (k3) = cimag(r3);
            }
            w1 += w1 * wd;
            w1 *= 2.0 - (creal(w1) * creal(w1) + cimag(w1) * cimag(w1));
            w2 = w1 * w1;
            w3 = w2 * w1;
          }
        }
        if (stage_stride == dim_stride)
          goto Permute_Results;	/* exit infinite loop */
        break;
      }

      default: {
        /* transform for odd factors */
 #ifdef FFT_RADIX4
        FFTRADIX_RETURN("compiled for radix 2/4 only");
        break;
 #else	/* FFT_RADIX4 */
        size_t ispan = stage_stride;
        size_t k = factors[i_factor];
        stage_stride /= factors[i_factor];

        switch (factors[i_factor]) {
          case 3:	/* transform for factor of 3 (optional code) */
            for (; kk < stage_stride; kk -= max_index) {
              for (; kk < max_index - 1; kk += 3 * stage_stride) {
                size_t k1 = kk + stage_stride;
                size_t k2 = k1 + stage_stride;
                CPLXFIX x0 = Re_Data (kk) + I * Im_Data (kk);
                CPLXFIX x1 = Re_Data (k1) + I * Im_Data (k1);
                CPLXFIX x2 = Re_Data (k2) + I * Im_Data (k2);
                CPLXFIX j = x1 + x2;
                CPLXFIX dc = x0 + j;
                Re_Data (kk) = creal(dc);
                Im_Data (kk) = cimag(dc);
                CPLXFIX tmp = x0 - 0.5 * j;
                j = (x1 - x2) * s60;
                CPLXFIX t_k1 = tmp + I * j;
                CPLXFIX t_k2 = tmp - I * j;
                Re_Data (k1) = creal(t_k1);
                Im_Data (k1) = cimag(t_k1);
                Re_Data (k2) = creal(t_k2);
                Im_Data (k2) = cimag(t_k2);
              }
            }
            break;

          case 5: {	/* transform for factor of 5 (optional code) */
            CPLXFIX w72 = c72 + I * s72;
            CPLXFIX w144 = w72 * w72;
            REALFIX c2 = creal(w144), s2 = cimag(w144);
            for (; kk < stage_stride; kk -= max_index) {
              for (; kk < max_index - 1; kk += 5 * stage_stride) {
                size_t k1 = kk + stage_stride;
                size_t k2 = k1 + stage_stride;
                size_t k3 = k2 + stage_stride;
                size_t k4 = k3 + stage_stride;
                CPLXFIX x0 = Re_Data (kk) + I * Im_Data (kk);
                CPLXFIX x1 = Re_Data (k1) + I * Im_Data (k1);
                CPLXFIX x2 = Re_Data (k2) + I * Im_Data (k2);
                CPLXFIX x3 = Re_Data (k3) + I * Im_Data (k3);
                CPLXFIX x4 = Re_Data (k4) + I * Im_Data (k4);
                CPLXFIX kp = x1 + x4;
                CPLXFIX km = x1 - x4;
                CPLXFIX jp = x2 + x3;
                CPLXFIX jm = x2 - x3;
                CPLXFIX t_kk = x0 + kp + jp;
                Re_Data (kk) = creal(t_kk);
                Im_Data (kk) = cimag(t_kk);
                CPLXFIX k = kp * c72 + jp * c2 + x0;
                CPLXFIX j = km * s72 + jm * s2;
                CPLXFIX t_k1 = k + I * j;
                CPLXFIX t_k4 = k - I * j;
                Re_Data (k1) = creal(t_k1);
                Im_Data (k1) = cimag(t_k1);
                Re_Data (k4) = creal(t_k4);
                Im_Data (k4) = cimag(t_k4);
                k = kp * c2 + jp * c72 + x0;
                j = km * s2 - jm * s72;
                CPLXFIX t_k2 = k + I * j;
                CPLXFIX t_k3 = k - I * j;
                Re_Data (k2) = creal(t_k2);
                Im_Data (k2) = cimag(t_k2);
                Re_Data (k3) = creal(t_k3);
                Im_Data (k3) = cimag(t_k3);
              }
            }
            break;
          }

        default:
          k = factors[i_factor];
          if (cached_radix != k) {
            cached_radix = k;
            REALFIX s1 = pi2 / (REALFIX) cached_radix;
            REALFIX c1 = cos (s1);
            s1 = sin (s1);
            if (cached_radix > work_count)
              FFTRADIX_RETURN("exceeded number of factors");
            Cos[cached_radix - 1] = 1.0;
            Sin[cached_radix - 1] = 0.0;
            size_t j = 0;
            for (; j < k - 1; j++) {
              Cos[j] = Cos[k - 1] * c1 + Sin[k - 1] * s1;
              Sin[j] = Cos[k - 1] * s1 - Sin[k - 1] * c1;
              k--;
              Cos[k - 1] = Cos[j];
              Sin[k - 1] = -Sin[j];
            }
          }
          for (; kk < stage_stride; kk -= max_index) {
            for (; kk < max_index; kk += ispan) {
              CPLXFIX K = Re_Data (kk) + I * Im_Data (kk), a = K;
              size_t k1 = kk + stage_stride;
              size_t k2 = kk + ispan - stage_stride;
              size_t j = 0;
              for (; k1 < k2; k1 += stage_stride, k2 -= stage_stride) {
                CPLXFIX x1 = Re_Data (k1) + I * Im_Data (k1);
                CPLXFIX x2 = Re_Data (k2) + I * Im_Data (k2);
                Tmp[j] = x1 + x2;
                K += Tmp[j++];
                Tmp[j++] = x1 - x2;
              }
              Re_Data (kk) = creal(K);
              Im_Data (kk) = cimag(K);
              k1 = kk + stage_stride;
              k2 = kk + ispan - stage_stride;
              size_t half_radix = (cached_radix - 1) / 2;
              for (j = 0; j < half_radix; j++, k1 += stage_stride, k2 -= stage_stride) {
                CPLXFIX cplx_j = 0.0;
                size_t jj = j;
                K = a;
                size_t idx = 0;
                for (; idx < cached_radix - 1; idx += 2) {
                  K += Tmp[idx] * Cos[jj];
                  cplx_j += Tmp[idx + 1] * Sin[jj];
                  jj += j + 1;
                  if (jj >= cached_radix)
                    jj -= cached_radix;
                }
                CPLXFIX t_k1 = K + I * cplx_j;
                Re_Data (k1) = creal(t_k1);
                Im_Data (k1) = cimag(t_k1);
                CPLXFIX t_k2 = K - I * cplx_j;
                Re_Data (k2) = creal(t_k2);
                Im_Data (k2) = cimag(t_k2);
              }
            }
          }
          break;
        }
        /* multiply by rotation factor (except for factors of 2 and 4) */
        if (i_factor == factors_count - 1)
          goto Permute_Results; /* exit infinite loop */
        CPLXFIX wd = -cd + I * sd;
        for (kk = dim_stride; kk < (dim_stride << 1); kk -= stage_stride - dim_stride - inc) {
          CPLXFIX w_step = 1.0 + wd;
          for (; kk < stage_stride; kk -= ispan - dim_stride) {
            CPLXFIX w = w_step;
            kk += stage_stride;
            for (; kk < ispan; kk -= end_offset - stage_stride) {
              for (; kk < end_offset; kk += ispan) {
                CPLXFIX xk = (Re_Data (kk) + I * Im_Data (kk)) * w;
                Re_Data (kk) = creal(xk);
                Im_Data (kk) = cimag(xk);
              }
              w *= w_step;
            }
            w_step += w_step * wd;
            w_step *= 2.0 - (creal(w_step) * creal(w_step) + cimag(w_step) * cimag(w_step));
          }
        }
        break;
 #endif	/* FFT_RADIX4 */
      }
    }
  }

/* permute the results to normal order -- done in two stages */
/* permutation for square factors of n */
Permute_Results:
  if (nsquarefactors || unpaired_factors_count > 1)
    perms[0] = next_dim_offset;
  if (nsquarefactors) {
    size_t k3;
    {
      int k = nsquarefactors << 1;
      if (k >= factors_count)
        k--;
      perms[k+1] = dim_stride;
      int j;
      for (j = 0; j < k; j++, k--) {
        perms[j + 1] = perms[j] / factors[j];
        perms[k] = perms[k + 1] * factors[j];
      }
      k3 = perms[k+1];
    }
    stage_stride = perms[1];
    size_t kk = dim_stride;
    size_t k2 = stage_stride;
    if (dim_length != total_elements) {
      /* permutation for multivariate transform */
      Permute_Multi:
      for (; k2 < next_dim_offset; k2 -= end_offset - stage_stride, kk -= end_offset - dim_stride) {
        for (; kk < end_offset; kk += next_dim_offset - dim_stride, k2 += next_dim_offset - dim_stride) {
          size_t k = kk + dim_stride;
          for (; kk < k; kk += inc, k2 += inc) {
            REAL_SWAP(Re_Data(kk), Re_Data(k2));
            REAL_SWAP(Im_Data(kk), Im_Data(k2));
          }
        }
      }
      for (; kk < next_dim_offset;) {
        size_t j = 0;
        do {
          k2 -= perms[j++];
          k2 += perms[j + 1];
        } while (k2 >= perms[j]);
        for (; k2 < next_dim_offset; kk += dim_stride, k2 += stage_stride) {
          if (kk < k2)
            goto Permute_Multi;
        }
      }
    } else {
      /* permutation for single-variate transform (optional code) */
Permute_Single:
      for (; k2 < next_dim_offset; kk += inc, k2 += stage_stride) {
        REAL_SWAP(Re_Data(kk), Re_Data(k2));
        REAL_SWAP(Im_Data(kk), Im_Data(k2));
      }
      for (; kk < next_dim_offset;) {
        size_t j = 0;
        do {
          k2 -= perms[j++];
          k2 += perms[j + 1];
        } while (k2 >= perms[j]);
        for (; k2 < next_dim_offset; kk += inc, k2 += stage_stride) {
          if (kk < k2)
            goto Permute_Single;
        }
      }
    }
    dim_stride = k3;
  }

  if (unpaired_factors_count < 2)
    FFTRADIX_RETURN(NULL);
  ptrdiff_t ispan = perms[nsquarefactors];

  /* permutation for square-free factors of n */
  int mid_end = factors_count - nsquarefactors, j;
  for (j = mid_end - 1; j > nsquarefactors; j--)
    factors[j - 1] *= factors[j];
  max_index = factors[nsquarefactors] - 1;
  nsquarefactors++;
  if (max_index > perms_count)
    FFTRADIX_RETURN("exceeded number of permutations");

  size_t jj = 0;
  for (j = 0; j < max_index; j++) {
    int k = nsquarefactors + 1;
    size_t k2 = factors[nsquarefactors - 1];
    size_t kk = factors[k - 1];
    for (jj += kk; jj >= k2; jj += kk) {
      jj -= k2;
      k2 = kk;
      kk = (k < mid_end) ? factors[k++] : 1;
    }
    perms[j] = jj;
  }
  /* determine the permutation cycles of length greater than 1 */
  size_t k3;
  for (j = 0;;) {
    ptrdiff_t kk;
    for (kk = perms[j++]; kk < 0; kk = perms[j++])
      ;
    if (kk != j) {
      for (; kk != j;) {
        ptrdiff_t k = kk - 1;
        kk = perms[k];
        perms[k] = -kk;
      }
      k3 = kk;
    } else {
      perms[j - 1] = -j;
      if (j == max_index)
        break;          /* exit infinite loop */
    }
  }

  work_count *= inc;

  /* reorder a and b, following the permutation cycles */
  for (; end_offset >= ispan;) {
    end_offset -= ispan;
    j = k3;
    ptrdiff_t ii = (ptrdiff_t)end_offset - (ptrdiff_t)inc;
    for (; j != 0;) {
      while (perms[--j] < 0)
        ;
      jj = dim_stride;
      for (; jj != 0;) {
        stage_stride = jj < work_count ? jj : work_count;

        jj -= stage_stride;
        ptrdiff_t k = perms[j];
        ptrdiff_t kk = (ptrdiff_t)dim_stride * k + ii + (ptrdiff_t)jj;
        ptrdiff_t k1 = kk + (ptrdiff_t)stage_stride;
        ptrdiff_t k2 = 0;
        for (; k1 != kk; k2++, k1 -= (ptrdiff_t)inc)
          Tmp[k2] = Re_Data (k1) + I * (Im_Data (k1));

        for (; k != j + 1;) {
          k1 = kk + (ptrdiff_t)stage_stride;
          k2 = k1 - (ptrdiff_t)dim_stride * (k + perms[k - 1]);
          k = -perms[k - 1];
          for (; k1 != kk; k1 -= (ptrdiff_t)inc, k2 -= (ptrdiff_t)inc) {
            Re_Data (k1) = Re_Data (k2);
            Im_Data (k1) = Im_Data (k2);
          }
          kk = k2;
        }

        k1 = kk + (ptrdiff_t)stage_stride;
        k2 = 0;
        for (; k1 != kk; k2++, k1 -= (ptrdiff_t)inc) {
          Re_Data (k1) = creal(Tmp[k2]);
          Im_Data (k1) = cimag(Tmp[k2]);
        }
      }
    }
  }
  FFTRADIX_RETURN(NULL);			/* exit point here */
#undef FFTRADIX_RETURN
}

char *
FFTN FFTN_ARGS(REAL)
{
#define FFTN_MALLOC(t, p, n) \
  t *p = malloc(sizeof(t) * n);
#define FFTN_RETURN(ret) \
  do { \
    free(factors_cumucounts); \
    free(factors_counts); \
    free(squarefactors_counts); \
    free(factors); \
    return ret; \
  } while (0)
  size_t total_elements, work_count, perms_count;
  char *ret = calc_workspace(ndim, dims, &total_elements, &work_count, &perms_count);
  if (ret)
    return ret;
  FFTN_MALLOC(size_t, factors_cumucounts, ndim);
  FFTN_MALLOC(int, factors_counts, ndim);
  FFTN_MALLOC(int, squarefactors_counts, ndim);
  FFTN_MALLOC(ptrdiff_t, factors, FFT_NFACTOR);
  if (!factors_cumucounts || !factors_counts || !squarefactors_counts || !factors)
    FFTN_RETURN("allocation error");
  size_t next_dim_stride = 1;
  size_t i, max_work_count = 0, max_trig_count = 0, max_perms_count = 0;
  for (i = 0; i < ndim; i++) {
    ptrdiff_t this_offset = i ? factors_cumucounts[i-1] : 0;
    ptrdiff_t max_factor, unpaired_factors_product;
    ret = factorise(dims[i], &factors_counts[i], &squarefactors_counts[i], factors + this_offset, FFT_NFACTOR, &max_factor, &unpaired_factors_product);
    if (ret)
      FFTN_RETURN(ret);
    size_t work_count = max_factor;
    if (work_count > max_work_count) max_work_count = work_count;
    size_t trig_count = (max_factor > FFT_MAX_SPECIAL_FACTOR) ? max_factor : 0;
    if (trig_count > max_trig_count) max_trig_count = trig_count;
    size_t stage1_count = squarefactors_counts[i] ? (factors_counts[i] + 1) : 0;
    size_t stage2_count = (factors_counts[i] > 2 * squarefactors_counts[i] + 1) ? (unpaired_factors_product + 1) : 0;
    size_t perms_count  = (stage1_count > stage2_count) ? stage1_count : stage2_count;
    if (perms_count > max_perms_count) max_perms_count = perms_count;
    factors_cumucounts[i] = factors_counts[i] + (i ? factors_cumucounts[i-1] : 0);
    factors = realloc(factors, sizeof(ptrdiff_t) * (factors_cumucounts[i] + FFT_NFACTOR));
    if (!factors)
      FFTN_RETURN("re-allocation error");
  }
  for (i = 0; i < ndim; i++) {
    ptrdiff_t this_offset = i ? factors_cumucounts[i-1] : 0;
    next_dim_stride *= dims[i];
    ret = FFTRADIX(Re, Im, total_elements, dims[i],
      next_dim_stride, iSign,
      factors + this_offset, factors_counts[i], squarefactors_counts[i],
      max_work_count, max_trig_count, max_perms_count);
    if (ret)
      FFTN_RETURN(ret);
  }
  /* Divide through by the normalizing constant: */
  if (scaling && scaling != 1.0) {
    size_t i;
    if (iSign < 0) iSign = -iSign;
    if (scaling < 0.0)
      scaling = (scaling < -1.0) ? sqrt (total_elements) : total_elements;
    scaling = 1.0 / scaling;	/* multiply is often faster */
    for (i = 0; i < total_elements; i += iSign) {
      Re_Data (i) *= scaling;
      Im_Data (i) *= scaling;
    }
  }
  FFTN_RETURN(NULL);
#undef FFTN_RETURN
#undef FFTN_MALLOC
}
#endif	/* _FFTN_C */
