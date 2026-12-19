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
 * int fftradix (REAL Re[], REAL Im[], size_t total_elements, size_t dim_length,
 *		 size_t next_dim_stride, int iSign, size_t maxFactors,
 *		 size_t maxPerm);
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
 * to give correct indexing increment, and data [0] and data [1] used
 * to pass the initial addresses for the sequences of real and
 * imaginary values,
 *
 * example:
 *	REAL data [2*total_elements];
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

#define NFACTOR	32
#define REALFIX       	long double
#define CPLXFIX       	long double complex

/*
 * use macros to access the Real/Imaginary parts so that it's possible
 * to substitute different macros if a complex struct is used
 */
#define Re_Data(i)	Re[i]
#define Im_Data(i)	Im[i]

static char *calc_dim(size_t *ndim, const size_t dims [], size_t *total_elements)
{
  /*
   * tally the number of elements in the data array
   * and determine the number of dimensions
   */
  *total_elements = 1;
  if (*ndim) {
    if (dims != NULL) {
      int i;
      /* number of dimensions was specified */
      for (i = 0; i < *ndim; i++) {
        if (dims [i] <= 0) goto Dimension_Error;
        *total_elements *= dims [i];
      }
    } else
      *total_elements *= *ndim;
  } else {
    int i;
    /* determine # of dimensions from zero-terminated list */
    if (dims == NULL) goto Dimension_Error;
    for (*ndim = i = 0; dims [i]; i++) {
      if (dims [i] <= 0)
        goto Dimension_Error;
      *total_elements *= dims [i];
      *ndim += 1;
    }
  }
  return NULL;
  Dimension_Error:
  return "dimension error";
}

static char *calc_factor_perms(
  size_t ndim, const size_t dims [], size_t total_elements,
  int *maxFactors, int *maxPerm
)
{
  /* determine maximum number of factors and permutations */
#if 1
  /*
   * follow John Beale's example, just use the largest dimension and don't
   * worry about excess allocation.  May be someone else will do it?
   */
  if (dims != NULL) {
    int i;
    for (*maxFactors = *maxPerm = 1, i = 0; i < ndim; i++) {
      if (dims [i] > *maxFactors) *maxFactors = dims [i];
      if (dims [i] > *maxPerm) *maxPerm = dims [i];
    }
  } else {
    *maxFactors = *maxPerm = total_elements;
  }
#else
  /* use the constants used in the original Fortran code */
  *maxFactors = 23;
  *maxPerm = 209;
#endif
  return NULL;
}

/* return the number of factors */
int
factorise (int dim_length, int * nsquarefactors, int *factor, int bufsiz)
{
  int nFactor = 0;
  *nsquarefactors = 0;
  /* determine the factors of n */
  while ((dim_length % 16) == 0) {	/* factors of 4 */
    if (factor && nFactor >= bufsiz) return nFactor+1;
    if (!factor) nFactor++; else factor [nFactor++] = 4;
    dim_length /= 16;
  }
  int j = 3, jj = 9;		/* factors of 3, 5, 7, ... */
  do {
    while ((dim_length % jj) == 0) {
      if (factor && nFactor >= bufsiz) return nFactor+1;
      if (!factor) nFactor++; else factor [nFactor++] = j;
      dim_length /= jj;
    }
    j += 2;
    jj = j * j;
  } while (jj <= dim_length);
  if (dim_length <= 4) {
    *nsquarefactors = nFactor;
    if (factor && nFactor >= bufsiz) return nFactor+1;
    if (factor) factor [nFactor] = dim_length;
    if (dim_length != 1)
      nFactor++;
  } else {
    if (!(dim_length & 0x3)) { /* exactly divisible by 4 */
      if (factor && nFactor >= bufsiz) return nFactor+1;
      if (!factor) nFactor++; else factor [nFactor++] = 2;
      dim_length /= 4;
    }
    *nsquarefactors = nFactor;
    j = 2;
    do {
      if ((dim_length % j) == 0) {
        if (factor && nFactor >= bufsiz) return nFactor+1;
        if (!factor) nFactor++; else factor [nFactor++] = j;
        dim_length /= j;
      }
      j = (j + 1) | 1; /* ensure odd */
    } while (j <= dim_length);
  }
  if (*nsquarefactors) {
    j = *nsquarefactors;
    do {
      if (factor && nFactor >= bufsiz) return nFactor+1;
      if (!factor) nFactor++, j--; else factor [nFactor++] = factor [--j];
    } while (j);
  }
  return nFactor;
}

# define FFTN		FFT_CONCAT(fftn, FFT_SUFFIX) /* maybe trailing [fl] */
# define FFTRADIX	FFT_CONCAT(fftradix, FFT_SUFFIX) /* maybe trailing [fl] */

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
FFTRADIX (REAL Re [],
	  REAL Im [],
	  size_t total_elements,
	  size_t dim_length,
	  size_t next_dim_stride,
	  int iSign,
	  int maxFactors,
	  int maxPerm)
{
#ifndef FFTRADIX_RETURN
#define FFTRADIX_RETURN(v) \
  do { \
    if (Tmp) free(Tmp); \
    if (Cos) free(Cos); \
    if (Sin) free(Sin); \
    if (Perm) free(Perm); \
    return v; \
  } while (0)
#endif
  if (dim_length < 2)
    return NULL;

  int nFactor, factor[NFACTOR];

#ifndef FFTRADIX_MALLOC
#define FFTRADIX_MALLOC(t, p, n) \
  t *p = malloc(sizeof(t) * n);
#endif
  FFTRADIX_MALLOC(CPLXFIX, Tmp, maxFactors); /* temp space for complex data */
  FFTRADIX_MALLOC(REALFIX, Cos, maxFactors); /* Cosine values */
  FFTRADIX_MALLOC(REALFIX, Sin, maxFactors); /* Sine values */
  FFTRADIX_MALLOC(int, Perm, maxPerm);
#undef FFTRADIX_MALLOC
  if (!Tmp || !Cos || !Sin || !Perm) FFTRADIX_RETURN("insufficient memory");

#ifndef FFT_RADIX4
  REALFIX s60 = SIN60;		/* sin(60 deg) */
  REALFIX s72 = SIN72;		/* sin(72 deg) */
  REALFIX c72 = COS72;		/* cos(72 deg) */
#endif
  REALFIX pi2 = M_PI;		/* use PI first, 2 PI later */

  /* Parameter adjustments, was fortran so fix zero-offset */
  Re--;
  Im--;

  /*
   * Function Body
   */
  int inc = iSign;
  if (iSign < 0) {
#ifndef FFT_RADIX4
    s60 = -s60;
    s72 = -s72;
#endif
    pi2 = -pi2;
    inc = -inc;		/* absolute value */
  }

  /* adjust for strange increments */
  int end_offset = inc * total_elements;
  int next_dim_offset = inc * next_dim_stride;
  int stage_stride = next_dim_offset;

  int max_index = end_offset - inc;
  int dim_stride = next_dim_offset / dim_length;
  REALFIX radf = pi2 * (REALFIX) dim_stride;
  pi2 *= 2.0;			/* use 2 PI from here on */

  /* determine the factors of n */
  int nsquarefactors;
  nFactor = factorise (dim_length, &nsquarefactors, factor, NFACTOR);
  /* test that nFactors is in range */
  if (nFactor > NFACTOR) {
    FFTRADIX_RETURN("exceeded number of factors");
  }

  int i_factor = 0;
  int cached_radix = 0;
  /* compute fourier transform */
  for (;; i_factor++) {
    REALFIX sd = radf / (REALFIX) stage_stride;
    REALFIX cd = sin (sd);
    cd = 2.0 * cd * cd;
    sd = sin (sd + sd);
    int kk = 1;

    switch (factor [i_factor]) {
      case 2:
        /* transform for factor of 2 (including rotation factor) */
        stage_stride /= 2;
        int k1 = stage_stride + 2;
        do {
          do {
            int k2 = kk + stage_stride;
            REALFIX atmp = Re_Data (k2);
            REALFIX btmp = Im_Data (k2);
            Re_Data (k2) = Re_Data (kk) - atmp;
            Im_Data (k2) = Im_Data (kk) - btmp;
            Re_Data (kk) += atmp;
            Im_Data (kk) += btmp;
            kk = k2 + stage_stride;
          } while (kk <= max_index);
          kk -= max_index;
        } while (kk <= dim_stride);
        if (kk > stage_stride)
          goto Permute_Results;	/* exit infinite loop */
        do {
          int k2;
          REALFIX c1 = 1.0 - cd;
          REALFIX s1 = sd;
          do {
            do {
              do {
                k2 = kk + stage_stride;
                REALFIX atmp = Re_Data (kk) - Re_Data (k2);
                REALFIX btmp = Im_Data (kk) - Im_Data (k2);
                Re_Data (kk) += Re_Data (k2);
                Im_Data (kk) += Im_Data (k2);
                Re_Data (k2) = c1 * atmp - s1 * btmp;
                Im_Data (k2) = s1 * atmp + c1 * btmp;
                kk = k2 + stage_stride;
              } while (kk < end_offset);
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
          k1 += (inc + inc);
          kk = (k1 - stage_stride) / 2 + dim_stride;
        } while (kk <= dim_stride << 1);
        break;

      case 4: {		/* transform for factor of 4 */
        int ispan = stage_stride;
        stage_stride /= 4;

        do {
          REALFIX c1 = 1.0;
          REALFIX s1 = 0.0;
          REALFIX c2 = 0.0, c3 = 0.0, s2 = 0.0, s3 = 0.0;
          do {
            do {
              int k1 = kk + stage_stride;
              int k2 = k1 + stage_stride;
              int k3 = k2 + stage_stride;
              CPLXFIX kp = Re_Data (kk) + Re_Data (k2) + I*(Im_Data (kk) + Im_Data (k2));
              CPLXFIX km = Re_Data (kk) - Re_Data (k2) + I*(Im_Data (kk) - Im_Data (k2));
              CPLXFIX jp = Re_Data (k1) + Re_Data (k3) + I*(Im_Data (k1) + Im_Data (k3));
              CPLXFIX jm = Re_Data (k1) - Re_Data (k3) + I*(Im_Data (k1) - Im_Data (k3));
              Re_Data (kk) = creal(kp + jp);
              Im_Data (kk) = cimag(kp + jp);
              jp = kp - jp;
              if (iSign < 0) {
                kp = km - I*jm;
                km += I*jm;
              } else {
                kp = km + I*jm;
                km -= I*jm;
              }
              /* avoid useless multiplies */
              if (s1 == 0.0) {
                Re_Data (k1) = creal(kp);
                Re_Data (k2) = creal(jp);
                Re_Data (k3) = creal(km);
                Im_Data (k1) = cimag(kp);
                Im_Data (k2) = cimag(jp);
                Im_Data (k3) = cimag(km);
              } else {
                Re_Data (k1) = creal(kp) * c1 - cimag(kp) * s1;
                Re_Data (k2) = creal(jp) * c2 - cimag(jp) * s2;
                Re_Data (k3) = creal(km) * c3 - cimag(km) * s3;
                Im_Data (k1) = creal(kp) * s1 + cimag(kp) * c1;
                Im_Data (k2) = creal(jp) * s2 + cimag(jp) * c2;
                Im_Data (k3) = creal(km) * s3 + cimag(km) * c3;
              }
              kk = k3 + stage_stride;
            } while (kk <= end_offset);

            c2 = c1 - (cd * c1 + sd * s1);
            s1 = sd * c1 - cd * s1 + s1;
            c1 = 2.0 - (c2 * c2 + s1 * s1);
            s1 *= c1;
            c1 *= c2;
            /* values of c2, c3, s2, s3 that will get used next time */
            c2 = c1 * c1 - s1 * s1;
            s2 = 2.0 * c1 * s1;
            c3 = c2 * c1 - s2 * s1;
            s3 = c2 * s1 + s2 * c1;
            kk -= end_offset - dim_stride;
          } while (kk <= stage_stride);
          kk -= stage_stride - inc;
        } while (kk <= dim_stride);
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
        int ispan = stage_stride;
        int k = factor [i_factor];
        stage_stride /= factor [i_factor];

        switch (factor [i_factor]) {
          case 3:	/* transform for factor of 3 (optional code) */
            do {
              do {
                int k1 = kk + stage_stride;
                int k2 = k1 + stage_stride;
                CPLXFIX tmp = Re_Data (kk) + I*(Im_Data (kk));
                CPLXFIX j = Re_Data (k1) + Re_Data (k2) + I*(Im_Data (k1) + Im_Data (k2));
                Re_Data (kk) = creal(tmp) + creal(j);
                Im_Data (kk) = cimag(tmp) + cimag(j);
                tmp -= 0.5 * j;
                j = (Re_Data (k1) - Re_Data (k2)) * s60 + I*((Im_Data (k1) - Im_Data (k2)) * s60);
                CPLXFIX t_k1 = tmp + I*j;
                CPLXFIX t_k2 = tmp - I*j;
                Re_Data (k1) = creal(t_k1);
                Re_Data (k2) = creal(t_k2);
                Im_Data (k1) = cimag(t_k1);
                Im_Data (k2) = cimag(t_k2);
                kk = k2 + stage_stride;
              } while (kk < max_index);
              kk -= max_index;
            } while (kk <= stage_stride);
            break;

          case 5: {	/* transform for factor of 5 (optional code) */
            REALFIX c2 = c72 * c72 - s72 * s72;
            REALFIX s2 = 2.0 * c72 * s72;
            do {
               do {
                  int k1 = kk + stage_stride;
                  int k2 = k1 + stage_stride;
                  int k3 = k2 + stage_stride;
                  int k4 = k3 + stage_stride;
                  CPLXFIX kp = Re_Data (k1) + Re_Data (k4) + I*(Im_Data (k1) + Im_Data (k4));
                  CPLXFIX km = Re_Data (k1) - Re_Data (k4) + I*(Im_Data (k1) - Im_Data (k4));
                  CPLXFIX jp = Re_Data (k2) + Re_Data (k3) + I*(Im_Data (k2) + Im_Data (k3));
                  CPLXFIX jm = Re_Data (k2) - Re_Data (k3) + I*(Im_Data (k2) - Im_Data (k3));
                  CPLXFIX a = Re_Data (kk) + I*(Im_Data (kk));
                  CPLXFIX t_kk = a + kp + jp;
                  Re_Data (kk) = creal(t_kk);
                  Im_Data (kk) = cimag(t_kk);
                  CPLXFIX k = kp*c72 + jp*c2 + a;
                  CPLXFIX j = km*s72 + jm*s2;
                  CPLXFIX t_k1 = k + I*j;
                  Re_Data (k1) = creal(t_k1);
                  Im_Data (k1) = cimag(t_k1);
                  CPLXFIX t_k4 = k - I*j;
                  Re_Data (k4) = creal(t_k4);
                  Im_Data (k4) = cimag(t_k4);
                  k = kp*c2 + jp*c72 + a;
                  j = km*s2 - jm*s72;
                  CPLXFIX t_k2 = k + I*j;
                  Re_Data (k2) = creal(t_k2);
                  Im_Data (k2) = cimag(t_k2);
                  CPLXFIX t_k3 = k - I*j;
                  Re_Data (k3) = creal(t_k3);
                  Im_Data (k3) = cimag(t_k3);
                  kk = k4 + stage_stride;
               } while (kk < max_index);
               kk -= max_index;
            } while (kk <= stage_stride);
            break;
          }

        default:
          k = factor [i_factor];
          if (cached_radix != k) {
            cached_radix = k;
            REALFIX s1 = pi2 / (REALFIX) cached_radix;
            REALFIX c1 = cos (s1);
            s1 = sin (s1);
            if (cached_radix > maxFactors)
              FFTRADIX_RETURN("exceeded number of factors");
            Cos [cached_radix - 1] = 1.0;
            Sin [cached_radix - 1] = 0.0;
            int j = 0;
            do {
              Cos [j] = Cos [k - 1] * c1 + Sin [k - 1] * s1;
              Sin [j] = Cos [k - 1] * s1 - Sin [k - 1] * c1;
              k--;
              Cos [k - 1] = Cos [j];
              Sin [k - 1] = -Sin [j];
              j++;
            } while (j < k-1);
          }
          do {
            do {
              CPLXFIX K = Re_Data (kk) + I*(Im_Data (kk)), a = K;
              int k1 = kk;
              int k2 = kk + ispan;
              int j = 0;
              k1 += stage_stride;
              do {
                k2 -= stage_stride;
                Tmp [j] = Re_Data (k1) + Re_Data (k2) + I*(Im_Data (k1) + Im_Data (k2));
                K += Tmp [j];
                j++;
                Tmp [j] = Re_Data (k1) + I*(Im_Data (k1)) - (Re_Data (k2) + I*(Im_Data (k2)));
                j++;
                k1 += stage_stride;
              } while (k1 < k2);
              Re_Data (kk) = creal(K);
              Im_Data (kk) = cimag(K);
              k1 = kk;
              k2 = kk + ispan;
              j = 0;
              do {
                CPLXFIX cplx_j = 0.0;
                k1 += stage_stride;
                k2 -= stage_stride;
                int jj = j;
                K = a;
                int k = 0;
                do {
                  K += Tmp [k] * Cos [jj];
                  k++;
                  cplx_j += Tmp [k] * Sin [jj];
                  k++;
                  jj += j+1;
                  if (jj > cached_radix-1)
                    jj -= cached_radix;
                } while (k < cached_radix-1);
                k = cached_radix - (j+1);
                CPLXFIX t_k1 = K + I*cplx_j;
                Re_Data (k1) = creal(t_k1);
                Im_Data (k1) = cimag(t_k1);
                CPLXFIX t_k2 = K - I*cplx_j;
                Re_Data (k2) = creal(t_k2);
                Im_Data (k2) = cimag(t_k2);
                j++;
              } while (j < k-1);
              kk += ispan;
            } while (kk <= max_index);
            kk -= max_index;
          } while (kk <= stage_stride);
          break;
        }
        /* multiply by rotation factor (except for factors of 2 and 4) */
        if (i_factor == nFactor-1)
          goto Permute_Results;	/* exit infinite loop */
        kk = dim_stride + 1;
        do {
          REALFIX c2 = 1.0 - cd;
          REALFIX s1 = sd;
          do {
            REALFIX c1 = c2;
            REALFIX s2 = s1;
            kk += stage_stride;
            do {
              do {
                REALFIX ak = Re_Data (kk);
                Re_Data (kk) = c2 * ak - s2 * Im_Data (kk);
                Im_Data (kk) = s2 * ak + c2 * Im_Data (kk);
                kk += ispan;
              } while (kk <= end_offset);
              REALFIX tmp = s1 * s2;
              s2 = s1 * c2 + c1 * s2;
              c2 = c1 * c2 - tmp;
              kk -= end_offset - stage_stride;
            } while (kk <= ispan);
            c2 = c1 - (cd * c1 + sd * s1);
            s1 += sd * c1 - cd * s1;
            c1 = 2.0 - (c2 * c2 + s1 * s1);
            s1 *= c1;
            c2 *= c1;
            kk -= ispan - dim_stride;
          } while (kk <= stage_stride);
          kk -= stage_stride - dim_stride - inc;
        } while (kk <= dim_stride << 1);
        break;
 #endif	/* FFT_RADIX4 */
      }
    }
  }

/* permute the results to normal order -- done in two stages */
/* permutation for square factors of n */
Permute_Results:
  Perm [0] = next_dim_offset;
  if (nsquarefactors) {
    int k3;
    {
      int k = nsquarefactors << 1;
      if (k >= nFactor)
        k--;
      Perm [k+1] = dim_stride;
      int j = 0;
      do {
        Perm [j+1] = Perm [j] / factor [j];
        Perm [k] = Perm [k+1] * factor [j];
        j++;
        k--;
      } while (j < k);
      k3 = Perm [k+1];
    }
    stage_stride = Perm [1];
    int kk = dim_stride + 1;
    int k2 = stage_stride + 1;
    if (dim_length != total_elements) {
      /* permutation for multivariate transform */
      Permute_Multi:
      do {
        do {
          int k = kk + dim_stride;
          do {
            REAL_SWAP(Re_Data(kk), Re_Data(k2));
            REAL_SWAP(Im_Data(kk), Im_Data(k2));
            kk += inc;
            k2 += inc;
          } while (kk < k);
          kk += (next_dim_offset - dim_stride);
          k2 += (next_dim_offset - dim_stride);
        } while (kk < end_offset);
        k2 -= end_offset - stage_stride;
        kk -= end_offset - dim_stride;
      } while (k2 < next_dim_offset);
      do {
        int j = 0;
        do {
          k2 -= Perm [j++];
          k2 += Perm [j+1];
        } while (k2 > Perm [j]);
        j = 0;
        do {
          if (kk < k2)
            goto Permute_Multi;
          kk += dim_stride;
          k2 += stage_stride;
        } while (k2 < next_dim_offset);
      } while (kk < next_dim_offset);
    } else {
      /* permutation for single-variate transform (optional code) */
Permute_Single:
      do {
        REAL_SWAP(Re_Data(kk), Re_Data(k2));
        REAL_SWAP(Im_Data(kk), Im_Data(k2));
        kk += inc;
        k2 += stage_stride;
      } while (k2 < next_dim_offset);
      do {
        int j = 0;
        do {
          k2 -= Perm [j];
          j++;
          k2 = k2 + Perm [j+1];
        } while (k2 > Perm [j]);
        do {
          if (kk < k2)
            goto Permute_Single;
          kk += inc;
          k2 += stage_stride;
        } while (k2 < next_dim_offset);
      } while (kk < next_dim_offset);
    }
    dim_stride = k3;
  }

  Re++; /* undo Fortran-based 1-indexing */
  Im++;

  if ((nsquarefactors << 1) + 1 >= nFactor)
    FFTRADIX_RETURN(NULL);
  int ispan = Perm [nsquarefactors];

  /* permutation for square-free factors of n */
  int j = nFactor - nsquarefactors;
  factor [j] = 1;
  do {
    factor [j - 1] *= factor [j];
    j--;
  } while (j != nsquarefactors);
  max_index = factor [nsquarefactors] - 1;
  nsquarefactors++;
  if (max_index > maxPerm)
    FFTRADIX_RETURN("exceeded number of permutations");

  int jj = 0;
  for (j = 0; j < max_index; j++) {
    int k = nsquarefactors + 1;
    int k2 = factor [nsquarefactors - 1];
    int kk = factor [k - 1];
    jj += kk;
    while (jj >= k2) {
      jj -= k2;
      k2 = kk;
      kk = factor [k++];
      jj += kk;
    }
    Perm [j] = jj;
  }
  /* determine the permutation cycles of length greater than 1 */
  int k3;
  for (j = 0;;) {
    int kk;
    do {
      kk = Perm [j++];
    } while (kk < 0);
    if (kk != j) {
      do {
        int k = kk-1;
        kk = Perm [k];
        Perm [k] = -kk;
      } while (kk != j);
      k3 = kk;
    } else {
      Perm [j - 1] = -j;
      if (j == max_index)
        break;		/* exit infinite loop */
    }
  }

  maxFactors *= inc;

  /* reorder a and b, following the permutation cycles */
  while (end_offset >= ispan) {
    end_offset -= ispan;
    j = k3;
    int ii = end_offset - inc;
    do {
      while (Perm [--j] < 0);
      jj = dim_stride;
      do {
        stage_stride = jj < maxFactors ? jj : maxFactors;

        jj -= stage_stride;
        int k = Perm [j];
        int kk = dim_stride * k + ii + jj;
        int k1 = kk + stage_stride;
        int k2 = 0;
        do {
          Tmp [k2] = Re_Data (k1) + I*(Im_Data (k1));
          k2++;
          k1 -= inc;
        } while (k1 != kk);

        do {
          k1 = kk + stage_stride;
          k2 = k1 - dim_stride * (k + Perm [k - 1]);
          k = -Perm [k - 1];
          do {
            Re_Data (k1) = Re_Data (k2);
            Im_Data (k1) = Im_Data (k2);
            k1 -= inc;
            k2 -= inc;
          } while (k1 != kk);
          kk = k2;
        } while (k != j+1);

        k1 = kk + stage_stride;
        k2 = 0;
        do {
          Re_Data (k1) = creal(Tmp [k2]);
          Im_Data (k1) = cimag(Tmp [k2]);
          k2++;
          k1 -= inc;
        } while (k1 != kk);
      } while (jj);
    } while (j != 0);
  }
  FFTRADIX_RETURN(NULL);			/* exit point here */
#undef FFTRADIX_RETURN
}

char *
FFTN (size_t ndim,
      const size_t dims [],
      REAL Re [],
      REAL Im [],
      int iSign,
      REAL scaling)
{
  size_t total_elements;
  char *ret = calc_dim(&ndim, dims, &total_elements);
  if (ret)
    return ret;

  int maxFactors, maxPerm;
  ret = calc_factor_perms(ndim, dims, total_elements, &maxFactors, &maxPerm);
  if (ret)
    return ret;
  /* loop over the dimensions: */
  if (dims != NULL) {
    size_t next_dim_stride = 1;
    int i;
    for (i = 0; i < ndim; i++) {
      next_dim_stride *= dims [i];
      char *ret = FFTRADIX (Re, Im, total_elements, dims [i], next_dim_stride, iSign,
                      maxFactors, maxPerm);
      /* exit, clean-up already done */
      if (ret)
        return ret;
    }
  } else {
    char *ret = FFTRADIX (Re, Im, total_elements, total_elements, total_elements, iSign,
                    maxFactors, maxPerm);
    /* exit, clean-up already done */
    if (ret)
      return ret;
  }

  /* Divide through by the normalizing constant: */
  if (scaling && scaling != 1.0) {
    int i;
    if (iSign < 0) iSign = -iSign;
    if (scaling < 0.0)
      scaling = (scaling < -1.0) ? sqrt (total_elements) : total_elements;
    scaling = 1.0 / scaling;	/* multiply is often faster */
    for (i = 0; i < total_elements; i += iSign) {
      Re_Data (i) *= scaling;
      Im_Data (i) *= scaling;
    }
  }
  return NULL;
}
#endif	/* _FFTN_C */
/*----------------------- end-of-file (C source) -----------------------*/
