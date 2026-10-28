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
 * int fftradix (REAL Re[], REAL Im[], size_t nTotal, size_t nPass,
 *		 size_t nSpan, int iSign, size_t maxFactors,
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
 * NTOTAL = the total number of complex data values
 * NPASS  = the dimension of the current variable
 * NSPAN/NPASS = the spacing of consecutive data values while indexing
 *	the current variable
 * ISIGN - see above documentation
 *
 * example:
 * tri-variate transform with Re[n1][n2][n3], Im[n1][n2][n3]
 *
 *	fftradix (Re, Im, n1*n2*n3, n1,       n1, 1, maxf, maxp);
 *	fftradix (Re, Im, n1*n2*n3, n2,    n1*n2, 1, maxf, maxp);
 *	fftradix (Re, Im, n1*n2*n3, n3, n1*n2*n3, 1, maxf, maxp);
 *
 * single-variate transform,
 *    NTOTAL = N = NSPAN = (number of complex data values),
 *
 *	fftradix (Re, Im, n, n, n, 1, maxf, maxp);
 *
 * The data can also be stored in a single array with alternating
 * real and imaginary parts, the magnitude of ISIGN is changed to 2
 * to give correct indexing increment, and data [0] and data [1] used
 * to pass the initial addresses for the sequences of real and
 * imaginary values,
 *
 * example:
 *	REAL data [2*NTOTAL];
 *	fftradix (&data[0], &data[1], NTOTAL, nPass, nSpan, 2, maxf, maxp);
 *
 * for temporary allocation:
 *
 * MAXFACTORS	>= the maximum prime factor of NPASS
 * MAXPERM	>= the number of prime factors of NPASS.  In addition,
 *	if the square-free portion K of NPASS has two or more prime
 *	factors, then MAXPERM >= (K-1)
 *
 * storage in FACTOR for a maximum of 15 prime factors of NPASS. if
 * NPASS has more than one square-free factor, the product of the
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
#include <math.h>
#include "fftn.h"

/*{{{ defines/constants */
#ifndef M_PI
# define M_PI	3.14159265358979323846264338327950288
#endif

#define FFT_STR(x) FFT_STR_HELPER(x)
#define FFT_STR_HELPER(x) #x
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

/*
 * use macros to access the Real/Imaginary parts so that it's possible
 * to substitute different macros if a complex struct is used
 */
#define Re_Data(i)	Re[i]
#define Im_Data(i)	Im[i]

static char *calc_dim(size_t *ndim, const size_t dims [], size_t *nTotal)
{
  /*
   * tally the number of elements in the data array
   * and determine the number of dimensions
   */
  *nTotal = 1;
  if (*ndim) {
    if (dims != NULL) {
      int i;
      /* number of dimensions was specified */
      for (i = 0; i < *ndim; i++) {
        if (dims [i] <= 0) goto Dimension_Error;
        *nTotal *= dims [i];
      }
    } else
      *nTotal *= *ndim;
  } else {
    int i;
    /* determine # of dimensions from zero-terminated list */
    if (dims == NULL) goto Dimension_Error;
    for (*ndim = i = 0; dims [i]; i++) {
      if (dims [i] <= 0)
        goto Dimension_Error;
      *nTotal *= dims [i];
      *ndim += 1;
    }
  }
  return NULL;

  Dimension_Error:
  return "dimension error";
}

static char *calc_factor_perms(
  size_t ndim, const size_t dims [], size_t nTotal,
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
    *maxFactors = *maxPerm = nTotal;
  }
#else
  /* use the constants used in the original Fortran code */
  *maxFactors = 23;
  *maxPerm = 209;
#endif
  return NULL;
}

/* return the number of factors */
static int
factorize (int nPass, int * kt, int *factor, int bufsiz)
{
  int nFactor = 0;
  *kt = 0;
  /* determine the factors of n */
  while ((nPass % 16) == 0) {	/* factors of 4 */
    if (nFactor >= bufsiz) return nFactor+1;
    factor [nFactor++] = 4;
    nPass /= 16;
  }
  int j = 3, jj = 9;		/* factors of 3, 5, 7, ... */
  do {
    while ((nPass % jj) == 0) {
      if (nFactor >= bufsiz) return nFactor+1;
      factor [nFactor++] = j;
      nPass /= jj;
    }
    j += 2;
    jj = j * j;
  } while (jj <= nPass);
  if (nPass <= 4) {
    *kt = nFactor;
    if (nFactor >= bufsiz) return nFactor+1;
    factor [nFactor] = nPass;
    if (nPass != 1)
      nFactor++;
  } else {
    if (nPass - (nPass / 4 << 2) == 0) {
      if (nFactor >= bufsiz) return nFactor+1;
      factor [nFactor++] = 2;
      nPass /= 4;
    }
    *kt = nFactor;
    j = 2;
    do {
      if ((nPass % j) == 0) {
        if (nFactor >= bufsiz) return nFactor+1;
        factor [nFactor++] = j;
        nPass /= j;
      }
      j = ((j + 1) / 2 << 1) + 1;
    } while (j <= nPass);
  }
  if (*kt) {
    j = *kt;
    do {
      if (nFactor >= bufsiz) return nFactor+1;
      factor [nFactor++] = factor [--j];
    } while (j);
  }
  return nFactor;
}

# define FFTN		FFT_CONCAT(fftn, FFT_SUFFIX) /* maybe trailing [fl] */
# define FFTRADIX	FFT_CONCAT(fftradix, FFT_SUFFIX) /* maybe trailing [fl] */
# define FFTRADIXS	FFT_STR(FFTRADIX)	/* name for error message */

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
	  size_t nTotal,
	  size_t nPass,
	  size_t nSpan,
	  int iSign,
	  int maxFactors,
	  int maxPerm)
{
#ifndef FFTRADIX_RETURN
#define FFTRADIX_RETURN(v) \
  do { \
    if (Rtmp) free(Rtmp); \
    if (Itmp) free(Itmp); \
    if (Cos) free(Cos); \
    if (Sin) free(Sin); \
    if (Perm) free(Perm); \
    return v; \
  } while (0)
#endif
  if (nPass < 2)
    return NULL;

  int nFactor, factor[NFACTOR];

#ifndef FFTRADIX_MALLOC
#define FFTRADIX_MALLOC(t, p, n) \
  t *p = malloc(sizeof(t) * n);
#endif
  FFTRADIX_MALLOC(REALFIX, Rtmp, maxFactors); /* temp space for real part */
  FFTRADIX_MALLOC(REALFIX, Itmp, maxFactors); /* temp space for imag part */
  FFTRADIX_MALLOC(REALFIX, Cos, maxFactors); /* Cosine values */
  FFTRADIX_MALLOC(REALFIX, Sin, maxFactors); /* Sine values */
  FFTRADIX_MALLOC(int, Perm, maxPerm);
#undef FFTRADIX_MALLOC
  if (!Rtmp || !Itmp || !Cos || !Sin || !Perm) FFTRADIX_RETURN( \
    "Error: " FFTRADIXS "() - insufficient memory." \
  );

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
  int nt = inc * nTotal;
  int ns = inc * nSpan;
  int kspan = ns;

  int nn = nt - inc;
  int jc = ns / nPass;
  REALFIX radf = pi2 * (double) jc;
  pi2 *= 2.0;			/* use 2 PI from here on */

  /* determine the factors of n */
  int kt;
  nFactor = factorize (nPass, &kt, factor, NFACTOR);
  /* test that nFactors is in range */
  if (nFactor > NFACTOR) {
    FFTRADIX_RETURN("Error: " FFTRADIXS "() - exceeded number of factors\n");
  }

  int ii = 0;
  int jf = 0;
  /* compute fourier transform */
  for (;; ii++) {
    REALFIX sd = radf / (double) kspan;
    REALFIX cd = sin (sd);
    cd = 2.0 * cd * cd;
    sd = sin (sd + sd);
    int kk = 1;

    switch (factor [ii]) {
      case 2:
        /* transform for factor of 2 (including rotation factor) */
        kspan /= 2;
        int k1 = kspan + 2;
        do {
          do {
            int k2 = kk + kspan;
            REALFIX tmpr = Re_Data (k2);
            REALFIX tmpi = Im_Data (k2);
            Re_Data (k2) = Re_Data (kk) - tmpr;
            Im_Data (k2) = Im_Data (kk) - tmpi;
            Re_Data (kk) += tmpr;
            Im_Data (kk) += tmpi;
            kk = k2 + kspan;
          } while (kk <= nn);
          kk -= nn;
        } while (kk <= jc);
        if (kk > kspan)
          goto Permute_Results;	/* exit infinite loop */
        do {
          int k2;
          REALFIX c1 = 1.0 - cd;
          REALFIX s1 = sd;
          do {
            do {
              do {
                k2 = kk + kspan;
                REALFIX tmpr = Re_Data (kk) - Re_Data (k2);
                REALFIX tmpi = Im_Data (kk) - Im_Data (k2);
                Re_Data (kk) += Re_Data (k2);
                Im_Data (kk) += Im_Data (k2);
                Re_Data (k2) = c1 * tmpr - s1 * tmpi;
                Im_Data (k2) = s1 * tmpr + c1 * tmpi;
                kk = k2 + kspan;
              } while (kk < nt);
              k2 = kk - nt;
              c1 = -c1;
              kk = k1 - k2;
            } while (kk > k2);
            REALFIX tmp = c1 - (cd * c1 + sd * s1);
            s1 = sd * c1 - cd * s1 + s1;
            c1 = 2.0 - (tmp * tmp + s1 * s1);
            s1 *= c1;
            c1 *= tmp;
            kk += jc;
          } while (kk < k2);
          k1 += (inc + inc);
          kk = (k1 - kspan) / 2 + jc;
        } while (kk <= jc + jc);
        break;

      case 4: {		/* transform for factor of 4 */
        int ispan = kspan;
        kspan /= 4;

        do {
          REALFIX c1 = 1.0;
          REALFIX s1 = 0.0;
          REALFIX c2 = 0.0, c3 = 0.0, s2 = 0.0, s3 = 0.0;
          do {
            do {
              int k1 = kk + kspan;
              int k2 = k1 + kspan;
              int k3 = k2 + kspan;
              REALFIX akp = Re_Data (kk) + Re_Data (k2);
              REALFIX akm = Re_Data (kk) - Re_Data (k2);
              REALFIX ajp = Re_Data (k1) + Re_Data (k3);
              REALFIX ajm = Re_Data (k1) - Re_Data (k3);
              REALFIX bkp = Im_Data (kk) + Im_Data (k2);
              REALFIX bkm = Im_Data (kk) - Im_Data (k2);
              REALFIX bjp = Im_Data (k1) + Im_Data (k3);
              REALFIX bjm = Im_Data (k1) - Im_Data (k3);
              Re_Data (kk) = akp + ajp;
              Im_Data (kk) = bkp + bjp;
              ajp = akp - ajp;
              bjp = bkp - bjp;
              if (iSign < 0) {
                akp = akm + bjm;
                bkp = bkm - ajm;
                akm -= bjm;
                bkm += ajm;
              } else {
                akp = akm - bjm;
                bkp = bkm + ajm;
                akm += bjm;
                bkm -= ajm;
              }
              /* avoid useless multiplies */
              if (s1 == 0.0) {
                Re_Data (k1) = akp;
                Re_Data (k2) = ajp;
                Re_Data (k3) = akm;
                Im_Data (k1) = bkp;
                Im_Data (k2) = bjp;
                Im_Data (k3) = bkm;
              } else {
                Re_Data (k1) = akp * c1 - bkp * s1;
                Re_Data (k2) = ajp * c2 - bjp * s2;
                Re_Data (k3) = akm * c3 - bkm * s3;
                Im_Data (k1) = akp * s1 + bkp * c1;
                Im_Data (k2) = ajp * s2 + bjp * c2;
                Im_Data (k3) = akm * s3 + bkm * c3;
              }
              kk = k3 + kspan;
            } while (kk <= nt);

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
            kk = kk - nt + jc;
          } while (kk <= kspan);
          kk = kk - kspan + inc;
        } while (kk <= jc);
        if (kspan == jc)
          goto Permute_Results;	/* exit infinite loop */
        break;
      }

      default: {
        /* transform for odd factors */
 #ifdef FFT_RADIX4
        FFTRADIX_RETURN("Error: " FFTRADIXS "(): compiled for radix 2/4 only\n");
        break;
 #else	/* FFT_RADIX4 */
        int ispan = kspan;
        int k = factor [ii];
        kspan /= factor [ii];

        switch (factor [ii]) {
          case 3:	/* transform for factor of 3 (optional code) */
            do {
              do {
                REALFIX aj, tmpr;
                REALFIX bj, tmpi;
                int k1 = kk + kspan;
                int k2 = k1 + kspan;
                tmpr = Re_Data (kk);
                tmpi = Im_Data (kk);
                aj = Re_Data (k1) + Re_Data (k2);
                bj = Im_Data (k1) + Im_Data (k2);
                Re_Data (kk) = tmpr + aj;
                Im_Data (kk) = tmpi + bj;
                tmpr -= 0.5 * aj;
                tmpi -= 0.5 * bj;
                aj = (Re_Data (k1) - Re_Data (k2)) * s60;
                bj = (Im_Data (k1) - Im_Data (k2)) * s60;
                Re_Data (k1) = tmpr - bj;
                Re_Data (k2) = tmpr + bj;
                Im_Data (k1) = tmpi + aj;
                Im_Data (k2) = tmpi - aj;
                kk = k2 + kspan;
              } while (kk < nn);
              kk -= nn;
            } while (kk <= kspan);
            break;

          case 5: {	/* transform for factor of 5 (optional code) */
            REALFIX c2 = c72 * c72 - s72 * s72;
            REALFIX s2 = 2.0 * c72 * s72;
            do {
               do {
                  int k1 = kk + kspan;
                  int k2 = k1 + kspan;
                  int k3 = k2 + kspan;
                  int k4 = k3 + kspan;
                  REALFIX akp = Re_Data (k1) + Re_Data (k4);
                  REALFIX akm = Re_Data (k1) - Re_Data (k4);
                  REALFIX bkp = Im_Data (k1) + Im_Data (k4);
                  REALFIX bkm = Im_Data (k1) - Im_Data (k4);
                  REALFIX ajp = Re_Data (k2) + Re_Data (k3);
                  REALFIX ajm = Re_Data (k2) - Re_Data (k3);
                  REALFIX bjp = Im_Data (k2) + Im_Data (k3);
                  REALFIX bjm = Im_Data (k2) - Im_Data (k3);
                  REALFIX aa = Re_Data (kk);
                  REALFIX bb = Im_Data (kk);
                  Re_Data (kk) = aa + akp + ajp;
                  Im_Data (kk) = bb + bkp + bjp;
                  REALFIX ak = akp * c72 + ajp * c2 + aa;
                  REALFIX bk = bkp * c72 + bjp * c2 + bb;
                  REALFIX aj = akm * s72 + ajm * s2;
                  REALFIX bj = bkm * s72 + bjm * s2;
                  Re_Data (k1) = ak - bj;
                  Re_Data (k4) = ak + bj;
                  Im_Data (k1) = bk + aj;
                  Im_Data (k4) = bk - aj;
                  ak = akp * c2 + ajp * c72 + aa;
                  bk = bkp * c2 + bjp * c72 + bb;
                  aj = akm * s2 - ajm * s72;
                  bj = bkm * s2 - bjm * s72;
                  Re_Data (k2) = ak - bj;
                  Re_Data (k3) = ak + bj;
                  Im_Data (k2) = bk + aj;
                  Im_Data (k3) = bk - aj;
                  kk = k4 + kspan;
               } while (kk < nn);
               kk -= nn;
            } while (kk <= kspan);
            break;
          }

        default:
          k = factor [ii];
          if (jf != k) {
            jf = k;
            REALFIX s1 = pi2 / (double) jf;
            REALFIX c1 = cos (s1);
            s1 = sin (s1);
            if (jf > maxFactors)
              FFTRADIX_RETURN("Error: " FFTRADIXS "() - exceeded number of factors\n");
            Cos [jf - 1] = 1.0;
            Sin [jf - 1] = 0.0;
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
              REALFIX ak = Re_Data (kk), aa = ak;
              REALFIX bk = Im_Data (kk), bb = bk;
              int k1 = kk;
              int k2 = kk + ispan;
              int j = 1;
              k1 += kspan;
              do {
                k2 -= kspan;
                Rtmp [j] = Re_Data (k1) + Re_Data (k2);
                ak += Rtmp [j];
                Itmp [j] = Im_Data (k1) + Im_Data (k2);
                bk += Itmp [j];
                j++;
                Rtmp [j] = Re_Data (k1) - Re_Data (k2);
                Itmp [j] = Im_Data (k1) - Im_Data (k2);
                j++;
                k1 += kspan;
              } while (k1 < k2);
              Re_Data (kk) = ak;
              Im_Data (kk) = bk;
              k1 = kk;
              k2 = kk + ispan;
              j = 1;
              do {
                REALFIX aj = 0.0;
                REALFIX bj = 0.0;
                k1 += kspan;
                k2 -= kspan;
                int jj = j-1;
                ak = aa;
                bk = bb;
                int k = 1;
                do {
                  ak += Rtmp [k] * Cos [jj];
                  bk += Itmp [k] * Cos [jj];
                  k++;
                  aj += Rtmp [k] * Sin [jj];
                  bj += Itmp [k] * Sin [jj];
                  k++;
                  jj += j;
                  if (jj > jf-1)
                    jj -= jf;
                } while (k < jf);
                k = jf - j;
                Re_Data (k1) = ak - bj;
                Im_Data (k1) = bk + aj;
                Re_Data (k2) = ak + bj;
                Im_Data (k2) = bk - aj;
                j++;
              } while (j < k);
              kk += ispan;
            } while (kk <= nn);
            kk -= nn;
          } while (kk <= kspan);
          break;
        }
        /* multiply by rotation factor (except for factors of 2 and 4) */
        if (ii == nFactor-1)
          goto Permute_Results;	/* exit infinite loop */
        kk = jc + 1;
        do {
          REALFIX c2 = 1.0 - cd;
          REALFIX s1 = sd;
          do {
            REALFIX c1 = c2;
            REALFIX s2 = s1;
            kk += kspan;
            do {
              do {
                REALFIX ak = Re_Data (kk);
                Re_Data (kk) = c2 * ak - s2 * Im_Data (kk);
                Im_Data (kk) = s2 * ak + c2 * Im_Data (kk);
                kk += ispan;
              } while (kk <= nt);
              REALFIX tmp = s1 * s2;
              s2 = s1 * c2 + c1 * s2;
              c2 = c1 * c2 - tmp;
              kk = kk - nt + kspan;
            } while (kk <= ispan);
            c2 = c1 - (cd * c1 + sd * s1);
            s1 += sd * c1 - cd * s1;
            c1 = 2.0 - (c2 * c2 + s1 * s1);
            s1 *= c1;
            c2 *= c1;
            kk = kk - ispan + jc;
          } while (kk <= kspan);
          kk = kk - kspan + jc + inc;
        } while (kk <= jc + jc);
        break;
 #endif	/* FFT_RADIX4 */
      }
    }
  }

/* permute the results to normal order -- done in two stages */
/* permutation for square factors of n */
Permute_Results:
  Perm [0] = ns;
  if (kt) {
    int k = kt + kt;
    if (k >= nFactor)
      k--;
    Perm [k+1] = jc;
    int j = 0;
    do {
      Perm [j+1] = Perm [j] / factor [j];
      Perm [k] = Perm [k+1] * factor [j];
      j++;
      k--;
    } while (j < k);
    int k3 = Perm [k+1];
    kspan = Perm [1];
    int kk = jc + 1;
    int k2 = kspan + 1;
    j = 0;
    if (nPass != nTotal) {
      /* permutation for multivariate transform */
      Permute_Multi:
      do {
        do {
          k = kk + jc;
          do {
            /* swap
             * Re_Data (kk) <> Re_Data (k2)
             * Im_Data (kk) <> Im_Data (k2)
             */
            REALFIX tmp;
            tmp = Re_Data (kk); Re_Data (kk) = Re_Data (k2); Re_Data (k2) = tmp;
            tmp = Im_Data (kk); Im_Data (kk) = Im_Data (k2); Im_Data (k2) = tmp;
            kk += inc;
            k2 += inc;
          } while (kk < k);
          kk += (ns - jc);
          k2 += (ns - jc);
        } while (kk < nt);
        k2 = k2 - nt + kspan;
        kk = kk - nt + jc;
      } while (k2 < ns);
      do {
        do {
          k2 -= Perm [j];
          j++;
          k2 = k2 + Perm [j+1];
        } while (k2 > Perm [j]);
        j = 0;
        do {
          if (kk < k2)
            goto Permute_Multi;
          kk += jc;
          k2 += kspan;
        } while (k2 < ns);
      } while (kk < ns);
    } else {
      /* permutation for single-variate transform (optional code) */
Permute_Single:
      do {
        /* swap
         * Re_Data (kk) <> Re_Data (k2)
         * Im_Data (kk) <> Im_Data (k2)
         */
        REALFIX t = Re_Data (kk); Re_Data (kk) = Re_Data (k2); Re_Data (k2) = t;
        t = Im_Data (kk); Im_Data (kk) = Im_Data (k2); Im_Data (k2) = t;
        kk += inc;
        k2 += kspan;
      } while (k2 < ns);
      do {
        do {
          k2 -= Perm [j];
          j++;
          k2 = k2 + Perm [j+1];
        } while (k2 > Perm [j]);
        j = 0;
        do {
          if (kk < k2)
            goto Permute_Single;
          kk += inc;
          k2 += kspan;
        } while (k2 < ns);
      } while (kk < ns);
    }
    jc = k3;
  }

  if ((kt << 1) + 1 >= nFactor)
    FFTRADIX_RETURN(NULL);
  int ispan = Perm [kt];

  /* permutation for square-free factors of n */
  int j = nFactor - kt;
  factor [j] = 1;
  do {
    factor [j - 1] *= factor [j];
    j--;
  } while (j != kt);
  nn = factor [kt] - 1;
  kt++;
  if (nn > maxPerm)
    FFTRADIX_RETURN("Error: " FFTRADIXS "() - exceeded number of permutations\n");

  int jj = 0;
  for (j = 0; j < nn; j++) {
    int k = kt + 1;
    int k2 = factor [kt - 1];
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
      if (j == nn)
        break;		/* exit infinite loop */
    }
  }

  maxFactors *= inc;
  Re++; /* undo Fortran-based 1-indexing */
  Im++;

  /* reorder a and b, following the permutation cycles */
  while (nt >= ispan) {
    nt -= ispan;
    j = k3;
    int ii = nt - inc;
    do {
      while (Perm [--j] < 0);
      jj = jc;
      do {
        kspan = jj < maxFactors ? jj : maxFactors;

        jj -= kspan;
        int k = Perm [j];
        int kk = jc * k + ii + jj;
        int k1 = kk + kspan;
        int k2 = 0;
        do {
          Rtmp [k2] = Re_Data (k1);
          Itmp [k2] = Im_Data (k1);
          k2++;
          k1 -= inc;
        } while (k1 != kk);

        do {
          k1 = kk + kspan;
          k2 = k1 - jc * (k + Perm [k - 1]);
          k = -Perm [k - 1];
          do {
            Re_Data (k1) = Re_Data (k2);
            Im_Data (k1) = Im_Data (k2);
            k1 -= inc;
            k2 -= inc;
          } while (k1 != kk);
          kk = k2;
        } while (k != j+1);

        k1 = kk + kspan;
        k2 = 0;
        do {
          Re_Data (k1) = Rtmp [k2];
          Im_Data (k1) = Itmp [k2];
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
  size_t nTotal;
  char *ret = calc_dim(&ndim, dims, &nTotal);
  if (ret)
    return ret;

  int maxFactors, maxPerm;
  ret = calc_factor_perms(ndim, dims, nTotal, &maxFactors, &maxPerm);
  if (ret)
    return ret;
  /* loop over the dimensions: */
  if (dims != NULL) {
    size_t nSpan = 1;
    int i;
    for (i = 0; i < ndim; i++) {
      nSpan *= dims [i];
      char *ret = FFTRADIX (Re, Im, nTotal, dims [i], nSpan, iSign,
                      maxFactors, maxPerm);
      /* exit, clean-up already done */
      if (ret)
        return ret;
    }
  } else {
    char *ret = FFTRADIX (Re, Im, nTotal, nTotal, nTotal, iSign,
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
      scaling = (scaling < -1.0) ? sqrt (nTotal) : nTotal;
    scaling = 1.0 / scaling;	/* multiply is often faster */
    for (i = 0; i < nTotal; i += iSign) {
      Re_Data (i) *= scaling;
      Im_Data (i) *= scaling;
    }
  }
  return NULL;
}
#endif	/* _FFTN_C */
/*----------------------- end-of-file (C source) -----------------------*/
