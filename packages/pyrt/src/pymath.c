/* Functions of Python's `math` module that have to match CPython to the last
 * digit. The gamma functions and the vector norm use the algorithms of CPython's
 * Modules/mathmodule.c (PSF licence). Domain errors are raised by the R code. */
#include <R.h>
#include <Rinternals.h>
#include <float.h>
#include <math.h>
#include <stdint.h>
#include <string.h>

static const double PI = 3.141592653589793238462643383279502884197;
static const double LOG_PI = 1.144729885849400174143427351353058711647;
static const double LANCZOS_G = 6.024680040776729583740234375;
static const double LANCZOS_G_MINUS_HALF = 5.524680040776729583740234375;

#define LANCZOS_N 13

static const double lanczos_num[LANCZOS_N] = {
  23531376880.410759688572007674451636754734846804940,
  42919803642.649098768957899047001988850926355848959,
  35711959237.355668049440185451547166705960488635843,
  17921034426.037209699919755754458931112671403265390,
  6039542586.3520280050642916443072979210699388420708,
  1439720407.3117216736632230727949123939715485786372,
  248874557.86205415651146038641322942321632125127801,
  31426415.585400194380614231628318205362874684987640,
  2876370.6289353724412254090516208496135991145378768,
  186056.26539522349504029498971604569928220784236328,
  8071.6720023658162106380029022722506138218516325024,
  210.82427775157934587250973392071336271166969580291,
  2.5066282746310002701649081771338373386264310793408
};

static const double lanczos_den[LANCZOS_N] = {
  0.0, 39916800.0, 120543840.0, 150917976.0, 105258076.0, 45995730.0, 13339535.0,
  2637558.0, 357423.0, 32670.0, 1925.0, 66.0, 1.0
};

static double lanczos_sum(double x) {
  double num = 0.0, den = 0.0;
  if (x < 5.0) {
    for (int i = LANCZOS_N - 1; i >= 0; i--) {
      num = num * x + lanczos_num[i];
      den = den * x + lanczos_den[i];
    }
  } else {
    for (int i = 0; i < LANCZOS_N; i++) {
      num = num / x + lanczos_num[i];
      den = den / x + lanczos_den[i];
    }
  }
  return num / den;
}

/* sin(pi * x), exact for multiples of 0.5. */
static double sin_pi(double x) {
  double y = fmod(fabs(x), 2.0), r;
  switch ((int) round(2.0 * y)) {
  case 0: r = sin(PI * y); break;
  case 1: r = cos(PI * (y - 0.5)); break;
  case 2: r = sin(PI * (1.0 - y)); break;
  case 3: r = -cos(PI * (y - 1.5)); break;
  default: r = sin(PI * (y - 2.0));
  }
  return copysign(1.0, x) * r;
}

/* `x` is finite and neither zero nor a negative whole number. */
static double gamma_of(double x) {
  if (x == floor(x) && x <= 23.0) {
    double product = 1.0;
    for (int i = 2; i < (int) x; i++) product *= i;
    return product;
  }
  double ax = fabs(x), r;
  if (ax < 1e-20) return 1.0 / x;
  if (ax > 200.0) return x < 0.0 ? 0.0 / sin_pi(x) : INFINITY;
  double y = ax + LANCZOS_G_MINUS_HALF, z;
  if (ax > LANCZOS_G_MINUS_HALF) {
    volatile double q = y - ax;
    z = q - LANCZOS_G_MINUS_HALF;
  } else {
    volatile double q = y - LANCZOS_G_MINUS_HALF;
    z = q - ax;
  }
  z = z * LANCZOS_G / y;
  if (x < 0.0) {
    r = -PI / sin_pi(ax) / ax * exp(y) / lanczos_sum(ax);
    r -= z * r;
    if (ax < 140.0) {
      r /= pow(y, ax - 0.5);
    } else {
      double root = pow(y, ax / 2.0 - 0.25);
      r /= root;
      r /= root;
    }
  } else {
    r = lanczos_sum(ax) / exp(y);
    r += z * r;
    if (ax < 140.0) {
      r *= pow(y, ax - 0.5);
    } else {
      double root = pow(y, ax / 2.0 - 0.25);
      r *= root;
      r *= root;
    }
  }
  return r;
}

static double lgamma_of(double x) {
  if (x == floor(x) && x <= 2.0) return 0.0;
  double ax = fabs(x);
  if (ax < 1e-20) return -log(ax);
  double r = log(lanczos_sum(ax)) - LANCZOS_G;
  r += (ax - 0.5) * (log(ax + LANCZOS_G - 0.5) - 1.0);
  if (x < 0.0) r = LOG_PI - log(fabs(sin_pi(ax))) - log(ax) - r;
  return r;
}

typedef struct { double hi, lo; } two_doubles;

static two_doubles sum_of(double a, double b) {
  volatile double x = a + b;
  volatile double y = b - (x - a);
  two_doubles out = {x, y};
  return out;
}

static two_doubles square_of(double x) {
  volatile double z = x * x;
  two_doubles out = {z, fma(x, x, -z)};
  return out;
}

/* The square root of the sum of squares; `x` has absolute values. */
static double norm_of(double *x, R_xlen_t n, double max) {
  if (max == 0.0 || n <= 1) return max;
  int exponent;
  frexp(max, &exponent);
  if (exponent < -1023) {
    for (R_xlen_t i = 0; i < n; i++) x[i] /= DBL_MIN;
    return DBL_MIN * norm_of(x, n, max / DBL_MIN);
  }
  double scale = ldexp(1.0, -exponent), total = 1.0, frac1 = 0.0, frac2 = 0.0;
  two_doubles square, sum;
  for (R_xlen_t i = 0; i < n; i++) {
    square = square_of(x[i] * scale);
    sum = sum_of(total, square.hi);
    total = sum.hi;
    frac1 += square.lo;
    frac2 += sum.lo;
  }
  double h = sqrt(total - 1.0 + (frac1 + frac2));
  square = square_of(h);
  sum = sum_of(total, -square.hi);
  total = sum.hi;
  frac1 -= square.lo;
  frac2 += sum.lo;
  h += (total - 1.0 + (frac1 + frac2)) / (2.0 * h);
  return h / scale;
}

SEXP ffi_math_norm(SEXP values) {
  R_xlen_t n = XLENGTH(values);
  double *x = (double *) R_alloc((size_t) n + 1, sizeof(double)), max = 0.0;
  int has_nan = 0;
  for (R_xlen_t i = 0; i < n; i++) {
    x[i] = fabs(REAL_RO(values)[i]);
    if (isnan(x[i])) has_nan = 1;
    if (x[i] > max) max = x[i];
  }
  if (isinf(max)) return Rf_ScalarReal(max);
  return Rf_ScalarReal(has_nan ? R_NaN : norm_of(x, n, max));
}

/* The position of a float when all floats are in order. */
static int64_t float_rank(double x) {
  int64_t bits;
  memcpy(&bits, &x, sizeof bits);
  return bits < 0 ? INT64_MIN - bits : bits;
}

static double float_at(int64_t rank) {
  double x;
  int64_t bits = rank < 0 ? INT64_MIN - rank : rank;
  memcpy(&x, &bits, sizeof x);
  return x;
}

static double step_towards(double x, double y, double steps) {
  if (isnan(x) || isnan(y)) return R_NaN;
  if (steps == 1.0) return nextafter(x, y);
  if (x == y || steps == 0.0) return steps == 0.0 ? x : y;
  int64_t from = float_rank(x), to = float_rank(y);
  uint64_t distance = to > from ? (uint64_t) to - (uint64_t) from : (uint64_t) from - (uint64_t) to;
  if (steps >= (double) distance) return y;
  uint64_t moved = (uint64_t) steps;
  double out = float_at((int64_t) (to > from ? (uint64_t) from + moved : (uint64_t) from - moved));
  return out == 0.0 ? copysign(0.0, x) : out;
}

SEXP ffi_math(SEXP name, SEXP values) {
  const char *f = CHAR(STRING_ELT(name, 0));
  const double *v = REAL_RO(values);
  double x = v[0], y = XLENGTH(values) > 1 ? v[1] : 0.0, z = XLENGTH(values) > 2 ? v[2] : 0.0;
  double out = 0.0;
  if (!strcmp(f, "gamma")) out = gamma_of(x);
  else if (!strcmp(f, "lgamma")) out = lgamma_of(x);
  else if (!strcmp(f, "cbrt")) out = cbrt(x);
  else if (!strcmp(f, "exp2")) out = exp2(x);
  else if (!strcmp(f, "erf")) out = erf(x);
  else if (!strcmp(f, "erfc")) out = erfc(x);
  else if (!strcmp(f, "copysign")) out = copysign(x, y);
  else if (!strcmp(f, "pow")) out = pow(x, y);
  else if (!strcmp(f, "fmod")) out = fmod(x, y);
  else if (!strcmp(f, "remainder")) out = remainder(x, y);
  else if (!strcmp(f, "ldexp")) out = ldexp(x, (int) y);
  else if (!strcmp(f, "fma")) out = fma(x, y, z);
  else if (!strcmp(f, "nextafter")) out = step_towards(x, y, z);
  else if (!strcmp(f, "frexp")) {
    int exponent = 0;
    SEXP pair = Rf_allocVector(REALSXP, 2);
    REAL(pair)[0] = frexp(x, &exponent);
    REAL(pair)[1] = exponent;
    return pair;
  } else {
    Rf_error("unknown function '%s'", f);
  }
  return Rf_ScalarReal(out);
}
