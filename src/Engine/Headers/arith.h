//
// Created by Francis McCabe on 6/18/17.
//

#ifndef STAR_ARITH_H
#define STAR_ARITH_H

#include "term.h"
#include "heap.h"
#include <assert.h>

// Integer structure: 62-bit signed ints are tagged (intTg); larger 64-bit ints are boxed.
#define MAX_SMALL_INT (((integer)1 << 61) - 1)
#define MIN_SMALL_INT (-((integer)1 << 61))

static inline logical isSmallInt(integer x) {
  return x >= MIN_SMALL_INT && x <= MAX_SMALL_INT;
}

typedef struct integer_record_ *integerPo;

integerPo C_INT(termPo t);
integer boxedIntVal(termPo t);
termPo makeBoxedInteger(integer x);

static inline logical isInteger(termPo t) {
  return pointerTag(t) == intTg || hasIndex(t, integerIndex);
}

static inline integer integerVal(termPo o) {
  if (pointerTag(o) == intTg)
    return ptrPayload(o);
  return boxedIntVal(o);
}

static inline termPo makeInteger(integer x) {
  if (isSmallInt(x))
    return ((termPo)(((uinteger)x << 2ul) | intTg));
  return makeBoxedInteger(x);
}

typedef struct float_record_ *floatPo;

floatPo C_FLOAT(termPo t);
double boxedFloatVal(termPo t);
termPo makeBoxedFloat(double dx);
termPo makeBoxedFloatBits(uinteger bits);

static inline uinteger float_bits(double d) {
  union {
    uinteger ix;
    double dx;
  } U;
  U.dx = d;
  return U.ix;
}

static inline double bits_float(uinteger i) {
  union {
    uinteger ix;
    double dx;
  } U;
  U.ix = i;
  return U.dx;
}

// Flonum tagging: rol64(bits, 4) puts sign in bit 3 and top 3 exponent bits in 2..0.
// Exponents with top 3 bits in {011, 100} (except ±2^-255) plus ±0.0 are tagged with fltTg.
static inline logical isSmallFloatBits(uinteger u) {
  if ((u & 0x7fffffffffffffffULL) == 0)
    return True;
  uinteger r = (u << 4u) | (u >> 60u);
  uinteger top3 = r & 7ULL;
  return (top3 == 3 || top3 == 4) && (r & ~8ULL) != 3ULL;
}

static inline termPo tagSmallFloatBits(uinteger u) {
  if ((u & 0x7fffffffffffffffULL) == 0)
    return (termPo)((u >> 60u) | fltTg);
  uinteger r = (u << 4u) | (u >> 60u);
  return (termPo)(r | fltTg);
}

static inline double untagSmallFloat(termPo o) {
  uinteger w = (uinteger)o;
  if ((w & ~8ULL) == 3ULL)
    return bits_float((w & 8ULL) << 60u);
  if (w & 4ULL)
    w ^= 3ULL;
  return bits_float((w >> 4u) | (w << 60u));
}

static inline logical isFloat(termPo t) {
  return pointerTag(t) == fltTg || hasIndex(t, floatIndex);
}

static inline double floatVal(termPo flt) {
  if (pointerTag(flt) == fltTg)
    return untagSmallFloat(flt);
  return boxedFloatVal(flt);
}

static inline termPo makeFloat(double dx) {
  uinteger u = float_bits(dx);
  if (isSmallFloatBits(u))
    return tagSmallFloatBits(u);
  return makeBoxedFloat(dx);
}

termPo fltMod(termPo l, termPo r);

termPo fltFma(termPo a, termPo b, termPo c);

integer floatHash(termPo f);

#define MIN_NORMAL ((double)0x0010000000000000L)

extern void initArith();

#endif //STAR_ARITH_H
