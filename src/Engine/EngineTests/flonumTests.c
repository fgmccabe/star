//
// Hybrid boxed / unboxed float (flonum) unit tests.
//

#include <float.h>
#include <math.h>
#include <stdint.h>
#include <string.h>
#include "engineTests.h"
#include "flonumTests.h"
#include "arithP.h"
#include "engineP.h"
#include "heapP.h"
#include "formioP.h"

static retCode fltBoundaryTest() {
  uinteger smallBits[] = {
    0x0000000000000000ULL, // +0.0
    0x8000000000000000ULL, // -0.0
    0x3ff0000000000000ULL, // +1.0
    0xbff0000000000000ULL, // -1.0
    0x4000000000000000ULL, // +2.0
    0xc000000000000000ULL, // -2.0
    0x3fe0000000000000ULL, // +0.5
    0xbfe0000000000000ULL, // -0.5
    0x400921fb54442d18ULL, // +pi
    0xc00921fb54442d18ULL, // -pi
    0x3000000000000001ULL, // smallest positive flonum: 2^-255 * (1 + 2^-52)
    0xb000000000000001ULL, // smallest negative flonum
    0x3fffffffffffffffULL, // largest top3==3 positive
    0xbfffffffffffffffULL, // largest top3==3 negative
    0x4fffffffffffffffULL, // largest positive flonum: (1 - 2^-53) * 2^257
    0xcfffffffffffffffULL, // largest negative flonum
  };

  for (int ix = 0; ix < (int)NumberOf(smallBits); ix++) {
    uinteger u = smallBits[ix];
    double d = bits_float(u);
    assert(isSmallFloatBits(u));
    termPo t = makeFloat(d);
    assert(pointerTag(t) == fltTg);
    assert(isFloat(t));
    assert(float_bits(floatVal(t)) == u);
    assert(sameTerm(t, makeFloat(d)));
    assert(builtinClassOf(t) == floatClass);
    assert(termHash(t) == floatHash(t));
  }

  // Exact tagged bit patterns for ±0.0 and +0.0 == -0.0 via sameTerm.
  termPo pZero = makeFloat(0.0);
  termPo nZero = makeFloat(bits_float(0x8000000000000000ULL));
  assert((uinteger)pZero == 3ULL);
  assert((uinteger)nZero == 11ULL);
  assert(pZero != nZero);
  assert(sameTerm(pZero, nZero));
  assert(termHash(pZero) == termHash(nZero));
  assert(floatHash(pZero) == floatHash(nZero));

  uinteger boxedBits[] = {
    0x3000000000000000ULL, // +2^-255 (collides with +0.0 if tagged)
    0xb000000000000000ULL, // -2^-255 (collides with -0.0 if tagged)
    0x2fffffffffffffffULL, // just below unboxed range (+)
    0xafffffffffffffffULL, // just below unboxed range (-)
    0x5000000000000000ULL, // +2^257 (just above unboxed range)
    0xd000000000000000ULL, // -2^257
    0x0000000000000001ULL, // smallest positive subnormal (5e-324)
    0x8000000000000001ULL, // smallest negative subnormal
    0x7fefffffffffffffULL, // DBL_MAX
    0xffefffffffffffffULL, // -DBL_MAX
    0x7ff0000000000000ULL, // +Inf
    0xfff0000000000000ULL, // -Inf
  };

  for (int ix = 0; ix < (int)NumberOf(boxedBits); ix++) {
    uinteger u = boxedBits[ix];
    double d = bits_float(u);
    assert(!isSmallFloatBits(u));
    termPo t1 = makeFloat(d);
    termPo t2 = makeBoxedFloatBits(u);
    assert(isPointer(t1) && hasIndex(t1, floatIndex));
    assert(t1 != t2);
    assert(isFloat(t1) && isFloat(t2));
    assert(float_bits(floatVal(t1)) == u);
    assert(float_bits(floatVal(t2)) == u);
    assert(sameTerm(t1, t2));
    assert(compTerm(t1, t2) == same);
    assert(termHash(t1) == termHash(t2));
    assert(termHash(t1) == floatHash(t1));
    assert(builtinClassOf(t1) == floatClass);
    assert(!sameTerm(t1, pZero));
  }

  // Distinct boxed values must not compare equal.
  assert(!sameTerm(makeFloat(bits_float(0x5000000000000000ULL)),
                   makeFloat(bits_float(0xd000000000000000ULL))));

  // Distinct NaN boxes are unequal, while sameTerm is reflexive on identical pointers.
  uinteger nanBits = 0x7ff8000000000000ULL;
  assert(!isSmallFloatBits(nanBits));
  termPo nan1 = makeFloat(bits_float(nanBits));
  termPo nan2 = makeFloat(bits_float(nanBits));
  assert(isPointer(nan1) && hasIndex(nan1, floatIndex));
  assert(isnan(floatVal(nan1)));
  assert(!sameTerm(nan1, nan2));
  assert(sameTerm(nan1, nan1));

  // Tagged flonums must not dereference in hasIndex/isALabel or look like heap refs.
  termPo one = makeFloat(1.0);
  assert(!hasIndex(one, floatIndex));
  assert(!isALabel(one));
  assert(!isNewRef(one));
  assert(!isHeapRef(one));

  return Ok;
}

static retCode fltCopyAndDispTest() {
  double big = 1.5e100;
  termPo src = makeFloat(big);
  assert(isPointer(src) && hasIndex(src, floatIndex));
  assert(floatClass->sizeFun(floatClass, src) == FloatCellCount);

  FloatRecord dstBuf;
  termPo next = floatClass->copyFun(floatClass, (termPo)&dstBuf, src);
  assert(next == (termPo)&dstBuf + FloatCellCount);
  assert(isFloat((termPo)&dstBuf));
  assert(floatVal((termPo)&dstBuf) == big);
  assert(sameTerm(src, (termPo)&dstBuf));

  char outBuf[64];
  strBufferPo sb = fixedStringBuffer(outBuf, NumberOf(outBuf));
  assert(dispTerm(O_IO(sb), makeFloat(3.5), 0, 2, False) == Ok);
  integer len;
  char* txt = getTextFromBuffer(sb, &len);
  assert(len == 3 && memcmp(txt, "3.5", 3) == 0);
  closeIo(O_IO(sb));

  strBufferPo sb2 = fixedStringBuffer(outBuf, NumberOf(outBuf));
  assert(dispTerm(O_IO(sb2), src, 0, 2, False) == Ok);
  char* txt2 = getTextFromBuffer(sb2, &len);
  assert(len > 0 && strstr(txt2, "1.5") != Null);
  closeIo(O_IO(sb2));

  return Ok;
}

retCode flonum_tests() {
  tryRet(run_test(fltBoundaryTest));
  tryRet(run_test(fltCopyAndDispTest));
  return Ok;
}
