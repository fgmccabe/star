//
// Boxed / unboxed integer unit tests.
//

#include <stdint.h>
#include <string.h>
#include "engineTests.h"
#include "intTests.h"
#include "arithP.h"
#include "engineP.h"
#include "formioP.h"

static retCode intBoundaryTest() {
  integer smalls[] = {
    0, 1, -1, 42, -42,
    (integer)1 << 30, -((integer)1 << 30),
    MAX_SMALL_INT - 1, MAX_SMALL_INT,
    MIN_SMALL_INT + 1, MIN_SMALL_INT
  };
  for (int ix = 0; ix < (int)NumberOf(smalls); ix++) {
    integer v = smalls[ix];
    assert(isSmallInt(v));
    termPo t = makeInteger(v);
    assert(pointerTag(t) == intTg);
    assert(isInteger(t));
    assert(integerVal(t) == v);
    assert(sameTerm(t, makeInteger(v)));
    assert(termHash(t) == hash61(v));
  }

  integer bigs[] = {
    MAX_SMALL_INT + 1,
    MIN_SMALL_INT - 1,
    (integer)1 << 62,
    -((integer)1 << 62),
    INT64_MAX - 1,
    INT64_MAX,
    INT64_MIN + 1,
    INT64_MIN
  };
  for (int ix = 0; ix < (int)NumberOf(bigs); ix++) {
    integer v = bigs[ix];
    assert(!isSmallInt(v));
    termPo t1 = makeInteger(v);
    termPo t2 = makeInteger(v);
    assert(isPointer(t1) && hasIndex(t1, integerIndex));
    assert(t1 != t2); // distinct heap allocations
    assert(isInteger(t1) && isInteger(t2));
    assert(integerVal(t1) == v);
    assert(integerVal(t2) == v);
    assert(sameTerm(t1, t2));
    assert(compTerm(t1, t2) == same);
    assert(termHash(t1) == termHash(t2));
    assert(termHash(t1) == hash61(v));
    assert(builtinClassOf(t1) == integerClass);
    assert(!sameTerm(t1, makeInteger(0)));
  }

  // Distinct boxed values must not compare equal
  assert(!sameTerm(makeInteger(INT64_MAX), makeInteger(INT64_MIN)));
  assert(!sameTerm(makeInteger(MAX_SMALL_INT + 1), makeInteger(MAX_SMALL_INT + 2)));

  // 64-bit countBits (used by ARM64 encodeBitMask for LARGE_INT61)
  assert(countBits(MAX_SMALL_INT) == 61);
  assert(countBits(INT64_MAX) == 63);
  assert(countBits(INT64_MIN) == 1);
  assert(countBits(-1) == 64);
  return Ok;
}

static retCode intCopyAndDispTest() {
  integer v = INT64_MIN;
  termPo src = makeInteger(v);
  assert(isPointer(src) && hasIndex(src, integerIndex));
  assert(integerClass->sizeFun(integerClass, src) == IntegerCellCount);

  IntegerRecord dstBuf;
  termPo next = integerClass->copyFun(integerClass, (termPo)&dstBuf, src);
  assert(next == (termPo)&dstBuf + IntegerCellCount);
  assert(isInteger((termPo)&dstBuf));
  assert(integerVal((termPo)&dstBuf) == v);
  assert(sameTerm(src, (termPo)&dstBuf));

  char outBuf[64];
  strBufferPo sb = fixedStringBuffer(outBuf, NumberOf(outBuf));
  retCode ret = dispTerm(O_IO(sb), src, 0, 2, False);
  assert(ret == Ok);
  integer len;
  char* txt = getTextFromBuffer(sb, &len);
  assert(len == 20 && memcmp(txt, "-9223372036854775808", 20) == 0);
  closeIo(O_IO(sb));

  return Ok;
}

retCode int_tests() {
  tryRet(run_test(intBoundaryTest));
  tryRet(run_test(intCopyAndDispTest));
  return Ok;
}
