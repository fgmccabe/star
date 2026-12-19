//
// Created by Francis McCabe on 3/1/18.
//

#include <math.h>
#include "arithP.h"
#include "labelsP.h"

static long intSize(builtinClassPo cl, termPo o);
static termPo intCopy(builtinClassPo cl, termPo dst, termPo src);
static retCode intScan(termHelper helper, void* c, termPo o);
static termPo intFinalizer(builtinClassPo class, termPo o);
static retCode intDisp(ioPo out, termPo t, integer precision, integer depth, logical alt);
static integer intHash(builtinClassPo cl, termPo o);
static logical intCmp(builtinClassPo cl, termPo t1, termPo t2);

BuiltinTerm IntegerClass = {
  .sizeFun = intSize,
  .copyFun = intCopy,
  .scanFun = intScan,
  .finalizer = intFinalizer,
  .compFun = intCmp,
  .hashFun = intHash,
  .dispFun = intDisp
};

builtinClassPo integerClass = &IntegerClass;
int32 integerIndex;

static long intSize(builtinClassPo cl, termPo o) {
  return IntegerCellCount;
}

static termPo intCopy(builtinClassPo cl, termPo dst, termPo src) {
  integerPo si = C_INT(src);
  integerPo di = (integerPo)dst;
  *di = *si;

  return (termPo)di + IntegerCellCount;
}

static retCode intScan(termHelper helper, void* c, termPo o) {
  return Ok;
}

static termPo intFinalizer(builtinClassPo class, termPo o) {
  return o + IntegerCellCount;
}

integerPo C_INT(termPo t) {
  assert(hasIndex(t, integerIndex));
  return (integerPo)t;
}

integer boxedIntVal(termPo t) {
  return C_INT(t)->ix;
}

termPo makeBoxedInteger(integer x) {
  integerPo i = (integerPo)allocateObject(integerIndex, IntegerCellCount);
  i->ix = x;
  return (termPo)i;
}

logical intCmp(builtinClassPo cl, termPo t1, termPo t2) {
  integer ix1 = integerVal(t1);
  integer ix2 = integerVal(t2);

  return (logical)(ix1 == ix2);
}

integer intHash(builtinClassPo cl, termPo o) {
  return hash61(integerVal(o));
}

static retCode intDisp(ioPo out, termPo t, integer precision, integer depth, logical alt) {
  return outInteger(out, integerVal(t), 10, 0, precision, 0, False, "", False);
}

static long floatSize(builtinClassPo cl, termPo o);
static termPo floatCopy(builtinClassPo cl, termPo dst, termPo src);
static retCode floatScan(termHelper helper, void* c, termPo o);
static logical fltCmp(builtinClassPo cl, termPo t1, termPo t2);
static integer fltHash(builtinClassPo cl, termPo o);
static retCode floatDisp(ioPo out, termPo t, integer precision, integer depth, logical alt);
static termPo floatFinalizer(builtinClassPo class, termPo o);

BuiltinTerm FloatClass = {
  .sizeFun = floatSize,
  .copyFun = floatCopy,
  .scanFun = floatScan,
  .finalizer = floatFinalizer,
  .compFun = fltCmp,
  .hashFun = fltHash,
  .dispFun = floatDisp
};

builtinClassPo floatClass = &FloatClass;
int32 floatIndex;

long floatSize(builtinClassPo cl, termPo o) {
  return FloatCellCount;
}

termPo floatCopy(builtinClassPo cl, termPo dst, termPo src) {
  floatPo si = C_FLOAT(src);
  floatPo di = (floatPo)dst;
  *di = *si;

  return (termPo)di + FloatCellCount;
}

retCode floatScan(termHelper helper, void* c, termPo o) {
  return Ok;
}

termPo floatFinalizer(builtinClassPo class, termPo o) {
  return o + FloatCellCount;
}

logical fltCmp(builtinClassPo cl, termPo t1, termPo t2) {
  double dx1 = floatVal(t1);
  double dx2 = floatVal(t2);

  return (logical)(dx1 == dx2);
}

integer floatHash(termPo f) {
  double d = floatVal(f);
  return hash61(d == 0.0 ? 0 : (integer)float_bits(d));
}

integer fltHash(builtinClassPo cl, termPo o) {
  return floatHash(o);
}

retCode floatDisp(ioPo out, termPo t, integer precision, integer depth, logical alt) {
  return outDouble(out, floatVal(t), 'g', 0, (int)precision, ' ', True, False);
}

floatPo C_FLOAT(termPo t) {
  assert(hasIndex(t, floatIndex));
  return (floatPo)t;
}

double boxedFloatVal(termPo t) {
  return C_FLOAT(t)->dx;
}

termPo makeBoxedFloat(double dx) {
  floatPo flt = (floatPo)allocateObject(floatIndex, FloatCellCount);
  flt->dx = dx;
  return (termPo)flt;
}

termPo makeBoxedFloatBits(uinteger bits) {
  return makeBoxedFloat(bits_float(bits));
}

termPo fltMod(termPo l, termPo r) {
  return makeFloat(fmod(floatVal(l), floatVal(r)));
}

termPo fltFma(termPo a, termPo b, termPo c) {
  return makeFloat(fma(floatVal(a), floatVal(b), floatVal(c)));
}

void initArith() {
  IntegerClass.special.lblIndex = specialIndex;
  integerIndex = standardIndex(integerClass);
  FloatClass.special.lblIndex = specialIndex;
  floatIndex = standardIndex(floatClass);
}
