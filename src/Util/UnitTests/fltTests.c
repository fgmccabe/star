#include "fltTests.h"
#include "formio.h"
#include "multi.h"
#include "utils.h"

#include <assert.h>
#include <limits.h>
#include <math.h>
#include <stdint.h>
#include <stdlib.h>
#include <string.h>

static uint64_t d2bits(double x) {
  uint64_t b;
  memcpy(&b, &x, sizeof(b));
  return b;
}

static double bits2d(uint64_t b) {
  double x;
  memcpy(&x, &b, sizeof(x));
  return x;
}

static void checkParseMatchesStrtod(const char *s) {
  double got = 0.0;
  retCode rc = parseDouble(s, (integer)strlen(s), &got);
  assert(rc == Ok);

  char *end = NULL;
  double expected = strtod(s, &end);
  assert(end != NULL && *end == '\0');
  assert(d2bits(got) == d2bits(expected));
}

static void checkParseFails(const char *s) {
  double got = 0.0;
  retCode rc = parseDouble(s, (integer)strlen(s), &got);
  assert(rc == Error);
}

static void checkFormat(double x, FloatDisplayMode mode, int prec, logical sign, const char *expected) {
  char buf[128];
  retCode rc = formatDouble(buf, (integer)sizeof(buf), x, mode, prec, sign);
  assert(rc == Ok);
  assert(strcmp(buf, expected) == 0);
}

static retCode parseDoubleTests() {
  const char *valid[] = {
    "0", "0.0", "-0.0", "+0.0", "1", "1.0", "99.5", "0.1", "0.2", "0.3",
    "1.25", "-2.5", "3.141592653589793", "3.141592653589793238462643383279",
    "1e5", "1E5", "1e+5", "1E+5", "1.0e-5", "1.0E-5", ".5", "5.",
    "10000000000000000000.0", "123456789012345678901234567890.5",
    "9007199254740991.0", "9007199254740992.0", "9007199254740993.0",
    "9007199254740992.5", "9007199254740993.5", "9007199254740994.5",
    "1e22", "1e23", "1e-22", "1e-23", "0.1e309", "1e308", "1e-308",
    "5e-324", "2.4703282292062327e-324", "2.4703282292062328e-324",
    "2.2250738585072009e-308", "2.225073858507201e-308",
    "2.2250738585072011e-308", "2.2250738585072014e-308",
    "1.7976931348623157e308", "1.7976931348623159e308",
    "1e400", "-1e400", "1e-400", "-1e-400",
    "1.00000000000000011102230246251565404236316680908203125",
    "1.00000000000000011102230246251565404236316680908203125000000001",
    "1.00000000000000033306690738754696212708950042724609375",
    "18014398509481984.0", "36028797018963968.0",
    "1.448997445238699", "0.14285714285714285",
  };
  for (size_t i = 0; i < sizeof(valid) / sizeof(valid[0]); i++)
    checkParseMatchesStrtod(valid[i]);

  // Exact 2^-1075 halfway tie (rounds to 0.0) vs 2^-1075 + eps (rounds to 2^-1074)
  double d = 0.0;
  const char *halfMin = "2.4703282292062327208828439643411068618252990130716238221279284125033775363510437593264991818081799618989828234772285886546332835517796989819938739800539093906315035659515570226392290858392449105184435931802849936536152500319370457678249219365623669863658480757001585769269903706311928279558551332927834338409351978015531246597263579574622766465272827220056374006485499977096599470454020828166226237857393450736339007967761930577506740176324673600968951340535537458516661134223766678604162159680461914467291840300530057530849048765391711386591646239524912623653881879636239373280423891018672348497668235089863388587925628302755995657524455507255189313690836254779186948667994968324049705821028513185451396213837722826145437693412532098591327667236328125e-324";
  const char *halfMinPlus = "2.47032822920623272088284396434110686182529901307162382212792841250337753635104375932649918180817996189898282347722858865463328355177969898199387398005390939063150356595155702263922908583924491051844359318028499365361525003193704576782492193656236698636584807570015857692699037063119282795585513329278343384093519780155312465972635795746227664652728272200563740064854999770965994704540208281662262378573934507363390079677619305775067401763246736009689513405355374585166611342237666786041621596804619144672918403005300575308490487653917113865916462395249126236538818796362393732804238910186723484976682350898633885879256283027559956575244555072551893136908362547791869486679949683240497058210285131854513962138377228261454376934125320985913276672363281251e-324";
  assert(parseDouble(halfMin, (integer)strlen(halfMin), &d) == Ok);
  assert(d2bits(d) == 0ULL);

  assert(parseDouble(halfMinPlus, (integer)strlen(halfMinPlus), &d) == Ok);
  assert(d2bits(d) == 1ULL);

  // Special values
  assert(parseDouble("Infinity", 8, &d) == Ok && isinf(d) && !signbit(d));
  assert(parseDouble("-Infinity", 9, &d) == Ok && isinf(d) && signbit(d));
  assert(parseDouble("NaN", 3, &d) == Ok && isnan(d));

  // Invalid inputs
  checkParseFails("");
  checkParseFails("-");
  checkParseFails("+");
  checkParseFails(".");
  checkParseFails("1.0e");
  checkParseFails("1.0e+");
  checkParseFails("1.0e-");
  checkParseFails("2.3x");
  checkParseFails("alpha");

  return Ok;
}

static retCode formatDoubleTests() {
  // Shortest exact round-trip (precision == 0)
  checkFormat(0.0, general, 0, False, "0.0");
  checkFormat(-0.0, general, 0, False, "-0.0");
  checkFormat(99.5, general, 0, False, "99.5");
  checkFormat(0.1, general, 0, False, "0.1");
  checkFormat(42.0, general, 0, False, "42.0");
  checkFormat(100.0, general, 0, False, "100.0");
  checkFormat(0.001, general, 0, False, "0.001");
  checkFormat(1.0e-5, general, 0, False, "1.0E-5");
  checkFormat(1.0e16, general, 0, False, "1.0E16");
  checkFormat(3.141592653589793, general, 0, False, "3.141592653589793");
  checkFormat(bits2d(1ULL), general, 0, False, "5.0E-324");
  checkFormat(1.7976931348623157e308, general, 0, False, "1.7976931348623157E308");
  checkFormat(INFINITY, general, 0, False, "Infinity");
  checkFormat(-INFINITY, general, 0, False, "-Infinity");
  checkFormat(NAN, general, 0, False, "NaN");

  // Fixed precision rounding
  checkFormat(99.5, general, 8, False, "99.50000000");
  checkFormat(9.999, fractional, 2, False, "10.00");
  checkFormat(0.006, fractional, 2, False, "0.01");
  checkFormat(0.25, fractional, 1, False, "0.2");
  checkFormat(0.75, fractional, 1, False, "0.8");
  checkFormat(0.0, scientific, 2, False, "0.00E0");

  // Negative precision normalizes to shortest mode; extreme precision stays bounded
  checkFormat(1.23e10, general, -1, False, "12300000000.0");
  checkFormat(1.23e20, general, -1, False, "1.23E20");
  checkFormat(0.123, general, -1, False, "0.123");
  char bigBuf[1024];
  assert(formatDouble(bigBuf, (integer)sizeof(bigBuf), 1.0, scientific, 2000, False) == Ok);
  assert(formatDouble(bigBuf, (integer)sizeof(bigBuf), 1.0, fractional, INT_MAX, False) == Ok);
  assert(formatDouble(bigBuf, (integer)sizeof(bigBuf), 1.0, scientific, INT_MAX, False) == Ok);
  // Small destination buffer stays NUL-terminated on truncation (including Infinity)
  char tinyBuf[16];
  memset(tinyBuf, 'X', sizeof(tinyBuf));
  formatDouble(tinyBuf, (integer)sizeof(tinyBuf), 5.0e-324, fractional, 0, False);
  assert(tinyBuf[sizeof(tinyBuf) - 1] == '\0');
  char tinyInf[6];
  memset(tinyInf, 'X', sizeof(tinyInf));
  formatDouble(tinyInf, (integer)sizeof(tinyInf), -INFINITY, general, 0, False);
  assert(tinyInf[sizeof(tinyInf) - 1] == '\0');
  assert(formatDouble(tinyInf, 0, 1.0, general, 0, False) == Error);

  // formattedFloat with 900 placeholders (> DEC_MAX_DIGITS=800) must not overflow or read uninit
  char longFmt[905];
  longFmt[0] = '9';
  longFmt[1] = '.';
  memset(longFmt + 2, '0', 900);
  longFmt[902] = '\0';
  char fmtOut[1024];
  integer endPos = 0;
  formattedFloat(1.5, fmtOut, &endPos, (integer)sizeof(fmtOut), longFmt, 902);
  endPos = 0;
  assert(formattedFloat(3.5, fmtOut, &endPos, (integer)sizeof(fmtOut), "9.99", 4) == Ok);
  assert(endPos == 4 && memcmp(fmtOut, "3.50", 4) == 0);

  // Extreme exponents in parseDouble
  checkParseMatchesStrtod("1e999999999");
  checkParseMatchesStrtod("1e-999999999");
  checkParseMatchesStrtod("-1e-999999999");
  checkParseMatchesStrtod("0e999999999");

  // INT64_MIN parsing, formatting, and intGCD
  integer parsedMin = 0;
  integer pPos = 0;
  const char *minStr = "-9223372036854775808";
  assert(parseInteger(minStr, &pPos, (integer)strlen(minStr), &parsedMin) == Ok);
  assert(parsedMin == INT64_MIN);
  char iBuf[64];
  integer iLen = int2StrByBase(iBuf, INT64_MIN, 0, 10);
  iBuf[iLen] = '\0';
  assert(strcmp(iBuf, minStr) == 0);
  assert(intGCD(INT64_MIN, 2) == 2);
  assert(intGCD(2, INT64_MIN) == 2);
  assert(intGCD(INT64_MIN, INT64_MIN) == 0);
  assert(intGCD(0, 0) == 0);
  assert(intGCD(-12, 0) == 12);

  // Bigint longComplement / multiCompare / multiMinus / multiTimes edge cases
  multiPo z = multiFromStr("0");
  multiPo m1 = multiFromStr("-1");
  multiPo p5 = multiFromStr("5");
  multiPo m3 = multiFromStr("-3");
  multiPo m2p31 = multiFromStr("-2147483648");
  multiPo p2p31 = multiFromStr("2147483648");
  multiPo m2p63 = multiFromStr("-9223372036854775808");
  multiPo p2p63 = multiFromStr("9223372036854775808");
  assert(multiCompare(z, z) == same);
  assert(multiCompare(m1, z) == smaller);
  assert(multiCompare(z, m1) == bigger);
  assert(multiCompare(m2p31, z) == smaller);
  assert(multiCompare(z, m2p31) == bigger);
  assert(multiCompare(m2p63, z) == smaller);
  assert(multiCompare(multiMinus(z, z), z) == same);
  assert(multiCompare(multiMinus(z, m2p31), p2p31) == same);
  assert(multiCompare(multiMinus(z, m2p63), p2p63) == same);
  assert(multiCompare(multiTimes(p5, m3), multiFromStr("-15")) == same);
  assert(multiCompare(multiTimes(m2p31, m1), p2p31) == same);
  assert(multiCompare(multiTimes(m2p31, m2p31), multiFromStr("4611686018427387904")) == same);
  assert(multiCompare(multiTimes(m2p63, m2p63), multiFromStr("85070591730234615865843651857942052864")) == same);
  multiPo dq = Null, dr = Null;
  assert(multiDivide(&dq, &dr, multiFromStr("10"), m3) == Ok);
  assert(multiCompare(dq, m3) == same && multiCompare(dr, multiFromStr("1")) == same);
  assert(multiDivide(&dq, &dr, multiFromStr("1"), p2p31) == Ok);
  assert(multiCompare(dq, z) == same && multiCompare(dr, multiFromStr("1")) == same);
  // Division by -2^31 (stripped leading 0 sign word) and unsigned quotients with bit 31 set
  assert(multiDivide(&dq, &dr, m2p63, m2p31) == Ok);
  assert(multiCompare(dq, multiFromStr("4294967296")) == same && multiCompare(dr, z) == same);
  assert(multiDivide(&dq, &dr, p2p63, m2p31) == Ok);
  assert(multiCompare(dq, multiFromStr("-4294967296")) == same && multiCompare(dr, z) == same);
  assert(multiDivide(&dq, &dr, multiFromStr("10737418240000000000"), multiFromStr("4294967296")) == Ok);
  assert(multiCompare(dq, multiFromStr("2500000000")) == same && multiCompare(dr, z) == same);
  assert(multiDivide(&dq, &dr, multiFromStr("10737418240000000000"), multiFromStr("-4294967296")) == Ok);
  assert(multiCompare(dq, multiFromStr("-2500000000")) == same && multiCompare(dr, z) == same);
  // Multi-limb Knuth Algorithm D regression cases (qrem+=v1, u==v, 2^95/2^63, 2^64/(2^63+1), 2^63/(2^63+1), D6 add-back)
  assert(multiDivide(&dq, &dr, multiFromStr("39614081238685424723062423552"), multiFromStr("9223372041149743103")) == Ok);
  assert(multiCompare(dq, multiFromStr("4294967292")) == same && multiCompare(dr, multiFromStr("21474836476")) == same);
  assert(multiDivide(&dq, &dr, multiFromStr("9223372041149743103"), multiFromStr("9223372041149743103")) == Ok);
  assert(multiCompare(dq, multiFromStr("1")) == same && multiCompare(dr, z) == same);
  assert(multiDivide(&dq, &dr, multiFromStr("39614081257132168796771975168"), multiFromStr("9223372036854775808")) == Ok);
  assert(multiCompare(dq, multiFromStr("4294967296")) == same && multiCompare(dr, z) == same);
  assert(multiDivide(&dq, &dr, multiFromStr("18446744073709551616"), multiFromStr("9223372036854775809")) == Ok);
  assert(multiCompare(dq, multiFromStr("1")) == same && multiCompare(dr, multiFromStr("9223372036854775807")) == same);
  assert(multiDivide(&dq, &dr, multiFromStr("9223372036854775808"), multiFromStr("9223372036854775809")) == Ok);
  assert(multiCompare(dq, z) == same && multiCompare(dr, multiFromStr("9223372036854775808")) == same);
  assert(multiDivide(&dq, &dr, multiFromStr("170141183420855150456108390845402578944"),
                     multiFromStr("39614081257132168801066942463")) == Ok);
  assert(multiCompare(dq, multiFromStr("4294967294")) == same &&
         multiCompare(dr, multiFromStr("39614081220238680662237773822")) == same);

  return Ok;
}

static retCode roundTripTests() {
  uint64_t state = 0x123456789abcdef0ULL;
  char buf[128];

  for (int i = 0; i < 20000; i++) {
    // xorshift64*
    state ^= state >> 12;
    state ^= state << 25;
    state ^= state >> 27;
    uint64_t bits = state * 2685821657736338717ULL;

    // Force a mix of subnormals and normal exponents
    if (i % 10 == 0)
      bits &= ~(0x7ffULL << 52);
    if (((bits >> 52) & 0x7ffULL) == 0x7ffULL)
      continue;

    double x = bits2d(bits);
    assert(formatDouble(buf, (integer)sizeof(buf), x, general, 0, False) == Ok);

    double y = 0.0;
    assert(parseDouble(buf, (integer)strlen(buf), &y) == Ok);
    assert(d2bits(y) == bits);

    // Also verify strtod agrees bit-for-bit on the formatted output
    char *end = NULL;
    double z = strtod(buf, &end);
    assert(end != NULL && *end == '\0');
    assert(d2bits(z) == bits);
  }
  return Ok;
}

retCode fltTests() {
  tryRet(run_test(parseDoubleTests));
  tryRet(run_test(formatDoubleTests));
  tryRet(run_test(roundTripTests));
  return Ok;
}
