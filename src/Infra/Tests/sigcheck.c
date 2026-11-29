//
// Hand-run checks for src/Infra/signature.c. Not wired into any CMake target;
// build and run it with:
//
//   cc -I src/Headers -I src/Util/Headers -I src/Infra/Headers -I <builddir> \
//      -o /tmp/sigcheck src/Infra/Tests/sigcheck.c \
//      <builddir>/src/Infra/libinfra.a <builddir>/src/Util/libooio.a && /tmp/sigcheck
//
// It covers the shapes nothing in the tree reaches: funSigArity with countCon
// set (no in-tree caller passes True), nested constraints, procedure
// signatures, and showSignature on a named type.
//
#include <stdio.h>
#include <string.h>
#include "signature.h"
#include "ooio.h"
#include "stringBuffer.h"

static int failures = 0;

static void checkArity(const char* what, const char* sig, logical countCon, int32 expect) {
  int32 arity = -1;
  retCode ret = funSigArity(sig, (integer) strlen(sig), countCon, &arity);
  if (ret != Ok || arity != expect) {
    fprintf(stderr,"FAIL %-26s %-26s ret=%d arity=%d want %d\n", what, sig, ret, arity, expect);
    failures++;
  } else
    fprintf(stderr,"ok   %-26s %-26s arity=%d\n", what, sig, arity);
}

static void checkSkip(const char* what, const char* sig) {
  integer pos = 0, len = (integer) strlen(sig);
  retCode ret = skipSig(sig, &pos, len);
  if (ret != Ok || pos != len) {
    fprintf(stderr,"FAIL %-26s %-26s skipSig ret=%d consumed %ld of %ld\n",
           what, sig, ret, (long) pos, (long) len);
    failures++;
  } else
    fprintf(stderr,"ok   %-26s %-26s fully consumed (%ld)\n", what, sig, (long) len);
}

static void checkShow(const char* sig, const char* expect) {
  strBufferPo buf = newStringBuffer();
  integer pos = 0, len = (integer) strlen(sig);
  retCode ret = showSignature(O_IO(buf), sig, &pos, len);
  integer tlen;
  char* text = getTextFromBuffer(buf, &tlen);
  if (ret != Ok || pos != len || (expect != NULL && (tlen != (integer) strlen(expect) || strncmp(text, expect, (size_t) tlen) != 0))) {
    fprintf(stderr,"FAIL show %-21s -> \"%.*s\" (want \"%s\") consumed %ld of %ld\n",
           sig, (int) tlen, text, expect ? expect : "*", (long) pos, (long) len);
    failures++;
  } else
    fprintf(stderr,"ok   show %-21s -> \"%.*s\"\n", sig, (int) tlen, text);
  closeIo(O_IO(buf));
}

static void checkReject(const char* what, const char* sig) {
  integer pos = 0, len = (integer) strlen(sig);
  retCode sret = skipSig(sig, &pos, len);
  strBufferPo buf = newStringBuffer();
  integer spos = 0;
  retCode shret = showSignature(O_IO(buf), sig, &spos, len);
  closeIo(O_IO(buf));
  if (sret == Ok && pos == len) {
    fprintf(stderr,"FAIL reject skip %-20s \"%s\" unexpectedly succeeded\n", what, sig);
    failures++;
  } else if (shret == Ok && spos == len) {
    fprintf(stderr,"FAIL reject show %-20s \"%s\" unexpectedly succeeded\n", what, sig);
    failures++;
  } else
    fprintf(stderr,"ok   reject %-24s \"%s\"\n", what, sig);
}

static void checkReturns(const char* what, const char* sig, int32 expect) {
  int32 count = -1;
  retCode ret = funSigReturns(sig, (integer) strlen(sig), &count);
  if (ret != Ok || count != expect) {
    fprintf(stderr,"FAIL returns %-23s %-26s ret=%d count=%d want %d\n", what, sig, ret, count, expect);
    failures++;
  } else
    fprintf(stderr,"ok   returns %-23s %-26s count=%d\n", what, sig, count);
}

int main(int argc, char** argv) {
  checkSkip("proc", "P(i)");
  checkArity("proc arity", "P(i)", False, 1);
  checkReturns("proc returns", "P(i)", 0);
  checkShow("P(i)", "(integer){}");

  checkSkip("func", "F(ii)i");
  checkArity("func arity", "F(ii)i", False, 2);
  checkReturns("func returns", "F(ii)i", 1);

  checkArity("raises, uncounted", "|F(i)irt'stopped'", False, 1);
  checkArity("raises, counted", "|F(i)irt'stopped'", True, 2);
  checkArity("proc+raises, counted", "|P(i)rt'stopped'", True, 2);
  checkSkip("constrained func", "|F(i)irt'stopped'");
  checkSkip("constrained proc", "|P(i)rt'stopped'");
  checkShow("|P(i)rt'stopped'", "(raises[stopped]) |= (integer){}");
  checkShow("t'myType'", "myType");
  checkShow("|F(i)irt'stopped'", "(raises[stopped]) |= (integer)=>integer");
  checkShow("||F(i)irt'stopped'rt'other'", "(raises[other]) |= (raises[stopped]) |= (integer)=>integer");

  checkArity("raises+raises", "||F(i)irt'stopped'rt'other'", True, 3);
  checkArity("contract+raises", "||F(i)irt'stopped'c'cc'(t'a')()", True, 3);
  checkArity("implicit+raises", "||F(i)irt'stopped'd'nm't'a'", True, 3);
  checkArity("hasField+raises", "||F(i)irt'stopped'at'rec'I{'f'i}{}", True, 3);
  checkSkip("raises+raises", "||F(i)irt'stopped'rt'other'");
  checkSkip("contract+raises", "||F(i)irt'stopped'c'cc'(t'a')()");
  checkSkip("implicit+raises", "||F(i)irt'stopped'd'nm't'a'");
  checkSkip("hasField+raises", "||F(i)irt'stopped'at'rec'I{'f'i}{}");
  checkSkip("hasField star face", "||F(i)irt'stopped'at'rec'I{'f'i}[]");

  // Constrained constraints
  checkArity("constrained con", "|F(s)i|c'coercion'(sk'x')()rt'exception'", True, 2);
  checkArity("constrained con, uncounted", "|F(s)i|c'coercion'(sk'x')()rt'exception'", False, 1);
  checkArity("2-pre constrained con", "|F(s)i||c'coercion'(sk'x')()c'display'(k'x')()rt'exception'", True, 2);
  checkArity("left-nested constrained", "|F(s)i|c'c2'(k'x')()|c'c1'(k'x')()rt'exception'", True, 2);
  checkSkip("constrained con", "|F(s)i|c'coercion'(sk'x')()rt'exception'");
  checkSkip("2-pre constrained con", "|F(s)i||c'coercion'(sk'x')()c'display'(k'x')()rt'exception'");
  checkSkip("left-nested constrained", "|F(s)i|c'c2'(k'x')()|c'c1'(k'x')()rt'exception'");
  checkShow("|F(s)i|c'coercion'(sk'x')()rt'exception'",
            "((raises[exception] |= coercion[string, x%])) |= (string)=>integer");
  checkShow("|F(s)i||c'coercion'(sk'x')()c'display'(k'x')()rt'exception'",
            "((raises[exception] |= (display[x%] |= coercion[string, x%]))) |= (string)=>integer");
  checkShow("|F(s)i|c'c2'(k'x')()|c'c1'(k'x')()rt'exception'",
            "(((raises[exception] |= c1[x%]) |= c2[x%])) |= (string)=>integer");

  // Truncated / malformed inputs
  checkReject("empty", "");
  checkReject("bare bar", "|");
  checkReject("missing constraint", "|F(i)i");
  checkReject("truncated constrained con", "|F(i)i|");
  checkReject("missing pre", "|F(i)i|rt'e'");
  checkReject("unterminated id", "t'abc");
  checkReject("trailing backslash", "t'a\\");
  checkReject("unclosed tuple", "F(ii");

  fprintf(stderr,"\n%s (%d failure%s)\n", failures == 0 ? "ALL OK" : "FAILURES", failures,
         failures == 1 ? "" : "s");
  return failures == 0 ? 0 : 1;
}
