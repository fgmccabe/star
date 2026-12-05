//
// Created by Francis McCabe on 1/15/18.
//

#include <heapP.h>
#include "codeP.h"
#include <assert.h>
#include <stdlib.h>

#include "abort.h"
#include "analyse.h"
#include "analyseP.h"
#include "arith.h"
#include "quick.h"
#include "disass.h"
#include "pkgP.h"
#include "strings.h"
#include "tree.h"
#include "verify.h"

static poolPo pkgPool;
static poolPo mtdPool;
static poolPo indexPool;
static hashPo packages;

static long mtdSize(builtinClassPo cl, termPo o);
static termPo mtdCopy(builtinClassPo cl, termPo dst, termPo src);
static retCode mtdScan(termHelper helper, void* c, termPo o);
static logical mtdCmp(builtinClassPo cl, termPo o1, termPo o2);
static integer mtdHash(builtinClassPo cl, termPo o);
static retCode mtdDisp(ioPo out, termPo t, integer precision, integer depth, logical alt);
static termPo codeFinalizer(builtinClassPo class, termPo o);

BuiltinTerm MethodClass = {
  .special = {0, 0},
  .sizeFun = mtdSize,
  .copyFun = mtdCopy,
  .scanFun = mtdScan,
  .finalizer = codeFinalizer,
  .compFun = mtdCmp,
  .hashFun = mtdHash,
  .dispFun = mtdDisp
};

builtinClassPo methodClass = &MethodClass;
int32 methodIndex;

static retCode delPkg(packagePo pkg, packagePo p);
static integer pkHash(packagePo pkg);
static comparison compPk(packagePo p1, packagePo p2);

logical profileCalls = False;

static treePo codeIndex;

typedef struct code_index_ {
  uinteger lowerBound;
  uinteger upperBound;
  methodPo mtd;
} LocIndexRecord, *locIndexPo;

static comparison indexCode(void* l, void* r) {
  locIndexPo lx = (locIndexPo)l;
  locIndexPo rx = (locIndexPo)r;

  if (lx->upperBound <= rx->lowerBound)
    return smaller;
  else if (rx->upperBound <= lx->lowerBound)
    return bigger;
  else if (lx->lowerBound >= rx->lowerBound && lx->upperBound <= rx->upperBound)
    return same;
  else
    return different;
}

static void recordCode(methodPo mtd, uinteger lower, uinteger upper) {
  locIndexPo indexEntry = (locIndexPo)allocPool(indexPool);

  indexEntry->lowerBound = lower;
  indexEntry->upperBound = upper;
  indexEntry->mtd = mtd;

  assert(indexEntry->lowerBound <= indexEntry->upperBound);

  treePut(codeIndex, indexEntry, indexEntry);
}

void recordMethodCode(methodPo mtd) {
  recordCode(mtd, (uinteger)(entryPoint(mtd)), (uinteger)(entryPoint(mtd) + codeSize(mtd)));
}

#ifndef NOJIT
void recordMethodJitCode(methodPo mtd) {
  recordCode(mtd, (uinteger)mtd->jit.code, (uinteger)mtd->jit.code + mtd->jit.codeSize);
}

static retCode dumpJitMapEntry(void *n, void *r, void *c) {
  locIndexPo entry = (locIndexPo)r;
  ioPo out = (ioPo)c;
  if (entry->mtd != Null && hasJit(entry->mtd))
    return outMsg(out, "%lx %lx %A\n", entry->lowerBound, entry->upperBound, entry->mtd->lbl);
  return Ok;
}

retCode dumpJitMap(char *path) {
  ioPo out = openOutFile(path, utf8Encoding);
  if (out == Null)
    return Error;
  retCode ret = processTree(dumpJitMapEntry, codeIndex, out);
  closeIo(out);
  return ret;
}
#endif

void bumpCallCount(methodPo mtd) {
  mtd->callCount++;
}

static retCode dumpCallCountEntry(void *n, void *r, void *c) {
  locIndexPo entry = (locIndexPo)r;
  ioPo out = (ioPo)c;
  methodPo mtd = entry->mtd;

  // Each method has exactly one bytecode-range entry in the tree (plus an optional, separate
  // jit-range entry); key off the bytecode range so a jitted method isn't reported twice.
  if (mtd != Null && mtd->callCount > 0 && entry->lowerBound == (uinteger)entryPoint(mtd))
    return outMsg(out, "%ld %A\n", mtd->callCount, mtd->lbl);
  return Ok;
}

retCode dumpCallCounts(char *path) {
  ioPo out = openOutFile(path, utf8Encoding);
  if (out == Null)
    return Error;
  retCode ret = processTree(dumpCallCountEntry, codeIndex, out);
  closeIo(out);
  return ret;
}

void rebalanceCodeTree() {
  rebalanceTree(codeIndex);
}

methodPo locateMethod(uinteger pc) {
  LocIndexRecord test = {.lowerBound = pc, .upperBound = pc + 1};
  locIndexPo entry = treeGet(codeIndex, &test);
  if (entry != Null)
    return entry->mtd;
  return Null;
}

void initCode() {
  MethodClass.special.lblIndex = specialIndex;
  methodIndex = standardIndex(methodClass);

  pkgPool = newPool(sizeof(PackageRec), 16);
  mtdPool = newPool(sizeof(MethodRec), 4096);
  indexPool = newPool(sizeof(LocIndexRecord), 4096);

  codeIndex = newTree(indexCode, Null);

  packages = newHash(16, (hashFun)pkHash, (compFun)compPk, (destFun)delPkg);
}

extern methodPo C_MTD(termPo t) {
  assert(hasIndex(t, methodIndex));
  return (methodPo)t;
}

long mtdSize(builtinClassPo cl, termPo o) {
  return MtdCellCount;
}

termPo mtdCopy(builtinClassPo cl, termPo dst, termPo src) {
  syserr("Should not be scanning code objects");
  methodPo si = C_MTD(src);
  methodPo di = (methodPo)dst;
  *di = *si;

  return ((termPo)di) + mtdSize(cl, src);
}

retCode mtdScan(termHelper helper, void* c, termPo o) {
  syserr("Should not be scanning code objects");
  methodPo mtd = C_MTD(o);

  helper((ptrPo)&mtd->lbl, c);

  return Ok;
}

retCode scanMethod(methodPo mtd, termHelper helper, void* cl) {
  return Ok;
}

void markMethod(methodPo mtd, gcSupportPo G) {}

termPo codeFinalizer(builtinClassPo class, termPo o) {
  methodPo mtd = C_MTD(o);
  if (mtd->instructions != Null) {
    free(mtd->instructions);
    mtd->instructions = Null;
  }

  return ((termPo)o) + mtdSize(class, o);
}

logical mtdCmp(builtinClassPo cl, termPo o1, termPo o2) {
  return (logical)(o1 == o2);
}

integer mtdHash(builtinClassPo cl, termPo o) {
  return hash61((integer)o);
}

retCode mtdDisp(ioPo out, termPo t, integer precision, integer depth, logical alt) {
  methodPo mtd = C_MTD(t);
  return outMsg(out, "%%%A", mtd->lbl);
}

labelPo mtdLabel(methodPo mtd) {
  return mtd->lbl;
}

logical mtdHasName(methodPo mtd, char* name) {
  return uniIsLit(lblName(mtdLabel(mtd)), name);
}

int32 stackDelta(methodPo mtd) {
  assert(mtd != Null);
  return mtd->stackDelta + mtd->lclcnt;
}

logical validPC(methodPo mtd, ssaInsPo pc) {
  return (logical)(pc >= mtd->instructions && pc < &mtd->instructions[mtd->insCount]);
}

int32 codeOffset(methodPo mtd, ssaInsPo pc) {
  ssaInsPo instructions = mtd->instructions;
  if (pc >= instructions && pc < instructions + mtd->insCount) {
    return (int32)(pc - instructions);
  }
#ifndef NOJIT
  void* address = pc;
  void* jitCode = (void*)mtd->jit.code;
  if (address >= jitCode && address < jitCode + mtd->jit.codeSize)
    return (int32)(address - jitCode);
#endif
  return -1;
}

retCode showMtdLbl(ioPo f, void* data, long depth, long precision, logical alt) {
  return mtdDisp(f, (termPo)data, precision, depth, alt);
}

void showMethodCode(ioPo out, char* msg, methodPo mtd) {
  ssaInsPo pc = entryPoint(mtd);
  ssaInsPo last = entryPoint(mtd) + codeSize(mtd);

  outMsg(out, "%s %A\n", msg, mtdLabel(mtd));
  outMsg(out, "%d locals\n", lclCount(mtd));

  while (pc < last) {
    pc = showIns(out, mtd, NULL, pc);
    outMsg(out, "\n");
  }
  flushOut();
}

int32 lclCount(methodPo mtd) {
  return mtd->lclcnt;
}

#ifndef NOJIT
logical hasJitCode(methodPo mtd) {
  return (logical)(mtd->jit.code != Null);
}
#endif

packagePo loadedPackage(const char* package) {
  return (packagePo)hashGet(packages, (void*)package);
}

logical isLoadedPackage(packagePo pkg) {
  packagePo lcl = loadedPackage(pkg->packageName);
  if (lcl != Null) {
    return compatiblePkg(pkg, lcl);
  }
  else
    return False;
}

packagePo createPkg(char* name, char* version) {
  packagePo pkg = (packagePo)allocPool(pkgPool);
  uniCpy((char*)&pkg->packageName, NumberOf(pkg->packageName), name);
  uniCpy((char*)&pkg->version, NumberOf(pkg->version), version);
  pkg->jitBase = Null;
  pkg->jitSize = 0;
  hashPut(packages, pkg, pkg);
  return pkg;
}

retCode delPkg(packagePo pkg, packagePo p) {
  freePool(pkgPool, p);
  return Ok;
}

char* loadedVersion(char* package) {
  packagePo pkg = loadedPackage(package);

  if (pkg != NULL)
    return (char*)&pkg->version;

  return NULL;
}

integer pkHash(packagePo pkg) {
  return uniHash(pkg->packageName);
}

comparison compPk(packagePo p1, packagePo p2) {
  return uniCmp(p1->packageName, p2->packageName);
}

packagePo markLoaded(char* package, char* version) {
  packagePo pkg = loadedPackage(package);

  if (pkg != NULL) {
    if (!compatiblVersion((char*)&pkg->version, version))
      return Null;
    else
      return pkg;
  }
  else
    return createPkg(package, version);
}

int32 mtdArity(methodPo mtd) {
  return lblArity(mtd->lbl);
}

int32 codeSize(methodPo mtd) {
  return mtd->insCount;
}

int32 mtdTryDepth(methodPo mtd) {
  return mtd->tryDepth;
}

int32 mtdMaxCallArgs(methodPo mtd) {
  return mtd->maxCallArgs;
}

methodPo defineMtd(int32 insCount, ssaInsPo instructions, int32 lclCount, int32 tryDepth,
                   int32 maxCallArgs, int32 stackLimit, labelPo lbl) {
  int root = gcAddRoot((ptrPo)&lbl);

  methodPo mtd = (methodPo)allocPool(mtdPool);

  mtd->clss.lblIndex = methodIndex;
  mtd->clss.space = FIVEAS;
  mtd->insCount = insCount;
  mtd->instructions = instructions;
#ifndef NOJIT
  mtd->jit.code = Null;
  mtd->jit.codeSize = 0;
#endif
  mtd->lbl = lbl;
  mtd->lclcnt = lclCount;
  mtd->tryDepth = tryDepth;
  mtd->maxCallArgs = maxCallArgs;
  mtd->stackDelta = stackLimit;
  mtd->callCount = 0;

  lbl->mtd = mtd;

  gcReleaseRoot(root);

  return mtd;
}

labelPo specialMethod(const char* name, int32 arity, int32 insCx, ssaInsPo instructions, int32 lcls, int32 stkLimit) {
  labelPo lbl = declareLbl(name, arity, 0);

  methodPo mtd = defineMtd(insCx, instructions, lcls, 0, 0, stkLimit, lbl);

#ifndef NOJIT
  char errMsg[MAXLINE];
  retCode ret = jitSpecialMethod(mtd, errMsg, NumberOf(errMsg));
  if (ret != Ok) {
    char msg[MAX_SYMB_LEN];
    strMsg(msg,NumberOf(msg), "could not generate jit code for special method %A,\nbecause %s", lbl, errMsg);
    syserr(msg);
  }
#endif

  return lbl;
}

#ifndef NOJIT
retCode setJitCode(methodPo mtd, jittedCode code, uint32 codeSize) {
  assert(!hasJit(mtd));
  mtd->jit.code = code;
  mtd->jit.codeSize = codeSize;
  return Ok;
}
#endif
