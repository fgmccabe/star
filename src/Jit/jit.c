//
// Created by Francis McCabe on 7/1/20.
//

#include <stdlib.h>
#include "config.h"
#include "codeP.h"
#include "debug.h"
#include "hash.h"
#include "jitP.h"
#include "assem.h"
#include "pkgP.h"
#include "analyseP.h"

logical jitOnLoad = True;

#ifdef TRACEJIT
tracingLevel traceJit = noTracing;
#endif

typedef struct {
  methodPo mtd;
  codeLblPo entryLbl;
  uint32 startOff;
  uint32 endOff;
} PkgMethodEntry;

typedef struct pkg_jit_ {
  assemCtxPo assemCtx;
  hashPo entryLabels; // labelPo -> codeLblPo
} PackageJitContext;

static integer lblPtrHash(void *p) {
  return (integer)((uinteger)p >> 3);
}

static comparison lblPtrCmp(void *p1, void *p2) {
  return p1 == p2 ? same : different;
}

codeLblPo lookupPkgEntryLabel(jitCompPo jit, labelPo tgt) {
  if (jit->pkgJit != Null && jit->pkgJit->entryLabels != Null) {
    return (codeLblPo)hashGet(jit->pkgJit->entryLabels, tgt);
  }
  return Null;
}

assemCtxPo assemCtx(jitCompPo jitCtx) {
  return jitCtx->assemCtx;
}

void verifyJitCtx(jitCompPo jitCtx, integer amnt, integer space) {
  //  check(jitCtx->vTop >= amnt && jitCtx->vTop < NumberOf(jitCtx->vStack) - space, "stack out of bounds");
}

retCode jitPackage(packagePo pkg, arrayPo methods, char* errMsg, integer msgLen) {
  int32 count = arrayCount(methods);
  if (count == 0)
    return Ok;

  assemCtxPo ctx = createCtxWithSize(16384);
  PkgMethodEntry* entries = (PkgMethodEntry*)malloc(sizeof(PkgMethodEntry) * (size_t)count);
  if (entries == Null) {
    discardCtx(ctx);
    strMsg(errMsg, msgLen, "out of memory allocating package JIT table");
    return Error;
  }

  hashPo entryLabels = newHash(count > 16 ? count * 2 : 16, lblPtrHash, lblPtrCmp, Null);

  // Pass 1: pre-create entry labels for all methods in the package.
  for (int32 ix = 0; ix < count; ix++) {
    methodPo mtd = *(methodPo*)nthEntry(methods, ix);
    assert(!hasJit(mtd));
    assert(hashGet(entryLabels, mtdLabel(mtd)) == Null);
    codeLblPo entry = newLabel(ctx);
    entries[ix] = (PkgMethodEntry){.mtd = mtd, .entryLbl = entry, .startOff = 0, .endOff = 0};
    hashPut(entryLabels, mtdLabel(mtd), entry);
  }

  PackageJitContext pkgJit = {.assemCtx = ctx, .entryLabels = entryLabels};
  retCode ret = Ok;

  // Pass 2: lower each method into the shared package buffer.
  for (int32 ix = 0; ret == Ok && ix < count; ix++) {
    methodPo mtd = entries[ix].mtd;
    alignCode(ctx, 16);
    entries[ix].startOff = currentPc(ctx);
    setLabel_(ctx, entries[ix].entryLbl);

    jitCompPo jit = jitContextWithAssem(mtd, ctx, &pkgJit);
    ret = jitInstructions(jit, mtd, defaultArgRegs(), errMsg, msgLen);
    if (ret == Ok) {
      entries[ix].endOff = currentPc(ctx);
    }
    else {
      strMsg(errMsg, msgLen, "error: %S in generating jit code for %A", jit->errMsg, uniStrLen(jit->errMsg),
             mtdLabel(mtd));
    }
    releaseJitContext(jit);
  }

  // Pass 3: allocate executable memory once and bind per-method entry pointers.
  if (ret == Ok) {
    uint32 totalSize = currentPc(ctx);
    uint8* base = (uint8*)createCode(ctx);
    if (pkg != Null) {
      assert(pkg->jitBase == Null);
      pkg->jitBase = base;
      pkg->jitSize = totalSize;
    }
    for (int32 ix = 0; ix < count; ix++) {
      uint32 size = entries[ix].endOff - entries[ix].startOff;
      assert(size > 0);
      setJitCode(entries[ix].mtd, (jittedCode)(base + entries[ix].startOff), size);
      recordMethodJitCode(entries[ix].mtd);
    }
    rebalanceCodeTree();
  }

  eraseHash(entryLabels);
  discardCtx(ctx);
  free(entries);
  return ret;
}

retCode jitSpecialMethod(methodPo mtd, char* errMsg, integer msgLen) {
  if (!hasJit(mtd)) {
    jitCompPo jit = jitContext(mtd);

    retCode ret = jitInstructions(jit, mtd, emptyRegSet(), errMsg, msgLen);

    if (ret == Ok) {
      assemCtxPo ctx = jit->assemCtx;
      ret = setJitCode(mtd, createCode(ctx), currentPc(ctx));
    }
    else
      strMsg(errMsg, msgLen, "error: %S in generating jit code for %A", jit->errMsg, uniStrLen(jit->errMsg),
             mtdLabel(mtd));

    clearJitContext(jit);
    recordMethodCode(mtd);
#ifndef NOJIT
    recordMethodJitCode(mtd);
#endif

    return ret;
  }
  return Ok;
}
