//
// Created by Francis McCabe on 4/1/20.
//

#include "formioP.h"
#include "jit.h"
#include "lowerP.h"
#include "jitP.h"

static poolPo contextPool = Null;

void initJit() {
  if (contextPool == Null) {
    contextPool = newPool(sizeof(JitCompilerContext), 8);

    reinstallMsgProc('X', showStackSlot);
    installMsgProc('V', showLocalVar);
  }
}

jitCompPo jitContextWithAssem(methodPo mtd, assemCtxPo ctx, pkgJitPo pkgJit) {
  jitCompPo jitComp = (jitCompPo) allocPool(contextPool);

  jitComp->mtd = mtd;
  jitComp->assemCtx = ctx;
  jitComp->pkgJit = pkgJit;
  jitComp->freeRegs = defltAvailRegSet();
  jitComp->minOffset = -stackDelta(mtd);
  jitComp->maxOffset = mtdArity(mtd);
  jitComp->lclCnt = lclCount(mtd);
  jitComp->arity = mtdArity(mtd);

  jitComp->errMsg[0] = '\0';
  jitComp->failed = False;

  return jitComp;
}

jitCompPo jitContext(methodPo mtd) {
  return jitContextWithAssem(mtd, createCtx(), Null);
}

void releaseJitContext(jitCompPo jit) {
  freePool(contextPool, jit);
}

void clearJitContext(jitCompPo jit) {
  discardCtx(jit->assemCtx);
  freePool(contextPool, jit);
}

mcRegister findFreeReg(jitCompPo jit) {
  mcRegister rg = nxtAvailReg(jit->freeRegs);
  check(rg!=XZR, "no available registers");
  if (rg != XZR)
    jit->freeRegs = dropReg(jit->freeRegs, rg);
  return rg;
}

void reserveReg(jitCompPo jit, mcRegister rg) {
  if (isRegInMap(jit->freeRegs, rg)) {
    jit->freeRegs = dropReg(jit->freeRegs, rg);
    return;
  }
  check(False, "Could not reserve register");
}

void releaseReg(jitCompPo jit, mcRegister rg) {
  check(rg != XZR, "cannot release XZR");
  if (rg != XZR)
    jit->freeRegs = freeReg(jit->freeRegs, rg);
}

logical haveFreeReg(jitCompPo jit) {
  return jit->freeRegs != emptyRegSet();
}

void resetRegMap(jitCompPo jit, registerMap defaultRegs) {
  jit->freeRegs = defaultRegs;
}
