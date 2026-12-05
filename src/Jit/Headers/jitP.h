//
// Created by Francis McCabe on 4/1/20.
//

#ifndef STAR_JITP_H
#define STAR_JITP_H

#include <config.h>
#include "jit.h"
#include "macros.h"
#include "code.h"
#include "infra.h"

typedef struct pkg_jit_ *pkgJitPo;

typedef struct jit_compiler_ {
  methodPo mtd;
  int32 arity;
  int32 lclCnt;
  registerMap freeRegs;
  assemCtxPo assemCtx;
  pkgJitPo pkgJit;
  int32 minOffset;
  int32 maxOffset;
  char errMsg[MAXLINE];
  logical failed;
} JitCompilerContext;

assemCtxPo assemCtx(jitCompPo jitCtx);

jitCompPo jitContext(methodPo mtd);
jitCompPo jitContextWithAssem(methodPo mtd, assemCtxPo ctx, pkgJitPo pkgJit);
void clearJitContext(jitCompPo ctx);
void releaseJitContext(jitCompPo ctx);
codeLblPo lookupPkgEntryLabel(jitCompPo jit, labelPo tgt);

jittedCode createCode(assemCtxPo ctx);

void verifyJitCtx(jitCompPo jitCtx, integer amnt, integer space);

void reserveReg(jitCompPo jit, mcRegister rg);
mcRegister findFreeReg(jitCompPo jit);
void releaseReg(jitCompPo jit, mcRegister rg);
logical haveFreeReg(jitCompPo jit);
void resetRegMap(jitCompPo jit, registerMap defaultRegs);

logical isByte(int64 x);
logical isI32(int64 x);

registerMap defaultArgRegs();

retCode jitInstructions(jitCompPo jitCtx, methodPo mtd, registerMap argRegisters, char *errMsg, integer msgLen);

#endif //STAR_JITP_H
