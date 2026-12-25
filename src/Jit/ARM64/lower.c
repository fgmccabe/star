//
// Created by Francis McCabe on 7/9/20.
//
#include <config.h>
#include "engineOptions.h"
#include "analyseP.h"
#include "cellP.h"
#include "lowerP.h"
#include "stackP.h"
#include "singleP.h"
#include "globalsP.h"
#include "constantsP.h"
#include "jitP.h"
#include "closureP.h"
#include "debug.h"
#include "engineP.h"
#include "abort.h"
#include "arithmetic.h"
#include "arithP.h"
#include "debugP.h"
#include "errorCodes.h"
#include "formioP.h"
#include "shuffle.h"
#include "sort.h"
#include "disass.h"
#include "labels.h"
#include "normalP.h"

/* Lower Star VM code to Arm64 code */
/*
* X0-X7 = argument registers & scratch registers
* X8-X9, X11 = temporary registers
* X10 = return value (RTV)
* X12 = Constants vector
* AG = X13 = args pointer
* STK = X14 = current stack structure pointer
* X15 = current process structure
* X16-X17 = intra procedure call scratch registers
* X18 = platform register
* X19-X28 = callee saved registers
* FP = X29 = frame pointer
* LR = X30 = link register
* SP = X31 = system stack pointer
* We only use the SP register when entering C calls.
*/

static retCode jitBlock(blockPo block, codeGenPo state, ssaInsPo code, int32 from, int32 endPc);

static void pushFrme(codeGenPo state, int32 pc, int32 argOffset, armReg tmp);
static void emitCallInvoke(codeGenPo state, int32 pc, int32 nextPc, int32 key, int32 argPnt);
static void emitTCallInvoke(codeGenPo state, int32 pc, int32 key, int32 tgtOff);
static void emitOCallInvoke(codeGenPo state, int32 pc, int32 nextPc, armReg lamReg, int32 argPnt);
static void emitTOCallInvoke(codeGenPo state, int32 pc, armReg lamReg, int32 tgtOff);
static void allocSmallStruct(codeGenPo state, int32 pc, int32 livePc, int32 index, integer amnt);
static void allocUnary(codeGenPo state, int32 pc, int32 livePc, int32 index, localVarPo arg);
static void allocBinary(codeGenPo state, int32 pc, int32 livePc, int32 index, localVarPo left, localVarPo right);

typedef void (*aluBinOpFn)(uint1 w, armReg Rd, armReg Rn, FlexOp S2, assemCtxPo ctx);
typedef void (*fpBinOpFn)(Precision p, fpReg Rd, fpReg Rn, fpReg Rm, assemCtxPo ctx);

static void mulFlex_(uint1 w, armReg Rd, armReg Rn, FlexOp S2, assemCtxPo ctx);

static void binaryIntOp(codeGenPo state, int32 pc, int32 nextPc, int32 dstOx, int32 leftOx, int32 rightOx,
                        aluBinOpFn op);
static void binaryIntAddSub(codeGenPo state, int32 pc, int32 nextPc, int32 dstOx, int32 leftOx, int32 rightOx,
                            logical isSub);

typedef enum {
  tagNone,   // AND, OR: tag bits combine to intTg on their own
  tagOrOne   // XOR: tag bits cancel to 0; or intTg back in
} tagFixup;

static void binaryIntBitwise(codeGenPo state, int32 pc, int32 nextPc, int32 dstOx, int32 leftOx, int32 rightOx,
                             aluBinOpFn op, tagFixup fixup);
static void binaryIntCompare(codeGenPo state, int32 pc, int32 dstOx, int32 leftOx, int32 rightOx, armCond cond);
static void binaryCharCompare(codeGenPo state, int32 pc, int32 dstOx, int32 leftOx, int32 rightOx, armCond cond);
static void binaryFloatOp(codeGenPo state, int32 pc, int32 nextPc, int32 dstOx, int32 leftOx, int32 rightOx,
                          fpBinOpFn op);
static void binaryFloatCompare(codeGenPo state, int32 pc, int32 dstOx, int32 leftOx, int32 rightOx, armCond cond);

static retCode handleBreakTable(codeGenPo state, ssaInsPo code, blockPo block, int32 pc, int32 limit);
static void mkFloat(codeGenPo state, int32 pc, int32 livePc, fpReg dx);
static void populateLocals(codeGenPo state, int32 arity, registerMap registerArgs);
static int32 operand(codeGenPo state, int32 pc, int32 ox);
static FlexOp localFlex(codeGenPo state, int32 pc, int32 vrNo);
static FlexOp sourceOperandFlex(codeGenPo state, int32 pc, int32 ax);
static localVarPo operandVar(codeGenPo state, int32 pc, int32 ax);
static int32 loadArguments(codeGenPo state, int32 livePc, int32 argBase, int32 arity);
static int32 loadLambdaArguments(codeGenPo state, int32 livePc, int32 argBase, int32 arity, armReg lamReg);
static int32 loadEscapeArguments(codeGenPo state, int32 pc, int32 livePc, int32 arity, int32 argBase);
static void dropArguments(codeGenPo state, int32 pc);
static int32 overrideArguments(codeGenPo state, registerMap argRegs, int32 argPc, int32 arity);
static void adjustAG(codeGenPo state, int32 pc, int32 tgtOff, armReg tmp);
static localVarPo findPhiVariable(codeGenPo state, int32 pc, int32 vrNo);
static void storeVar(codeGenPo state, int32 pc, FlexOp val, localVarPo var);
static FlexOp varSrc(codeGenPo state, int32 pc, localVarPo var);

static void srcHasIndex(codeGenPo state, int32 pc, FlexOp src, int32 index);

static void retireExpiredVars(codeGenPo state, int32 pc);
static logical registerInUse(codeGenPo state, FlexOp src);

#define opand(ox) operand(state, pc, (ox))

// Unwind divide-by-zero via X17 so no register from freeRegs is needed.
static void unwindDivZero(codeGenPo state, int32 pc, int32 livePc, int32 tokVar) {
  jitCompPo jit = state->jit;
  assemCtxPo ctx = assemCtx(jit);

  SaveFrameState(state);
  loadRegister(state, X17, localFlex(state, pc, tokVar));
  invokeIntrinsic(state, pc, livePc, (runtimeFn)jitUnwindTry, 3,
                  (FlexOp[]){RG(PR), RG(X17), constantFlex(divZeroIndex)}, True, 1, (FlexOp[]){RG(RTV)});
  ldr(X16, OF(STK, OffsetOf(StackRecord, pc)));
  br(X16);
  RestoreFrameState(state);
}

retCode jitInstructions(jitCompPo jit, methodPo mtd, registerMap argRegisters, char* errMsg, integer msgLen) {
#ifdef TRACEJIT
  if (traceJit > noTracing) {
    showMethodCode(logFile, "Jit method", mtd);
  }
#endif

  AnalysisRecord analysis;

  retCode ret;
  if ((ret = analyseMethod(mtd, &analysis)) == Ok) {
    int32 numSlots = slotCount(&analysis);
    int32 arity = mtdArity(mtd);
    LocalVar locals[numSlots];
    logical voided[numSlots];

    CodeGenState state = {
      .mtd = mtd, .code = entryPoint(mtd), .analysis = &analysis, .locals = locals, .numLocals = numSlots,
      .jit = jit, .voided = voided, .argMark = numSlots - arity
    };

    populateLocals(&state, arity, argRegisters);

    JitBlock block = {
      .startPc = 0, .endPc = codeSize(mtd),
      .breakLbl = Null, .loopLbl = Null,
      .parent = Null, .phiCnt = 0, .phiVars = Null
    };

    if (lineDebugging != noTracing) {
      assemCtxPo ctx = assemCtx(jit);
      str(LR, OF(FP, OffsetOf(StackFrame, link) - (int32)sizeof(StackFrame)));
    }

    if (profileCalls) {
      // Bump mtd->callCount directly -- too early in the method for invokeIntrinsic's
      // live-variable machinery, which isn't set up until jitBlock starts running. X16/X17
      // are the ARM64 PCS scratch registers, never used to pass arguments, so this is safe
      // to splice in ahead of the method body without disturbing the just-populated args.
      assemCtxPo ctx = assemCtx(jit);
      mov(X16, IM((integer)&mtd->callCount));
      ldr(X17, OF(X16, 0));
      add(X17, X17, IM(1));
      str(X17, OF(X16, 0));
    }

    ret = jitBlock(&block, &state, entryPoint(mtd), 0, codeSize(mtd));
  }

  tearDownAnalysis(&analysis);
  return ret;
}

retCode jitBlock(blockPo block, codeGenPo state, ssaInsPo code, int32 from, int32 endPc) {
  retCode ret = Ok;
  jitCompPo jit = state->jit;
  assemCtxPo ctx = assemCtx(jit);

#ifdef TRACEJIT
  if (traceJit >= generalTracing) {
    outMsg(logFile, "Jit block %d -> %d\n%_", from, endPc);
  }
#endif
  for (int32 pc = from; ret == Ok && pc < endPc;) {
    retireExpiredVars(state, pc);
    verifyState(state, pc);
#ifdef TRACEJIT
    if (traceJit >= detailedTracing) {
      dumpState(state, pc);
    }
    if (traceJit >= generalTracing) {
      showIns(logFile, state->mtd, Null, &code[pc]);
      outMsg(logFile, "\n%_");
    }
#endif
    switch (code[pc].op.op) {
    case sHalt: {
      // Stop execution
      int32 insSize = 2;
      FlexOp src = localFlex(state, pc, opand(1));

      armReg vl = findARegister(state, pc);
      loadRegister(state, vl, src);
      getIntVal(jit, vl);
      invokeIntrinsic(state, pc, pc + insSize, (runtimeFn)star_exit, 1, (FlexOp[]){RG(vl)}, False, 0,
                      (FlexOp[]){});
      pc += insSize;
      continue;
    }
    case sAbort: {
      // abort with message
      int32 insSize = 3;
      armReg loc = findARegister(state, pc);
      adr(loc, here());
      str(loc, OF(STK,OffsetOf(StackRecord,pc)));
      loadConstant(jit, opand(1), loc);
      armReg vl = findARegister(state, pc);
      loadRegister(state, vl, sourceOperandFlex(state, pc, 2));
      invokeIntrinsic(state, pc, pc + insSize, (runtimeFn)abort_star, 3, (FlexOp[]){RG(PR), RG(loc), RG(vl)},
                      False, 0, (FlexOp[]){});
      releaseReg(jit, loc);
      releaseReg(jit, vl);
      pc += insSize;
      continue;
    }
    case sCall: {
      int32 insSize = opand(2) + 3;
      int32 key = opand(1);
      int32 arity = lblArity(C_LBL(getConstant(key)));
      int32 nextPc = pc + insSize;

      int32 argPnt = loadArguments(state, nextPc, pc + 3, arity);
      emitCallInvoke(state, pc, nextPc, key, argPnt);
      pc = nextPc;
      continue;
    }
    case sOCall: {
      int32 numArgs = opand(2);
      int32 insSize = numArgs + 3;
      int32 nextPc = pc + insSize;
      FlexOp lam = sourceOperandFlex(state, pc, 1); // Pick up the closure
      armReg lamReg = X17;
      loadRegister(state, lamReg, lam);

      codeLblPo haveMtd = newLabel(ctx);
      srcHasIndex(state, pc, RG(lamReg), closureIndex);
      beq(haveMtd);
      bailOut(state, pc, undefinedCode);

      bind(haveMtd);
      int32 argPnt = loadLambdaArguments(state, nextPc, pc + 3, numArgs + 1, lamReg);
      emitOCallInvoke(state, pc, nextPc, lamReg, argPnt);
      pc = nextPc;
      continue;
    }
    case sTCall: {
      int32 insSize = opand(2) + 3;
      int32 nextPc = pc + insSize;
      int32 key = opand(1);
      labelPo tgt = C_LBL(getConstant(key));
      int32 arity = lblArity(tgt);

      int32 argPc = pc + 3;
      int32 tgtOff = overrideArguments(state, defaultArgRegs(), argPc, arity);

      emitTCallInvoke(state, pc, key, tgtOff);
      pc = nextPc;
      continue;
    }
    case sTOCall: {
      int32 insSize = opand(2) + 3;
      int32 numArgs = opand(2);
      int32 argPc = pc + 3;
      int32 nextPc = pc + insSize;
      armReg lamReg = X16;
      FlexOp lam = sourceOperandFlex(state, pc, 1); // Pick up the closure
      loadRegister(state, lamReg, lam);

      codeLblPo haveMtd = newLabel(ctx);
      srcHasIndex(state, pc, RG(lamReg), closureIndex);
      beq(haveMtd);
      bailOut(state, pc, undefinedCode);

      bind(haveMtd);
      int32 tgtOff = overrideArguments(state, lambdaArgRegs(), argPc, numArgs) - 1;

      ldr(X0, OF(lamReg, OffsetOf(ClosureRecord, free)));
      if (lineDebugging != noTracing) {
        store(ctx, X0, AG, tgtOff * pointerSize, fixedRegSet(X17));
      }
      emitTOCallInvoke(state, pc, lamReg, tgtOff);
      pc = nextPc;
      continue;
    }
    case sEscape: {
      int32 escNo = opand(1);
      int32 dstVar = opand(2);
      int32 arity = opand(3);
      int32 insSize = arity + 4;
      int32 nextPc = pc + insSize;
      escapePo esc = getEscape(escNo);
      assert(arity == escapeArity(esc));

      int32 tgtOff = loadEscapeArguments(state, pc, nextPc, arity, pc + 4);
      stashEngineState(state->jit, tgtOff, fixedRegSet(X16));
      registerMap saveMap = criticalRegs();
      saveRegisters(ctx, saveMap);
      mov(X16, IM((integer)escapeCode(esc)));
      blr(X16);
      mov(X16, RG(X0));
      mov(RTV, RG(X1));
      restoreRegisters(ctx, saveMap);
      loadCGlobal(ctx, CO, &constAnts);
      unstashEngineState(state->jit);
      dropArguments(state, nextPc);

      codeLblPo escOk = newLabel(ctx);
      cbz_w(X16, escOk);
      bailOut(state, pc, unhandledExceptionCode);

      bind(escOk);
      localVarPo tgt = localTarget(state, nextPc, dstVar);
      storeVar(state, nextPc, RG(RTV), tgt);

      pc = nextPc;
      continue;
    }
    case sEscapeX: {
      int32 escNo = opand(1);
      int32 tokVar = opand(2);
      int32 dstVar = opand(3);
      int32 arity = opand(4);
      int32 insSize = arity + 5;
      int32 nextPc = pc + insSize;
      escapePo esc = getEscape(escNo);
      assert(arity == escapeArity(esc));

      // Save tagged try token across the C call.
      loadRegister(state, X17, localFlex(state, pc, tokVar));
      stp(X17, XZR, PRX(SP, -16));

      int32 tgtOff = loadEscapeArguments(state, pc, nextPc, arity, pc + 5);
      stashEngineState(state->jit, tgtOff, fixedRegSet(X16));
      registerMap saveMap = criticalRegs();
      saveRegisters(ctx, saveMap);
      mov(X16, IM((integer)escapeCode(esc)));
      blr(X16);
      mov(X16, RG(X0));
      mov(RTV, RG(X1));
      restoreRegisters(ctx, saveMap);
      ldp(X17, X0, PSX(SP, 16));
      loadCGlobal(ctx, CO, &constAnts);
      unstashEngineState(state->jit);
      dropArguments(state, nextPc);

      codeLblPo escOk = newLabel(ctx);
      cbz_w(X16, escOk);
      {
        SaveFrameState(state);
        invokeIntrinsic(state, nextPc, nextPc, (runtimeFn)jitUnwindTry, 3,
                        (FlexOp[]){RG(PR), RG(X17), RG(RTV)}, True, 1, (FlexOp[]){RG(RTV)});
        ldr(X16, OF(STK, OffsetOf(StackRecord, pc)));
        br(X16);
        RestoreFrameState(state);
      }

      bind(escOk);
      localVarPo tgt = localTarget(state, nextPc, dstVar);
      storeVar(state, nextPc, RG(RTV), tgt);

      pc = nextPc;
      continue;
    }
    case sEntry: {
      int32 nextPc = pc + 3;
      if (lineDebugging == noTracing) {
        str(LR, OF(FP, OffsetOf(StackFrame, link) - (int32)sizeof(StackFrame)));
      }
      // if (mtdHasName(state->mtd, "test.bg@fact")) {
      //   installBkPt(state, pc);
      // }
      flushArguments(state, nextPc);
      stackCheck(state, pc, opand(1), opand(2));
      int32 arity = mtdArity(state->mtd);
      int32 frameSize = state->numLocals - arity;
      voidOutFrameLocals(state, nextPc, -frameSize, state->jit->freeRegs);
      pc = nextPc;
      continue;
    }
    case sRSP: {
      int32 insSize = 2;
      localVarPo tgt = localTarget(state, pc, opand(1));
      storeVar(state, pc, RG(RTV), tgt);

      if (!registerInUse(state, RG(RTV)) && !isRegInMap(jit->freeRegs, RTV))
        releaseReg(jit, RTV);
      pc += insSize;
      continue;
    }
    case sRet: {
      int32 insSize = 2;
      FlexOp vl = sourceOperandFlex(state, pc, 1); // Pick up the result variable
      loadRegister(state, RTV, vl);

      // Restore caller args & link from top CallFrame, then pop it.
      ldr(AG, OF(FP, OffsetOf(StackFrame, args) - (int32)sizeof(StackFrame)));
      ldr(X16, OF(FP, OffsetOf(StackFrame, link) - (int32)sizeof(StackFrame)));
      sub(FP, FP, IM(sizeof(StackFrame)));
      br(X16);

      pc += insSize;
      continue;
    }
    case sRtn: {
      int32 insSize = 1;

      ldr(AG, OF(FP, OffsetOf(StackFrame, args) - (int32)sizeof(StackFrame)));
      ldr(X16, OF(FP, OffsetOf(StackFrame, link) - (int32)sizeof(StackFrame)));
      sub(FP, FP, IM(sizeof(StackFrame)));
      loadRegister(state, RTV, constantFlex(voidIndex));
      br(X16);
      pc += insSize;
      continue;
    }
    case sBlock: {
      // vlof block of instructions
      int32 arity = opand(1);
      int32 blockLen = opand(arity+2);
      int32 nextPc = pc + blockLen;
      codeLblPo brkLbl = newLabel(ctx);
      localVarPo phiVars[arity];

      for (int32 ax = 0; ax < arity; ax++)
        phiVars[ax] = findPhiVariable(state, pc,opand(ax+2));

      JitBlock subBlock = {
        .blockType = sBlock,
        .startPc = pc,
        .endPc = nextPc,
        .breakLbl = brkLbl,
        .loopLbl = here(),
        .parent = block,
        .phiCnt = arity,
        .phiVars = phiVars
      };

      ret = jitBlock(&subBlock, state, code, pc + arity + 3, nextPc);
      pc = nextPc; // Skip over the block
      bind(brkLbl);
      continue;
    }
    case sLoop: {
      int32 arity = opand(1);
      int32 blockLen = opand(2 * arity + 3);
      int32 nextPc = pc + blockLen;
      codeLblPo brkLbl = newLabel(ctx);
      localVarPo phiVars[arity > 0 ? arity : 1];

      if (arity > 0) {
        ArgSpec initOps[arity];
        for (int32 ax = 0; ax < arity; ax++) {
          localVarPo pVar = localTarget(state, pc, opand(2 + ax));
          if (!pVar->inited) {
            if (pVar->desc->registerCandidate && haveFreeReg(state->jit)) {
              pVar->src = RG(findARegister(state, pc));
              pVar->stashed = False;
              pVar->inited = True;
            } else {
              pVar->stkOff = nextStkOff(state, pc);
              pVar->src = varFlex(pVar->stkOff);
              pVar->stashed = True;
              pVar->inited = True;
              state->voided[state->argMark + pVar->stkOff] = False;
            }
          }
          phiVars[ax] = pVar;
          initOps[ax] = argSpec(localFlex(state, pc, opand(arity + 3 + ax)), pVar->src);
        }
        shuffleVars(state->jit, initOps, arity, &jit->freeRegs);
      }

      // Loop header and exit are merge points; do not assume slots stay zeroed across back-edges.
      for (int32 ix = 0; ix < state->numLocals; ix++)
        state->voided[ix] = False;

      codeLblPo loopLbl = here();
      JitBlock subBlock = {
        .blockType = sLoop,
        .startPc = pc,
        .endPc = nextPc,
        .breakLbl = brkLbl,
        .loopLbl = loopLbl,
        .parent = block,
        .phiCnt = arity,
        .phiVars = phiVars
      };

      ret = jitBlock(&subBlock, state, code, pc + 2 * arity + 4, nextPc);
      pc = nextPc;
      bind(brkLbl);
      for (int32 ix = 0; ix < state->numLocals; ix++)
        state->voided[ix] = False;
      continue;
    }
    case sTry: {
      int32 blockLen = opand(3);
      int32 nextPc = pc + blockLen;
      int32 insSize = 4;

      codeLblPo afterTry = newLabel(ctx);
      adr(X16, afterTry);
      str(X16, OF(FP, OffsetOf(TryFrame, catchPc)));
      ldr(X16, OF(STK, OffsetOf(StackRecord, tryFp)));
      str(X16, OF(FP, OffsetOf(TryFrame, prevTry)));

      ldr(X16, OF(PR, OffsetOf(EngineRecord, tryCount)));
      add(X17, X16, IM(1));
      str(X17, OF(PR, OffsetOf(EngineRecord, tryCount)));
      // TryFrame tokens must stay tagged (bit 0 = 1) to distinguish from CallFrame.
      lsl(X16, X16, IM(2));
      orr(X16, X16, IM(intTg));
      str(X16, OF(FP, OffsetOf(TryFrame, token)));

      str(FP, OF(STK, OffsetOf(StackRecord, tryFp)));
      add(FP, FP, IM(sizeof(TryFrame)));

      localVarPo tgt = localTarget(state, pc, opand(2));
      storeVar(state, pc, RG(X16), tgt);

      {
        SaveFrameState(state);
        ret = jitBlock(block, state, code, pc + insSize, nextPc);
        RestoreFrameState(state);
      }

      pc = nextPc; // Skip over the block
      bind(afterTry);
      continue;
    }
    case sThrow: {
      int32 insSize = 3;
      int32 livePc = pc + insSize;
      SaveFrameState(state);
      FlexOp tokSrc = localFlex(state, pc, opand(1));
      FlexOp valSrc = localFlex(state, pc, opand(2));

      assert(allStashed(state, livePc));
      loadRegister(state, X17, tokSrc);
      loadRegister(state, RTV, valSrc);

      codeLblPo slowPath = newLabel(ctx);
      codeLblPo found = newLabel(ctx);
      codeLblPo unwindDone = newLabel(ctx);

      // Fast path: unwind within current stack segment (X0 = tf, X17 = token, RTV = value).
      ldr(X0, OF(STK, OffsetOf(StackRecord, tryFp)));
      codeLblPo findLoop = here();
      cbz(X0, slowPath);
      ldr(X16, OF(X0, OffsetOf(TryFrame, token)));
      cmp(X16, RG(X17));
      beq(found);
      ldr(X0, OF(X0, OffsetOf(TryFrame, prevTry)));
      b(findLoop);

      bind(found);
      codeLblPo unwindLoop = here();
      cmp(FP, RG(X0));
      bls(unwindDone);
      sub(FP, FP, IM(sizeof(StackFrame)));
      ldr(X16, OF(FP, OffsetOf(StackFrame, args)));
      tbnz(X16, 0, unwindLoop);
      mov(AG, RG(X16));
      b(unwindLoop);

      bind(unwindDone);
      ldr(X16, OF(X0, OffsetOf(TryFrame, prevTry)));
      str(X16, OF(STK, OffsetOf(StackRecord, tryFp)));
      ldr(X16, OF(X0, OffsetOf(TryFrame, catchPc)));
      br(X16);

      bind(slowPath);
      jit->freeRegs = dropReg(defltAvailRegSet(), RTV);
      invokeIntrinsic(state, pc, livePc, (runtimeFn)jitUnwindTry, 3,
                      (FlexOp[]){RG(PR), RG(X17), RG(RTV)}, True, 1, (FlexOp[]){RG(RTV)});
      ldr(X16, OF(STK, OffsetOf(StackRecord, pc)));
      br(X16);
      RestoreFrameState(state);
      pc += insSize;
      continue;
    }
    case sBreak: {
      int32 insSize = 2;
      int32 tgt = pc + opand(1);
      blockPo tgtBlock = targetBlock(block, tgt, sBlock);
      breakOut(state, pc + insSize, tgtBlock);
      pc += insSize;
      continue;
    }
    case sPopTry: {
      int32 insSize = 2;
      loadRegister(state, X17, localFlex(state, pc, opand(1))); // tagged token

      logical spilledTf = !haveFreeReg(jit);
      armReg tfReg;
      if (!spilledTf) {
        tfReg = findARegister(state, pc);
      }
      else {
        tfReg = X0;
        stp(tfReg, XZR, PRX(SP, -16));
      }
      ldr(tfReg, OF(STK, OffsetOf(StackRecord, tryFp)));

      codeLblPo notFound = newLabel(ctx);
      codeLblPo found = newLabel(ctx);
      codeLblPo popped = newLabel(ctx);
      codeLblPo loop = here();
      cbz(tfReg, notFound);
      ldr(X16, OF(tfReg, OffsetOf(TryFrame, token)));
      cmp(X16, RG(X17));
      beq(found);
      ldr(tfReg, OF(tfReg, OffsetOf(TryFrame, prevTry)));
      b(loop);

      bind(found);
      mov(FP, RG(tfReg));
      ldr(X16, OF(tfReg, OffsetOf(TryFrame, prevTry)));
      str(X16, OF(STK, OffsetOf(StackRecord, tryFp)));
      if (spilledTf)
        ldp(tfReg, XZR, PSX(SP, 16));
      else
        releaseReg(jit, tfReg);
      b(popped);

      bind(notFound);
      {
        SaveFrameState(state); // popTryFrame aborts; this never falls through
        if (spilledTf)
          ldp(tfReg, XZR, PSX(SP, 16));
        invokeIntrinsic(state, pc, pc + insSize, (runtimeFn)popTryFrame, 2,
                        (FlexOp[]){RG(PR), RG(X17)}, True, 0, (FlexOp[]){});
        RestoreFrameState(state);
      }
      bind(popped);
      pc += insSize;
      continue;
    }
    case sResult: {
      // return value out of block
      int32 arity = opand(2);
      int32 insSize = arity + 3;
      blockPo tgtBlock = targetBlock(block, pc + opand(1), sBlock);

      assert(tgtBlock->phiCnt==arity);

      ArgSpec operands[arity];
      for (int32 ax = 0; ax < arity; ax++) {
        FlexOp src = localSource(state, pc, opand(ax+3))->src; // result arg
        FlexOp dst = varSrc(state, pc, tgtBlock->phiVars[ax]);
        operands[ax] = argSpec(src, dst);
      }
      shuffleVars(state->jit, operands, arity, &jit->freeRegs);

      breakOut(state, pc + insSize, tgtBlock);
      pc += insSize;
      continue;
    }
    case sLoopCont: {
      int32 arity = opand(2);
      int32 insSize = arity + 3;
      blockPo tgtBlock = targetBlock(block, pc + opand(1), sLoop);
      assert(tgtBlock != Null && tgtBlock->phiCnt == arity);

      if (arity > 0) {
        ArgSpec operands[arity];
        for (int32 ax = 0; ax < arity; ax++) {
          FlexOp src = localFlex(state, pc, opand(ax + 3));
          FlexOp dst = varSrc(state, pc, tgtBlock->phiVars[ax]);
          operands[ax] = argSpec(src, dst);
        }
        shuffleVars(state->jit, operands, arity, &jit->freeRegs);
      }

      codeLblPo loop = loopLabel(tgtBlock);
      assert(loop != Null);
      b(loop);
      pc += insSize;
      continue;
    }
    case sICase: {
      int32 insSize = 3;
      armReg ix = findARegister(state, pc);
      int32 skip = opand(2);
      localVarPo govVr = operandVar(state, pc, 1);
      assert(govVr->inUse);
      loadRegister(state, ix, govVr->src);
      getIntVal(jit, ix);
      and(ix, ix, IM(LARGE_INT61));

      int32 mx = (skip - insSize) / 2;
      immModulo(ctx, ix, mx, jit->freeRegs);

      codeLblPo jmpTbl = newLabel(ctx);
      armReg off = findARegister(state, pc);
      adr(off, jmpTbl);
      add(off, off, LS(ix, 2));
      br(off);
      releaseReg(jit, off);
      releaseReg(jit, ix);
      bind(jmpTbl);
      return handleBreakTable(state, code, block, pc + 3, pc + skip);
    }
    case sCase: {
      // T --> T, case <Max>
      int32 skip = opand(2);
      int32 insSize = 3;
      localVarPo govVr = operandVar(state, pc, 1);
      assert(govVr->inUse);
      armReg ix = findARegister(state, pc);
      invokeIntrinsic(state, pc, pc, (runtimeFn)hashTerm, 1, (FlexOp[]){govVr->src}, True, 1,
                      (FlexOp[]){RG(ix)});
      int32 mx = (skip - insSize) / 2;
      immModulo(ctx, ix, mx, jit->freeRegs);
      codeLblPo jmpTbl = newLabel(ctx);
      armReg off = findARegister(state, pc);
      adr(off, jmpTbl);
      add(off, off, LS(ix, 2));
      br(off);
      releaseReg(jit, off);
      releaseReg(jit, ix);
      bind(jmpTbl);
      return handleBreakTable(state, code, block, pc + 3, pc + skip);
    }
    case sIxCase: {
      // check and jump on index
      int32 insSize = 3;
      armReg ix = findARegister(state, pc);
      int32 skip = opand(2);
      localVarPo govVr = operandVar(state, pc, 1);
      assert(govVr->inUse);
      loadRegister(state, ix, govVr->src);
      ldrw(ix, OF(ix, OffsetOf(TermHead,lblIndex))); // pick up the label index
      armReg labels = findARegister(state, pc);
      mov(labels, IM((uinteger)labelConstructorIndex));
      ldrw(ix, EX2(labels, ix, U_XTX, 2));
      int32 mx = (skip - insSize) / 2;
      immModulo(ctx, ix, mx, jit->freeRegs);

      codeLblPo jmpTbl = newLabel(ctx);
      armReg off = findARegister(state, pc);
      adr(off, jmpTbl);
      add(off, off, LS(ix, 2));
      br(off);
      releaseReg(jit, off);
      releaseReg(jit, labels);
      releaseReg(jit, ix);
      bind(jmpTbl);
      return handleBreakTable(state, code, block, pc + 3, pc + skip);
    }
    case sCLbl: {
      // T,Lbl --> test for a data term, break if not lbl
      int32 insSize = 4;

      int32 key = opand(1);
      labelPo lbl = C_LBL(getConstant(key));
      int32 index = indexOfLabel(lbl);
      blockPo tgt = targetBlock(block, pc + opand(2), sBlock);
      FlexOp vl = localFlex(state, pc, opand(3));

      srcHasIndex(state, pc, vl, index);
      bne(breakLabel(tgt));

      pc += insSize;
      continue;
    }
    case sCInt: {
      int32 insSize = 4;
      FlexOp vl = localFlex(state, pc, opand(3));
      int32 key = opand(1);
      termPo lt = getConstant(key);
      blockPo tgt = targetBlock(block, pc + opand(2), sBlock);

      loadRegister(state, X16, vl);
      if (pointerTag(lt) == intTg) {
        integer lit = (integer)lt;
        if (is12bit(lit))
          cmp(X16, IM(lit));
        else {
          mov(X17, IM(lit));
          cmp(X16, RG(X17));
        }
        bne(breakLabel(tgt));
      }
      else {
        tst(X16, IM(0b11));
        bne(breakLabel(tgt));
        ldr(X16, OF(X16, OffsetOf(IntegerRecord, ix)));
        mov(X17, IM(integerVal(lt)));
        cmp(X16, RG(X17));
        bne(breakLabel(tgt));
      }
      pc += insSize;
      continue;
    }
    case sCChar: {
      int32 insSize = 4;
      FlexOp vl = localFlex(state, pc, opand(3));
      loadRegister(state, X16, vl);
      int32 key = opand(1);

      integer lit = (integer)getConstant(key);
      if (is12bit(lit))
        cmp(X16, IM(lit));
      else {
        loadConstant(jit, key, X17);
        cmp(X16, RG(X17));
      }
      blockPo tgt = targetBlock(block, pc + opand(2), sBlock);
      bne(breakLabel(tgt));
      pc += insSize;
      continue;
    }
    case sCFlt:
    case sCLit: {
      // T,lit --> test for a literal value, break if not
      int32 insSize = 4;
      int32 key = opand(1);
      FlexOp vl = localFlex(state, pc, opand(3));
      invokeIntrinsic(state, pc, pc, (runtimeFn)sameTerm, 2, (FlexOp[]){vl, constantFlex(key)}, True,
                      1, (FlexOp[]){RG(RTV)});
      cmp_w(RTV, IM(True));
      blockPo tgt = targetBlock(block, pc + opand(2), sBlock);
      bne(breakLabel(tgt));
      pc += insSize;
      continue;
    }
    case sMC: {
      // Place a literal from constant pool
      int32 insSize = 3;
      int32 key = opand(2);
      localVarPo dst = localTarget(state, pc,opand(1));
      storeVar(state, pc, constantFlex(key), dst);
      pc += insSize;
      continue;
    }
    case sMv: {
      // Copy variables
      int32 insSize = 3;
      localVarPo src = localSource(state, pc,opand(2));
      localVarPo dst = localTarget(state, pc,opand(1));
      storeVar(state, pc, src->src, dst);
      pc += insSize;
      continue;
    }
    case sLG: {
      // load a global variable
      int32 insSize = 2;
      int32 nextPc = pc + insSize;
      int32 key = opand(1);
      armReg glb = findFreeReg(jit);
      globalPo glbVr = findGlobalVar(key);
      mov(glb, IM((integer) glbVr));
      // Check if global is set
      ldr(RTV, OF(glb, OffsetOf(GlobalRecord, content)));
      releaseReg(jit, glb);

      codeLblPo haveContent = newLabel(ctx);
      cbnz(RTV, haveContent);

      labelPo glbLbl = globalInitLbl(glbVr);
      if (glbLbl == Null)
        glbLbl = declareLbl(globalVarName(glbVr), 0, -1);
      if (glbLbl == Null)
        return jitError(jit, "no label definition for global %s", globalVarName(glbVr));

      int32 lblKey = defineConstantLiteral((termPo)glbLbl);
      loadConstant(jit, lblKey, X16);

      // pick up the pointer to the method
      ldr(X17, OF(X16, OffsetOf(LblRecord, mtd)));

      codeLblPo haveMtd = newLabel(ctx);
      cbnz(X17, haveMtd);

      bailOut(state, pc, undefinedCode);

      bind(haveMtd);

      int32 minOffset = stashLiveLocals(state, nextPc, True); // save vars that will be live after the call
      voidOutFrameLocals(state, nextPc, minOffset, state->jit->freeRegs);
      pushFrme(state, pc, minOffset, X16);

      // Pick up the jit code itself
      ldr(X16, OF(X17, OffsetOf(MethodRec, jit.code)));

      blr(X16);
      dropArguments(state, nextPc);
      bind(haveContent);
      pc = nextPc;
      continue;
    }
    case sSG: {
      int32 insSize = 3;
      globalPo glbVr = findGlobalVar(opand(1));
      armReg glbReg = findFreeReg(jit);
      mov(glbReg, IM((integer) glbVr)); // Global var names are not subject to GC

      // store into a global variable
      localVarPo src = localSource(state, pc, opand(2));

      // Assign to the global var's content field
      storeFlex(state, pc, src->src, OF(glbReg, OffsetOf(GlobalRecord, content)));
      releaseReg(jit, glbReg);

      pc += insSize;
      continue;
    }
    case sSav: {
      // create a single assignment variable
      int32 insSize = 2;
      int32 nextPc = pc + insSize;

      armReg savReg = findARegister(state, pc);

      invokeIntrinsic(state, pc, nextPc, (runtimeFn)newSingleVar, 0, (FlexOp[]){}, False, 1, (FlexOp[]){RG(savReg)});

      localVarPo tgt = localTarget(state, pc, opand(1));
      storeVar(state, pc,RG(savReg), tgt);
      releaseReg(jit, savReg);
      pc = nextPc;
      continue;
    }
    case sLdSav: {
      int32 insSize = 4;
      // dereference a sav, break if not set
      FlexOp sng = localFlex(state, pc, opand(3));
      armReg tmp = findARegister(state, pc);
      loadFlex(state, pc, sng,RG(tmp));
      ldr(tmp, OF(tmp, OffsetOf(SingleRecord, content)));
      cbz(tmp, breakLabel(targetBlock(block, pc + opand(2), sBlock)));

      localVarPo tgt = localTarget(state, pc, opand(1));
      storeVar(state, pc,RG(tmp), tgt);
      releaseReg(jit, tmp);
      pc += insSize;
      continue;
    }
    case sTstSav: {
      // test a sav, return a logical
      int32 insSize = 3;
      FlexOp sng = localFlex(state, pc, opand(2));
      armReg tmp = findARegister(state, pc);
      loadFlex(state, pc, sng,RG(tmp));
      armReg tr = findARegister(state, pc);
      armReg fl = findARegister(state, pc);
      loadConstant(jit, falseIndex, fl);
      loadConstant(jit, trueIndex, tr);
      ldr(tmp, OF(tmp, OffsetOf(SingleRecord, content)));
      tst(tmp, RG(tmp));
      csel(tmp, fl, tr, EQ);
      localVarPo tgt = localTarget(state, pc, opand(1));
      storeVar(state, pc, RG(tmp), tgt);
      releaseReg(jit, tr);
      releaseReg(jit, fl);
      pc += insSize;
      continue;
    }
    case sStSav: {
      // store a value into a single assignment
      int32 insSize = 4;
      FlexOp sng = localFlex(state, pc, opand(2));
      writeBarrier(state, pc, sng);
      armReg sngReg = findARegister(state, pc);
      loadFlex(state, pc, sng,RG(sngReg));
      localVarPo val = localSource(state, pc, opand(3));
      if (isRegisterOp(val->src)) {
        storeFlex(state, pc, val->src,OF(sngReg, OffsetOf(SingleRecord, content)));
        storeVar(state, pc, val->src, localTarget(state, pc, opand(1)));
      }
      else {
        armReg vlReg = findARegister(state, pc);
        loadRegister(state, vlReg, val->src);
        storeFlex(state, pc, RG(vlReg), OF(sngReg, OffsetOf(SingleRecord, content)));
        localVarPo tgt = localTarget(state, pc, opand(1));
        storeVar(state, pc, RG(vlReg), tgt);
        releaseReg(jit, vlReg);
      }
      releaseReg(jit, sngReg);
      pc += insSize;
      continue;
    }
    case sCell: {
      // create R/W cell
      int32 insSize = 3;
      int32 nextPc = pc + insSize;

      armReg cell = findARegister(state, pc);

      invokeIntrinsic(state, pc, nextPc, (runtimeFn)newCell, 1, (FlexOp[]){
                        localFlex(state, pc, opand(2))
                      }, False, 1, (FlexOp[]){RG(cell)});

      localVarPo tgt = localTarget(state, pc, opand(1));
      storeVar(state, pc,RG(cell), tgt);
      releaseReg(jit, cell);

      pc = nextPc;
      continue;
    }
    case sGet: {
      // access a R/W cell
      int32 insSize = 3;
      FlexOp cel = localFlex(state, pc, opand(2));
      armReg vl = findARegister(state, pc);

      loadFlex(state, pc, cel,RG(vl));
      ldr(vl, OF(vl, OffsetOf(CellRecord, content)));
      localVarPo tgt = localTarget(state, pc, opand(1));
      storeVar(state, pc,RG(vl), tgt);
      releaseReg(jit, vl);
      pc += insSize;
      continue;
    }
    case sAssign: {
      // assign to a R/W cell
      int32 insSize = 3;
      FlexOp cel = localFlex(state, pc, opand(1));
      writeBarrier(state, pc, cel);
      FlexOp vl = localFlex(state, pc, opand(2));
      armReg tmp = findARegister(state, pc);
      armReg tmp2 = findARegister(state, pc);
      loadFlex(state, pc, cel,RG(tmp));
      loadFlex(state, pc, vl,RG(tmp2));

      str(tmp2, OF(tmp, OffsetOf(CellRecord, content)));

      releaseReg(jit, tmp);
      releaseReg(jit, tmp2);
      pc += insSize;
      continue;
    }
    case sNth: {
      // T --> el, pick up the nth element
      int32 insSize = 4;
      FlexOp trm = localFlex(state, pc, opand(3));
      armReg tmp = findARegister(state, pc);
      armReg tmp2 = findARegister(state, pc);
      loadFlex(state, pc, trm,RG(tmp));
      loadElement(jit, tmp2, tmp, opand(2) + 1);
      localVarPo dst = localTarget(state, pc, opand(1));
      storeVar(state, pc,RG(tmp2), dst);
      releaseReg(jit, tmp);
      releaseReg(jit, tmp2);
      pc += insSize;
      continue;
    }
    case sStNth: {
      // T el --> store in nth element
      int32 insSize = 4;
      FlexOp trm = localFlex(state, pc, opand(1));
      writeBarrier(state, pc, trm);
      FlexOp vl = localFlex(state, pc, opand(3));
      armReg tmp = findARegister(state, pc);
      armReg tmp2 = findARegister(state, pc);
      loadRegister(state, tmp, trm);
      loadRegister(state, tmp2, vl);
      storeElement(jit, tmp2, tmp, opand(2) + 1);
      releaseReg(jit, tmp);
      releaseReg(jit, tmp2);
      pc += insSize;
      continue;
    }
    case sIAdd: {
      // L R --> L+R
      int32 insSize = 4;
      binaryIntAddSub(state, pc, pc + insSize, opand(1), opand(2), opand(3), False);
      pc += insSize;
      continue;
    }
    case sISub: {
      // L R --> L-R
      int32 insSize = 4;
      binaryIntAddSub(state, pc, pc + insSize, opand(1), opand(2), opand(3), True);
      pc += insSize;
      continue;
    }
    case sIMul: {
      // L R --> L*R
      int32 insSize = 4;
      binaryIntOp(state, pc, pc + insSize, opand(1), opand(2), opand(3), mulFlex_);
      pc += insSize;
      continue;
    }
    case sIDiv: {
      int32 insSize = 5;
      FlexOp left = localFlex(state, pc, opand(3));
      FlexOp right = localFlex(state, pc, opand(4));

      loadRegister(state, X16, right);
      getIntVal(jit, X16);

      codeLblPo skip = newLabel(ctx);
      cbnz(X16, skip);
      unwindDivZero(state, pc, pc + insSize, opand(1));
      bind(skip);

      loadRegister(state, X17, left);
      getIntVal(jit, X17);
      sdiv(X17, X17, X16);
      mkIntVal(state, pc, pc + insSize, X17);
      localVarPo dst = localTarget(state, pc, opand(2));
      storeVar(state, pc, RG(X17), dst);
      pc += insSize;
      continue;
    }
    case sIMod: {
      int32 insSize = 5;
      FlexOp left = localFlex(state, pc, opand(3));
      FlexOp right = localFlex(state, pc, opand(4));

      loadRegister(state, X16, right);
      getIntVal(jit, X16);

      codeLblPo skip = newLabel(ctx);
      cbnz(X16, skip);
      unwindDivZero(state, pc, pc + insSize, opand(1));
      bind(skip);

      loadRegister(state, X17, left);
      getIntVal(jit, X17);
      if (haveFreeReg(jit)) {
        armReg quotient = findARegister(state, pc);
        sdiv(quotient, X17, X16);
        msub(X17, quotient, X16, X17);
        releaseReg(jit, quotient);
      }
      else {
        stp(X0, XZR, PRX(SP, -16));
        sdiv(X0, X17, X16);
        msub(X17, X0, X16, X17);
        ldp(X0, XZR, PSX(SP, 16));
      }

      mkIntVal(state, pc, pc + insSize, X17);
      localVarPo dst = localTarget(state, pc, opand(2));
      storeVar(state, pc, RG(X17), dst);
      pc += insSize;
      continue;
    }
    case sIAbs: {
      // L --> abs(L)
      int32 insSize = 3;
      FlexOp left = localFlex(state, pc, opand(2));
      localVarPo dst = localTarget(state, pc, opand(1));
      codeLblPo boxedLbl = newLabel(ctx);
      codeLblPo ovfLbl = newLabel(ctx);
      codeLblPo boxLbl = newLabel(ctx);
      codeLblPo doneLbl = newLabel(ctx);

      loadRegister(state, X16, left);
      tbz(X16, 0, boxedLbl);
      cmp(X16, IM(0));
      bge(doneLbl);
      mov(X17, IM(2));
      subs(X17, X17, RG(X16));
      bvs(ovfLbl);
      mov(X16, RG(X17));
      b(doneLbl);

      bind(ovfLbl);
      asr(X16, X16, IM(2));
      neg(X16, X16, LSL, 0);
      b(boxLbl);

      bind(boxedLbl);
      ldr(X17, OF(X16, OffsetOf(IntegerRecord, ix)));
      cmp(X17, IM(0));
      bge(doneLbl);
      neg(X16, X17, LSL, 0);

      bind(boxLbl);
      mkIntVal(state, pc, pc + insSize, X16);

      bind(doneLbl);
      storeVar(state, pc, RG(X16), dst);
      pc += insSize;
      continue;
    }
    case sCEq: {
      int32 insSize = 4;
      binaryCharCompare(state, pc, opand(1), opand(2), opand(3), EQ);
      pc += insSize;
      continue;
    }
    case sIEq: {
      // L R --> L==R
      int32 insSize = 4;
      binaryIntCompare(state, pc, opand(1), opand(2), opand(3), EQ);
      pc += insSize;
      continue;
    }
    case sCLt: {
      int32 insSize = 4;
      binaryCharCompare(state, pc, opand(1), opand(2), opand(3), LT);
      pc += insSize;
      continue;
    }
    case sILt: {
      // L R --> L<R
      int32 insSize = 4;
      binaryIntCompare(state, pc, opand(1), opand(2), opand(3), LT);
      pc += insSize;
      continue;
    }
    case sCGe: {
      int32 insSize = 4;
      binaryCharCompare(state, pc, opand(1), opand(2), opand(3), GE);
      pc += insSize;
      continue;
    }
    case sIGe: {
      // L R --> L>=R
      int32 insSize = 4;
      binaryIntCompare(state, pc, opand(1), opand(2), opand(3), GE);
      pc += insSize;
      continue;
    }
    case sBAnd: {
      // L R --> L&R
      int32 insSize = 4;
      binaryIntBitwise(state, pc, pc + insSize, opand(1), opand(2), opand(3), and_, tagNone);
      pc += insSize;
      continue;
    }
    case sBOr: {
      // L R --> L|R
      int32 insSize = 4;
      binaryIntBitwise(state, pc, pc + insSize, opand(1), opand(2), opand(3), orr_, tagNone);
      pc += insSize;
      continue;
    }
    case sBXor: {
      // L R --> L^R
      int32 insSize = 4;
      binaryIntBitwise(state, pc, pc + insSize, opand(1), opand(2), opand(3), eor_, tagOrOne);
      pc += insSize;
      continue;
    }
    case sBLsl: {
      // L R --> L<<R
      int32 insSize = 4;
      binaryIntOp(state, pc, pc + insSize, opand(1), opand(2), opand(3), lsl_);
      pc += insSize;
      continue;
    }
    case sBLsr: {
      // L R --> L>>R
      int32 insSize = 4;
      binaryIntOp(state, pc, pc + insSize, opand(1), opand(2), opand(3), lsr_);
      pc += insSize;
      continue;
    }
    case sBAsr: {
      // L R --> L>>>R
      int32 insSize = 4;
      binaryIntOp(state, pc, pc + insSize, opand(1), opand(2), opand(3), asr_);
      pc += insSize;
      continue;
    }
    case sBNot: {
      // L --> ~L
      int32 insSize = 3;
      FlexOp left = localFlex(state, pc, opand(2));
      localVarPo dst = localTarget(state, pc, opand(1));
      codeLblPo slowLbl = newLabel(ctx);
      codeLblPo doneLbl = newLabel(ctx);

      loadRegister(state, X16, left);
      tbz(X16, 0, slowLbl);
      // NOT(4v+1) = -4v-2; subtract 1 to get tagged(~v) = -4v-3.
      mvn(X16, X16, LSL, 0);
      sub(X16, X16, IM(1));
      b(doneLbl);

      bind(slowLbl);
      ldr(X16, OF(X16, OffsetOf(IntegerRecord, ix)));
      mvn(X16, X16, LSL, 0);
      mkIntVal(state, pc, pc + insSize, X16);

      bind(doneLbl);
      storeVar(state, pc, RG(X16), dst);
      pc += insSize;
      continue;
    }
    case sFAdd: {
      // L R --> L+R
      int32 insSize = 4;
      int32 nextPc = pc + insSize;
      binaryFloatOp(state, pc, nextPc, opand(1), opand(2), opand(3), fadd_);
      pc += insSize;
      continue;
    }
    case sFSub: {
      // L R --> L-R
      int32 insSize = 4;
      int32 nextPc = pc + insSize;
      binaryFloatOp(state, pc, nextPc, opand(1), opand(2), opand(3), fsub_);
      pc += insSize;
      continue;
    }
    case sFMul: {
      // L R --> L*R
      int32 insSize = 4;
      int32 nextPc = pc + insSize;
      binaryFloatOp(state, pc, nextPc, opand(1), opand(2), opand(3), fmul_);
      pc += insSize;
      continue;
    }
    case sFMAdd: {
      int32 insSize = 5;
      int32 nextPc = pc + insSize;
      FlexOp a = localFlex(state, pc, opand(2));
      FlexOp b = localFlex(state, pc, opand(3));
      FlexOp c = localFlex(state, pc, opand(4));
      localVarPo dst = localTarget(state, pc, opand(1));

      armReg r0 = isRegisterOp(a) ? a.reg : (loadRegister(state, X16, a), X16);
      getFltVal(jit, r0, F0);
      armReg r1 = isRegisterOp(b) ? b.reg : (loadRegister(state, X16, b), X16);
      getFltVal(jit, r1, F1);
      armReg r2 = isRegisterOp(c) ? c.reg : (loadRegister(state, X16, c), X16);
      getFltVal(jit, r2, F2);

      fmadd(F0, F0, F1, F2);
      mkFloat(state, pc, nextPc, F0);
      storeVar(state, pc, RG(X16), dst);
      pc += insSize;
      continue;
    }
    case sFDiv: {
      // L R --> L/R
      int32 insSize = 5;
      int32 nextPc = pc + insSize;
      FlexOp left = localFlex(state, pc, opand(3));
      FlexOp right = localFlex(state, pc, opand(4));

      armReg dividend = isRegisterOp(left) ? left.reg : (loadRegister(state, X16, left), X16);
      getFltVal(jit, dividend, F0);
      armReg divisor = isRegisterOp(right) ? right.reg : (loadRegister(state, X16, right), X16);
      getFltVal(jit, divisor, F1);

      fmov(FP(F2), RG(XZR));
      fcmp(F1, F2);
      codeLblPo skip = newLabel(ctx);
      bne(skip);

      unwindDivZero(state, pc, nextPc, opand(1));
      bind(skip);
      fdiv(F0, F0, F1);
      mkFloat(state, pc, nextPc, F0);
      localVarPo dst = localTarget(state, pc, opand(2));
      storeVar(state, pc, RG(X16), dst);
      pc += insSize;
      continue;
    }
    case sFMod: {
      // L R --> L%R
      int32 insSize = 5;
      int32 nextPc = pc + insSize;
      FlexOp left = localFlex(state, pc, opand(3));
      FlexOp right = localFlex(state, pc, opand(4));

      armReg divisor = isRegisterOp(right) ? right.reg : (loadRegister(state, X17, right), X17);
      getFltVal(jit, divisor, F1);

      fmov(FP(F2), RG(XZR));
      fcmp(F1, F2);
      codeLblPo skip = newLabel(ctx);
      bne(skip);

      unwindDivZero(state, pc, nextPc, opand(1));
      bind(skip);

      invokeIntrinsic(state, pc, nextPc, (runtimeFn)fltMod, 2,
                      (FlexOp[]){left, right}, True, 1, (FlexOp[]){RG(RTV)});
      localVarPo dst = localTarget(state, pc, opand(2));
      storeVar(state, pc, RG(RTV), dst);
      pc += insSize;
      continue;
    }
    case sFAbs: {
      // L --> abs(L)
      int32 insSize = 3;
      int32 nextPc = pc + insSize;
      FlexOp left = localFlex(state, pc, opand(2));

      armReg a1 = isRegisterOp(left) ? left.reg : (loadRegister(state, X16, left), X16);
      getFltVal(jit, a1, F0);

      fabs(F0, F0);
      mkFloat(state, pc, nextPc, F0);
      localVarPo dst = localTarget(state, pc, opand(1));
      storeVar(state, pc, RG(X16), dst);
      pc = nextPc;
      continue;
    }
    case sFEq: {
      // L R --> L==
      int32 insSize = 4;
      binaryFloatCompare(state, pc, opand(1), opand(2), opand(3), EQ);
      pc += insSize;
      continue;
    }
    case sFLt: {
      // L R --> L<R
      int32 insSize = 4;
      binaryFloatCompare(state, pc, opand(1), opand(2), opand(3), MI);
      pc += insSize;
      continue;
    }
    case sFGe: {
      // L R --> L>=R
      int32 insSize = 4;
      binaryFloatCompare(state, pc, opand(1), opand(2), opand(3), GE);
      pc += insSize;
      continue;
    }
    case sAlloc: {
      // new structure, elements from stack
      int32 key = opand(1);
      labelPo label = C_LBL(getConstant(key));
      int32 arity = lblArity(label);
      int32 insSize = arity + 4;
      int32 nextPc = pc + insSize;

      if (arity == 1)
        allocUnary(state, pc, nextPc, label->labelIndex, localSource(state, pc, opand(4)));
      else if (arity == 2)
        allocBinary(state, pc, nextPc, label->labelIndex, localSource(state, pc, opand(4)),
                    localSource(state, pc, opand(5)));
      else {
        allocSmallStruct(state, pc, pc, label->labelIndex, NormalCellCount(arity));
        for (int32 ix = 0; ix < arity; ix++) {
          FlexOp tmp = localFlex(state, pc, opand(ix+4));
          storeFlex(state, pc, tmp,OF(RTV, (ix + 1) * pointerSize));
        }
      }

      storeVar(state, pc,RG(RTV), localTarget(state, pc,opand(2)));

#ifdef TRACEMEM
      if (traceMemory >= detailedTracing) {
        invokeIntrinsic(state, nextPc, nextPc, (runtimeFn)verifyEngine, 1, (FlexOp[]){RG(PR)}, False, 0, (FlexOp[]){});
      }
#endif

      pc = nextPc;
      continue;
    }
    case sClosure: {
      int32 insSize = 4;
      int32 nextPc = pc + insSize;
      int32 key = opand(1);

      armReg cl = findARegister(state, pc);
      FlexOp freeTerm = localFlex(state, pc, opand(3));

      invokeIntrinsic(state, pc, nextPc, (runtimeFn)newClosure,
                      2, (FlexOp[]){constantFlex(key), freeTerm}, False, 1,
                      (FlexOp[]){RG(cl)});

      storeVar(state, pc,RG(cl), localTarget(state, pc,opand(2)));
      releaseReg(jit, cl);
      pc += insSize;
      continue;
    }
    case sFiber: {
      int32 insSize = 3;
      FlexOp lam = localFlex(state, pc, opand(2));
      invokeIntrinsic(state, pc, pc + insSize, (runtimeFn)newStack, 3, (FlexOp[]){RG(PR), IM(True), lam},
                      True,
                      1, (FlexOp[]){RG(RTV)});
      storeVar(state, pc,RG(RTV), localTarget(state, pc,opand(1)));
      pc += insSize;
      continue;
    }
    case sSuspend: {
      int32 insSize = 3;
      armReg tmp = findARegister(state, pc);
      codeLblPo rtn = newLabel(ctx);
      adr(tmp, rtn);
      str(tmp, OF(STK, OffsetOf(StackRecord, pc)));

      loadRegister(state, tmp, localFlex(state, pc, opand(2)));
      stp(tmp, XZR, PRX(SP, -16)); // preserve event value for RTV
      releaseReg(jit, tmp);

      invokeIntrinsic(state, pc, pc + insSize, (runtimeFn)detachStack, 2, (FlexOp[]){
                        RG(PR), localFlex(state, pc, opand(1))
                      }, True, 0, (FlexOp[]){});

      ldp(RTV, X16, PSX(SP, 16));
      ldr(X16, OF(STK, OffsetOf(StackRecord, pc)));
      br(X16);
      bind(rtn);
      pc += insSize;
      continue;
    }
    case sResume: {
      int32 insSize = 3;
      codeLblPo rtn = newLabel(ctx);
      armReg tmp = findARegister(state, pc);

      adr(tmp, rtn);
      str(tmp, OF(STK, OffsetOf(StackRecord, pc)));

      loadRegister(state, tmp, localFlex(state, pc, opand(2)));
      stp(tmp, XZR, PRX(SP, -16)); // preserve event value for RTV
      releaseReg(jit, tmp);

      invokeIntrinsic(state, pc, pc + insSize, (runtimeFn)attachStack, 2, (FlexOp[]){
                        RG(PR), localFlex(state, pc, opand(1))
                      }, True, 0, (FlexOp[]){});
      ldp(RTV, X16, PSX(SP, 16));
      ldr(X16, OF(STK, OffsetOf(StackRecord, pc)));
      br(X16);
      bind(rtn);
      pc += insSize;
      continue;
    }
    case sUnderflow: {
      int32 insSize = 1;
      // underflow from current stack
      stp(RTV, XZR, PRX(SP, -16));
      invokeIntrinsic(state, pc, pc, (runtimeFn)detachDropStack, 2, (FlexOp[]){RG(PR), RG(STK)}, False, 0,
                      (FlexOp[]){});
      ldp(RTV, X16, PSX(SP, 16));
      ldr(X16, OF(STK, OffsetOf(StackRecord, pc)));
      br(X16);
      pc += insSize;
      continue;
    }
    case sLine: {
      int32 insSize = 2;
      if (lineDebugging > generalTracing) {
        int32 locKey = opand(1);
        invokeIntrinsic(state, pc, pc + insSize, (runtimeFn)lineDebug, 2, (FlexOp[]){
                          RG(PR), constantFlex(locKey)
                        }, False, 0, (FlexOp[]){});
      }
      pc += insSize;
      continue;
    }
    case sBind: {
      int32 insSize = 4;
      if (lineDebugging > noTracing) {
        FlexOp var = constantFlex(opand(1));
        FlexOp loc = constantFlex(opand(2));
        FlexOp vl = localFlex(state, pc, opand(3));

        invokeIntrinsic(state, pc, pc + insSize, (runtimeFn)bindDebug, 4, (FlexOp[]){
                          RG(PR), var, loc, vl
                        }, False, 0, (FlexOp[]){});
      }
      pc += insSize;
      continue;
    }
    case sdBug: {
      // enter the line debugger
      int32 insSize = 2;
      if (lineDebugging > noTracing) {
        int32 locKey = opand(1);
        int32 nextPc = pc + insSize;
        switch (code[nextPc].op.op) {
        case sAbort: {
          invokeIntrinsic(state, pc, nextPc, (runtimeFn)abortDebug, 2,
                          (FlexOp[]){RG(PR), constantFlex(locKey)}, False, 0, (FlexOp[]){});
          break;
        }
        case sEntry: {
          int32 lblKey = defineConstantLiteral((termPo)mtdLabel(jit->mtd));
          invokeIntrinsic(state, pc, nextPc, (runtimeFn)entryDebug, 3, (FlexOp[]){
                            RG(PR), constantFlex(locKey), constantFlex(lblKey)
                          }, False, 0, (FlexOp[]){});
          break;
        }
        case sCall: {
          // Stage the call's arguments before the debug hook fires, so showArgs sees them
          // at their final location instead of the caller's stale locals (see loadArguments).
          int32 key = operand(state, nextPc, 1);
          int32 numArgs = operand(state, nextPc, 2);
          int32 callInsSize = numArgs + 3;
          int32 afterCallPc = nextPc + callInsSize;
          int32 arity = lblArity(C_LBL(getConstant(key)));

          int32 argPnt = loadArguments(state, afterCallPc, nextPc + 3, arity);

          invokeIntrinsic(state, pc, nextPc, (runtimeFn)callDebug, 4, (FlexOp[]){
                            RG(PR), IM(sCall), constantFlex(locKey),
                            constantFlex(key)
                          }, False, 0, (FlexOp[]){});

          emitCallInvoke(state, nextPc, afterCallPc, key, argPnt);
          pc = afterCallPc;
          continue;
        }
        case sTCall: {
          int32 key = operand(state, nextPc, 1);
          int32 numArgs = operand(state, nextPc, 2);
          int32 callInsSize = numArgs + 3;
          int32 afterCallPc = nextPc + callInsSize;
          int32 arity = lblArity(C_LBL(getConstant(key)));
          int32 argPc = nextPc + 3;

          int32 tgtOff = overrideArguments(state, defaultArgRegs(), argPc, arity);

          invokeIntrinsic(state, pc, nextPc, (runtimeFn)tcallDebug, 3, (FlexOp[]){
                            RG(PR), constantFlex(locKey),
                            constantFlex(key)
                          }, False, 0, (FlexOp[]){});

          emitTCallInvoke(state, nextPc, key, tgtOff);
          pc = afterCallPc;
          continue;
        }
        case sOCall: {
          int32 numArgs = operand(state, nextPc, 2);
          int32 callInsSize = numArgs + 3;
          int32 afterCallPc = nextPc + callInsSize;
          FlexOp lamSrc = sourceOperandFlex(state, nextPc, 1); // Pick up the closure
          armReg lamReg = X17;
          loadRegister(state, lamReg, lamSrc);

          codeLblPo haveMtd = newLabel(ctx);
          srcHasIndex(state, pc, RG(lamReg), closureIndex);
          beq(haveMtd);
          bailOut(state, pc, undefinedCode);

          bind(haveMtd);
          int32 argPnt = loadLambdaArguments(state, afterCallPc, nextPc + 3, numArgs + 1, lamReg);

          // Preserve lamReg across ocallDebug (which may clobber X17, while lamSrc's
          // original register may already have been overwritten by loadLambdaArguments).
          stp(lamReg, XZR, PRX(SP, -16));
          invokeIntrinsic(state, pc, nextPc, (runtimeFn)ocallDebug, 4, (FlexOp[]){
                            RG(PR), IM(sOCall), constantFlex(locKey), RG(lamReg)
                          }, False, 0, (FlexOp[]){});
          ldp(lamReg, XZR, PSX(SP, 16));
          emitOCallInvoke(state, nextPc, afterCallPc, lamReg, argPnt);
          pc = afterCallPc;
          continue;
        }
        case sTOCall: {
          int32 numArgs = operand(state, nextPc, 2);
          int32 callInsSize = numArgs + 3;
          int32 afterCallPc = nextPc + callInsSize;
          int32 argPc = nextPc + 3;
          armReg lamReg = X16;
          FlexOp lamSrc = sourceOperandFlex(state, nextPc, 1); // Pick up the closure
          loadRegister(state, lamReg, lamSrc);

          codeLblPo haveMtd = newLabel(ctx);
          srcHasIndex(state, pc, RG(lamReg), closureIndex);
          beq(haveMtd);
          bailOut(state, pc, undefinedCode);

          bind(haveMtd);
          int32 tgtOff = overrideArguments(state, lambdaArgRegs(), argPc, numArgs) - 1;

          ldr(X0, OF(lamReg, OffsetOf(ClosureRecord, free)));
          store(ctx, X0, AG, tgtOff * pointerSize, fixedRegSet(X17));

          // Preserve lamReg across tocallDebug: overrideArguments may have overwritten
          // lamSrc's original register or caller stack slot in place.
          stp(lamReg, XZR, PRX(SP, -16));
          invokeIntrinsic(state, pc, nextPc, (runtimeFn)tocallDebug, 3, (FlexOp[]){
                            RG(PR), constantFlex(locKey), RG(lamReg)
                          }, False, 0, (FlexOp[]){});
          ldp(lamReg, XZR, PSX(SP, 16));
          emitTOCallInvoke(state, nextPc, lamReg, tgtOff);
          pc = afterCallPc;
          continue;
        }
        case sRet: {
          FlexOp vl = localFlex(state, pc, operand(state, nextPc, 1));
          invokeIntrinsic(state, pc, nextPc, (runtimeFn)retDebug, 4, (FlexOp[]){
                            RG(PR), constantFlex(locKey), IM((uinteger)state->mtd), vl
                          }, False, 0, (FlexOp[]){});
          break;
        }
        case sRtn: {
          invokeIntrinsic(state, pc, nextPc, (runtimeFn)rtnDebug, 3, (FlexOp[]){
                            RG(PR), constantFlex(locKey), IM((uinteger)state->mtd)
                          }, False, 0, (FlexOp[]){});
          break;
        }
        case sAssign: {
          FlexOp dst = localFlex(state, pc, operand(state, nextPc, 1));
          FlexOp src = localFlex(state, pc, operand(state, nextPc, 2));
          invokeIntrinsic(state, pc, nextPc, (runtimeFn)assignDebug, 4,
                          (FlexOp[]){RG(PR), constantFlex(locKey), dst, src}, False, 0, (FlexOp[]){});
          break;
        }
        case sLG: {
          int32 glbKey = operand(state, nextPc, 1);
          globalPo glbVr = findGlobalVar(glbKey);
          invokeIntrinsic(state, pc, nextPc, (runtimeFn)glbDebug, 3,
                          (FlexOp[]){RG(PR), constantFlex(locKey), IM((uint64)glbVr)}, False, 0, (FlexOp[]){});
          break;
        }
        case sFiber: {
          FlexOp vl = localFlex(state, pc, operand(state, nextPc, 2));
          invokeIntrinsic(state, pc, nextPc, (runtimeFn)fiberDebug, 3, (FlexOp[]){
                            RG(PR), constantFlex(locKey), vl
                          }, False, 0, (FlexOp[]){});
          break;
        }
        case sSuspend: {
          FlexOp con = localFlex(state, pc, operand(state, nextPc, 1));
          FlexOp evt = localFlex(state, pc, operand(state, nextPc, 2));
          invokeIntrinsic(state, pc, nextPc, (runtimeFn)suspendDebug, 4, (FlexOp[]){
                            RG(PR), constantFlex(locKey), con, evt
                          }, False, 0, (FlexOp[]){});
          break;
        }
        case sResume: {
          FlexOp con = localFlex(state, pc, operand(state, nextPc, 1));
          FlexOp evt = localFlex(state, pc, operand(state, nextPc, 2));
          invokeIntrinsic(state, pc, nextPc, (runtimeFn)resumeDebug, 4, (FlexOp[]){
                            RG(PR), constantFlex(locKey), con, evt
                          }, False, 0, (FlexOp[]){});
          break;
        }
        default:
          return jitError(jit, "invalid instruction following DBug");
        }
      }
      pc += insSize;
      continue;
    }

    default:
      return jitError(jit, "unknown instruction: %s", ssaOpNames[code[pc].op.op]);
    }
  }

  return ret;
}

// mul_ takes a register operand rather than a FlexOp; adapt it to the aluBinOpFn shape
// so sIMul can share binaryIntOp with the other binary integer ops.
static void mulFlex_(uint1 w, armReg Rd, armReg Rn, FlexOp S2, assemCtxPo ctx) {
  assert(isRegisterOp(S2));
  mul_(w, Rd, Rn, S2.reg, ctx);
}

// Shared shape for sIMul/sBLsl/sBLsr/sBAsr (uses X16/X17 so zero freeRegs are needed).
void binaryIntOp(codeGenPo state, int32 pc, int32 nextPc, int32 dstOx, int32 leftOx, int32 rightOx, aluBinOpFn op) {
  jitCompPo jit = state->jit;
  assemCtxPo ctx = assemCtx(jit);
  FlexOp left = localFlex(state, pc, leftOx);
  FlexOp right = localFlex(state, pc, rightOx);
  localVarPo dst = localTarget(state, pc, dstOx);

  loadRegister(state, X16, left);
  loadRegister(state, X17, right);
  getIntVal(jit, X16);
  getIntVal(jit, X17);

  op(1, X16, X16, RG(X17), ctx);

  mkIntVal(state, pc, nextPc, X16);
  storeVar(state, pc, RG(X16), dst);
}

// Fast tagged add/sub with overflow and boxed-operand fallback (uses X16/X17 only).
void binaryIntAddSub(codeGenPo state, int32 pc, int32 nextPc, int32 dstOx, int32 leftOx, int32 rightOx,
                     logical isSub) {
  jitCompPo jit = state->jit;
  assemCtxPo ctx = assemCtx(jit);
  FlexOp left = localFlex(state, pc, leftOx);
  FlexOp right = localFlex(state, pc, rightOx);
  localVarPo dst = localTarget(state, pc, dstOx);
  codeLblPo slowLbl = newLabel(ctx);
  codeLblPo doneLbl = newLabel(ctx);

  armReg a1 = isRegisterOp(left) ? left.reg : (loadRegister(state, X16, left), X16);
  armReg a2 = isRegisterOp(right) ? right.reg : (loadRegister(state, X17, right), X17);

  tbz(a1, 0, slowLbl);
  tbz(a2, 0, slowLbl);

  if (isSub) {
    subs(X16, a1, RG(a2));
    bvs(slowLbl);
    orr(X16, X16, IM(intTg));
  }
  else {
    sub(X16, a1, IM(intTg));
    adds(X16, X16, RG(a2));
    bvs(slowLbl);
  }
  b(doneLbl);

  bind(slowLbl);
  loadRegister(state, X16, left);
  loadRegister(state, X17, right);
  getIntVal(jit, X16);
  getIntVal(jit, X17);
  if (isSub)
    sub(X16, X16, RG(X17));
  else
    add(X16, X16, RG(X17));
  mkIntVal(state, pc, nextPc, X16);

  bind(doneLbl);
  storeVar(state, pc, RG(X16), dst);
}

// Fast tagged AND/OR/XOR with boxed-operand fallback (uses X16/X17 only).
void binaryIntBitwise(codeGenPo state, int32 pc, int32 nextPc, int32 dstOx, int32 leftOx, int32 rightOx,
                      aluBinOpFn op, tagFixup fixup) {
  jitCompPo jit = state->jit;
  assemCtxPo ctx = assemCtx(jit);
  FlexOp left = localFlex(state, pc, leftOx);
  FlexOp right = localFlex(state, pc, rightOx);
  localVarPo dst = localTarget(state, pc, dstOx);
  codeLblPo slowLbl = newLabel(ctx);
  codeLblPo doneLbl = newLabel(ctx);

  armReg a1 = isRegisterOp(left) ? left.reg : (loadRegister(state, X16, left), X16);
  armReg a2 = isRegisterOp(right) ? right.reg : (loadRegister(state, X17, right), X17);

  tbz(a1, 0, slowLbl);
  tbz(a2, 0, slowLbl);

  op(1, X16, a1, RG(a2), ctx);
  if (fixup == tagOrOne)
    orr(X16, X16, IM(intTg));
  b(doneLbl);

  bind(slowLbl);
  if (a1 != X16)
    loadRegister(state, X16, left);
  if (a2 != X17)
    loadRegister(state, X17, right);
  getIntVal(jit, X16);
  getIntVal(jit, X17);
  op(1, X16, X16, RG(X17), ctx);
  mkIntVal(state, pc, nextPc, X16);

  bind(doneLbl);
  storeVar(state, pc, RG(X16), dst);
}

// Shared shape for sCEq/sCLt/sCGe (characters are always tagged).
void binaryCharCompare(codeGenPo state, int32 pc, int32 dstOx, int32 leftOx, int32 rightOx, armCond cond) {
  jitCompPo jit = state->jit;
  assemCtxPo ctx = assemCtx(jit);
  FlexOp left = localFlex(state, pc, leftOx);
  FlexOp right = localFlex(state, pc, rightOx);
  localVarPo dst = localTarget(state, pc, dstOx);

  armReg a1 = isRegisterOp(left) ? left.reg : (loadRegister(state, X16, left), X16);
  armReg a2 = isRegisterOp(right) ? right.reg : (loadRegister(state, X17, right), X17);
  cmp(a1, RG(a2));

  loadConstant(jit, trueIndex, X16);
  loadConstant(jit, falseIndex, X17);
  csel(X16, X16, X17, cond);

  storeVar(state, pc, RG(X16), dst);
}

// Shared shape for sIEq/sILt/sIGe (tagged fast path + boxed fallback).
void binaryIntCompare(codeGenPo state, int32 pc, int32 dstOx, int32 leftOx, int32 rightOx, armCond cond) {
  jitCompPo jit = state->jit;
  assemCtxPo ctx = assemCtx(jit);
  FlexOp left = localFlex(state, pc, leftOx);
  FlexOp right = localFlex(state, pc, rightOx);
  localVarPo dst = localTarget(state, pc, dstOx);
  codeLblPo slowLbl = newLabel(ctx);
  codeLblPo selLbl = newLabel(ctx);

  armReg a1 = isRegisterOp(left) ? left.reg : (loadRegister(state, X16, left), X16);
  armReg a2 = isRegisterOp(right) ? right.reg : (loadRegister(state, X17, right), X17);
  tbz(a1, 0, slowLbl);
  tbz(a2, 0, slowLbl);
  cmp(a1, RG(a2));
  b(selLbl);

  bind(slowLbl);
  if (a1 != X16)
    loadRegister(state, X16, left);
  if (a2 != X17)
    loadRegister(state, X17, right);
  getIntVal(jit, X16);
  getIntVal(jit, X17);
  cmp(X16, RG(X17));

  bind(selLbl);
  loadConstant(jit, trueIndex, X16);
  loadConstant(jit, falseIndex, X17);
  csel(X16, X16, X17, cond);

  storeVar(state, pc, RG(X16), dst);
}

// Shared shape for sFAdd/sFSub/sFMul: unbox both operands sequentially, apply FP op, tag/box into X16.
void binaryFloatOp(codeGenPo state, int32 pc, int32 nextPc, int32 dstOx, int32 leftOx, int32 rightOx,
                   fpBinOpFn op) {
  jitCompPo jit = state->jit;
  FlexOp left = localFlex(state, pc, leftOx);
  FlexOp right = localFlex(state, pc, rightOx);
  localVarPo dst = localTarget(state, pc, dstOx);

  armReg a1 = isRegisterOp(left) ? left.reg : (loadRegister(state, X16, left), X16);
  getFltVal(jit, a1, F0);
  armReg a2 = isRegisterOp(right) ? right.reg : (loadRegister(state, X16, right), X16);
  getFltVal(jit, a2, F1);
  op(Double, F0, F0, F1, assemCtx(jit));
  mkFloat(state, pc, nextPc, F0);
  storeVar(state, pc, RG(X16), dst);
}

// Shared shape for sFEq/sFLt/sFGe
void binaryFloatCompare(codeGenPo state, int32 pc, int32 dstOx, int32 leftOx, int32 rightOx, armCond cond) {
  jitCompPo jit = state->jit;
  assemCtxPo ctx = assemCtx(jit);
  FlexOp left = localFlex(state, pc, leftOx);
  FlexOp right = localFlex(state, pc, rightOx);
  localVarPo dst = localTarget(state, pc, dstOx);

  armReg a1 = isRegisterOp(left) ? left.reg : (loadRegister(state, X16, left), X16);
  getFltVal(jit, a1, F0);
  armReg a2 = isRegisterOp(right) ? right.reg : (loadRegister(state, X16, right), X16);
  getFltVal(jit, a2, F1);
  fcmp(F0, F1);

  loadConstant(jit, trueIndex, X16);
  loadConstant(jit, falseIndex, X17);
  csel(X16, X16, X17, cond);

  storeVar(state, pc, RG(X16), dst);
}

void allocSmallStruct(codeGenPo state, int32 pc, int32 livePc, int32 index, integer amnt) {
  invokeIntrinsic(state, pc, livePc, (runtimeFn)allocateObject, 2, (FlexOp[]){
                    IM(index), IM(amnt)
                  }, True, 1, (FlexOp[]){RG(RTV)});
}

void allocUnary(codeGenPo state, int32 pc, int32 livePc, int32 index, localVarPo arg) {
  invokeIntrinsic(state, pc, livePc, (runtimeFn)allocateUnary, 2, (FlexOp[]){
                    IM(index), arg->src,
                  }, True, 1, (FlexOp[]){RG(RTV)});
}

void allocBinary(codeGenPo state, int32 pc, int32 livePc, int32 index, localVarPo left, localVarPo right) {
  invokeIntrinsic(state, pc, livePc, (runtimeFn)allocateBinary, 3, (FlexOp[]){
                    IM(index), left->src, right->src
                  }, True, 1, (FlexOp[]){RG(RTV)});
}

// Tag small floats as flonums (fltTg) in X16, falling back to makeBoxedFloatBits.
void mkFloat(codeGenPo state, int32 pc, int32 livePc, fpReg dx) {
  assemCtxPo ctx = assemCtx(state->jit);
  codeLblPo zeroLbl = newLabel(ctx);
  codeLblPo tagLbl = newLabel(ctx);
  codeLblPo boxLbl = newLabel(ctx);
  codeLblPo doneLbl = newLabel(ctx);

  fmov(RG(X16), FP(dx));
  lsl(X17, X16, IM(1));
  cbz(X17, zeroLbl);

  ror(X17, X16, IM(60));
  and(X16, X17, IM(7));
  sub(X16, X16, IM(3));
  cmp(X16, IM(1));
  bhi(boxLbl);

  tbnz(X17, 2, tagLbl);
  lsr(X16, X17, IM(4));
  cbz(X16, boxLbl);

  bind(tagLbl);
  orr(X16, X17, IM(fltTg));
  b(doneLbl);

  bind(zeroLbl);
  lsr(X16, X16, IM(60));
  orr(X16, X16, IM(fltTg));
  b(doneLbl);

  bind(boxLbl);
  ror(X16, X17, IM(4));
  SaveFrameState(state);
  invokeIntrinsic(state, pc, livePc, (runtimeFn)makeBoxedFloatBits, 1, (FlexOp[]){RG(X16)}, False, 1,
                  (FlexOp[]){RG(X16)});
  RestoreFrameStateMerge(state);

  bind(doneLbl);
}

void pushFrme(codeGenPo state, int32 pc, int32 argOffset, armReg tmp) {
  jitCompPo jit = state->jit;
  assemCtxPo ctx = assemCtx(jit);
  str(AG, OF(FP, OffsetOf(StackFrame, args)));
  add(FP, FP, IM(sizeof(StackFrame)));
  adjustAG(state, pc, argOffset, tmp);
}

// Resolve the callee and branch to it. Arguments must already be staged (see loadArguments).
void emitCallInvoke(codeGenPo state, int32 pc, int32 nextPc, int32 key, int32 argPnt) {
  jitCompPo jit = state->jit;
  assemCtxPo ctx = assemCtx(jit);
  labelPo tgt = C_LBL(getConstant(key));
  codeLblPo pkgEntry = lookupPkgEntryLabel(jit, tgt);

  if (pkgEntry != Null) {
    pushFrme(state, pc, argPnt, X17);
    bl(pkgEntry);
    dropArguments(state, nextPc);
    return;
  }

  methodPo callee = labelMtd(tgt);

  if (callee != Null && hasJitCode(callee)) {
    jittedCode jitted = jitCode(callee);
    mov(X16, IM((uinteger)jitted));
  }
  else {
    loadConstant(jit, key, X16);

    // pick up the pointer to the method
    ldr(X16, OF(X16, OffsetOf(LblRecord, mtd)));
    codeLblPo noMtd = newLabel(ctx);
    cbz(X16, noMtd);
    // Pick up the jit code itself
    ldr(X16, OF(X16, OffsetOf(MethodRec, jit.code)));
    codeLblPo runMtd = newLabel(ctx);
    cbnz(X16, runMtd);

    bind(noMtd);
    bailOut(state, pc, undefinedCode);

    bind(runMtd);
  }

  pushFrme(state, pc, argPnt, X17);
  blr(X16);
  dropArguments(state, nextPc);
}

// Resolve the callee and tail-branch to it. Arguments must already be staged (see overrideArguments).
void emitTCallInvoke(codeGenPo state, int32 pc, int32 key, int32 tgtOff) {
  jitCompPo jit = state->jit;
  assemCtxPo ctx = assemCtx(jit);
  labelPo tgt = C_LBL(getConstant(key));
  codeLblPo pkgEntry = lookupPkgEntryLabel(jit, tgt);

  if (pkgEntry != Null) {
    adjustAG(state, pc, tgtOff, X17);
    str(AG, OF(STK, OffsetOf(StackRecord, args)));
    ldr(LR, OF(FP, OffsetOf(StackFrame, link) - (int32)sizeof(StackFrame)));
    b(pkgEntry);
    return;
  }

  methodPo callee = labelMtd(tgt);

  if (callee != Null && hasJitCode(callee)) {
    mov(X16, IM((uinteger)jitCode(callee)));
  }
  else {
    loadConstant(jit, key, X16);

    // pick up the pointer to the method
    ldr(X16, OF(X16, OffsetOf(LblRecord, mtd)));
    codeLblPo noMtd = newLabel(ctx);
    cbz(X16, noMtd);
    // Pick up the jit code itself
    ldr(X16, OF(X16, OffsetOf(MethodRec, jit.code)));
    codeLblPo runMtd = newLabel(ctx);
    cbnz(X16, runMtd);

    bind(noMtd);
    bailOut(state, pc, undefinedCode);

    bind(runMtd);
  }
  adjustAG(state, pc, tgtOff, X17);
  str(AG, OF(STK, OffsetOf(StackRecord,args)));

  // Pick up the old return address
  ldr(LR, OF(FP, OffsetOf(StackFrame, link) - (int32)sizeof(StackFrame)));
  br(X16);
}

// Resolve the closure's method and branch to it. lamReg must hold the closure pointer and
// arguments must already be staged (see loadLambdaArguments).
void emitOCallInvoke(codeGenPo state, int32 pc, int32 nextPc, armReg lamReg, int32 argPnt) {
  jitCompPo jit = state->jit;
  assemCtxPo ctx = assemCtx(jit);
  ldr(X16, OF(lamReg, OffsetOf(ClosureRecord, lbl)));
  ldr(X16, OF(X16, OffsetOf(LblRecord, mtd)));
  codeLblPo noMtd = newLabel(ctx);
  codeLblPo haveCode = newLabel(ctx);
  cbz(X16, noMtd);
  ldr(X16, OF(X16, OffsetOf(MethodRec, jit.code)));
  cbnz(X16, haveCode);
  bind(noMtd);
  bailOut(state, pc, undefinedCode);

  bind(haveCode);
  pushFrme(state, pc, argPnt, X17);
  blr(X16);
  dropArguments(state, nextPc);
}

// Resolve the closure's method and tail-branch to it. lamReg must hold the closure pointer and
// arguments must already be staged (see overrideArguments).
void emitTOCallInvoke(codeGenPo state, int32 pc, armReg lamReg, int32 tgtOff) {
  jitCompPo jit = state->jit;
  assemCtxPo ctx = assemCtx(jit);
  ldr(lamReg, OF(lamReg, OffsetOf(ClosureRecord, lbl)));
  ldr(lamReg, OF(lamReg, OffsetOf(LblRecord, mtd)));
  codeLblPo haveMtd = newLabel(ctx);
  codeLblPo noMtd = newLabel(ctx);
  cbz(lamReg, noMtd);
  assert(lamReg != X17);
  ldr(X17, OF(lamReg, OffsetOf(MethodRec, jit.code)));
  cbnz(X17, haveMtd);
  bind(noMtd);
  bailOut(state, pc, undefinedCode);

  bind(haveMtd);
  adjustAG(state, pc, tgtOff, X16);
  str(AG, OF(STK, OffsetOf(StackRecord,args)));
  // Pick up the old return address
  ldr(LR, OF(FP, OffsetOf(StackFrame, link) - (int32)sizeof(StackFrame)));
  br(X17);
}

retCode handleBreakTable(codeGenPo state, ssaInsPo code, blockPo block, int32 pc, int32 limit) {
  jitCompPo jit = state->jit;
  assemCtxPo ctx = assemCtx(jit);
  while (pc < limit) {
    check(code[pc].op.op == sBreak, "Expecting a Break instruction");
    blockPo tgtBlock = targetBlock(block, pc + opand(1), sBlock);
    b(breakLabel(tgtBlock));
    pc += 2;
  }
  return Ok;
}

void populateLocals(codeGenPo state, int32 arity, registerMap registerArgs) {
  for (int32 ix = 0; ix < state->numLocals; ix++) {
    state->locals[ix].inUse = False;
    state->locals[ix].desc = Null;
    state->voided[ix] = False;
  }

  int32 regArgCnt = 0;
  for (int32 ax = 0; ax < arity; ax++) {
    varDescPo desc = findVar(state->analysis, ax);
    localVarPo var = findSpareLocal(state, 0);
    state->voided[state->argMark + ax] = False;

    var->inUse = True;
    var->inited = True;
    var->desc = desc;
    if (lineDebugging == noTracing) {
      armReg rg = nxtAvailReg(registerArgs);
      if (rg != XZR) {
        var->src = RG(rg);
        var->stashed = False;
        registerArgs = dropReg(registerArgs, rg);
        reserveReg(state->jit, rg);
        regArgCnt++;
        continue;
      }
    }
    var->stkOff = ax;
    var->stashed = True;
    var->src = varFlex(var->stkOff);
  }

#ifdef TRACEJIT
  if (traceJit >= detailedTracing) {
    showRegisterMap(logFile, registerArgs);
  }
#endif
}

int32 loadArguments(codeGenPo state, int32 livePc, int32 argBase, int32 arity) {
  registerMap argRegs = defaultArgRegs();
  ArgSpec operands[arity];
  int32 currVarLimit = stashLiveLocals(state, livePc, True); // save vars that will be live after the call
  for (int32 ix = 0; ix < arity; ix++) {
    FlexOp argSrc = sourceOperandFlex(state, argBase, ix);
    if (lineDebugging == noTracing) {
      armReg ax = nxtAvailReg(argRegs);
      if (ax != XZR) {
        argRegs = dropReg(argRegs, ax);
        operands[ix] = argSpec(argSrc, RG(ax));
        continue;
      }
    }
    int32 argSlot = currVarLimit - arity + ix;
    operands[ix] = argSpec(argSrc, OF(AG,argSlot*pointerSize));
  }
  shuffleVars(state->jit, operands, arity, &state->jit->freeRegs);
  voidOutFrameLocals(state, livePc, currVarLimit, state->jit->freeRegs & ~(defaultArgRegs() & ~argRegs));
  return currVarLimit - arity; // return how must space is needed to preserve current locals and arguments.
}

int32 loadLambdaArguments(codeGenPo state, int32 livePc, int32 argBase, int32 arity, armReg lamReg) {
  registerMap argRegs = defaultArgRegs();
  ArgSpec operands[arity];
  int32 currVarLimit = stashLiveLocals(state, livePc, True); // save vars that will be live after the call
  for (int32 ix = 0; ix < arity; ix++) {
    FlexOp argSrc = ix == 0 ? OF(lamReg, OffsetOf(ClosureRecord, free)) : sourceOperandFlex(state, argBase, ix - 1);
    if (lineDebugging == noTracing) {
      armReg ax = nxtAvailReg(argRegs);
      if (ax != XZR) {
        argRegs = dropReg(argRegs, ax);
        operands[ix] = argSpec(argSrc, RG(ax));
        continue;
      }
    }
    int32 argSlot = currVarLimit - arity + ix;
    operands[ix] = argSpec(argSrc, OF(AG,argSlot*pointerSize));
  }
  shuffleVars(state->jit, operands, arity, &state->jit->freeRegs);
  voidOutFrameLocals(state, livePc, currVarLimit, state->jit->freeRegs & ~(defaultArgRegs() & ~argRegs));
  return currVarLimit - arity; // return how must space is needed to preserve current locals and arguments.
}

int32 loadEscapeArguments(codeGenPo state, int32 pc, int32 livePc, int32 arity, int32 argBase) {
  ArgSpec operands[arity + 1];

  operands[0] = argSpec(RG(PR), RG(X0));
  registerMap argRegs = dropReg(defaultArgRegs(), X0);

  int32 currVarLimit = stashLiveLocals(state, livePc, True); // save vars that will be live after the call

  for (int32 ix = 0; ix < arity; ix++) {
    FlexOp argSrc = sourceOperandFlex(state, argBase, ix);
    armReg ax = nxtAvailReg(argRegs);
    int32 argSlot = currVarLimit - arity + ix;
    if (ax != XZR) {
      argRegs = dropReg(argRegs, ax);
      operands[ix + 1] = argSpec(argSrc, RG(ax));
    }
    else {
      operands[ix + 1] = argSpec(argSrc, OF(AG,argSlot*pointerSize));
    }
  }
  shuffleVars(state->jit, operands, arity + 1, &state->jit->freeRegs);

  voidOutFrameLocals(state, livePc, currVarLimit, state->jit->freeRegs & ~(defaultArgRegs() & ~argRegs));
  return currVarLimit;                             // return how must space is needed to preserve current locals.
}

int32 overrideArguments(codeGenPo state, registerMap argRegs, int32 argPc, int32 arity) {
  ArgSpec operands[arity];

  int32 callerArity = mtdArity(state->jit->mtd);
  int32 tgtOff = callerArity - arity;

  for (int32 ix = 0; ix < arity; ix++) {
    FlexOp arg = sourceOperandFlex(state, argPc, ix);
    if (lineDebugging == noTracing) {
      armReg rx = nxtAvailReg(argRegs);
      if (rx != XZR) {
        argRegs = dropReg(argRegs, rx);
        operands[ix] = argSpec(arg, RG(rx));
        continue;
      }
    }
    int32 argSlot = tgtOff + ix;
    operands[ix] = argSpec(arg, OF(AG,argSlot*pointerSize));
  }
  shuffleVars(state->jit, operands, arity, &state->jit->freeRegs);
  return tgtOff;
}

void adjustAG(codeGenPo state, int32 pc, int32 tgtOff, armReg tmp) {
  int32 delta = tgtOff * pointerSize;
  assemCtxPo ctx = assemCtx(state->jit);
  if (delta > 0) {
    if (is12bit(delta))
      add(AG, AG, IM(delta));
    else {
      mov(tmp, IM(delta));
      add(AG, AG, RG(tmp));
    }
  }
  else if (delta < 0) {
    delta = -delta;
    if (is12bit(delta))
      sub(AG, AG, IM(delta));
    else {
      mov(tmp, IM(delta));
      sub(AG, AG, RG(tmp));
    }
  }
}

void dropArguments(codeGenPo state, int32 pc) {
  retireExpiredVars(state, pc);
  resetRegMap(state->jit, defltAvailRegSet());
}

localVarPo findPhiVariable(codeGenPo state, int32 pc, int32 vrNo) {
  localVarPo var = localTarget(state, pc, vrNo);
  if (!var->desc->registerCandidate) {
    storeVar(state, pc, RG(XZR), var);
    state->voided[state->argMark + var->stkOff] = True;
  }
  return var;
}

void storeVar(codeGenPo state, int32 pc, FlexOp val, localVarPo var) {
  if (!var->inited) {
    if (var->desc->registerCandidate && haveFreeReg(state->jit)) {
      FlexOp rg = RG(findARegister(state, pc));
      storeFlex(state, pc, val, rg);
      var->inited = True;
      var->stashed = False;
      var->src = rg;
    }
    else {
      var->stkOff = nextStkOff(state, pc);
      var->src = varFlex(var->stkOff);
      storeFlex(state, pc, val, var->src);
      var->inited = True;
      var->stashed = True;
    }
  }
  else {
    assert(var->desc->kind == valof);
    storeFlex(state, pc, val, var->src);
  }
}

FlexOp varSrc(codeGenPo state, int32 pc, localVarPo var) {
  if (!var->inited) {
    if (var->desc->registerCandidate && haveFreeReg(state->jit)) {
      FlexOp rg = RG(findARegister(state, pc));
      var->inited = True;
      var->stashed = False;
      var->src = rg;
      return rg;
    }
    else {
      var->stkOff = nextStkOff(state, pc);
      var->src = varFlex(var->stkOff);
      var->inited = True;
      var->stashed = True;
      return var->src;
    }
  }
  return var->src;
}

localVarPo localSource(codeGenPo state, int32 pc, int32 lx) {
  varDescPo varDesc = findVar(state->analysis, lx);
  for (int32 ix = 0; ix < state->numLocals; ix++) {
    localVarPo lcl = &state->locals[ix];
    if (lcl->desc == varDesc)
      return lcl;
  }
  return Null;
}

localVarPo localTarget(codeGenPo state, int32 pc, int32 lx) {
  varDescPo desc = findVar(state->analysis, lx);
  for (int32 ix = 0; ix < state->numLocals; ix++) {
    localVarPo lcl = &state->locals[ix];
    if (lcl->inUse && lcl->desc == desc)
      return lcl;
  }
  localVarPo slot = findSpareLocal(state, pc);

  if (slot != Null) {
    slot->inUse = True;
    slot->inited = False;
    slot->desc = desc;
    slot->stashed = False;
  }

  return slot;
}

logical registerInUse(codeGenPo state, FlexOp src) {
  for (int32 ix = 0; ix < state->numLocals; ix++) {
    if (state->locals[ix].inUse && sameFlexOp(state->locals[ix].src, src)) {
      return True;
    }
  }
  return False;
}

void retireExpiredVars(codeGenPo state, int32 pc) {
  for (int32 ix = 0; ix < state->numLocals; ix++) {
    localVarPo lcl = &state->locals[ix];
    if (lcl->inUse) {
      varDescPo desc = lcl->desc;
      if (desc->end <= pc) {
#ifdef TRACEJIT
        if (traceJit >= detailedTracing) {
          outMsg(logFile, "Retire variable %V at %d\n", lcl, pc);
        }
#endif
        lcl->inUse = False;
        state->voided[state->argMark + desc->varNo] = False;
        if (isRegisterOp(lcl->src) && !registerInUse(state, lcl->src)) {
          releaseReg(state->jit, lcl->src.reg);
          lcl->src = RG(XZR);
        }
      }
    }
  }
}

int32 operand(codeGenPo state, int32 pc, int32 ox) {
  return state->code[pc + ox].op.ltrl;
}

FlexOp localFlex(codeGenPo state, int32 pc, int32 vrNo) {
  localVarPo lcl = localSource(state, pc, vrNo);
  return lcl->src;
}

FlexOp sourceOperandFlex(codeGenPo state, int32 pc, int32 ax) {
  return localFlex(state, pc, opand(ax));
}

localVarPo operandVar(codeGenPo state, int32 pc, int32 ax) {
  return localSource(state, pc, opand(ax));
}

void srcHasIndex(codeGenPo state, int32 pc, FlexOp src, int32 index) {
  jitCompPo jit = state->jit;
  assemCtxPo ctx = assemCtx(jit);
  armReg tmp = (isRegisterOp(src) && src.reg == X16) ? X17 : X16;
  codeLblPo flLbl = newLabel(ctx);

  loadRegister(state, tmp, src);
  tst(tmp, IM(0b11));
  bne(flLbl);

  ldrw(tmp, OF(tmp, OffsetOf(TermHead, lblIndex))); // pick up the class

  if (is12bit(index))
    cmp_w(tmp, IM(index));
  else if (haveFreeReg(jit)) {
    armReg tmp2 = findARegister(state, pc);
    mov_w(tmp2, IM(index));
    cmp_w(tmp, RG(tmp2));
    releaseReg(jit, tmp2);
  }
  else {
    stp(X0, XZR, PRX(SP, -16));
    mov_w(X0, IM(index));
    cmp_w(tmp, RG(X0));
    ldp(X0, XZR, PSX(SP, 16));
  }
  bind(flLbl);
}

ValueReturn invokeJitMethod(enginePo P, methodPo mtd) {
  jittedCode code = jitCode(mtd);
  stackPo stk = P->stk;
  int32 arity = lblArity(mtdLabel(mtd));
  int32 numArgRegisters = maxArgRegister + 1;
  int64 argCount = (numArgRegisters - arity) << 2;
  ptrPo exitSP = stk->sp + arity - 1;

  termPo val = voidEnum;

  asm("stp x29,x30, [sp, #-16]!\n"
    "stp x8,x9, [sp, #-16]!\n"
    "stp x10,x11, [sp, #-16]!\n"
    "stp x12,x13, [sp, #-16]!\n"
    "stp x17,x19, [sp, #-16]!\n"
    "mov x14, %[stk]\n"
    "ldr x13, %[ag]\n"
    "mov x12, %[constants]\n"
    "mov x15, %[process]\n"
    "mov x16, %[code]\n"
    "mov x0, %[argcount]\n"
    "adr x1, 1f\n"
    "add x1, x1, x0\n"
    "br  x1\n"
    "1: ldr X7, [x13, #56]\n"
    "ldr x6, [x13, #48]\n"
    "ldr x5, [x13, #40]\n"
    "ldr x4, [x13, #32]\n"
    "ldr x3, [x13, #24]\n"
    "ldr x2, [x13, #16]\n"
    "ldr x1, [x13, #8]\n"
    "ldr x0, [x13, #0]\n"
    "ldr x29, %[fp]\n"
    "blr x16\n"
    "str X13, [x14,#%c[argsOff]]\n"
    "str x29, [x14,#%c[fpOff]]\n"
    "ldp x17,x19, [sp], #16\n"
    "ldp x12,x13, [sp], #16\n"
    "mov %[val], x10\n"
    "ldp x10,x11, [sp], #16\n"
    "ldp x8,x9, [sp], #16\n"
    "ldp x29,x30, [sp], #16\n"
    : [val] "=r" (val)
    : [process]"r"(P), [stk] "r"(stk), [code] "r"(code), [ag] "m"(stk->args), [argcount] "r" (argCount),
    [constants] "r"(constAnts),[fp] "m"(stk->fp),
    [argsOff] "i" (OffsetOf(StackRecord, args)), [fpOff] "i" (OffsetOf(StackRecord, fp))
    : "x0", "x1", "x2", "x3", "x4", "x5", "x6", "x7", "x8", "x9", "x10","x11", "x12", "x13", "x14", "x15", "x16",
    "memory");

  P->stk->sp = exitSP;
  return (ValueReturn){.value = val, .status = Normal};
}
