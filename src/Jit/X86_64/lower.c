//
// Created by Francis McCabe on 7/9/20.
//
#include <config.h>
#if defined(__x86_64__) || defined(_M_X64)
#include <cpuid.h>
#endif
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

static logical hasFma3(void) {
#if defined(__x86_64__) || defined(_M_X64)
  static int8 cached = -1;
  if (cached < 0) {
    unsigned int eax = 0, ebx = 0, ecx = 0, edx = 0;
    if (__get_cpuid(1, &eax, &ebx, &ecx, &edx) &&
        (ecx & (1u << 12)) && (ecx & (1u << 27)) && (ecx & (1u << 28))) {
      unsigned int xcr0_lo = 0, xcr0_hi = 0;
      __asm__ volatile("xgetbv" : "=a"(xcr0_lo), "=d"(xcr0_hi) : "c"(0));
      cached = ((xcr0_lo & 0x6u) == 0x6u) ? 1 : 0;
    } else {
      cached = 0;
    }
  }
  return cached ? True : False;
#else
  return False;
#endif
}

/* Lower Star VM code to X86_64 code */
/*
 * RAX = scratch register
 * RDX = RTV = return value / X2 = argument 3
 * RDI = X0 = argument 1
 * RSI = X1 = argument 2
 * RCX = X3 = argument 4
 * R8  = X4 = argument 5
 * R9  = X5 = argument 6
 * R10 = X16 = intra-procedure call scratch register / lambda register
 * R11 = LR = link register (holds return address for calls)
 * R12 = CO = constants vector pointer
 * R13 = AG = args pointer (points to arguments on stack frame)
 * R14 = STK = current stack structure pointer
 * R15 = PR = current process structure pointer
 * RBP = FP = frame pointer
 * RSP = SP = system stack pointer (only used when entering C calls)
 * RBX = unused callee-saved scratch register
 *
 * Float operand registers:
 * F0-F15 = XMM0-XMM15
 */

static retCode jitBlock(blockPo block, codeGenPo state, ssaInsPo code, int32 from, int32 endPc);

static void pushFrme(codeGenPo state, int32 pc, int32 argOffset);
static void allocSmallStruct(codeGenPo state, int32 pc, int32 livePc, int32 index, integer amnt);
static void allocUnary(codeGenPo state, int32 pc, int32 livePc, int32 index, localVarPo arg);
static void allocBinary(codeGenPo state, int32 pc, int32 livePc, int32 index, localVarPo left, localVarPo right);
static mcRegister allocCallArgVector(codeGenPo state, int32 argPc, int32 livePc);
static retCode handleBreakTable(codeGenPo state, ssaInsPo code, blockPo block, int32 pc, int32 limit);
static void boxAndStoreFloat(codeGenPo state, int32 pc, int32 livePc, fpReg dx, localVarPo dst);
static void populateLocals(codeGenPo state, int32 arity, registerMap registerArgs);
static int32 operand(codeGenPo state, int32 pc, int32 ox);
static FlexOp localFlex(codeGenPo state, int32 pc, int32 vrNo);
static FlexOp sourceOperandFlex(codeGenPo state, int32 pc, int32 ax);
static localVarPo operandVar(codeGenPo state, int32 pc, int32 ax);
static int32 loadArguments(codeGenPo state, int32 livePc, int32 argBase, int32 arity);
static int32 loadLambdaArguments(codeGenPo state, int32 pc, int32 livePc, int32 argBase, int32 arity,
                                 int32 lamVar, mcRegister lamReg);
static int32 loadEscapeArguments(codeGenPo state, int32 pc, int32 livePc, int32 arity, int32 argBase);
static void dropArguments(codeGenPo state, int32 pc, int32 tgtOff);
static int32 overrideArguments(codeGenPo state, registerMap argRegs, int32 argPc, int32 arity);
// As overrideArguments, but `extra` is moved into `extraReg` as part of the same parallel
// move. sTOCall needs this for the closure because any register may be the source or
// destination of one of the argument moves.
static int32 overrideArgumentsAnd(codeGenPo state, registerMap argRegs, int32 argPc, int32 arity,
                                  FlexOp extra, mcRegister extraReg);
static void adjustAG(codeGenPo state, int32 pc, int32 tgtOff);
static localVarPo findPhiVariable(codeGenPo state, int32 pc, int32 vrNo);
static void storeVar(codeGenPo state, int32 pc, FlexOp val, localVarPo var);
static FlexOp varSrc(codeGenPo state, int32 pc, localVarPo var);

static void srcHasIndex(codeGenPo state, int32 pc, FlexOp src, int32 index);

static void retireExpiredVars(codeGenPo state, int32 pc);
static logical registerInUse(codeGenPo state, FlexOp src);

typedef void (*aluBinOpFn)(FlexOp dst, FlexOp src, assemCtxPo ctx);
typedef void (*fpBinOpFn)(FlexOp dst, FlexOp src, assemCtxPo ctx);

// Resolve an operand to a register for read-only use (the caller never writes through
// the returned register): if already a register, use it directly -- no allocation, no
// liveness check needed, since nothing here mutates it. Otherwise load into a fresh
// scratch register. *allocated tells the caller whether it owns a register it must
// release; do not use this for an operand the caller will also write to (see
// operandRegister for that case).
static mcRegister readOperandRegister(codeGenPo state, int32 pc, FlexOp src, logical *allocated);

// Resolve an operand to a register for a destructive binary op: if the operand is
// already in a register AND this use is its last (desc->end <= nextPc, i.e. no
// recorded use at or after nextPc) AND that register isn't `avoid` (the register
// already chosen for the other operand -- guards against e.g. `X op X` aliasing,
// where reusing X's register for both operands would corrupt the first operation's
// input before the second reads it), operate on that register directly. Otherwise
// copy into a fresh register, exactly as before. Pass XZR for `avoid` when there is
// no other operand register to avoid yet (i.e. when resolving the first operand).
// *allocated tells the caller whether it owns a register it must release: when the
// reuse branch fires, the returned register is still owned by the (about to expire)
// local variable slot, and retireExpiredVars will release it once the variable
// actually retires -- releasing it again here would double-free it.
static mcRegister operandRegister(codeGenPo state, int32 pc, int32 nextPc, int32 varOx, FlexOp src, mcRegister avoid,
                                   logical *allocated);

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
static void binaryIntShift(codeGenPo state, int32 pc, int32 nextPc, ssaOp op, int32 dstOx, int32 leftOx,
                           int32 rightOx);
static void binaryIntCompare(codeGenPo state, int32 pc, int32 dstOx, int32 leftOx, int32 rightOx, uint8 cond);
static void binaryCharCompare(codeGenPo state, int32 pc, int32 dstOx, int32 leftOx, int32 rightOx, uint8 cond);
static void loadFloat(codeGenPo state, int32 pc, FlexOp src, fpReg tgt);
static void binaryFloatOp(codeGenPo state, int32 pc, int32 nextPc, int32 dstOx, int32 leftOx, int32 rightOx,
                          fpBinOpFn op);
static void binaryFloatCompare(codeGenPo state, int32 pc, int32 dstOx, int32 leftOx, int32 rightOx, uint8 cond);
static mcRegister dstRegOf(localVarPo dst);
static mcRegister pickScratchAvoiding(FlexOp left, FlexOp right, localVarPo dst);

#define opand(ox) operand(state, pc, (ox))

// The divide-by-zero path shared by IDiv/IMod/FDiv/FMod: unwind to the try frame
// the token names. It never falls through, so the generator's view of the frame
// is rolled back - see saveFrameState.
static void unwindDivZero(codeGenPo state, int32 pc, int32 livePc, int32 tokVar) {
  jitCompPo jit = state->jit;
  assemCtxPo ctx = assemCtx(jit);

  SaveFrameState(state);
  stashLiveLocals(state, pc, True);
  mcRegister tokReg = findMcRegister(state, pc);
  loadRegister(state, tokReg, localFlex(state, pc, tokVar));
  invokeIntrinsic(state, pc, livePc, (runtimeFn)jitUnwindTry, 3,
                  (FlexOp[]){RG(PR), RG(tokReg), constantFlex(divZeroIndex)}, True, 1, (FlexOp[]){RG(RTV)});
  ldr(X16, OF(STK, OffsetOf(StackRecord, pc)));
  br(X16);
  RestoreFrameState(state);
}

// Shared lowering for sIDiv and sIMod. Tests the divisor for zero before touching
// RAX/RDX so the unwind path keeps all free registers and balanced RSP, then runs
// cqo/idiv with at most one allocated scratch register (borrowing RCX via stack if
// every register other than RAX/RDX is live).
static void intDivMod(codeGenPo state, int32 pc, int32 nextPc, int32 tokOx, int32 dstOx,
                      int32 leftOx, int32 rightOx, logical isMod) {
  jitCompPo jit = state->jit;
  assemCtxPo ctx = assemCtx(jit);
  FlexOp left = localFlex(state, pc, leftOx);
  FlexOp right = localFlex(state, pc, rightOx);
  localVarPo dst = localTarget(state, pc, dstOx);

  registerMap freeAtStart = jit->freeRegs;
  logical raxInUse = !isRegInMap(freeAtStart, RAX);
  logical rdxInUse = !isRegInMap(freeAtStart, RDX);

  // Prefer a free register other than RAX/RDX for the divisor; fall back to RAX/RDX
  // when all other registers are occupied, or spill RCX/RBX (avoiding dst) when zero regs are free.
  registerMap nonAxDx = dropReg(dropReg(jit->freeRegs, RAX), RDX);
  logical spilledDivisor = False;
  mcRegister divisor;
  if (nonAxDx != emptyRegSet()) {
    divisor = nxtAvailReg(nonAxDx);
    reserveReg(jit, divisor);
  }
  else if (haveFreeReg(jit)) {
    divisor = findMcRegister(state, pc);
  }
  else {
    spilledDivisor = True;
    divisor = (dstRegOf(dst) == RCX) ? RBX : RCX;
    push(RG(divisor));
  }

  loadRegister(state, divisor, right);
  getIntVal(jit, divisor);

  codeLblPo skip = newLabel(ctx);
  cbnz(divisor, skip);

  {
    SaveFrameState(state);
    if (spilledDivisor)
      pop(RG(divisor)); // restore spilled reg and balance RSP before unwinding
    else
      releaseReg(jit, divisor); // dead on the unwind path; guarantees a reg for tokReg
    unwindDivZero(state, pc, nextPc, tokOx);
    RestoreFrameState(state);
  }
  bind(skip);

  if (raxInUse) push(RG(RAX));
  if (rdxInUse) push(RG(RDX));

  logical borrowedRcx = !spilledDivisor && (divisor == RAX || divisor == RDX);
  mcRegister divReg = divisor;
  if (borrowedRcx) {
    push(RG(RCX));
    mov(RG(RCX), RG(divisor));
    divReg = RCX;
    if (isRegisterOp(left) && left.op.reg == RCX)
      mov(RG(RAX), BS(RSP, 0));
    else
      loadRegister(state, RAX, left);
  }
  else if (spilledDivisor && isRegisterOp(left) && left.op.reg == divisor) {
    // Stack holds [RDX (0), RAX (8), orig_divisor (16)] since both raxInUse and rdxInUse are true.
    mov(RG(RAX), BS(RSP, 16));
  }
  else {
    loadRegister(state, RAX, left);
  }

  getIntVal(jit, RAX);
  // Guard INT64_MIN / -1 against x86_64 #DE trap: quotient wraps to INT64_MIN, remainder is 0.
  codeLblPo doDiv = newLabel(ctx);
  codeLblPo divDone = newLabel(ctx);
  cmp(RG(divReg), IM(-1));
  jne(doDiv);
  mov(RG(RDX), RG(RAX));
  neg(RG(RDX));
  jno(doDiv);
  xor(RG(RDX), RG(RDX));
  jmp(LB(divDone));

  bind(doDiv);
  cqo();
  idiv(RG(divReg));
  bind(divDone);

  mcRegister resSrc = isMod ? RDX : RAX;
  if (divisor != resSrc)
    mov(RG(divisor), RG(resSrc));

  if (borrowedRcx) pop(RG(RCX));
  if (rdxInUse) pop(RG(RDX));
  if (raxInUse) pop(RG(RAX));

  mkIntVal(state, pc, nextPc, divisor, spilledDivisor);
  storeVar(state, pc, RG(divisor), dst);
  if (spilledDivisor)
    pop(RG(divisor));
  else
    releaseReg(jit, divisor);
}

void debug_state(codeGenPo state) {
  volatile int dummy = 0;
}

retCode jitInstructions(jitCompPo jit, methodPo mtd, registerMap argRegisters, char* errMsg, integer msgLen) {
#ifdef TRACEJIT
  if (traceJit > noTracing) {
    showMethodCode(logFile, "Jit method", mtd);
  }
#endif

  AnalysisRecord analysis;

  retCode ret;
  logical failed = False;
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
      mov(BS(FP, OffsetOf(StackFrame, link) - (int32)sizeof(StackFrame)), RG(LR));
    }

    // profileCalls (-C/--call-counts) is only wired up for the ARM64 backend so far -- see
    // src/Jit/ARM64/lower.c. This build's host architecture decides which backend is actually
    // compiled (src/Jit/CMakeLists.txt), so it hasn't been possible to test an X86_64 version here.

    ret = jitBlock(&block, &state, entryPoint(mtd), 0, codeSize(mtd));
    failed = state.jit->failed;
    debug_state(&state);
  }


  tearDownAnalysis(&analysis);
  return (ret == Ok && failed) ? Error : ret;
}

retCode jitBlock(blockPo block, codeGenPo state, ssaInsPo code, int32 from, int32 endPc) {
  retCode ret = Ok;
  jitCompPo jit = state->jit;
  assemCtxPo ctx = assemCtx(jit);

#ifdef TRACEJIT
  if (traceJit >= generalTracing) {
    outMsg(logFile, "Jit block %d -> %d\n%_", from, endPc);
    flushOut();
  }
#endif
  for (int32 pc = from; ret == Ok && !state->jit->failed && pc < endPc;) {
    retireExpiredVars(state, pc);
    verifyState(state, pc);
#ifdef TRACEJIT
    if (traceJit >= detailedTracing) {
      dumpState(state, pc);
    }
    if (traceJit >= generalTracing) {
      showIns(logFile, state->mtd, Null, &code[pc]);
      outMsg(logFile, "\n%_");
      flushOut();
    }
#endif
    switch (code[pc].op.op) {
    case sHalt: {
      // Stop execution
      int32 insSize = 2;
      FlexOp src = localFlex(state, pc, opand(1));
      invokeIntrinsic(state, pc, pc + insSize, (runtimeFn)star_exit, 1, (FlexOp[]){src}, False, 0,
                      Null);
      pc += insSize;
      continue;
    }
    case sAbort: {
      // abort with message
      int32 insSize = 3;
      mcRegister loc = findMcRegister(state, pc);
      adr(loc, here());
      str(loc, OF(STK,OffsetOf(StackRecord,pc)));
      FlexOp val = sourceOperandFlex(state, pc, 2);
      loadConstant(jit, opand(1), loc);
      invokeIntrinsic(state, pc, pc + insSize, (runtimeFn)abort_star, 3, (FlexOp[]){RG(PR), RG(loc), val},
                      False, 0, Null);
      releaseReg(jit, loc);
      pc += insSize;
      continue;
    }
    case sCall: {
      int32 insSize = opand(2) + 3;
      int32 key = opand(1);
      int32 arity = lblArity(C_LBL(getConstant(key)));
      int32 nextPc = pc + insSize;

      labelPo tgt = C_LBL(getConstant(key));
#ifdef TRACEJIT
      if (traceJit >= detailedTracing) {
        methodPo debug_callee = labelMtd(tgt);
        outMsg(logFile, "JIT Call pc %d target: %s (", pc, tgt->lbl.name);
        for (int i = 0; tgt->lbl.name[i] != 0; i++) {
          outMsg(logFile, "%02x ", (unsigned char)tgt->lbl.name[i]);
        }
        outMsg(logFile, "), mtd: 0x%lx, jit: 0x%lx\n",
               (long)debug_callee, debug_callee != Null ? (long)debug_callee->jit.code : 0L);
      }
#endif
      methodPo callee = labelMtd(tgt);

      int32 argPnt = loadArguments(state, nextPc, pc + 3, arity);
      codeLblPo pkgEntry = lookupPkgEntryLabel(jit, tgt);
      if (pkgEntry != Null) {
        pushFrme(state, pc, argPnt);
        codeLblPo rtn = newLabel(ctx);
        lea(RG(LR), LB(rtn));
        jmp(LB(pkgEntry));
        bind(rtn);
        dropArguments(state, nextPc, argPnt);
        pc = nextPc;
        continue;
      }

      if (callee != Null && hasJitCode(callee)) {
        jittedCode jitted = jitCode(callee);
#ifdef TRACEJIT
        if (traceJit >= detailedTracing) {
          outMsg(logFile, "JIT Call pc %d EMITTING jit: 0x%lx\n", pc, (long)jitted);
        }
#endif
        mov(RG(R10), IM((uinteger)jitted));
      }
      else {
        loadConstant(jit, key, R10);

        // pick up the pointer to the method
        mov(RG(R10), BS(R10, OffsetOf(LblRecord, mtd)));
        codeLblPo noMtd = newLabel(ctx);
        test(RG(R10), RG(R10));
        je(noMtd);
        // Pick up the jit code itself
        mov(RG(R10), BS(R10, OffsetOf(MethodRec, jit.code)));
        codeLblPo runMtd = newLabel(ctx);
        test(RG(R10), RG(R10));
        jne(runMtd);

        bind(noMtd);
        bailOut(state, pc, undefinedCode);

        bind(runMtd);
      }

      pushFrme(state, pc, argPnt);

      codeLblPo rtn = newLabel(ctx);
      lea(RG(LR), LB(rtn)); // Use LR (R11) symbolically
      jmp(RG(R10));
      bind(rtn);
      dropArguments(state, nextPc, argPnt);
      pc = nextPc;
      continue;
    }
    case sOCall: {
      int32 numArgs = opand(2);
      int32 insSize = numArgs + 3;
      int32 nextPc = pc + insSize;
      int32 lamVar = opand(1);
      FlexOp lam = localFlex(state, pc, lamVar); // Pick up the closure

      codeLblPo haveMtd = newLabel(ctx);
      srcHasIndex(state, pc, lam, closureIndex);
      je(haveMtd);
      bailOut(state, pc, undefinedCode);

      bind(haveMtd);
      mcRegister lamReg = X16;
      int32 argPnt = loadLambdaArguments(state, pc, nextPc, pc + 3, numArgs, lamVar, lamReg) - 1;
      ldr(X0, OF(lamReg, OffsetOf(ClosureRecord, free)));
      ldr(lamReg, OF(lamReg, OffsetOf(ClosureRecord, lbl)));
      ldr(lamReg, OF(lamReg, OffsetOf(LblRecord, mtd)));
      codeLblPo noMtd = newLabel(ctx);
      codeLblPo haveCode = newLabel(ctx);
      cbz(lamReg, noMtd);
      ldr(X16, OF(lamReg, OffsetOf(MethodRec, jit.code)));
      cbnz(X16, haveCode);
      bind(noMtd);
      bailOut(state, pc, undefinedCode);
      bind(haveCode);
      pushFrme(state, pc, argPnt);
      blr(X16);
      dropArguments(state, pc + insSize, argPnt);
      pc = nextPc;
      continue;
    }
    case sTCall: {
      int32 insSize = opand(2) + 3;
      int32 nextPc = pc + insSize;
      int32 key = opand(1);
      labelPo tgt = C_LBL(getConstant(key));
#ifdef TRACEJIT
      if (traceJit >= detailedTracing) {
        methodPo debug_callee = labelMtd(tgt);
        outMsg(logFile, "JIT TCall pc %d target: %s, mtd: 0x%lx, jit: 0x%lx\n",
               pc, tgt->lbl.name, (long)debug_callee, debug_callee != Null ? (long)debug_callee->jit.code : 0L);
      }
#endif
      int32 arity = lblArity(tgt);
      methodPo callee = labelMtd(tgt);

      int32 argPc = pc + 3;
      int32 tgtOff = overrideArguments(state, defaultArgRegs(), argPc, arity);
      codeLblPo pkgEntry = lookupPkgEntryLabel(jit, tgt);
      if (pkgEntry != Null) {
        adjustAG(state, pc, tgtOff);
        mov(BS(STK, OffsetOf(StackRecord, args)), RG(AG));
        mov(RG(LR), BS(FP, OffsetOf(StackFrame, link) - (int32)sizeof(StackFrame)));
        jmp(LB(pkgEntry));
        pc = nextPc;
        continue;
      }

      if (callee != Null && hasJitCode(callee)) {
        jittedCode jitted = jitCode(callee);
#ifdef TRACEJIT
        if (traceJit >= detailedTracing) {
          outMsg(logFile, "JIT TCall pc %d EMITTING jit: 0x%lx\n", pc, (long)jitted);
        }
#endif
        mov(RG(R10), IM((uinteger)jitted));
      }
      else {
        loadConstant(jit, key, R10);

        // pick up the pointer to the method
        mov(RG(R10), BS(R10, OffsetOf(LblRecord, mtd)));
        codeLblPo noMtd = newLabel(ctx);
        test(RG(R10), RG(R10));
        je(noMtd);
        // Pick up the jit code itself
        mov(RG(R10), BS(R10, OffsetOf(MethodRec, jit.code)));
        codeLblPo runMtd = newLabel(ctx);
        test(RG(R10), RG(R10));
        jne(runMtd);

        bind(noMtd);
        bailOut(state, pc, undefinedCode);

        bind(runMtd);
      }
      adjustAG(state, pc, tgtOff);
      mov(BS(STK, OffsetOf(StackRecord, args)), RG(AG));

      // Pick up the old return address
      mov(RG(LR), BS(FP, OffsetOf(StackFrame, link) - (int32)sizeof(StackFrame)));
      jmp(RG(R10));
      pc = nextPc;
      continue;
    }
    case sTOCall: {
      int32 insSize = opand(2) + 3;
      int32 numArgs = opand(2);
      int32 argPc = pc + 3;
      int32 nextPc = pc + insSize;
      FlexOp lam = sourceOperandFlex(state, pc, 1); // Pick up the closure

      codeLblPo haveMtd0 = newLabel(ctx);
      srcHasIndex(state, pc, lam, closureIndex);
      je(haveMtd0);
      bailOut(state, pc, undefinedCode);

      bind(haveMtd0);
      // The closure travels as part of the argument shuffle rather than being loaded
      // into a register beforehand, since any register may be overwritten by the
      // argument permutation. X0 is not in lambdaArgRegs(), so it is a safe destination.
      mcRegister lamReg = X0;
      int32 tgtOff = overrideArgumentsAnd(state, lambdaArgRegs(), argPc, numArgs, lam, lamReg) - 1;

      ldr(X16, OF(lamReg, OffsetOf(ClosureRecord, lbl)));
      ldr(X16, OF(X16, OffsetOf(LblRecord, mtd)));
      // the free vars overwrite lamReg, so this has to come after the label is extracted
      ldr(X0, OF(lamReg, OffsetOf(ClosureRecord, free)));
      codeLblPo haveMtd = newLabel(ctx);
      codeLblPo noMtd = newLabel(ctx);
      cbz(X16, noMtd);
      ldr(X16, OF(X16, OffsetOf(MethodRec, jit.code)));
      cbnz(X16, haveMtd);
      bind(noMtd);
      bailOut(state, pc, undefinedCode);

      bind(haveMtd);
      adjustAG(state, pc, tgtOff);
      str(AG, OF(STK, OffsetOf(StackRecord,args)));
      // Pick up the old return address
      ldr(LR, OF(FP, OffsetOf(StackFrame, link) - (int32)sizeof(StackFrame)));
      br(X16);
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
      mov(RG(RAX), RG(RSP));
      and(RG(RSP), IM(-16));
      sub(RG(RSP), IM(16));
      mov(BS(RSP, 8), RG(RAX));
      mov(RG(X16), IM((integer)escapeCode(esc)));
      call(RG(X16));
      mov(RG(RSP), BS(RSP, 8));
      restoreRegisters(ctx, saveMap);
      loadCGlobal(ctx, CO, &constAnts);
      unstashEngineState(state->jit);
      dropArguments(state, nextPc, tgtOff);

      codeLblPo escOk = newLabel(ctx);
      cbz_w(RAX, escOk);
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

      // Save tagged try token across the C call without clobbering live regs.
      FlexOp tokSrc = localFlex(state, pc, tokVar);
      if (haveFreeReg(jit)) {
        mcRegister tokReg = findMcRegister(state, pc);
        loadRegister(state, tokReg, tokSrc);
        push(RG(tokReg));
        releaseReg(jit, tokReg);
      }
      else {
        mcRegister save = (isRegisterOp(tokSrc) && tokSrc.op.reg == RAX) ? RCX : RAX;
        push(RG(save)); // slot for try token
        push(RG(save)); // preserve save register
        loadRegister(state, save, tokSrc);
        mov(BS(RSP, 8), RG(save));
        pop(RG(save));
      }

      int32 tgtOff = loadEscapeArguments(state, pc, nextPc, arity, pc + 5);
      stashEngineState(state->jit, tgtOff, fixedRegSet(X16));
      registerMap saveMap = criticalRegs();
      saveRegisters(ctx, saveMap);
      mov(RG(RAX), RG(RSP));
      and(RG(RSP), IM(-16));
      sub(RG(RSP), IM(16));
      mov(BS(RSP, 8), RG(RAX));
      mov(RG(X16), IM((integer)escapeCode(esc)));
      call(RG(X16));
      mov(RG(RSP), BS(RSP, 8));
      restoreRegisters(ctx, saveMap);
      pop(RG(X16));
      loadCGlobal(ctx, CO, &constAnts);
      unstashEngineState(state->jit);
      dropArguments(state, nextPc, tgtOff);

      codeLblPo escOk = newLabel(ctx);
      cbz_w(RAX, escOk);
      {
        SaveFrameState(state);
        jit->freeRegs = dropReg(dropReg(jit->freeRegs, RTV), X16);
        invokeIntrinsic(state, nextPc, nextPc, (runtimeFn)jitUnwindTry, 3,
                        (FlexOp[]){RG(PR), RG(X16), RG(RTV)}, True, 1, (FlexOp[]){RG(RTV)});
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
        mov(BS(FP, OffsetOf(StackFrame, link) - (int32)sizeof(StackFrame)), RG(LR));
      }
      flushArguments(state, nextPc);
      stackCheck(state, pc, opand(1), opand(2));
      int32 arity = mtdArity(state->mtd);
      int32 frameSize = state->numLocals - arity;
      voidOutFrameLocals(state, nextPc, -frameSize);
      pc = nextPc;
      continue;
    }
    case sRSP: {
      int32 insSize = 2;
      localVarPo tgt = localTarget(state, pc, opand(1));
      storeVar(state, pc, RG(RTV), tgt);

      if (!registerInUse(state, RG(RTV))) {
        if (!isRegInMap(jit->freeRegs, RTV))
          releaseReg(jit, RTV);
      }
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
      sub(RG(FP), IM(sizeof(StackFrame)));
      br(X16);

      pc += insSize;
      continue;
    }
    case sRtn: {
      int32 insSize = 1;

      mov(RG(AG), BS(FP, OffsetOf(StackFrame, args) - (int32)sizeof(StackFrame)));
      mov(RG(R10), BS(FP, OffsetOf(StackFrame, link) - (int32)sizeof(StackFrame)));
      sub(RG(FP), IM(sizeof(StackFrame)));
      loadRegister(state, RTV, constantFlex(voidIndex));
      jmp(RG(R10));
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
              pVar->src = RG(findMcRegister(state, pc));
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
      logical spilledTmp = !haveFreeReg(jit);
      mcRegister tmpReg = spilledTmp ? RAX : findMcRegister(state, pc);
      if (spilledTmp)
        push(RG(tmpReg));
      adr(tmpReg, afterTry);
      str(tmpReg, OF(FP, OffsetOf(TryFrame, catchPc)));
      ldr(tmpReg, OF(STK, OffsetOf(StackRecord, tryFp)));
      str(tmpReg, OF(FP, OffsetOf(TryFrame, prevTry)));

      ldr(tmpReg, OF(PR, OffsetOf(EngineRecord, tryCount)));
      add(RG(tmpReg), IM(1));
      str(tmpReg, OF(PR, OffsetOf(EngineRecord, tryCount)));
      sub(RG(tmpReg), IM(1));
      // TryFrame tokens must stay tagged (bit 0 = 1) to distinguish from CallFrame.
      shl(RG(tmpReg), IM(2));
      or(RG(tmpReg), IM(intTg));
      str(tmpReg, OF(FP, OffsetOf(TryFrame, token)));

      str(FP, OF(STK, OffsetOf(StackRecord, tryFp)));
      add(RG(FP), IM(sizeof(TryFrame)));

      localVarPo tgt = localTarget(state, pc, opand(2));
      if (!spilledTmp && !tgt->inited && tgt->desc->registerCandidate) {
        tgt->inited = True;
        tgt->stashed = False;
        tgt->src = RG(tmpReg);
      }
      else {
        storeVar(state, pc, RG(tmpReg), tgt);
        if (spilledTmp)
          pop(RG(tmpReg));
        else
          releaseReg(jit, tmpReg);
      }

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
      registerMap scratchRegs = defltAvailRegSet();
      ArgSpec ops[2] = {
        {.src = tokSrc, .dst = RG(RSI), .mark = True, .group = -1},
        {.src = valSrc, .dst = RG(RTV), .mark = True, .group = -1}
      };
      shuffleVars(jit, ops, 2, &scratchRegs);

      codeLblPo slowPath = newLabel(ctx);
      codeLblPo found = newLabel(ctx);
      codeLblPo unwindDone = newLabel(ctx);

      // Fast path: unwind within current stack segment (RAX = tf, RSI = token, RTV = value).
      ldr(RAX, OF(STK, OffsetOf(StackRecord, tryFp)));
      codeLblPo findLoop = here();
      cbz(RAX, slowPath);
      cmp(RG(RSI), OF(RAX, OffsetOf(TryFrame, token)));
      je(found);
      ldr(RAX, OF(RAX, OffsetOf(TryFrame, prevTry)));
      b(findLoop);

      bind(found);
      codeLblPo unwindLoop = here();
      cmp(RG(FP), RG(RAX));
      jna(unwindDone);
      sub(RG(FP), IM(sizeof(StackFrame)));
      ldr(X16, OF(FP, OffsetOf(StackFrame, args)));
      test(RG(X16), IM(1));
      jne(unwindLoop);
      mov(RG(AG), RG(X16));
      b(unwindLoop);

      bind(unwindDone);
      ldr(X16, OF(RAX, OffsetOf(TryFrame, prevTry)));
      str(X16, OF(STK, OffsetOf(StackRecord, tryFp)));
      ldr(X16, OF(RAX, OffsetOf(TryFrame, catchPc)));
      br(X16);

      bind(slowPath);
      jit->freeRegs = dropReg(dropReg(defltAvailRegSet(), RSI), RTV);
      invokeIntrinsic(state, pc, livePc, (runtimeFn)jitUnwindTry, 3,
                      (FlexOp[]){RG(PR), RG(RSI), RG(RTV)}, True, 1, (FlexOp[]){RG(RTV)});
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
      FlexOp tokSrc = localFlex(state, pc, opand(1)); // tagged token
      logical tokFresh = False;
      logical spilledTok = False;
      mcRegister tokReg;
      if (isRegisterOp(tokSrc)) {
        tokReg = tokSrc.op.reg;
      }
      else if (haveFreeReg(jit)) {
        tokReg = findMcRegister(state, pc);
        loadRegister(state, tokReg, tokSrc);
        tokFresh = True;
      }
      else {
        tokReg = RAX;
        push(RG(tokReg));
        loadRegister(state, tokReg, tokSrc);
        spilledTok = True;
      }

      logical spilledTf = !haveFreeReg(jit);
      mcRegister tfReg;
      if (!spilledTf) {
        tfReg = findMcRegister(state, pc);
      }
      else {
        tfReg = (tokReg == RAX) ? RCX : RAX;
        push(RG(tfReg));
      }
      ldr(tfReg, OF(STK, OffsetOf(StackRecord, tryFp)));

      codeLblPo notFound = newLabel(ctx);
      codeLblPo found = newLabel(ctx);
      codeLblPo popped = newLabel(ctx);
      codeLblPo loop = here();
      cbz(tfReg, notFound);
      cmp(RG(tokReg), OF(tfReg, OffsetOf(TryFrame, token)));
      je(found);
      ldr(tfReg, OF(tfReg, OffsetOf(TryFrame, prevTry)));
      b(loop);

      bind(found);
      mov(RG(FP), RG(tfReg));
      ldr(tfReg, OF(tfReg, OffsetOf(TryFrame, prevTry)));
      str(tfReg, OF(STK, OffsetOf(StackRecord, tryFp)));
      if (spilledTf)
        pop(RG(tfReg));
      else
        releaseReg(jit, tfReg);
      b(popped);

      bind(notFound);
      {
        SaveFrameState(state); // popTryFrame aborts; this never falls through
        if (spilledTf)
          pop(RG(tfReg));
        else
          releaseReg(jit, tfReg);
        if (spilledTok)
          pop(RG(tokReg));
        else if (tokFresh)
          releaseReg(jit, tokReg);
        invokeIntrinsic(state, pc, pc + insSize, (runtimeFn)popTryFrame, 2,
                        (FlexOp[]){RG(PR), tokSrc}, True, 0, Null);
        RestoreFrameState(state);
      }
      bind(popped);
      if (spilledTok)
        pop(RG(tokReg));
      else if (tokFresh)
        releaseReg(jit, tokReg);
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
        FlexOp src = localFlex(state, pc, opand(ax+3)); // result arg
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
      mcRegister ix = findMcRegister(state, pc);
      int32 skip = opand(2);
      localVarPo govVr = operandVar(state, pc, 1);
      assert(govVr->inUse);
      loadRegister(state, ix, govVr->src);
      getIntVal(jit, ix);
      mcRegister tmp = findMcRegister(state, pc);
      mov(RG(tmp), IM(LARGE_INT61));
      and(RG(ix), RG(tmp));
      releaseReg(jit, tmp);

      int32 mx = (skip - insSize) / 2;
      immModulo(ctx, ix, mx, jit->freeRegs);

      codeLblPo jmpTbl = newLabel(ctx);
      mcRegister off = findMcRegister(state, pc);
      adr(off, jmpTbl);
      lea(RG(off), IX(off, ix, 4, 0));
      add(RG(off), RG(ix));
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
      mcRegister ix = findMcRegister(state, pc);
      invokeIntrinsic(state, pc, pc, (runtimeFn)hashTerm, 1, (FlexOp[]){govVr->src}, True, 1,
                      (FlexOp[]){RG(ix)});
      int32 mx = (skip - insSize) / 2;
      immModulo(ctx, ix, mx, jit->freeRegs);
      codeLblPo jmpTbl = newLabel(ctx);
      mcRegister off = findMcRegister(state, pc);
      adr(off, jmpTbl);
      lea(RG(off), IX(off, ix, 4, 0));
      add(RG(off), RG(ix));
      br(off);
      releaseReg(jit, off);
      releaseReg(jit, ix);
      bind(jmpTbl);
      return handleBreakTable(state, code, block, pc + 3, pc + skip);
    }
    case sIxCase: {
      // check and jump on index
      int32 insSize = 3;
      mcRegister ix = findMcRegister(state, pc);
      int32 skip = opand(2);
      localVarPo govVr = operandVar(state, pc, 1);
      assert(govVr->inUse);
      loadRegister(state, ix, govVr->src);
      ldrw(ix, OF(ix, OffsetOf(TermHead,lblIndex))); // pick up the label index
      mcRegister labels = findMcRegister(state, pc);
      mov(RG(labels), IM((uinteger)labelConstructorIndex));
      ldrw(ix, IX(labels, ix, 4, 0));
      int32 mx = (skip - insSize) / 2;
      immModulo(ctx, ix, mx, jit->freeRegs);

      codeLblPo jmpTbl = newLabel(ctx);
      mcRegister off = findMcRegister(state, pc);
      adr(off, jmpTbl);
      lea(RG(off), IX(off, ix, 4, 0));
      add(RG(off), RG(ix));
      br(off);
      releaseReg(jit, off);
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
      jne(breakLabel(tgt));

      pc += insSize;
      continue;
    }
    case sCInt: {
      int32 insSize = 4;
      FlexOp vl = localFlex(state, pc, opand(3));
      int32 key = opand(1);
      termPo ltTerm = getConstant(key);
      blockPo tgt = targetBlock(block, pc + opand(2), sBlock);

      logical spilledTmp = False;
      mcRegister tmp;
      if (haveFreeReg(jit)) {
        tmp = findMcRegister(state, pc);
      }
      else {
        tmp = RAX;
        push(RG(tmp));
        spilledTmp = True;
      }
      loadRegister(state, tmp, vl);

      if (pointerTag(ltTerm) == intTg) {
        integer lit = (integer)ltTerm;
        if (isI32(lit))
          cmp(RG(tmp), IM(lit));
        else if (haveFreeReg(jit)) {
          mcRegister litReg = findMcRegister(state, pc);
          loadConstant(jit, key, litReg);
          cmp(RG(tmp), RG(litReg));
          releaseReg(jit, litReg);
        }
        else {
          mcRegister litReg = (tmp == RAX) ? RCX : RAX;
          push(RG(litReg));
          loadConstant(jit, key, litReg);
          cmp(RG(tmp), RG(litReg));
          pop(RG(litReg)); // POP preserves flags
        }
        if (spilledTmp)
          pop(RG(tmp)); // POP preserves flags
        else
          releaseReg(jit, tmp);
        jne(breakLabel(tgt));
      }
      else {
        codeLblPo failLbl = spilledTmp ? newLabel(ctx) : breakLabel(tgt);
        test(RG(tmp), IM(0b11));
        jne(failLbl);
        mov(RG(tmp), BS(tmp, OffsetOf(IntegerRecord, ix)));
        if (haveFreeReg(jit)) {
          mcRegister litReg = findMcRegister(state, pc);
          mov(RG(litReg), IM(integerVal(ltTerm)));
          cmp(RG(tmp), RG(litReg));
          releaseReg(jit, litReg);
        }
        else {
          mcRegister litReg = (tmp == RAX) ? RCX : RAX;
          push(RG(litReg));
          mov(RG(litReg), IM(integerVal(ltTerm)));
          cmp(RG(tmp), RG(litReg));
          pop(RG(litReg)); // POP preserves flags
        }
        if (spilledTmp) {
          codeLblPo passLbl = newLabel(ctx);
          jne(failLbl);
          pop(RG(tmp));
          jmp(LB(passLbl));
          bind(failLbl);
          pop(RG(tmp));
          jmp(LB(breakLabel(tgt)));
          bind(passLbl);
        }
        else {
          releaseReg(jit, tmp);
          jne(breakLabel(tgt));
        }
      }
      pc += insSize;
      continue;
    }
    case sCChar: {
      int32 insSize = 4;
      FlexOp vl = localFlex(state, pc, opand(3));
      int32 key = opand(1);

      logical spilledTmp = False;
      mcRegister tmp;
      if (haveFreeReg(jit)) {
        tmp = findMcRegister(state, pc);
      }
      else {
        tmp = RAX;
        push(RG(tmp));
        spilledTmp = True;
      }
      loadRegister(state, tmp, vl);

      integer lit = (integer)getConstant(key);
      if (isI32(lit))
        cmp(RG(tmp), IM(lit));
      else if (haveFreeReg(jit)) {
        mcRegister litReg = findMcRegister(state, pc);
        loadConstant(jit, key, litReg);
        cmp(RG(tmp), RG(litReg));
        releaseReg(jit, litReg);
      }
      else {
        mcRegister litReg = (tmp == RAX) ? RCX : RAX;
        push(RG(litReg));
        loadConstant(jit, key, litReg);
        cmp(RG(tmp), RG(litReg));
        pop(RG(litReg)); // POP preserves flags
      }
      if (spilledTmp)
        pop(RG(tmp)); // POP preserves flags
      else
        releaseReg(jit, tmp);
      blockPo tgt = targetBlock(block, pc + opand(2), sBlock);
      jne(breakLabel(tgt));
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
      jne(breakLabel(tgt));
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
      mcRegister glb = findFreeReg(jit);
      globalPo glbVr = findGlobalVar(key);
      mov(RG(glb), IM((integer) glbVr));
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
      ldr(X16, OF(X16, OffsetOf(LblRecord, mtd)));

      codeLblPo haveMtd = newLabel(ctx);
      cbnz(X16, haveMtd);

      bailOut(state, pc, undefinedCode);

      bind(haveMtd);

      int32 minOffset = stashLiveLocals(state, nextPc, True); // save vars that will be live after the call
      voidOutFrameLocals(state, nextPc, minOffset);           // void out gaps in the locals map
      pushFrme(state, pc, minOffset);

      // Pick up the jit code itself
      ldr(X16, OF(X16, OffsetOf(MethodRec, jit.code)));

      blr(X16);
      dropArguments(state, nextPc, minOffset);
      bind(haveContent);
      pc = nextPc;
      continue;
    }
    case sSG: {
      int32 insSize = 3;
      globalPo glbVr = findGlobalVar(opand(1));
      mcRegister glbReg = findFreeReg(jit);
      mov(RG(glbReg), IM((integer) glbVr)); // Global var names are not subject to GC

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

      mcRegister savReg = findMcRegister(state, pc);

      invokeIntrinsic(state, pc, nextPc, (runtimeFn)newSingleVar, 0, Null, False, 1, (FlexOp[]){RG(savReg)});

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
      mcRegister tmp = findMcRegister(state, pc);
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
      mcRegister tmp = findMcRegister(state, pc);
      loadFlex(state, pc, sng,RG(tmp));
      mcRegister tr = findMcRegister(state, pc);
      mcRegister fl = findMcRegister(state, pc);
      loadConstant(jit, falseIndex, fl);
      loadConstant(jit, trueIndex, tr);
      ldr(tmp, OF(tmp, OffsetOf(SingleRecord, content)));
      test(RG(tmp), RG(tmp));
      csel(tmp, tr, fl, NE);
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
      mcRegister sngReg = findMcRegister(state, pc);
      loadFlex(state, pc, sng,RG(sngReg));
      localVarPo val = localSource(state, pc, opand(3));
      if (isRegisterOp(val->src)) {
        storeFlex(state, pc, val->src,OF(sngReg, OffsetOf(SingleRecord, content)));
        storeVar(state, pc, val->src, localTarget(state, pc, opand(1)));
      }
      else {
        mcRegister vlReg = findMcRegister(state, pc);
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

      mcRegister cell = findMcRegister(state, pc);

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
      mcRegister vl = findMcRegister(state, pc);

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
      mcRegister tmp = findMcRegister(state, pc);
      mcRegister tmp2 = findMcRegister(state, pc);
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
      mcRegister tmp = findMcRegister(state, pc);
      loadFlex(state, pc, trm,RG(tmp));
      loadElement(jit, tmp, tmp, opand(2) + 1);
      localVarPo dst = localTarget(state, pc, opand(1));
      storeVar(state, pc,RG(tmp), dst);
      releaseReg(jit, tmp);
      pc += insSize;
      continue;
    }
    case sStNth: {
      // T el --> store in nth element
      int32 insSize = 4;
      FlexOp trm = localFlex(state, pc, opand(1));
      writeBarrier(state, pc, trm);
      FlexOp vl = localFlex(state, pc, opand(3));
      mcRegister tmp = findMcRegister(state, pc);
      mcRegister tmp2 = findMcRegister(state, pc);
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
      binaryIntOp(state, pc, pc + insSize, opand(1), opand(2), opand(3), imul_);
      pc += insSize;
      continue;
    }
    case sIDiv: {
      // L R --> L/R
      int32 insSize = 5;
      intDivMod(state, pc, pc + insSize, opand(1), opand(2), opand(3), opand(4), False);
      pc += insSize;
      continue;
    }
    case sIMod: {
      // L R --> L%R
      int32 insSize = 5;
      intDivMod(state, pc, pc + insSize, opand(1), opand(2), opand(3), opand(4), True);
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

      logical spilledA1 = False;
      mcRegister a1;
      if (haveFreeReg(jit)) {
        a1 = findMcRegister(state, pc);
      }
      else {
        a1 = pickScratchAvoiding(left, RG(XZR), dst);
        push(RG(a1));
        spilledA1 = True;
      }
      loadRegister(state, a1, left);

      test(RG(a1), IM(1));
      je(boxedLbl);
      cmp(RG(a1), IM(0));
      j_cc_(doneLbl, GE_CC, ctx);
      neg(RG(a1));
      add(RG(a1), IM(2));
      jo(ovfLbl);
      jmp(LB(doneLbl));

      bind(ovfLbl);
      loadRegister(state, a1, left);
      sar(RG(a1), IM(2));
      neg(RG(a1));
      jmp(LB(boxLbl));

      bind(boxedLbl);
      cmp(BS(a1, OffsetOf(IntegerRecord, ix)), IM(0));
      j_cc_(doneLbl, GE_CC, ctx);
      mov(RG(a1), BS(a1, OffsetOf(IntegerRecord, ix)));
      neg(RG(a1));

      bind(boxLbl);
      mkIntVal(state, pc, pc + insSize, a1, spilledA1);

      bind(doneLbl);
      storeVar(state, pc, RG(a1), dst);
      if (spilledA1)
        pop(RG(a1));
      else
        releaseReg(jit, a1);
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
      binaryIntBitwise(state, pc, pc + insSize, opand(1), opand(2), opand(3), or_, tagNone);
      pc += insSize;
      continue;
    }
    case sBXor: {
      // L R --> L^R
      int32 insSize = 4;
      binaryIntBitwise(state, pc, pc + insSize, opand(1), opand(2), opand(3), xor_, tagOrOne);
      pc += insSize;
      continue;
    }
    case sBLsl: {
      // L R --> L<<R
      int32 insSize = 4;
      binaryIntShift(state, pc, pc + insSize, sBLsl, opand(1), opand(2), opand(3));
      pc += insSize;
      continue;
    }
    case sBLsr: {
      // L R --> L>>R
      int32 insSize = 4;
      binaryIntShift(state, pc, pc + insSize, sBLsr, opand(1), opand(2), opand(3));
      pc += insSize;
      continue;
    }
    case sBAsr: {
      // L R --> L>>>R
      int32 insSize = 4;
      binaryIntShift(state, pc, pc + insSize, sBAsr, opand(1), opand(2), opand(3));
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

      logical spilledA1 = False;
      mcRegister a1;
      if (haveFreeReg(jit)) {
        a1 = findMcRegister(state, pc);
      }
      else {
        a1 = pickScratchAvoiding(left, RG(XZR), dst);
        push(RG(a1));
        spilledA1 = True;
      }
      loadRegister(state, a1, left);

      test(RG(a1), IM(1));
      je(slowLbl);
      // NOT(4v+1) = -4v-2; subtract 1 to get tagged(~v) = -4v-3.
      not(RG(a1));
      sub(RG(a1), IM(1));
      jmp(LB(doneLbl));

      bind(slowLbl);
      mov(RG(a1), BS(a1, OffsetOf(IntegerRecord, ix)));
      not(RG(a1));
      mkIntVal(state, pc, pc + insSize, a1, spilledA1);

      bind(doneLbl);
      storeVar(state, pc, RG(a1), dst);
      if (spilledA1)
        pop(RG(a1));
      else
        releaseReg(jit, a1);
      pc += insSize;
      continue;
    }
    case sFAdd: {
      int32 insSize = 4;
      binaryFloatOp(state, pc, pc + insSize, opand(1), opand(2), opand(3), addsd_);
      pc += insSize;
      continue;
    }
    case sFSub: {
      int32 insSize = 4;
      binaryFloatOp(state, pc, pc + insSize, opand(1), opand(2), opand(3), subsd_);
      pc += insSize;
      continue;
    }
    case sFMul: {
      int32 insSize = 4;
      binaryFloatOp(state, pc, pc + insSize, opand(1), opand(2), opand(3), mulsd_);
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

      if (hasFma3()) {
        loadFloat(state, pc, a, F0);
        loadFloat(state, pc, b, F1);
        loadFloat(state, pc, c, F2);

        vfmadd213sd(FLT(F0), FLT(F1), FLT(F2));
        boxAndStoreFloat(state, pc, nextPc, F0, dst);
      } else {
        if (haveFreeReg(jit)) {
          mcRegister resReg = findMcRegister(state, pc);
          SaveFrameState(state);
          invokeIntrinsic(state, pc, nextPc, (runtimeFn)fltFma, 3,
                          (FlexOp[]){a, b, c}, False, 1, (FlexOp[]){RG(resReg)});
          RestoreFrameStateMerge(state);
          storeVar(state, pc, RG(resReg), dst);
          releaseReg(jit, resReg);
        } else {
          // Keep resReg live across fltFma so GC updates it; swap result in after the call.
          mcRegister resReg = (dstRegOf(dst) == RAX) ? RCX : RAX;
          sub(RG(RSP), IM(8));
          SaveFrameState(state);
          invokeIntrinsic(state, pc, nextPc, (runtimeFn)fltFma, 3,
                          (FlexOp[]){a, b, c}, False, 1, (FlexOp[]){BS(RSP, 0)});
          RestoreFrameStateMerge(state);
          xchg(BS(RSP, 0), RG(resReg));
          storeVar(state, pc, RG(resReg), dst);
          pop(RG(resReg));
        }
      }
      pc += insSize;
      continue;
    }
    case sFDiv: {
      int32 insSize = 5;
      int32 nextPc = pc + insSize;
      FlexOp left = localFlex(state, pc, opand(3));
      FlexOp right = localFlex(state, pc, opand(4));

      loadFloat(state, pc, left, F0);
      loadFloat(state, pc, right, F1);

      xorpd(FLT(F2), FLT(F2));
      ucomisd(FLT(F1), FLT(F2));
      codeLblPo skip = newLabel(ctx);
      jpe(skip);
      jne(skip);

      unwindDivZero(state, pc, nextPc, opand(1));

      bind(skip);
      divsd(FLT(F0), FLT(F1));
      localVarPo dst = localTarget(state, pc, opand(2));
      boxAndStoreFloat(state, pc, nextPc, F0, dst);
      pc += insSize;
      continue;
    }
    case sFMod: {
      int32 insSize = 5;
      int32 nextPc = pc + insSize;
      FlexOp left = localFlex(state, pc, opand(3));
      FlexOp right = localFlex(state, pc, opand(4));

      loadFloat(state, pc, right, F1);

      xorpd(FLT(F2), FLT(F2));
      ucomisd(FLT(F1), FLT(F2));
      codeLblPo skip = newLabel(ctx);
      jpe(skip);
      jne(skip);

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
      int32 insSize = 3;
      int32 nextPc = pc + insSize;
      FlexOp left = localFlex(state, pc, opand(2));

      loadFloat(state, pc, left, F0);

      if (haveFreeReg(jit)) {
        mcRegister mask = findMcRegister(state, pc);
        mov(RG(mask), IM(0x7fffffffffffffff));
        movq_g2x(FLT(F1), RG(mask));
        releaseReg(jit, mask);
      } else {
        push(RG(RAX));
        mov(RG(RAX), IM(0x7fffffffffffffff));
        movq_g2x(FLT(F1), RG(RAX));
        pop(RG(RAX));
      }
      andpd(FLT(F0), FLT(F1));

      localVarPo dst = localTarget(state, pc, opand(1));
      boxAndStoreFloat(state, pc, nextPc, F0, dst);
      pc += insSize;
      continue;
    }
    case sFEq: {
      int32 insSize = 4;
      binaryFloatCompare(state, pc, opand(1), opand(2), opand(3), EQ_CC);
      pc += insSize;
      continue;
    }
    case sFLt: {
      int32 insSize = 4;
      binaryFloatCompare(state, pc, opand(1), opand(2), opand(3), C_CC);
      pc += insSize;
      continue;
    }
    case sFGe: {
      int32 insSize = 4;
      binaryFloatCompare(state, pc, opand(1), opand(2), opand(3), AE_CC);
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
        invokeIntrinsic(state, nextPc, nextPc, (runtimeFn)verifyEngine, 1, (FlexOp[]){RG(PR)}, False, 0, Null);
      }
#endif

      pc = nextPc;
      continue;
    }
    case sClosure: {
      int32 insSize = 4;
      int32 nextPc = pc + insSize;
      int32 key = opand(1);

      mcRegister cl = findMcRegister(state, pc);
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
      mcRegister tmp = findMcRegister(state, pc);
      codeLblPo rtn = newLabel(ctx);
      adr(tmp, rtn);
      str(tmp, OF(STK, OffsetOf(StackRecord, pc)));

      loadRegister(state, tmp, localFlex(state, pc, opand(2)));
      push(RG(tmp));
      releaseReg(jit, tmp);

      invokeIntrinsic(state, pc, pc + insSize, (runtimeFn)detachStack, 2, (FlexOp[]){
                        RG(PR), localFlex(state, pc, opand(1))
                      }, True, 0, Null);
      pop(RG(RTV));
      ldr(X16, OF(STK, OffsetOf(StackRecord, pc)));
      br(X16);
      bind(rtn);
      pc += insSize;
      continue;
    }
    case sResume: {
      int32 insSize = 3;
      codeLblPo rtn = newLabel(ctx);
      mcRegister tmp = findMcRegister(state, pc);
      adr(tmp, rtn);
      str(tmp, OF(STK, OffsetOf(StackRecord, pc)));

      loadRegister(state, tmp, localFlex(state, pc, opand(2)));
      push(RG(tmp));
      releaseReg(jit, tmp);

      invokeIntrinsic(state, pc, pc + insSize, (runtimeFn)attachStack, 2, (FlexOp[]){
                        RG(PR), localFlex(state, pc, opand(1))
                      }, True, 0, Null);
      pop(RG(RTV));
      ldr(X16, OF(STK, OffsetOf(StackRecord, pc)));
      br(X16);
      bind(rtn);
      pc += insSize;
      continue;
    }
    case sUnderflow: {
      int32 insSize = 1;
      // underflow from current stack
      push(RG(RTV));
      invokeIntrinsic(state, pc, pc, (runtimeFn)detachDropStack, 2, (FlexOp[]){RG(PR), RG(STK)}, False, 0,
                      Null);
      pop(RG(RTV));
      ldr(X16, OF(STK, OffsetOf(StackRecord, pc)));
      br(X16);
      pc += insSize;
      continue;
    }
    case sLine: {
      int32 insSize = 2;
      if (lineDebugging >= detailedTracing) {
        int32 locKey = opand(1);
        invokeIntrinsic(state, pc, pc + insSize, (runtimeFn)lineDebug, 2, (FlexOp[]){
                          RG(PR), constantFlex(locKey)
                        }, False, 0, Null);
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
        invokeIntrinsic(state, pc, pc + insSize, (runtimeFn)bindDebug, 4, (FlexOp[]){ RG(PR), var, loc, vl }, False, 0, Null);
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
                          (FlexOp[]){RG(PR), constantFlex(locKey)}, False, 0, Null);
          break;
        }
        case sEntry: {
          int32 lblKey = defineConstantLiteral((termPo)mtdLabel(jit->mtd));
          invokeIntrinsic(state, pc, nextPc, (runtimeFn)entryDebug, 3, (FlexOp[]){
                            RG(PR), constantFlex(locKey), constantFlex(lblKey)
                          }, False, 0, Null);
          break;
        }
        case sCall: {
          mcRegister argReg = allocCallArgVector(state, nextPc + 2, nextPc);

          invokeIntrinsic(state, pc, nextPc, (runtimeFn)callDebug, 5, (FlexOp[]){
                            RG(PR), IM(sCall), constantFlex(locKey),
                            constantFlex(operand(state, nextPc, 1)),
                            RG(argReg)
                          }, False, 0, Null);
          releaseReg(jit, argReg);
          break;
        }
        case sTCall: {
          mcRegister argReg = allocCallArgVector(state, nextPc + 2, nextPc);

          invokeIntrinsic(state, pc, nextPc, (runtimeFn)tcallDebug, 4, (FlexOp[]){
                            RG(PR), constantFlex(locKey),
                            constantFlex(operand(state, nextPc, 1)),RG(argReg)
                          }, False, 0, Null);
          releaseReg(jit, argReg);
          break;
        }
        case sOCall: {
          mcRegister argReg = allocCallArgVector(state, nextPc + 2, nextPc);
          FlexOp lam = localFlex(state, pc, operand(state, nextPc, 1));
          invokeIntrinsic(state, pc, nextPc, (runtimeFn)ocallDebug, 5, (FlexOp[]){
                            RG(PR), IM(sOCall), constantFlex(locKey), lam, RG(argReg)
                          }, False, 0, Null);
          releaseReg(jit, argReg);
          break;
        }
        case sTOCall: {
          mcRegister argReg = allocCallArgVector(state, nextPc + 2, nextPc);
          FlexOp lam = localFlex(state, pc, operand(state, nextPc, 1));
          invokeIntrinsic(state, pc, nextPc, (runtimeFn)tocallDebug, 4, (FlexOp[]){
                            RG(PR), constantFlex(locKey), lam, RG(argReg)
                          }, False, 0, Null);
          releaseReg(jit, argReg);
          break;
        }
        case sRet: {
          FlexOp vl = localFlex(state, pc, operand(state, nextPc, 1));
          invokeIntrinsic(state, pc, nextPc, (runtimeFn)retDebug, 4, (FlexOp[]){
                            RG(PR), constantFlex(locKey), IM((uinteger)state->mtd), vl
                          }, False, 0, Null);
          break;
        }
        case sRtn: {
          invokeIntrinsic(state, pc, nextPc, (runtimeFn)rtnDebug, 3, (FlexOp[]){
                            RG(PR), constantFlex(locKey), IM((uinteger)state->mtd)
                          }, False, 0, Null);
          break;
        }
        case sAssign: {
          FlexOp dst = localFlex(state, pc, operand(state, nextPc, 1));
          FlexOp src = localFlex(state, pc, operand(state, nextPc, 2));
          invokeIntrinsic(state, pc, nextPc, (runtimeFn)assignDebug, 4,
                          (FlexOp[]){RG(PR), constantFlex(locKey), dst, src}, False, 0, Null);
          break;
        }
        case sLG: {
          int32 glbKey = operand(state, nextPc, 1);
          globalPo glbVr = findGlobalVar(glbKey);
          invokeIntrinsic(state, pc, nextPc, (runtimeFn)glbDebug, 3,
                          (FlexOp[]){RG(PR), constantFlex(locKey), IM((uint64)glbVr)}, False, 0, Null);
          break;
        }
        case sFiber: {
          FlexOp vl = localFlex(state, pc, operand(state, nextPc, 2));
          invokeIntrinsic(state, pc, nextPc, (runtimeFn)fiberDebug, 3, (FlexOp[]){
                            RG(PR), constantFlex(locKey), vl
                          }, False, 0, Null);
          break;
        }
        case sSuspend: {
          FlexOp con = localFlex(state, pc, operand(state, nextPc, 1));
          FlexOp evt = localFlex(state, pc, operand(state, nextPc, 2));
          invokeIntrinsic(state, pc, nextPc, (runtimeFn)suspendDebug, 4, (FlexOp[]){
                            RG(PR), constantFlex(locKey), con, evt
                          }, False, 0, Null);
          break;
        }
        case sResume: {
          FlexOp con = localFlex(state, pc, operand(state, nextPc, 1));
          FlexOp evt = localFlex(state, pc, operand(state, nextPc, 2));
          invokeIntrinsic(state, pc, nextPc, (runtimeFn)resumeDebug, 4, (FlexOp[]){
                            RG(PR), constantFlex(locKey), con, evt
                          }, False, 0, Null);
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

  if (state->jit->failed)
    ret = Error;
  return ret;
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

// Tag small floats as flonums (fltTg) in resReg, falling back to makeBoxedFloatBits.
static void mkFloat(codeGenPo state, int32 pc, int32 livePc, fpReg dx, mcRegister resReg, logical spilledRes) {
  jitCompPo jit = state->jit;
  assemCtxPo ctx = assemCtx(jit);
  codeLblPo zeroLbl = newLabel(ctx);
  codeLblPo tagLbl = newLabel(ctx);
  codeLblPo boxFromTmpLbl = newLabel(ctx);
  codeLblPo doneLbl = newLabel(ctx);

  movq_x2g(RG(resReg), FLT(dx));

  logical spilledTmp = False;
  mcRegister tmp;
  if (haveFreeReg(jit)) {
    tmp = findMcRegister(state, pc);
  } else {
    tmp = (resReg == RAX) ? RCX : RAX;
    push(RG(tmp));
    spilledTmp = True;
  }

  mov(RG(tmp), RG(resReg));
  shl(RG(tmp), IM(1));
  je(zeroLbl);

  mov(RG(tmp), RG(resReg));
  rol(RG(tmp), IM(4));
  mov(RG(resReg), RG(tmp));
  and(RG(resReg), IM(7));
  sub(RG(resReg), IM(3));
  cmp(RG(resReg), IM(1));
  ja(boxFromTmpLbl);

  test(RG(tmp), IM(4));
  jne(tagLbl);
  mov(RG(resReg), RG(tmp));
  shr(RG(resReg), IM(4));
  je(boxFromTmpLbl);

  bind(tagLbl);
  mov(RG(resReg), RG(tmp));
  or(RG(resReg), IM(fltTg));
  if (spilledTmp)
    pop(RG(tmp));
  jmp(LB(doneLbl));

  bind(zeroLbl);
  shr(RG(resReg), IM(60));
  or(RG(resReg), IM(fltTg));
  if (spilledTmp)
    pop(RG(tmp));
  jmp(LB(doneLbl));

  bind(boxFromTmpLbl);
  mov(RG(resReg), RG(tmp));
  ror(RG(resReg), IM(4));
  if (spilledTmp)
    pop(RG(tmp));
  else
    releaseReg(jit, tmp);

  if (spilledRes) {
    xchg(BS(RSP, 0), RG(resReg));
    SaveFrameState(state);
    invokeIntrinsic(state, pc, livePc, (runtimeFn)makeBoxedFloatBits, 1,
                    (FlexOp[]){BS(RSP, 0)}, False, 1, (FlexOp[]){BS(RSP, 0)});
    RestoreFrameStateMerge(state);
    xchg(BS(RSP, 0), RG(resReg));
  } else {
    SaveFrameState(state);
    invokeIntrinsic(state, pc, livePc, (runtimeFn)makeBoxedFloatBits, 1,
                    (FlexOp[]){RG(resReg)}, False, 1, (FlexOp[]){RG(resReg)});
    RestoreFrameStateMerge(state);
  }

  bind(doneLbl);
}

static void boxAndStoreFloat(codeGenPo state, int32 pc, int32 livePc, fpReg dx, localVarPo dst) {
  jitCompPo jit = state->jit;
  assemCtxPo ctx = assemCtx(jit);
  logical spilledRes = False;
  mcRegister resReg;
  if (haveFreeReg(jit)) {
    resReg = findMcRegister(state, pc);
  } else {
    resReg = (dstRegOf(dst) == RAX) ? RCX : RAX;
    push(RG(resReg));
    spilledRes = True;
  }

  mkFloat(state, pc, livePc, dx, resReg, spilledRes);
  storeVar(state, pc, RG(resReg), dst);

  if (spilledRes)
    pop(RG(resReg));
  else
    releaseReg(jit, resReg);
}

void pushFrme(codeGenPo state, int32 pc, int32 argOffset) {
  jitCompPo jit = state->jit;
  assemCtxPo ctx = assemCtx(jit);
  mov(BS(FP, OffsetOf(StackFrame, args)), RG(AG));
  add(RG(FP), IM(sizeof(StackFrame)));
  adjustAG(state, pc, argOffset);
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
    state->locals[ix].stkOff = -1;
    state->locals[ix].stashed = False;
    state->locals[ix].inited = False;
    state->locals[ix].src = (FlexOp){.mode = Reg, .size = sz64, .op.reg = XZR};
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
    mcRegister rg = nxtAvailArgReg(registerArgs);
    if (rg != XZR) {
      var->src = RG(rg);
      var->stashed = False;
      registerArgs = dropReg(registerArgs, rg);
      reserveReg(state->jit, rg);
      regArgCnt++;
    }
    else {
      var->stkOff = ax;
      var->stashed = True;
      var->src = varFlex(var->stkOff);
    }
  }

#ifdef TRACEJIT
  if (traceJit >= detailedTracing) {
    showRegisterMap(logFile, registerArgs);
  }
#endif
}

int32 loadArgsToRegisters(codeGenPo state, registerMap argRegs, int32 livePc, int32 argBase, int32 arity) {
  ArgSpec operands[arity];

  int32 currVarLimit = stashLiveLocals(state, livePc, True); // save vars that will be live after the call

  for (int32 ix = 0; ix < arity; ix++) {
    FlexOp argSrc = sourceOperandFlex(state, argBase, ix);
    mcRegister ax = nxtAvailArgReg(argRegs);
    if (ax != XZR) {
      argRegs = dropReg(argRegs, ax);
      operands[ix] = argSpec(argSrc, RG(ax));
    }
    else {
      int32 argSlot = currVarLimit - arity + ix;
      operands[ix] = argSpec(argSrc, OF(AG,argSlot*pointerSize));
    }
  }
  shuffleVars(state->jit, operands, arity, &state->jit->freeRegs);

  voidOutFrameLocals(state, livePc, currVarLimit); // void out gaps in the locals map
  return currVarLimit - arity; // return how must space is needed to preserve current locals and arguments.
}

int32 loadArguments(codeGenPo state, int32 livePc, int32 argBase, int32 arity) {
  registerMap argRegs = defaultArgRegs();
  ArgSpec operands[arity];
  int32 currVarLimit = stashLiveLocals(state, livePc, True); // save vars that will be live after the call
  for (int32 ix = 0; ix < arity; ix++) {
    FlexOp argSrc = sourceOperandFlex(state, argBase, ix);
    mcRegister ax = nxtAvailArgReg(argRegs);
    if (ax != XZR) {
      argRegs = dropReg(argRegs, ax);
      operands[ix] = argSpec(argSrc, RG(ax));
    }
    else {
      int32 argSlot = currVarLimit - arity + ix;
      operands[ix] = argSpec(argSrc, OF(AG,argSlot*pointerSize));
    }
  }
  shuffleVars(state->jit, operands, arity, &state->jit->freeRegs);
  voidOutFrameLocals(state, livePc, currVarLimit); // void out gaps in the locals map
  return currVarLimit - arity; // return how must space is needed to preserve current locals and arguments.
}

int32 loadLambdaArguments(codeGenPo state, int32 pc, int32 livePc, int32 argBase, int32 arity,
                          int32 lamVar, mcRegister lamReg) {
  registerMap argRegs = dropReg(defaultArgRegs(), RDI);
  ArgSpec operands[arity + 1];
  int32 currVarLimit = stashLiveLocals(state, livePc, True); // save vars that will be live after the call
  for (int32 ix = 0; ix < arity; ix++) {
    FlexOp argSrc = sourceOperandFlex(state, argBase, ix);
    mcRegister ax = nxtAvailArgReg(argRegs);
    if (ax != XZR) {
      argRegs = dropReg(argRegs, ax);
      operands[ix] = argSpec(argSrc, RG(ax));
    }
    else {
      int32 argSlot = currVarLimit - arity + ix;
      operands[ix] = argSpec(argSrc, OF(AG,argSlot*pointerSize));
    }
  }
  operands[arity] = argSpec(localFlex(state, pc, lamVar), RG(lamReg));
  shuffleVars(state->jit, operands, arity + 1, &state->jit->freeRegs);
  voidOutFrameLocals(state, livePc, currVarLimit); // void out gaps in the locals map
  return currVarLimit - arity; // return how must space is needed to preserve current locals and arguments.
}

int32 loadEscapeArguments(codeGenPo state, int32 pc, int32 livePc, int32 arity, int32 argBase) {
  // SysV AMD64 passes PR in RDI and up to 5 Star args in RSI, RDX, RCX, R8, R9.
  assert(arity <= 5);
  ArgSpec operands[arity + 1];

  operands[0] = argSpec(RG(PR), RG(RDI));
  registerMap argRegs = dropReg(defaultArgRegs(), X0);

  int32 currVarLimit = stashLiveLocals(state, livePc, True); // save vars that will be live after the call

  for (int32 ix = 0; ix < arity; ix++) {
    FlexOp argSrc = sourceOperandFlex(state, argBase, ix);
    mcRegister ax = nxtAvailArgReg(argRegs);
    assert(ax != XZR);
    argRegs = dropReg(argRegs, ax);
    operands[ix + 1] = argSpec(argSrc, RG(ax));
  }
  shuffleVars(state->jit, operands, arity + 1, &state->jit->freeRegs);

  voidOutFrameLocals(state, livePc, currVarLimit); // void out gaps in the locals map
  return currVarLimit;                             // return how must space is needed to preserve current locals.
}

int32 overrideArguments(codeGenPo state, registerMap argRegs, int32 argPc, int32 arity) {
  ArgSpec operands[arity];

  int32 callerArity = mtdArity(state->jit->mtd);
  int32 tgtOff = callerArity - arity;

  for (int32 ix = 0; ix < arity; ix++) {
    FlexOp arg = sourceOperandFlex(state, argPc, ix);
    mcRegister rx = nxtAvailArgReg(argRegs);
    if (rx != XZR) {
      argRegs = dropReg(argRegs, rx);
      operands[ix] = argSpec(arg, RG(rx));
    }
    else {
      int32 argSlot = tgtOff + ix;
      operands[ix] = argSpec(arg, OF(AG,argSlot*pointerSize));
    }
  }
  shuffleVars(state->jit, operands, arity, &state->jit->freeRegs);
  return tgtOff;
}

// See the forward declaration for why the extra operand has to travel with the argument
// shuffle rather than being loaded into a register ahead of it.
int32 overrideArgumentsAnd(codeGenPo state, registerMap argRegs, int32 argPc, int32 arity,
                           FlexOp extra, mcRegister extraReg) {
  ArgSpec operands[arity + 1];

  int32 callerArity = mtdArity(state->jit->mtd);
  int32 tgtOff = callerArity - arity;

  for (int32 ix = 0; ix < arity; ix++) {
    FlexOp arg = sourceOperandFlex(state, argPc, ix);
    mcRegister rx = nxtAvailArgReg(argRegs);
    if (rx != XZR) {
      argRegs = dropReg(argRegs, rx);
      operands[ix] = argSpec(arg, RG(rx));
    }
    else {
      int32 argSlot = tgtOff + ix;
      operands[ix] = argSpec(arg, OF(AG,argSlot*pointerSize));
    }
  }
  operands[arity] = argSpec(extra, RG(extraReg));
  shuffleVars(state->jit, operands, arity + 1, &state->jit->freeRegs);
  return tgtOff;
}

void adjustAG(codeGenPo state, int32 pc, int32 tgtOff) {
  assemCtxPo ctx = assemCtx(state->jit);
  int32 delta = tgtOff * pointerSize;
  if (delta > 0) {
    add(RG(AG), IM(delta));
  }
  else if (delta < 0) {
    sub(RG(AG), IM(-delta));
  }
}

void dropArguments(codeGenPo state, int32 pc, int32 tgtOff) {
  retireExpiredVars(state, pc);
  resetRegMap(state->jit, defltAvailRegSet());
  for (int32 lx = tgtOff - 1; lx >= -state->argMark; lx--) {
    state->voided[state->argMark + lx] = False;
  }
}

localVarPo findPhiVariable(codeGenPo state, int32 pc, int32 vrNo) {
  localVarPo var = localTarget(state, pc, vrNo);
  if (!var->desc->registerCandidate) {
    storeVar(state, pc, IM(0), var);
    state->voided[state->argMark + var->stkOff] = True;
  }
  return var;
}

void storeVar(codeGenPo state, int32 pc, FlexOp val, localVarPo var) {
  if (!var->inited) {
    if (var->desc->registerCandidate && haveFreeReg(state->jit)) {
      FlexOp rg = RG(findMcRegister(state, pc));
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
      FlexOp rg = RG(findMcRegister(state, pc));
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
  if (varDesc == Null)
    return Null;
  for (int32 ix = 0; ix < state->numLocals; ix++) {
    localVarPo lcl = &state->locals[ix];
    if (lcl->desc == varDesc)
      return lcl;
  }
  return Null;
}

localVarPo localTarget(codeGenPo state, int32 pc, int32 lx) {
  varDescPo desc = findVar(state->analysis, lx);
  if (desc == Null)
    return Null;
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
          releaseReg(state->jit, lcl->src.op.reg);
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
  if (lcl == Null) {
    state->jit->failed = True;
    strMsg(state->jit->errMsg, NumberOf(state->jit->errMsg), "undefined variable %s[%d] at pc %d",
           (vrNo >= 0 ? "A" : "L"), vrNo, pc);
    return RG(XZR);
  }
  return lcl->src;
}

FlexOp sourceOperandFlex(codeGenPo state, int32 pc, int32 ax) {
  return localFlex(state, pc, opand(ax));
}

localVarPo operandVar(codeGenPo state, int32 pc, int32 ax) {
  return localSource(state, pc, opand(ax));
}

mcRegister readOperandRegister(codeGenPo state, int32 pc, FlexOp src, logical *allocated) {
  if (isRegisterOp(src)) {
    *allocated = False;
    return src.op.reg;
  }
  mcRegister fresh = findMcRegister(state, pc);
  loadRegister(state, fresh, src);
  *allocated = True;
  return fresh;
}

// See the forward declaration comment for the safety argument. `var` is looked up via
// localSource purely to read its liveness (desc->end); its .src is not used here since
// `src` (already fetched by the caller via localFlex) is the same thing.
mcRegister operandRegister(codeGenPo state, int32 pc, int32 nextPc, int32 varOx, FlexOp src, mcRegister avoid,
                            logical *allocated) {
  if (isRegisterOp(src) && src.op.reg != avoid) {
    localVarPo var = localSource(state, pc, varOx);
    if (var != Null && var->desc->end <= nextPc) {
      *allocated = False;
      return src.op.reg; // last use of this variable -- safe to operate on its register directly
    }
  }
  mcRegister fresh = findMcRegister(state, pc);
  loadRegister(state, fresh, src);
  *allocated = True;
  return fresh;
}

// Shared shape for sIMul: load both operands, untag, apply the ALU op, retag, store.
// (sIAdd/sISub use binaryIntAddSub; sBAnd/sBOr/sBXor use binaryIntBitwise.)
void binaryIntOp(codeGenPo state, int32 pc, int32 nextPc, int32 dstOx, int32 leftOx, int32 rightOx, aluBinOpFn op) {
  jitCompPo jit = state->jit;
  assemCtxPo ctx = assemCtx(jit);
  FlexOp left = localFlex(state, pc, leftOx);
  FlexOp right = localFlex(state, pc, rightOx);
  localVarPo dst = localTarget(state, pc, dstOx);

  logical a1Fresh = False, a2Fresh = False;
  logical spilledA1 = False, spilledA2 = False;
  mcRegister a1, a2;

  localVarPo lVar = isRegisterOp(left) ? localSource(state, pc, leftOx) : Null;
  if (lVar != Null && lVar->desc->end <= nextPc &&
      !(isRegisterOp(right) && right.op.reg == left.op.reg)) {
    a1 = left.op.reg;
  }
  else if (haveFreeReg(jit)) {
    a1 = findMcRegister(state, pc);
    loadRegister(state, a1, left);
    a1Fresh = True;
  }
  else {
    a1 = pickScratchAvoiding(left, right, dst);
    push(RG(a1));
    loadRegister(state, a1, left);
    spilledA1 = True;
  }

  localVarPo rVar = (isRegisterOp(right) && right.op.reg != a1) ? localSource(state, pc, rightOx) : Null;
  if (rVar != Null && rVar->desc->end <= nextPc) {
    a2 = right.op.reg;
  }
  else if (haveFreeReg(jit)) {
    a2 = findMcRegister(state, pc);
    loadRegister(state, a2, right);
    a2Fresh = True;
  }
  else {
    a2 = (a1 == RAX) ? RCX : RAX;
    push(RG(a2));
    loadRegister(state, a2, right);
    spilledA2 = True;
  }

  getIntVal(jit, a1);
  getIntVal(jit, a2);

  op(RG(a1), RG(a2), ctx);

  if (spilledA2)
    pop(RG(a2));
  else if (a2Fresh)
    releaseReg(jit, a2);

  mkIntVal(state, pc, nextPc, a1, spilledA1);
  storeVar(state, pc, RG(a1), dst);
  if (spilledA1)
    pop(RG(a1));
  else if (a1Fresh)
    releaseReg(jit, a1);
}

static mcRegister dstRegOf(localVarPo dst) {
  return (dst != Null && dst->inited && isRegisterOp(dst->src)) ? dst->src.op.reg : XZR;
}

static mcRegister pickScratchAvoiding(FlexOp left, FlexOp right, localVarPo dst) {
  mcRegister lReg = isRegisterOp(left) ? left.op.reg : XZR;
  mcRegister rReg = isRegisterOp(right) ? right.op.reg : XZR;
  mcRegister dReg = dstRegOf(dst);
  mcRegister cands[] = {RAX, RCX, RDX, RBX};
  for (int ix = 0; ix < 4; ix++) {
    if (cands[ix] != lReg && cands[ix] != rReg && cands[ix] != dReg)
      return cands[ix];
  }
  return RBX;
}

static void binaryIntShift(codeGenPo state, int32 pc, int32 nextPc, ssaOp op, int32 dstOx, int32 leftOx,
                           int32 rightOx) {
  jitCompPo jit = state->jit;
  assemCtxPo ctx = assemCtx(jit);
  FlexOp left = localFlex(state, pc, leftOx);
  FlexOp right = localFlex(state, pc, rightOx);
  localVarPo dst = localTarget(state, pc, dstOx);

  logical spilledA1 = False, spilledA2 = False;
  mcRegister a1, a2;
  if (haveFreeReg(jit)) {
    a1 = findMcRegister(state, pc);
  }
  else {
    a1 = pickScratchAvoiding(left, right, dst);
    push(RG(a1));
    spilledA1 = True;
  }
  loadRegister(state, a1, left);
  getIntVal(jit, a1);

  if (haveFreeReg(jit)) {
    a2 = findMcRegister(state, pc);
  }
  else {
    a2 = (a1 == RAX) ? RCX : RAX;
    push(RG(a2));
    spilledA2 = True;
  }
  loadRegister(state, a2, right);
  getIntVal(jit, a2);

  shiftRegister(state, pc, op, a1, a1, a2);
  if (spilledA2)
    pop(RG(a2));
  else
    releaseReg(jit, a2);

  mkIntVal(state, pc, nextPc, a1, spilledA1);
  storeVar(state, pc, RG(a1), dst);
  if (spilledA1)
    pop(RG(a1));
  else
    releaseReg(jit, a1);
}

// Fast tagged add/sub with overflow and boxed-operand fallback.
void binaryIntAddSub(codeGenPo state, int32 pc, int32 nextPc, int32 dstOx, int32 leftOx, int32 rightOx,
                     logical isSub) {
  jitCompPo jit = state->jit;
  assemCtxPo ctx = assemCtx(jit);
  FlexOp left = localFlex(state, pc, leftOx);
  FlexOp right = localFlex(state, pc, rightOx);
  localVarPo dst = localTarget(state, pc, dstOx);
  codeLblPo slowLbl = newLabel(ctx);
  codeLblPo doneLbl = newLabel(ctx);

  logical a1Fresh = False, spilledA1 = False;
  mcRegister a1;
  if (haveFreeReg(jit)) {
    a1 = findMcRegister(state, pc);
    a1Fresh = True;
  }
  else {
    a1 = pickScratchAvoiding(left, right, dst);
    push(RG(a1));
    spilledA1 = True;
  }

  loadRegister(state, a1, left);
  test(RG(a1), IM(1));
  je(slowLbl);
  test(right, IM(1));
  je(slowLbl);

  if (isSub) {
    sub(RG(a1), right);
    jo(slowLbl);
    or(RG(a1), IM(intTg));
  }
  else {
    sub(RG(a1), IM(intTg));
    add(RG(a1), right);
    jo(slowLbl);
  }
  jmp(LB(doneLbl));

  bind(slowLbl);
  loadRegister(state, a1, left);
  getIntVal(jit, a1);
  logical a2Fresh = False, spilledA2 = False;
  mcRegister a2;
  if (haveFreeReg(jit)) {
    a2 = findMcRegister(state, pc);
    loadRegister(state, a2, right);
    a2Fresh = True;
  }
  else {
    a2 = (a1 == RAX) ? RCX : RAX;
    push(RG(a2));
    loadRegister(state, a2, right);
    spilledA2 = True;
  }
  getIntVal(jit, a2);
  if (isSub)
    sub(RG(a1), RG(a2));
  else
    add(RG(a1), RG(a2));
  if (spilledA2)
    pop(RG(a2));
  else if (a2Fresh)
    releaseReg(jit, a2);
  mkIntVal(state, pc, nextPc, a1, spilledA1);

  bind(doneLbl);
  storeVar(state, pc, RG(a1), dst);
  if (spilledA1)
    pop(RG(a1));
  else if (a1Fresh)
    releaseReg(jit, a1);
}

// Fast tagged AND/OR/XOR with boxed-operand fallback.
void binaryIntBitwise(codeGenPo state, int32 pc, int32 nextPc, int32 dstOx, int32 leftOx, int32 rightOx,
                      aluBinOpFn op, tagFixup fixup) {
  jitCompPo jit = state->jit;
  assemCtxPo ctx = assemCtx(jit);
  FlexOp left = localFlex(state, pc, leftOx);
  FlexOp right = localFlex(state, pc, rightOx);
  localVarPo dst = localTarget(state, pc, dstOx);
  codeLblPo slowLbl = newLabel(ctx);
  codeLblPo doneLbl = newLabel(ctx);

  logical a1Fresh = False, spilledA1 = False;
  mcRegister a1;
  if (haveFreeReg(jit)) {
    a1 = findMcRegister(state, pc);
    a1Fresh = True;
  }
  else {
    a1 = pickScratchAvoiding(left, right, dst);
    push(RG(a1));
    spilledA1 = True;
  }

  loadRegister(state, a1, left);
  test(RG(a1), IM(1));
  je(slowLbl);
  test(right, IM(1));
  je(slowLbl);

  op(RG(a1), right, ctx);
  if (fixup == tagOrOne)
    or(RG(a1), IM(intTg));
  jmp(LB(doneLbl));

  bind(slowLbl);
  getIntVal(jit, a1);
  logical a2Fresh = False, spilledA2 = False;
  mcRegister a2;
  if (haveFreeReg(jit)) {
    a2 = findMcRegister(state, pc);
    loadRegister(state, a2, right);
    a2Fresh = True;
  }
  else {
    a2 = (a1 == RAX) ? RCX : RAX;
    push(RG(a2));
    loadRegister(state, a2, right);
    spilledA2 = True;
  }
  getIntVal(jit, a2);
  op(RG(a1), RG(a2), ctx);
  if (spilledA2)
    pop(RG(a2));
  else if (a2Fresh)
    releaseReg(jit, a2);
  mkIntVal(state, pc, nextPc, a1, spilledA1);

  bind(doneLbl);
  storeVar(state, pc, RG(a1), dst);
  if (spilledA1)
    pop(RG(a1));
  else if (a1Fresh)
    releaseReg(jit, a1);
}

static void storeCondBool(codeGenPo state, int32 pc, uint8 cond, logical rejectUnordered, localVarPo dst) {
  jitCompPo jit = state->jit;
  assemCtxPo ctx = assemCtx(jit);
  logical spilledTr = False;
  mcRegister tr;
  if (haveFreeReg(jit)) {
    tr = findMcRegister(state, pc);
  }
  else {
    tr = (dstRegOf(dst) == RAX) ? RCX : RAX;
    push(RG(tr)); // PUSH preserves flags
    spilledTr = True;
  }

  codeLblPo falseLbl = newLabel(ctx);
  codeLblPo endLbl = newLabel(ctx);
  if (rejectUnordered)
    jpe(falseLbl);
  j_cc_(falseLbl, cond ^ 1, ctx);
  loadConstant(jit, trueIndex, tr);
  jmp(LB(endLbl));
  bind(falseLbl);
  loadConstant(jit, falseIndex, tr);
  bind(endLbl);

  storeVar(state, pc, RG(tr), dst);
  if (spilledTr)
    pop(RG(tr));
  else
    releaseReg(jit, tr);
}

// Shared shape for sCEq/sCLt/sCGe (characters are always tagged, 0-free-reg safe).
void binaryCharCompare(codeGenPo state, int32 pc, int32 dstOx, int32 leftOx, int32 rightOx, uint8 cond) {
  jitCompPo jit = state->jit;
  assemCtxPo ctx = assemCtx(jit);
  FlexOp left = localFlex(state, pc, leftOx);
  FlexOp right = localFlex(state, pc, rightOx);
  localVarPo dst = localTarget(state, pc, dstOx);

  logical a1Fresh = False, a2Fresh = False;
  logical spilledA1 = False, spilledA2 = False;
  mcRegister a1, a2;

  if (isRegisterOp(left)) {
    a1 = left.op.reg;
  }
  else if (haveFreeReg(jit)) {
    a1 = findMcRegister(state, pc);
    loadRegister(state, a1, left);
    a1Fresh = True;
  }
  else {
    a1 = (isRegisterOp(right) && right.op.reg == RAX) ? RCX : RAX;
    push(RG(a1));
    loadRegister(state, a1, left);
    spilledA1 = True;
  }

  if (isRegisterOp(right)) {
    a2 = right.op.reg;
  }
  else if (haveFreeReg(jit)) {
    a2 = findMcRegister(state, pc);
    loadRegister(state, a2, right);
    a2Fresh = True;
  }
  else {
    a2 = (a1 == RAX) ? RCX : RAX;
    push(RG(a2));
    loadRegister(state, a2, right);
    spilledA2 = True;
  }

  cmp(RG(a1), RG(a2));

  if (spilledA2)
    pop(RG(a2)); // POP preserves flags
  else if (a2Fresh)
    releaseReg(jit, a2);

  if (spilledA1)
    pop(RG(a1)); // POP preserves flags
  else if (a1Fresh)
    releaseReg(jit, a1);

  storeCondBool(state, pc, cond, False, dst);
}

static void loadFloat(codeGenPo state, int32 pc, FlexOp src, fpReg tgt) {
  jitCompPo jit = state->jit;
  assemCtxPo ctx = assemCtx(jit);
  if (isRegisterOp(src)) {
    getFltVal(state, pc, src.op.reg, tgt);
  }
  else if (haveFreeReg(jit)) {
    mcRegister tmp = findMcRegister(state, pc);
    loadRegister(state, tmp, src);
    getFltVal(state, pc, tmp, tgt);
    releaseReg(jit, tmp);
  }
  else {
    push(RG(RAX));
    loadRegister(state, RAX, src);
    getFltVal(state, pc, RAX, tgt);
    pop(RG(RAX));
  }
}

// Shared shape for sIEq/sILt/sIGe (tagged fast path + boxed fallback, 0-free-reg safe).
void binaryIntCompare(codeGenPo state, int32 pc, int32 dstOx, int32 leftOx, int32 rightOx, uint8 cond) {
  jitCompPo jit = state->jit;
  assemCtxPo ctx = assemCtx(jit);
  FlexOp left = localFlex(state, pc, leftOx);
  FlexOp right = localFlex(state, pc, rightOx);
  localVarPo dst = localTarget(state, pc, dstOx);

  logical a1Fresh = False, a2Fresh = False;
  logical spilledA1 = False, spilledA2 = False;
  mcRegister a1, a2;

  if (isRegisterOp(left)) {
    a1 = left.op.reg;
  }
  else if (haveFreeReg(jit)) {
    a1 = findMcRegister(state, pc);
    loadRegister(state, a1, left);
    a1Fresh = True;
  }
  else {
    a1 = (isRegisterOp(right) && right.op.reg == RAX) ? RCX : RAX;
    push(RG(a1));
    loadRegister(state, a1, left);
    spilledA1 = True;
  }

  if (isRegisterOp(right)) {
    a2 = right.op.reg;
  }
  else if (haveFreeReg(jit)) {
    a2 = findMcRegister(state, pc);
    loadRegister(state, a2, right);
    a2Fresh = True;
  }
  else {
    a2 = (a1 == RAX) ? RCX : RAX;
    push(RG(a2));
    loadRegister(state, a2, right);
    spilledA2 = True;
  }

  if (a1 == a2) {
    cmp(RG(a1), RG(a2));
  }
  else {
    codeLblPo slowLbl = newLabel(ctx);
    codeLblPo selLbl = newLabel(ctx);

    test(RG(a1), IM(1));
    je(slowLbl);
    test(RG(a2), IM(1));
    je(slowLbl);
    cmp(RG(a1), RG(a2));
    jmp(LB(selLbl));

    bind(slowLbl);
    if (!a1Fresh && !spilledA1)
      push(RG(a1));
    if (!a2Fresh && !spilledA2)
      push(RG(a2));
    getIntVal(jit, a1);
    getIntVal(jit, a2);
    cmp(RG(a1), RG(a2));
    if (!a2Fresh && !spilledA2)
      pop(RG(a2)); // POP preserves flags
    if (!a1Fresh && !spilledA1)
      pop(RG(a1)); // POP preserves flags

    bind(selLbl);
  }

  if (spilledA2)
    pop(RG(a2)); // POP preserves flags
  else if (a2Fresh)
    releaseReg(jit, a2);

  if (spilledA1)
    pop(RG(a1)); // POP preserves flags
  else if (a1Fresh)
    releaseReg(jit, a1);

  storeCondBool(state, pc, cond, False, dst);
}

// Shared shape for sFAdd/sFSub/sFMul: unbox both operands sequentially, apply FP op, tag/box result.
void binaryFloatOp(codeGenPo state, int32 pc, int32 nextPc, int32 dstOx, int32 leftOx, int32 rightOx,
                   fpBinOpFn op) {
  jitCompPo jit = state->jit;
  assemCtxPo ctx = assemCtx(jit);
  FlexOp left = localFlex(state, pc, leftOx);
  FlexOp right = localFlex(state, pc, rightOx);
  localVarPo dst = localTarget(state, pc, dstOx);

  loadFloat(state, pc, left, F0);
  loadFloat(state, pc, right, F1);

  op(FLT(F0), FLT(F1), ctx);
  boxAndStoreFloat(state, pc, nextPc, F0, dst);
}

// Shared shape for sFEq/sFLt/sFGe (unordered NaN evaluates to .false).
void binaryFloatCompare(codeGenPo state, int32 pc, int32 dstOx, int32 leftOx, int32 rightOx, uint8 cond) {
  jitCompPo jit = state->jit;
  assemCtxPo ctx = assemCtx(jit);
  FlexOp left = localFlex(state, pc, leftOx);
  FlexOp right = localFlex(state, pc, rightOx);
  localVarPo dst = localTarget(state, pc, dstOx);

  loadFloat(state, pc, left, F0);
  loadFloat(state, pc, right, F1);

  ucomisd(FLT(F0), FLT(F1));
  storeCondBool(state, pc, cond, True, dst);
}

mcRegister allocCallArgVector(codeGenPo state, int32 argPc, int32 livePc) {
  int32 arity = operand(state, argPc, 0);
  labelPo label = tplLbl(arity);
  mcRegister tplReg = findMcRegister(state, livePc);

  invokeIntrinsic(state, argPc, livePc, (runtimeFn)allocateObject, 2, (FlexOp[]){
                    IM(label->labelIndex), IM(NormalCellCount(arity))
                  }, True, 1, (FlexOp[]){RG(tplReg)});

  for (int32 ix = 0; ix < arity; ix++) {
    FlexOp tmp = localFlex(state, argPc, operand(state, argPc, ix + 1));
    storeFlex(state, argPc, tmp,OF(tplReg, (ix + 1) * pointerSize));
  }
  return tplReg;
}

ValueReturn invokeJitMethod(enginePo P, methodPo mtd) {
  jittedCode code = jitCode(mtd);
  stackPo stk = P->stk;
  int32 arity = lblArity(mtdLabel(mtd));
  ptrPo exitSP = stk->sp + arity - 1;

  termPo val = voidEnum;

  register termPo *co_reg asm("r12") = constAnts;
  register ptrPo ag_reg asm("r13") = stk->args;
  register stackPo stk_reg asm("r14") = stk;
  register enginePo pr_reg asm("r15") = P;
  register jittedCode code_reg asm("rax") = code;
  register framePo fp_reg asm("r10") = stk->fp;
  register int32 arity_reg asm("r11") = arity;

  asm volatile(
      "push %%rbp\n"
      "mov %%r10, %%rbp\n" // FP = stk->fp

      "cmp $1, %%r11\n"
      "jl 0f\n"
      "mov 0(%%r13), %%rdi\n"
      "cmp $2, %%r11\n"
      "jl 0f\n"
      "mov 8(%%r13), %%rsi\n"
      "cmp $3, %%r11\n"
      "jl 0f\n"
      "mov 16(%%r13), %%rdx\n"
      "cmp $4, %%r11\n"
      "jl 0f\n"
      "mov 24(%%r13), %%rcx\n"
      "cmp $5, %%r11\n"
      "jl 0f\n"
      "mov 32(%%r13), %%r8\n"
      "cmp $6, %%r11\n"
      "jl 0f\n"
      "mov 40(%%r13), %%r9\n"
      "0:\n"

      "lea 1f(%%rip), %%r11\n"
      "jmp *%%rax\n"
      "1:\n"

      "mov %%r13, 40(%%r14)\n" // stk->args = AG
      "mov %%rbp, 64(%%r14)\n" // stk->fp = FP
      "pop %%rbp\n"
      : "+a"(code_reg), "=d"(val)
      : "r"(co_reg), "r"(ag_reg), "r"(stk_reg), "r"(pr_reg), "r"(fp_reg), "r"(arity_reg)
      : "rdi", "rsi", "rcx", "r8", "r9", "memory"
  );

  P->stk->sp = exitSP;
  return (ValueReturn){.value = val, .status = Normal};
}

void conditionalSelect(assemCtxPo ctx, FlexOp dst, FlexOp trueVal, FlexOp falseVal, uint8 cond) {
  codeLblPo falseLbl = newLabel(ctx);
  codeLblPo endLbl = newLabel(ctx);
  j_cc_(falseLbl, cond ^ 1, ctx);
  move(ctx, dst, trueVal, scratchRegs());
  jmp(LB(endLbl));
  bind(falseLbl);
  move(ctx, dst, falseVal, scratchRegs());
  bind(endLbl);
}

void shiftRegister(codeGenPo state, int32 pc, ssaOp op, mcRegister dst, mcRegister src1, mcRegister src2) {
  assemCtxPo ctx = assemCtx(state->jit);
  logical swapped = False;
  if (src2 != RCX) {
    xchg(RG(RCX), RG(src2));
    swapped = True;
  }
  mcRegister real_src1 = (src1 == RCX) ? src2 : src1;
  mcRegister real_dst = (dst == RCX) ? src2 : dst;
  if (real_dst != real_src1) {
    mov(RG(real_dst), RG(real_src1));
  }
  switch (op) {
    case sBLsl:
      shl(RG(real_dst), RG(RCX));
      break;
    case sBLsr:
      shr(RG(real_dst), RG(RCX));
      break;
    case sBAsr:
      sar(RG(real_dst), RG(RCX));
      break;
    default:
      syserr("unsupported shift op");
  }
  if (swapped) {
    xchg(RG(RCX), RG(src2));
  }
}

void srcHasIndex(codeGenPo state, int32 pc, FlexOp src, int32 index) {
  jitCompPo jit = state->jit;
  assemCtxPo ctx = assemCtx(jit);
  logical spilledTmp = False;
  mcRegister tmp;
  if (haveFreeReg(jit)) {
    tmp = findMcRegister(state, pc);
  }
  else {
    tmp = RAX;
    push(RG(tmp));
    spilledTmp = True;
  }
  codeLblPo flLbl = newLabel(ctx);

  loadRegister(state, tmp, src);
  test(RG(tmp), IM(0b11));
  jne(flLbl);

  ldrw(tmp, OF(tmp, OffsetOf(TermHead,lblIndex))); // pick up the class

  cmp_w(tmp, IM(index));
  bind(flLbl);
  if (spilledTmp)
    pop(RG(tmp)); // POP preserves flags
  else
    releaseReg(jit, tmp);
}
