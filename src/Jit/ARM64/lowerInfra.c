//
// Created by Francis McCabe on 3/20/26.
//

#include <string.h>
#include "arithP.h"
#include "arm64.h"
#include "constants.h"
#include "constantsP.h"
#include "formioP.h"
#include "jit.h"
#include "jitP.h"
#include "lowerP.h"
#include "ooio.h"
#include "stackP.h"
#include "codeP.h"
#include "debugP.h"
#include "engineP.h"
#include "shuffle.h"
#include "sort.h"

static int32 stashVar(codeGenPo state, int32 pc, localVarPo var, logical moveOwnership);
static localVarPo findLclByOffset(codeGenPo state, int32 pc, int32 offset);

blockPo targetBlock(blockPo block, int32 tgt, ssaOp blockType) {
  while (block != Null) {
    if (block->startPc == tgt) {
      return block;
    }
    block = block->parent;
  }
  return Null;
}

codeLblPo breakLabel(blockPo block) {
  return block->breakLbl;
}

codeLblPo loopLabel(blockPo block) {
  return block->loopLbl;
}

void breakOut(codeGenPo state, int32 nextPc, blockPo tgt) {
  if (tgt->endPc != nextPc) {
    assemCtxPo ctx = assemCtx(state->jit);
    b(breakLabel(tgt));
  }
}

retCode getIntVal(jitCompPo jit, armReg rg) {
  assemCtxPo ctx = assemCtx(jit);
  codeLblPo boxedLbl = newLabel(ctx);
  codeLblPo doneLbl = newLabel(ctx);

  tbz(rg, 0, boxedLbl);
  asr(rg, rg, IM(2));
  b(doneLbl);

  bind(boxedLbl);
  ldr(rg, OF(rg, OffsetOf(IntegerRecord, ix)));

  bind(doneLbl);
  return Ok;
}

void mkIntVal(codeGenPo state, int32 pc, int32 livePc, armReg rg) {
  assemCtxPo ctx = assemCtx(state->jit);
  assert(rg == X16 || rg == X17);
  armReg tmp = (rg == X16) ? X17 : X16;
  codeLblPo boxLbl = newLabel(ctx);
  codeLblPo doneLbl = newLabel(ctx);

  lsl(tmp, rg, IM(2));
  cmp(rg, AS(tmp, 2));
  bne(boxLbl);
  orr(rg, tmp, IM(intTg));
  b(doneLbl);

  bind(boxLbl);
  SaveFrameState(state);
  invokeIntrinsic(state, pc, livePc, (runtimeFn)makeBoxedInteger, 1, (FlexOp[]){RG(rg)}, False, 1,
                  (FlexOp[]){RG(rg)});
  RestoreFrameStateMerge(state);

  bind(doneLbl);
}

void getFltVal(jitCompPo jit, armReg rg, fpReg tgt) {
  assemCtxPo ctx = assemCtx(jit);
  armReg tmp = (rg == X16) ? X17 : X16;
  codeLblPo boxedLbl = newLabel(ctx);
  codeLblPo lowExpLbl = newLabel(ctx);
  codeLblPo zeroLbl = newLabel(ctx);
  codeLblPo doneLbl = newLabel(ctx);

  tbz(rg, 0, boxedLbl);
  tbz(rg, 2, lowExpLbl);
  eor(tmp, rg, IM(fltTg));
  ror(tmp, tmp, IM(4));
  fmov(FP(tgt), RG(tmp));
  b(doneLbl);

  bind(lowExpLbl);
  lsr(tmp, rg, IM(4));
  cbz(tmp, zeroLbl);
  ror(tmp, rg, IM(4));
  fmov(FP(tgt), RG(tmp));
  b(doneLbl);

  bind(zeroLbl);
  and(tmp, rg, IM(8));
  lsl(tmp, tmp, IM(60));
  fmov(FP(tgt), RG(tmp));
  b(doneLbl);

  bind(boxedLbl);
  fldr(tgt, OF(rg, OffsetOf(FloatRecord, dx)));

  bind(doneLbl);
}

armReg findARegister(codeGenPo state, int32 pc) {
  armReg tmp = findFreeReg(state->jit);
  if (tmp == XZR)
    syserr("Not enough free registers");

  return tmp;
}

registerMap criticalRegs() { return 1u << CO | 1u << PR; }

registerMap defaultArgRegs() {
  return 1u << X0 | 1u << X1 | 1u << X2 | 1u << X3 | 1u << X4 | 1u << X5 | 1u << X6 | 1u << X7;
}

registerMap lambdaArgRegs() {
  return dropReg(defaultArgRegs(), X0);
}

registerMap systemArgRegs() {
  return 1u << X0 | 1u << X1 | 1u << X2 | 1u << X3 | 1u << X4 | 1u << X5 | 1u << X6 | 1u << X7;
}

int32 maxArgRegister = 7;

void loadRegister(codeGenPo state, armReg rg, FlexOp src) {
  assemCtxPo ctx = state->jit->assemCtx;
  if (isRegisterOp(src))
    mov(rg, src);
  else if (src.mode == sOff) {
    load(ctx, rg, src.reg, src.immediate);
  }
  else
    ldr(rg, src);
}

logical liveVar(localVarPo var, int32 pc) {
  return var->inUse && var->desc->start <= pc && var->desc->end > pc;
}

static int32 varOffset(localVarPo var, codeGenPo state, int32 pc) {
  assert(liveVar(var, pc) && var->inited);

  if (isRegisterOp(var->src)) {
    varDescPo desc = var->desc;
    if (desc->varNo >= 0) {
      state->voided[state->argMark + desc->varNo] = False;
      return var->stkOff = desc->varNo;
    }
    return var->stkOff = nextStkOff(state, pc);
  }
  else
    return var->stkOff;
}

int32 stashVar(codeGenPo state, int32 pc, localVarPo var, logical moveOwnership) {
  if (liveVar(var, pc) && var->inited) {
    if (!var->stashed) {
      if (isRegisterOp(var->src)) {
        FlexOp lclFlex = varFlex(varOffset(var, state, pc));
        storeFlex(state, pc, var->src, lclFlex);
        releaseReg(state->jit, var->src.reg);
        if (moveOwnership) {
          var->src = lclFlex;
        }
        var->stashed = True;
        return var->stkOff;
      }
    }
    return var->stkOff;
  }
  return 0;
}

int32 stashLiveLocals(codeGenPo state, int32 pc, logical moveOwnership) {
  int32 minOffset = 0;
  for (int32 ix = 0; ix < state->numLocals; ix++) {
    localVarPo var = &state->locals[ix];
    if (liveVar(var, pc)) {
      minOffset = min(minOffset, stashVar(state, pc, var, moveOwnership));
    }
  }
  return minOffset;
}

registerMap registerLocals(codeGenPo state, int32 pc) {
  registerMap map = emptyRegSet();

  for (int32 ix = 0; ix < state->numLocals; ix++) {
    localVarPo var = &state->locals[ix];
    if (liveVar(var, pc) && var->inited && isRegisterOp(var->src)) {
      map = addReg(map, var->src.reg);
    }
  }
  return map;
}

logical allStashed(codeGenPo state, int32 pc) {
  for (int32 ix = 0; ix < state->numLocals; ix++) {
    localVarPo var = &state->locals[ix];
    if (liveVar(var, pc) && var->inited) {
      if (isRegisterOp(var->src) && !var->stashed)
        return False;
    }
  }
  return True;
}

void showLocalSlotMap(ioPo out, codeGenPo state, int32 pc) {
  int32 minSlot = -lclCount(state->mtd);
  for (int32 lx = -1; lx >= minSlot; lx--) {
    localVarPo var = findLclByOffset(state, pc, lx);
    if (var == Null)
      outChar(out, '*');
    else if (var->inited)
      outMsg(out, "(%d)I", var->desc->varNo);
    else
      outMsg(out, "(%d)U", var->desc->varNo);
  }
  outMsg(out, "\n%_");
}

static void showLiveLocals(ioPo out, codeGenPo state, int32 pc) {
  outMsg(out, "Live locals:\n");
  // showLocalSlotMap(out, state, pc);
  for (int32 ix = 0; ix < state->numLocals; ix++) {
    localVarPo lcl = &state->locals[ix];
    if (lcl->inUse) {
      outMsg(out, "%V\n%_", lcl);
    }
  }
}

void dumpState(codeGenPo state, int32 pc) {
  showLiveLocals(logFile, state, pc);
  dRegisterMap(state->jit->freeRegs);
}

void storeFlex(codeGenPo state, int32 pc, FlexOp src, FlexOp tgt) {
  if (!sameFlexOp(src, tgt)) {
    assemCtxPo ctx = assemCtx(state->jit);
    if (isRegisterOp(tgt)) {
      loadRegister(state, tgt.reg, src);
    }
    else {
      move(ctx, tgt, src, state->jit->freeRegs);
    }
  }
}

void loadFlex(codeGenPo state, int32 pc, FlexOp src, FlexOp tgt) {
  if (!sameFlexOp(src, tgt)) {
    assemCtxPo ctx = assemCtx(state->jit);
    if (isRegisterOp(tgt))
      loadRegister(state, tgt.reg, src);
    else
      move(ctx, tgt, src, state->jit->freeRegs);
  }
}

FlexOp constantFlex(int32 index) {
  return OF(CO, index*pointerSize);
}

FlexOp varFlex(int32 index) {
  return OF(AG, index*pointerSize);
}

static void voidOutSlot(codeGenPo state, int32 pc, int32 offset, registerMap freeRegs) {
  for (int32 vx = 0; vx < state->numLocals; vx++) {
    localVarPo var = &state->locals[vx];
    if (liveVar(var, pc) && var->stashed && var->stkOff == offset)
      return; // Because C does not have labeled breaks
  }
  assert(state->argMark+offset>=0 && state->argMark+offset<state->numLocals);
  if (!state->voided[state->argMark + offset]) {
    store(assemCtx(state->jit), XZR, AG, offset * pointerSize, freeRegs);
    state->voided[state->argMark + offset] = True;
  }
}

void voidOutFrameLocals(codeGenPo state, int32 pc, int32 minOffset, registerMap freeRegs) {
  for (int32 ix = -1; ix >= minOffset; ix--) {
    voidOutSlot(state, pc, ix, freeRegs);
  }
  for (int32 ix = 0; ix < mtdArity(state->mtd); ix++)
    voidOutSlot(state, pc, ix, freeRegs);
  for (int32 ix = 0; ix < state->argMark + minOffset; ix++) {
    state->voided[ix] = False;
  }
}

int32 flushArg(codeGenPo state, int32 pc, localVarPo var, void* cl) {
  if (liveVar(var, pc)) {
    if (var->inited) {
      int32 vOffset = var->stkOff = var->desc->varNo;
      if (isRegisterOp(var->src) && !var->desc->registerCandidate) {
        FlexOp lclFlex = varFlex(vOffset);
        storeFlex(state, pc, var->src, lclFlex);
        releaseReg(state->jit, var->src.reg);
        var->src = lclFlex;
        var->stashed = True;
        return vOffset;
      }
    }
  }
  return 0;
}

int32 flushArguments(codeGenPo state, int32 pc) {
  return processLocals(state, pc, flushArg, Null);
}

int32 processLocals(codeGenPo state, int32 pc, localVarProc vProc, void* cl) {
  int32 minOffset = 0;

  for (int32 ix = 0; ix < state->numLocals; ix++) {
    localVarPo var = &state->locals[ix];
    if (liveVar(var, pc)) {
      minOffset = min(minOffset, vProc(state, pc, var, cl));
    }
  }
  return minOffset;
}

static localVarPo findLclByOffset(codeGenPo state, int32 pc, int32 offset) {
  for (int32 ix = 0; ix < state->numLocals; ix++) {
    localVarPo var = &state->locals[ix];
    if (liveVar(var, pc) && !isRegisterOp(var->src) && var->stkOff == offset) {
      return var;
    }
  }
  return Null;
}

void invokeIntrinsic(codeGenPo state, int32 pc, int32 livePc, runtimeFn fn, int32 arity, FlexOp args[],
                     logical moveOwnership,
                     int32 rsCnt, FlexOp results[]) {
  assemCtxPo ctx = assemCtx(state->jit);

  int32 lastSlot = stashLiveLocals(state, livePc, moveOwnership);

  ArgSpec operands[arity];

  registerMap argRegs = systemArgRegs();

  for (int32 ix = 0; ix < arity; ix++) {
    armReg ax = nxtAvailReg(argRegs);
    argRegs = dropReg(argRegs, ax);
    assert(ax!=XZR);
    operands[ix] = (ArgSpec){
      .src = args[ix], .dst = RG(ax), .mark = True, .group = -1
    };
  }
  shuffleVars(state->jit, operands, arity, &state->jit->freeRegs);
  registerMap usedArgRegs = systemArgRegs() & ~argRegs;
  voidOutFrameLocals(state, livePc, lastSlot, state->jit->freeRegs & ~usedArgRegs);

  assert(allStashed(state,livePc));

  stashEngineState(state->jit, lastSlot, argRegs);
  registerMap saveMap = criticalRegs();
  saveRegisters(ctx, saveMap);
  mov(X16, IM((integer) fn));
  blr(X16);
  restoreRegisters(ctx, saveMap);
  loadCGlobal(ctx, CO, &constAnts);
  unstashEngineState(state->jit);

  assert(rsCnt >=0 && rsCnt<=2);

  argRegs = systemArgRegs();

  ArgSpec rsltOps[rsCnt];

  for (int32 ix = 0; ix < rsCnt; ix++) {
    armReg ax = nxtAvailReg(argRegs);
    argRegs = dropReg(argRegs, ax);
    assert(ax!=XZR);
    rsltOps[ix] = argSpec(RG(ax), results[ix]);
  }
  shuffleVars(state->jit, rsltOps, rsCnt, &state->jit->freeRegs);
  restoreStashedLocals(state, livePc);
}

retCode jitError(jitCompPo jit, char* msg, ...) {
  char buff[MAXLINE];
  strBufferPo f = fixedStringBuffer(buff, NumberOf(buff));

  va_list args;        /* access the generic arguments */
  va_start(args, msg); /* start the variable argument sequence */

  __voutMsg(O_IO(f), msg, args); /* Display into the string buffer */

  va_end(args);
  outByte(O_IO(f), 0); /* Terminate the string */

  closeIo(O_IO(f));

  strMsg(jit->errMsg, NumberOf(jit->errMsg), RED_ESC_ON "%s"RED_ESC_OFF, buff);
  return Error;
}

// A branch that never falls through must leave the generator's view of the frame
// exactly as it found it. invokeIntrinsic stashes register-resident locals into
// slots, takes ownership of them and marks slots voided; emitted under a
// conditional, those stores run only on that branch, so the belief has to be
// rolled back with them or the fall-through reads a slot nothing wrote.
void saveFrameState(codeGenPo state, LocalVar* locals, logical* voided, registerMap* regs) {
  memcpy(locals, state->locals, state->numLocals * sizeof(LocalVar));
  memcpy(voided, state->voided, state->numLocals * sizeof(logical));
  *regs = state->jit->freeRegs;
}

void restoreFrameState(codeGenPo state, LocalVar* locals, logical* voided, registerMap regs) {
  memcpy(state->locals, locals, state->numLocals * sizeof(LocalVar));
  memcpy(state->voided, voided, state->numLocals * sizeof(logical));
  state->jit->freeRegs = regs;
}

void restoreFrameStateMerge(codeGenPo state, LocalVar* locals, logical* voided, registerMap regs) {
  memcpy(state->locals, locals, state->numLocals * sizeof(LocalVar));
  for (int32 ix = 0; ix < state->numLocals; ix++)
    state->voided[ix] = voided[ix] && state->voided[ix];
  state->jit->freeRegs = regs;
}

void bailOut(codeGenPo state, int32 pc, ExitCode code) {
  assemCtxPo ctx = assemCtx(state->jit);
  mov(X17, IM((integer)star_exit));
  mov(X0, IM(code));
  br(X17);

  /* char buff[MAXLINE]; */
  /* strBufferPo f = fixedStringBuffer(buff, NumberOf(buff)); */

  /* va_list args;      /\* access the generic arguments *\/ */
  /* va_start(args, msg);    /\* start the variable argument sequence *\/ */

  /* __voutMsg(O_IO(f), msg, args);  /\* Display into the string buffer *\/ */

  /* va_end(args); */
  /* outByte(O_IO(f), 0);                /\* Terminate the string *\/ */

  /* closeIo(O_IO(f)); */

  /* assemCtxPo ctx = assemCtx(jit);   */
  /* integer conString = stringConstant(ctx,buff,uniStrlen(buff)); */
  /* ldr(X0,IM(conString)); */

  /* return callIntrinsic(ctx, (runtimeFn) star_exit, 1, IM(conString)); */
}

void loadElement(jitCompPo jit, armReg tgt, armReg base, int32 ix) {
  assert(tgt!=base);
  assemCtxPo ctx = assemCtx(jit);
  int32 offset = ix * pointerSize;
  if (is9bit(offset))
    ldur(tgt, base, offset);
  else {
    mov(tgt, IM(ix));
    ldr(tgt, EX2(base, tgt, U_XTX, 3));
  }
}

void storeElement(jitCompPo jit, armReg src, armReg base, int32 ix) {
  assemCtxPo ctx = assemCtx(jit);
  int32 offset = ix * pointerSize;
  if (is9bit(offset))
    stur(src, base, offset);
  else {
    armReg tmp = findFreeReg(jit);
    mov(tmp, IM(ix));
    str(src, EX2(base, tmp, U_XTX, 3));
    releaseReg(jit, tmp);
  }
}

void loadConstant(jitCompPo jit, int32 key, armReg tgt) {
  assemCtxPo ctx = assemCtx(jit);
  termPo lit = getConstant(key);

  if (isSmall(lit))
    mov(tgt, IM((integer) lit));
  else
    loadElement(jit, tgt, CO, key);
}

int32 stashArg(codeGenPo state, int32 pc, localVarPo var) {
  var->stkOff = nextStkOff(state, pc);
  var->stashed = True;
  storeFlex(state, pc, var->src, varFlex(var->stkOff));
  return var->stkOff;
}

int32 stashArgs(codeGenPo state, int32 pc) {
  int32 minOffset = 0;
  for (int32 ix = 0; ix < state->numLocals; ix++) {
    localVarPo var = &state->locals[ix];
    if (liveVar(var, pc)) {
      if (isRegisterOp(var->src))
        minOffset = min(minOffset, stashArg(state, pc, var));
      else
        minOffset = min(minOffset, var->stkOff);
    }
  }
  return minOffset;
}

void restoreArgs(codeGenPo state, int32 pc) {
  for (int32 ix = 0; ix < state->numLocals; ix++) {
    localVarPo var = &state->locals[ix];
    if (liveVar(var, pc) && var->stashed && isRegisterOp(var->src)) {
      loadFlex(state, pc, varFlex(var->stkOff), var->src);
      var->stashed = False;
    }
  }
}

void stackCheck(codeGenPo state, int32 pc, int32 arity, int32 lcls) {
  jitCompPo jit = state->jit;
  assemCtxPo ctx = assemCtx(jit);
  codeLblPo okLbl = newLabel(ctx);
  int32 callArgs = maximum(arity, mtdMaxCallArgs(state->mtd));
  int32 delta = (callArgs + lcls + mtdTryDepth(state->mtd) * (int32)TryFrameCellCount +
                 (int32)(FrameCellCount + FrameCellCount)) * pointerSize;
  registerMap savedFree = jit->freeRegs;
  jit->freeRegs = dropReg(jit->freeRegs, RTV);
  armReg tmp = findFreeReg(jit);
  jit->freeRegs = dropReg(savedFree, tmp);

  if (is12bit(delta))
    sub(tmp, AG, IM(delta));
  else {
    mov(tmp, IM(delta));
    sub(tmp, AG, RG(tmp));
  }
  cmp(tmp, RG(FP));
  bhi(okLbl);

  adr(tmp, okLbl);
  str(tmp, OF(STK, OffsetOf(StackRecord, pc)));

  stashLiveLocals(state, pc, False);

  invokeIntrinsic(state, pc, pc + 1, (runtimeFn)handleStackOverflow,
                  3, (FlexOp[]){RG(PR), IM(delta), IM(arity)}, False, 0, (FlexOp[]){});
  bind(okLbl);
  releaseReg(jit, tmp);
}

retCode showStackSlot(ioPo out, void* data, long depth, long precision, logical alt) {
  localVarPo var = (localVarPo)data;

  return outMsg(out, "%s[%d]%s", (var->stkOff < 0 ? "L" : "A"), var->stkOff, (var->inited ? "*" : ""));
}

void stashEngineState(jitCompPo jit, int32 stackLevel, registerMap freeRegs) {
  assert(stackLevel<=0);
  assemCtxPo ctx = assemCtx(jit);
  str(AG, OF(STK, OffsetOf(StackRecord, args)));
  armReg currSP = nxtAvailReg(freeRegs);
  if (stackLevel != 0) {
    integer delta = -stackLevel * pointerSize;
    if (is12bit(delta))
      sub(currSP, AG, IM(delta));
    else {
      mov(currSP, IM(delta));
      sub(currSP, AG, RG(currSP));
    }
    str(currSP, OF(STK, OffsetOf(StackRecord, sp)));
  }
  else {
    str(AG, OF(STK, OffsetOf(StackRecord, sp)));
  }
  str(FP, OF(STK, OffsetOf(StackRecord, fp)));
}

void unstashEngineState(jitCompPo jit) {
  assemCtxPo ctx = assemCtx(jit);
  ldr(STK, OF(PR, OffsetOf(EngineRecord, stk)));
  ldr(AG, OF(STK, OffsetOf(StackRecord, args)));
  ldr(FP, OF(STK, OffsetOf(StackRecord, fp)));
}

void restoreStashedLocals(codeGenPo state, int32 pc) {
  for (int32 ix = 0; ix < state->numLocals; ix++) {
    localVarPo var = &state->locals[ix];
    if (liveVar(var, pc) && var->inited && var->stashed) {
      if (isRegisterOp(var->src)) {
        loadRegister(state, var->src.reg, varFlex(var->stkOff));
        reserveReg(state->jit, var->src.reg);
        var->stashed = False;
      }
    }
  }
}

retCode showLocalVar(ioPo out, void* data, long depth, long precision, logical alt) {
  localVarPo var = (localVarPo)data;
  varDescPo desc = var->desc;
  outMsg(out, "%s[%d]%s [%d,%d)", varKindName(desc->kind), var->desc->varNo,
         (var->inited ? (var->stashed ? "S" : "") : "u"),
         desc->start, desc->end);
  if (var->inited) {
    outMsg(out, " @ %F", &var->src);
  }
  return Ok;
}

int32 nextStkOff(codeGenPo state, int32 pc) {
  int32 lastSlot = 0;

  for (int32 ix = 0; ix < state->numLocals; ix++) {
    localVarPo lcl = &state->locals[ix];
    if (liveVar(lcl, pc)) {
      if ((lcl->stashed || !isRegisterOp(lcl->src)) && lcl->inited && lcl->stkOff < lastSlot)
        lastSlot = lcl->stkOff;
    }
  }

  state->voided[state->argMark + lastSlot - 1] = False;
  return lastSlot - 1;
}

localVarPo findSpareLocal(codeGenPo state, int32 pc) {
  for (int32 lx = 0; lx < state->numLocals; lx++) {
    localVarPo slot = &state->locals[lx];
    if (!liveVar(slot, pc)) {
      return slot;
    }
  }
  return Null;
}

FlexOp getLclSrc(codeGenPo state, int32 pc, int32 lclNo) {
  localVarPo lcl = localSource(state, pc, lclNo);
  assert(lcl!=Null && liveVar(lcl,pc));
  return lcl->src;
}

int32 argSaveCnt(int32 arity) {
  return (int32)(clamp(0, arity - countBits(defaultArgRegs()), arity));
}

void verifyState(codeGenPo state, int32 pc) {
  registerMap freeRegs = state->jit->freeRegs;
  for (int32 ix = 0; ix < state->numLocals; ix++) {
    localVarPo v = &state->locals[ix];
    if (v->inUse && v->inited) {
      assert(v->desc->end >= pc);
      assert(isRegisterOp(v->src) || isOffsetOp(v->src));
      assert(isRegisterOp(v->src) ? !isRegInMap(freeRegs,v->src.reg):
        v->stashed ? v->src.immediate==v->stkOff*pointerSize:True);
      assert(v->stashed ? (v->stkOff>=-state->numLocals && v->stkOff<mtdArity(state->mtd)):True);
    }
  }
}

// Implement write barrier
/*
if (t >= heap.old && t < heap.oldLimit) {
uint64 add = t - heap.old;

heap.cards[add >> CARDSHIFT] |= masks[add & CARDMASK];
}
*/
void writeBarrier(codeGenPo state, int32 pc, FlexOp src) {
  assemCtxPo ctx = assemCtx(state->jit);
  armReg trm = findARegister(state, pc);
  armReg hpReg = findARegister(state, pc);
  armReg tmp = findARegister(state, pc);
  armReg tmp2 = findARegister(state, pc);
  codeLblPo skipLbl = newLabel(ctx);

  // installBkPt(state, pc);

  loadRegister(state, trm, src);
  mov(hpReg, IM((uinteger)&heap));
  ldp(tmp, tmp2, OF(hpReg,OffsetOf(HeapRecord,old)));
  cmp(trm, RG(tmp2));
  ccmp(trm, RG(tmp), 0, LO);
  blo(skipLbl); // skip if not in old space

  sub(trm, trm, RG(tmp)); // relative address in old space
  lsr(trm, trm, IM(3));   // convert addr difference to cell number

  mov(tmp, IM(1));
  and(tmp2, trm, IM(63));
  lsl(tmp2, tmp, RG(tmp2)); // 1<<cell&0x1f
  ldr(hpReg, OF(hpReg,OffsetOf(HeapRecord,cards)));
  asr(trm, trm, IM(6));
  ldr(tmp, EX2(hpReg,trm,U_XTX, 3)); // Get card table entry
  orr(tmp, tmp, RG(tmp2));
  str(tmp, EX2(hpReg, trm, U_XTX, 3));
  bind(skipLbl);
  releaseReg(state->jit, tmp);
  releaseReg(state->jit, hpReg);
  releaseReg(state->jit, trm);
  releaseReg(state->jit, tmp2);
}

void breakPt() {}

void installBkPt(codeGenPo state, int32 pc) {
  armReg rg = findARegister(state, pc);
  assemCtxPo ctx = assemCtx(state->jit);
  mov(rg, IM((uinteger)breakPt));
  blr(rg);
  releaseReg(state->jit, rg);
}
