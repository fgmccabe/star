//
// Created by Francis McCabe on 2/19/21.
//

#include "debugP.h"
#include "engineP.h"
#include "stackP.h"
#include <assert.h>
#include <globals.h>
#include "abort.h"
#include "arith.h"
#include "constants.h"

#ifdef TRACESTACK
tracingLevel traceStack = noTracing; // stack operation tracing
#endif

integer minStackSize = 256;             /* Smallest stack size */
integer defaultStackSize = 1024 * 1024; // Initial default stack size when running
integer stackRegionSize = (1 << 26);    /* 64M cells is default stack region */

static long stkSize(builtinClassPo cl, termPo o);
static termPo stkCopy(builtinClassPo cl, termPo dst, termPo src);
static retCode stkScan(termHelper helper, void* c, termPo o);
static logical stkCmp(builtinClassPo cl, termPo o1, termPo o2);
static integer stkHash(builtinClassPo cl, termPo o);
static retCode stkDisp(ioPo out, termPo t, integer precision, integer depth, logical alt);
static termPo stkFinalizer(builtinClassPo class, termPo o);

static BuiltinTerm StackClass = {
  .special = {},
  .sizeFun = stkSize,
  .copyFun = stkCopy,
  .scanFun = stkScan,
  .finalizer = stkFinalizer,
  .compFun = stkCmp,
  .hashFun = stkHash,
  .dispFun = stkDisp
};

static labelPo underflowProg;
static labelPo taskProg;

static builtinClassPo stackClass = &StackClass;
int32 stackIndex;

static integer stackCount = 0;
#ifdef TRACESTACK
static integer stackReleases = 0;
#endif
static buddyRegionPo stackRegion;

void initStacks() {
  StackClass.special.lblIndex = specialIndex;
  stackIndex = standardIndex(stackClass);

  static Instruction underflowCode[] = {sUnderflow};
  underflowProg = specialMethod("underflow", 0, NumberOf(underflowCode), underflowCode, 0, 1);
  static Instruction newTaskCode[] = {sEntry, 2, 1, sRSP, -1, sOCall, 1, 2, 0, -1, sUnderflow};
  taskProg = specialMethod("newTask", 2, NumberOf(newTaskCode), newTaskCode, 1, 1);

  integer regionSize = (1 << lg2(stackRegionSize));

#ifdef TRACESTACK
  if (traceStack > noTracing)
    outMsg(logFile, "setting stack region to %d words\n", regionSize);
#endif

  stackRegion = createRegion(regionSize, minStackSize);
}

stackPo C_STACK(termPo t) {
  assert(isStack(t));
  return (stackPo)t;
}

stackPo allocateStack(enginePo P, integer sze, labelPo underFlow, logical execJit, StackState state,
                      stackPo attachment) {
  if (sze > stackRegionSize)
    syserr("tried to allocate too large a stack");

  sze = (1 << lg2Ceiling(sze)) - 1; // Adjust stack size to be just under a power of two

  int root = gcAddRoot((ptrPo)&attachment);

  stackPo stk = (stackPo)allocateObject(stackIndex, StackCellCount);
  stk->stkMem = (ptrPo)allocateBuddy(stackRegion, sze);

  if (stk->stkMem == Null) {
    stackTrace(P, logFile, P->stk, 5, showPrognames, 25);
    star_exit(oomCode);
  }

  stk->sze = sze;
  stk->hwm = sze;
  stk->sp = &stk->stkMem[sze];
  stk->fp = stackFrameBase(stk);
  stk->attachment = attachment;
  stk->bottom = (state == active ? Null : stk);
  stk->state = state;
  stk->hash = stackCount++;
  stk->tryFp = Null;

#ifdef TRACESTACK
  if (traceStack > noTracing)
    outMsg(logFile, "new stack %d of %d words\n%_", stk->hash, sze);
#endif

  stk->prog = labelMtd(underFlow);
#ifndef NOJIT
  stk->pc = (execJit ? (void*)jitCode(stk->prog) : entryPoint(stk->prog));
#else
  stk->pc = entryPoint(stk->prog);
#endif
  stk->args = stk->sp;
  for (int32 lx = 0; lx < lclCount(stk->prog); lx++) {
    *--stk->sp = voidEnum;
  }
  gcReleaseRoot(root);

  return stk;
}

StackState stackState(stackPo tsk) { return tsk->state; }

static retCode markActive(stackPo tsk) {
  switch (tsk->state) {
  case suspended:
    tsk->state = active;
    return Ok;
  default:
    return Error;
  }
}

framePo currFrame(stackPo stk) { return stk->fp; }

framePo previousFrame(stackPo stk, framePo fp) {
  assert(validFP(stk, fp));
  while (fp > stackFrameBase(stk) && isTryFrameTop(fp))
    fp = (framePo)topTryFrame(fp);
  if (fp > stackFrameBase(stk))
    fp = topCallFrame(fp);
  while (fp > stackFrameBase(stk) && isTryFrameTop(fp))
    fp = (framePo)topTryFrame(fp);
  return fp;
}

framePo dropFrame(stackPo stk) {
  framePo fp = stk->fp;
  assert(validFP(stk, fp) && fp > stackFrameBase(stk));

  while (fp > stackFrameBase(stk) && isTryFrameTop(fp)) {
    tryPo tf = topTryFrame(fp);
    stk->tryFp = tf->prevTry;
    fp = (framePo)tf;
  }
  assert(fp > stackFrameBase(stk));
  framePo cf = topCallFrame(fp);

  stk->sp = stk->args + mtdArity(locateMethod((uinteger)stk->pc));

  stk->pc = cf->link;
  stk->prog = cf->prog;
  stk->args = cf->args;
  stk->fp = cf;
  return stk->fp;
}

integer stackHwm(stackPo tsk) { return tsk->hwm; }

void propagateHwm(stackPo tsk) {
  integer hwm = tsk->hwm;

  while (tsk->attachment != Null) {
    tsk = tsk->attachment;
    if (tsk->hwm < hwm)
      tsk->hwm = hwm;
  }
}

framePo pushFrame(stackPo stk, logical execJit, methodPo mtd) {
  assert(stackHasSpace(stk, FrameCellCount));
  framePo f = stk->fp;

  f->prog = stk->prog;
  f->args = stk->args;
  f->link = stk->pc;
#ifndef NOJIT
  if (execJit) {
    stk->pc = (ssaInsPo)jitCode(mtd);
    if (stk->pc == Null)
      star_exit(undefinedCode);
  }
  else
#endif
    stk->pc = entryPoint(mtd);
  stk->prog = mtd;
  stk->args = stk->sp;
  stk->fp = (framePo)((char*)f + sizeof(StackFrame));

  return stk->fp;
}

long stkSize(builtinClassPo cl, termPo o) { return StackCellCount; }

void stackSanityCheck(stackPo stk) {
  switch (stk->state) {
  case active:
    assert(stk->bottom == Null);
    break;
  case suspended:
    assert(
      stk->bottom != Null &&
      (stk->attachment == Null ? isAttachedStack(stk->bottom, stk) : True));
    break;
  case moribund:
    assert(stk->stkMem == Null);
    return;
  }
  assert(stk->fp >= stackFrameBase(stk) && (ptrPo)stk->fp <= stk->sp);
  assert(stk->tryFp == Null ||
         ((framePo)stk->tryFp >= stackFrameBase(stk) &&
          (char*)stk->tryFp + sizeof(TryFrame) <= (char*)stk->fp));
  assert(!inFreeBlock(stackRegion, stk->stkMem));
}

void verifyStack(stackPo stk) {
  while (stk != Null) {
    assert(hasIndex((termPo)stk, stackIndex));
    assert(stk->fp >= stackFrameBase(stk) && (ptrPo)stk->fp <= (ptrPo)stk->sp);

    if (stk->stkMem != Null) {
      stackSanityCheck(stk);
      ptrPo spLimit = stackLimit(stk);
      framePo fp = stk->fp;
      framePo fpLimit = stackFrameBase(stk);
      ptrPo args = stk->args;
      tryPo expectTry = stk->tryFp;

      while (fp > fpLimit) {
        if (isTryFrameTop(fp)) {
          tryPo tf = topTryFrame(fp);
          check(tf == expectTry, "tryFp chain out of step");
          expectTry = tf->prevTry;
          fp = (framePo)tf;
        }
        else {
          framePo cf = topCallFrame(fp);
          check(args <= cf->args, "frame args out of step");
          args = cf->args;
          fp = cf;
        }
      }
      check(expectTry == Null, "dangling tryFp");

      // Walk the value stack...
      for (ptrPo p = stk->sp; p < spLimit; p++)
        validPtr(*p);
    }
    stk = stk->attachment;
  }
}

termPo stkCopy(builtinClassPo cl, termPo dst, termPo src) {
  stackPo ss = C_STACK(src);
  stackPo ds = (stackPo)dst; // Dest not yet a valid stack structure
  *ds = *ss;                 // Copy the structural part

  return ((termPo)ds) + StackCellCount;
}

logical stkCmp(builtinClassPo cl, termPo o1, termPo o2) { return o1 == o2; }

integer stkHash(builtinClassPo cl, termPo o) {
  return hash61(C_STACK(o)->hash);
}

integer stackNo(stackPo tsk) { return tsk->hash; }

void pushStack(stackPo stk, termPo ptr) {
  *--stk->sp = ptr;
  assert(validStkPtr(stk, stk->sp));
}

termPo stackVariable(stackPo stk, integer lclNo) {
  assert(validStkPtr(stk, stk->args+lclNo));
  return stk->args[lclNo];
}

retCode stkScan(termHelper helper, void* c, termPo o) {
  stackPo stk = C_STACK(o);
  assert(stk != Null);
  retCode ret = Ok;

  if (stk->stkMem != Null) {
    // Walk the value stack...
    ptrPo spLimit = stackLimit(stk);
    for (ptrPo sp = stk->sp; ret == Ok && sp < spLimit; sp++)
      ret = helper(sp, c);

    if (ret == Ok && stk->attachment != Null)
      ret = helper((ptrPo)&stk->attachment, c);
    if (ret == Ok && stk->bottom != Null)
      ret = helper((ptrPo)&stk->bottom, c);

#ifdef TRACESTACK
    if (traceStack > noTracing)
      stackSanityCheck(stk);
#endif
  }
  return ret;
}

retCode scanStack(stackPo stk, termHelper helper, void* cl) {
  retCode ret = Ok;
  if (stk->stkMem != Null && stk->state != moribund) {
    // Walk the value stack...
    ptrPo spLimit = stackLimit(stk);
    for (ptrPo sp = stk->sp; ret == Ok && sp < spLimit; sp++)
      ret = helper(sp, cl);

    if (ret == Ok && stk->attachment != Null)
      ret = helper((ptrPo)&stk->attachment, cl);
    if (ret == Ok && stk->bottom != Null)
      ret = helper((ptrPo)&stk->bottom, cl);
  }
  return ret;
}

termPo stkFinalizer(builtinClassPo class, termPo o) {
  stackPo tsk = C_STACK(o);
  if (tsk->stkMem != Null) {
    tsk->state = moribund;
    tsk->tryFp = Null;
    releaseBlock(stackRegion, (voidPtr)tsk->stkMem);
    tsk->stkMem = Null;
  }
  return o + StackCellCount;
}

char* stackStateName(StackState ste) {
  switch (ste) {
  case active:
    return "active";
  case suspended:
    return "suspended";
  case moribund:
    return "moribund";
  default:
    return "unknown state";
  }
}

retCode stkDisp(ioPo out, termPo t, integer precision, integer depth,
                logical alt) {
  stackPo stk = C_STACK(t);

  return outMsg(out, "(.stack %d:[%s] %T -> %T .)", stk->hash,
                stackStateName(stk->state),
                stackState(stk) == moribund ? voidEnum : (termPo)locateMethod((uinteger)stk->pc),
                stk->attachment);
}

void showStackCall(ioPo out, integer depth, ptrPo args, integer frameNo,
                   StackTraceLevel level, ssaInsPo pc) {
  methodPo callProg = locateMethod((uinteger)pc);

  if (callProg != Null) {
    outMsg(out, "[%d]: %T[%d]", frameNo, callProg, codeOffset(callProg, pc));

    int32 count = mtdArity(callProg);

    switch (level) {
    default:
    case showPrognames: {
      outMsg(out, "\n");
      break;
    }
    case showArguments: {
      if (depth > 0) {
        outMsg(out, "(");
        char* sep = "";
        for (integer ix = 0; ix < count; ix++) {
          outMsg(out, "%s%,*T", sep, depth - 1, *stackVarble(args, ix));
          sep = ", ";
        }
        outMsg(out, ")\n");
      }
      else
        outMsg(out, "\n");
      break;
    }
    case showLocalVars: {
      outMsg(out, "(");
      char* sep = "";
      for (int32 ix = 0; ix < count; ix++) {
        outMsg(out, "%s%,*T", sep, depth - 1, *stackVarble(args, ix));
        sep = ", ";
      }
      outMsg(out, ")\n");
      count = lclCount(callProg);

      for (int32 vx = 1; vx <= count; vx++) {
        ptrPo var = stackVarble(args, -vx);
        if (*var != Null && *var != voidEnum)
          outMsg(out, "  L[%d] = %,*T\n", vx, depth - 1, *var);
      }
    }
    }
  }
  else {
    outMsg(out, "[%d] 0x%x in \?\?()\n", frameNo, pc);
  }
}

void stackTrace(enginePo p, ioPo out, stackPo stk, integer depth,
                StackTraceLevel level, integer maxDepth) {
  outMsg(out, "Stack trace for process %d\n", p->processNo);

  integer frameNo = 0;
  framePo fp = stk->fp;
  ptrPo args = stk->args;
  ssaInsPo pc = stk->pc;

  do {
    while (fp > stackFrameBase(stk) && maxDepth > 0) {
      if (isTryFrameTop(fp)) {
        fp = (framePo)topTryFrame(fp);
      }
      else {
        framePo cf = topCallFrame(fp);
        showStackCall(out, depth, args, frameNo++, level, pc);
        maxDepth--;
        args = cf->args;
        pc = cf->link;
        fp = cf;
      }
    }

    if (maxDepth <= 0)
      break;

    stk = stk->attachment;
    if (stk != Null) {
      fp = stk->fp;
      args = stk->args;
      pc = stk->pc;
    }
  }
  while (stk != Null);

  if (maxDepth <= 0 && stk != Null) {
    integer hidden = 0;
    do {
      while (fp > stackFrameBase(stk)) {
        if (isTryFrameTop(fp)) {
          fp = (framePo)topTryFrame(fp);
        }
        else {
          hidden++;
          fp = topCallFrame(fp);
        }
      }

      stk = stk->attachment;
      if (stk != Null)
        fp = stk->fp;
    }
    while (stk != Null);

    if (hidden > 0) {
      outMsg(out, "...\n");
      outMsg(out, "%ld frames\n", frameNo + hidden);
    }
  }
}

stackPo glueOnStack(enginePo P, logical execJit, integer size, integer arity) {
  stackPo stk = P->stk;
#ifdef TRACESTACK
  if (traceStack > noTracing) {
    outMsg(logFile, "glue on extension to %T\n", stk);
    verifyStack(stk);
  }
#endif
  int root = gcAddRoot((ptrPo)&stk);

  assert(size >= minStackSize && stackState(stk) != moribund);
  assert(validStkPtr(stk, stk->sp + arity));
  assert(stk->sp == stk->args);

  stackPo child =
    allocateStack(P, size, underflowProg, execJit, stackState(stk), stk);

  pushFrame(child, execJit, locateMethod((uinteger)stk->pc));
  child->pc = stk->pc;
  ptrPo src = stk->sp + arity;
  ptrPo dst = child->sp;
  for (integer ix = arity; ix > 0; ix--) {
    *--dst = *--src;
  }
  child->sp = child->args = dst;
  stk->sp += arity;
  dropFrame(stk);
  propagateHwm(child);
  gcReleaseRoot(root);
  return P->stk = child;
}

void handleStackOverflow(enginePo P, integer delta, int32 saveCnt) {
  glueOnStack(P, True, (P->stk->sze * 3) / 2 + CellCount(delta), saveCnt);
}

stackPo spinupStack(enginePo P, logical execJit, integer size) {
  assert(size >= minStackSize);

  return allocateStack(P, size, underflowProg, execJit, suspended, Null);
}

stackPo newStack(enginePo P, logical execJit, termPo lam) {
  int root = gcAddRoot((ptrPo)&lam);
  integer size = minStackSize;
  stackPo child = allocateStack(P, size, underflowProg, execJit, suspended, Null);
  gcReleaseRoot(root);

  pushStack(child, lam);
  pushStack(child, (termPo)child);
  child->fp = pushFrame(child, execJit, labelMtd(taskProg));

  return child;
}

// Checked, not asserted. The interpreter tests this itself before Resume,
// but the JIT calls attachStack straight from lowered code with no test of its
// own, so with asserts compiled out a fiber that is already running or moribund
// would walk an attachment chain that is not there.
static void checkAttachable(stackPo stk, stackPo top, stackPo bottom) {
  if (bottom == Null) {
    logMsg(logFile, "cannot resume %s fiber %ld: no bottom segment",
           stackStateName(stackState(top)), stackNo(top));
    syserr("fiber not suspended");
  }
  if (stackState(stk) != active || stackState(top) != suspended ||
      stackState(bottom) != suspended) {
    logMsg(logFile, "cannot resume %s fiber %ld (bottom %s) into %s stack %ld",
           stackStateName(stackState(top)), stackNo(top),
           stackStateName(stackState(bottom)),
           stackStateName(stackState(stk)), stackNo(stk));
    syserr("fiber not suspended");
  }
}

void attachStack(enginePo P, stackPo top) {
  stackPo stk = P->stk;
  stackPo bottom = top->bottom;

#ifdef TRACESTACK
  if (traceStack > noTracing)
    outMsg(logFile, "attach stack %T to %T\n%_", top, stk);
#endif

  checkAttachable(stk, top, bottom);
  assert(isAttachedStack(bottom, top));

  stackPo f = bottom;

  while (f != top) {
    markActive(f);
    f->bottom = Null;
    f = f->attachment;
  }
  markActive(f);

  assert(f == top && top->attachment == Null);
  top->attachment = stk;
  top->bottom = Null;
  P->stk = bottom;
  recordTermUpdate((termPo)bottom); // We must mark resumed stacks
}

// Get the stack immediately below the identified parent
void detachStack(enginePo P, stackPo top) {
  stackPo base = P->stk;
#ifdef TRACESTACK
  if (traceStack > noTracing) {
    outMsg(logFile, "detach %T\n", base);
    verifyStack(base);
  }
#endif
  assert(stackState(top) == active && top->bottom == Null);
  assert(isAttachedStack(base, top));

  stackPo s = base;
  stackPo parent = top->attachment;

  do {
    assert(s->state == active);
    s->state = suspended;
    s->bottom = base;
    s = s->attachment;
  }
  while (s != parent);

#ifdef TRACESTACK
  if (traceStack > noTracing) {
    outMsg(logFile, "now at %T\n", parent);
    assert(hasIndex((termPo) parent, stackIndex));
  }
#endif
  top->attachment = Null;
  P->stk = parent;
  recordTermUpdate((termPo)parent); // We must mark resumed stacks
}

stackPo dropStack(stackPo tsk) {
#ifdef TRACESTACK
  if (traceStack > noTracing)
    outMsg(logFile, "%ld drop stack\n%_", pcCount);
  stackReleases++;
#endif
  stackPo previous = tsk->attachment;
  tsk->attachment = Null;
  tsk->bottom = Null;
  tsk->tryFp = Null;
  tsk->state = moribund;
  releaseBlock(stackRegion, (voidPtr)tsk->stkMem);
  tsk->stkMem = Null;
  tsk->sze = -1;
  recordTermUpdate((termPo)previous);
  return previous;
}

void detachDropStack(enginePo P, stackPo top) {
  detachStack(P, top);
  dropStack(top);
}

logical isAttachedStack(stackPo base, stackPo tgt) {
  while (base != Null && base != tgt)
    base = base->attachment;
  return base == tgt;
}

integer pushTryFrame(enginePo P, ssaInsPo catchPc) {
  stackPo stk = P->stk;
  assert(stackHasSpace(stk, TryFrameCellCount));

  integer token = P->tryCount++;
  assert(isSmallInt(token));
  tryPo tf = (tryPo)stk->fp;
  tf->catchPc = catchPc;
  tf->prevTry = stk->tryFp;
  tf->token = makeInteger(token);
  stk->tryFp = tf;
  stk->fp = (framePo)((char*)tf + sizeof(TryFrame));
  return token;
}

static tryPo findTryFrame(stackPo stk, termPo tokTerm) {
  for (tryPo tf = stk->tryFp; tf != Null; tf = tf->prevTry) {
    if (tf->token == tokTerm)
      return tf;
  }
  return Null;
}

void popTryFrame(enginePo P, termPo tokTerm) {
  stackPo stk = P->stk;
  tryPo tf = findTryFrame(stk, tokTerm);

  if (tf == Null) {
    logMsg(logFile, "popTry %ld: not among live frames of stack %ld",
           (long)integerVal(tokTerm), (long)stk->hash);
    for (tryPo f = stk->tryFp; f != Null; f = f->prevTry)
      logMsg(logFile, "  token %ld", (long)integerVal(f->token));
    syserr("no live try frame for token");
  }

  stk->fp = (framePo)tf;
  stk->tryFp = tf->prevTry;
}

static tryPo findTryAcrossSegments(enginePo P, termPo tokTerm, ptrPo* outArgs, methodPo* outProg) {
  stackPo stk = P->stk;
  tryPo tf = findTryFrame(stk, tokTerm);

  while (tf == Null) {
    if (stk->attachment == Null) {
      logMsg(logFile, "uncaught exception: no live try token %ld", (long)integerVal(tokTerm));
      syserr("uncaught exception");
    }
    stk = dropStack(stk);
    P->stk = stk;
    tf = findTryFrame(stk, tokTerm);
  }

  ptrPo savedArgs = stk->args;
  methodPo savedProg = stk->prog;
  framePo scan = stk->fp;
  while (scan > (framePo)tf) {
    if (isTryFrameTop(scan)) {
      scan = (framePo)topTryFrame(scan);
    }
    else {
      framePo cf = topCallFrame(scan);
      savedArgs = cf->args;
      if (outProg != Null)
        savedProg = cf->prog;
      scan = cf;
    }
  }
  assert(scan == (framePo)tf);

  *outArgs = savedArgs;
  if (outProg != Null)
    *outProg = savedProg;
  return tf;
}

termPo findAndUnwindTry(enginePo P, termPo tokTerm, termPo value) {
  ptrPo savedArgs;
  methodPo prog;
  tryPo tf = findTryAcrossSegments(P, tokTerm, &savedArgs, &prog);
  assert(prog != Null);

  stackPo stk = P->stk;
  stk->fp = (framePo)tf;
  stk->tryFp = tf->prevTry;
  stk->args = savedArgs;
  stk->prog = prog;
  stk->sp = savedArgs - lclCount(prog);
  stk->pc = tf->catchPc;
  return value;
}

termPo jitUnwindTry(enginePo P, termPo tokTerm, termPo value) {
  ptrPo savedArgs;
  tryPo tf = findTryAcrossSegments(P, tokTerm, &savedArgs, Null);

  stackPo stk = P->stk;
  stk->fp = (framePo)tf;
  stk->tryFp = tf->prevTry;
  stk->args = savedArgs;
  stk->sp = savedArgs;
  stk->pc = tf->catchPc;
  return value;
}

void dumpStackStats(ioPo out) {
#ifdef TRACESTACK
  outMsg(out, "%d stacks allocated\n", stackCount);
  outMsg(out, "%d stacks dropped\n", stackReleases);
#endif
}
