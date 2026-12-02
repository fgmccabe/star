//
// Created by Francis McCabe on 2/19/21.
//

#ifndef STAR_STACKP_H
#define STAR_STACKP_H

#include <assert.h>
#include <stddef.h>
#include "stack.h"
#include "engine.h"
#include "heap.h"
#include "labelsP.h"

/* A Stack memory has a value stack growing down from the top, and
 * interleaved CallFrames (StackFrame) and TryFrames growing up from the base.
 * FP points to the next free frame slot above the top frame.
 *
 * |-----------|
 * |           |
 * | Arg n     |
 * | Arg n-1   |
 * |  ...      |
 * | Arg 0     |   <- ARGS
 * | Local 1   |
 * | ...       |
 * | ......... |
 * | Stack 0   |
 * |  ..       |
 * |-----------|   <- SP
 *      ..
 *      ,,
 * |-----------|   <- FP (next free frame slot)
 * |  ARGS/TOK |   (low bit 0: CallFrame.args; low bit 1: TryFrame.token)
 * |  PROG/PRV |
 * |  PC/CATCH |
 * |===========|   <- stkMem
 *
 * Note: TryFrame.catchPc stores a bytecode PC in interpreter mode or a native
 * code address in JIT mode. Interpreter and JIT frames must not mix on the
 * same unwind path.
 */
typedef struct stack_frame_ *framePo;
typedef struct stack_frame_ {
  ssaInsPo link;                // The return program counter
  methodPo prog;                // The return program
  ptrPo args;                   // Arg/local split (8-byte aligned; low bit 0 marks CallFrame)
} StackFrame;

#define FrameCellCount (CellCount(sizeof(StackFrame)))

// Interleaved with StackFrame on stkMem; FP points past the top frame.
typedef struct try_frame_ *tryPo;
typedef struct try_frame_ {
  ssaInsPo catchPc;             // Address right after the Try block (bytecode or native)
  tryPo    prevTry;             // Enclosing live TryFrame on this stack segment, or Null
  termPo   token;               // Tagged integer token (low bit 1 marks TryFrame)
} TryFrame;

_Static_assert(sizeof(TryFrame) == sizeof(StackFrame), "TryFrame and StackFrame sizes match");
_Static_assert(offsetof(StackFrame, args) == sizeof(StackFrame) - sizeof(uinteger),
               "StackFrame.args must occupy the final word for frame-tag discrimination");
_Static_assert(offsetof(TryFrame, token) == sizeof(TryFrame) - sizeof(uinteger),
               "TryFrame.token must occupy the final word for frame-tag discrimination");
_Static_assert((intTg & 1u) != 0, "intTg must set bit 0 to distinguish TryFrame from CallFrame");

#define TryFrameCellCount (CellCount(sizeof(TryFrame)))

typedef struct StackStructure {
  TermHead clss;                // == stackClass
  integer hash;                 // Hash code of stack (== count of created stacks)
  integer sze;                  // Size of stack
  integer hwm;                  // High watermark of stack sizes rooted off this stack
  ssaInsPo pc;                  // Current program counter
  ptrPo args;                   // Current argument pointer
  methodPo prog;                // Currently running function
  ptrPo sp;                     // Current stack pointer
  framePo fp;                   // Next free frame slot (grows up from stkMem)
  stackPo attachment;           // Where is the stack attached
  stackPo bottom;               // What is the actual innermost stack
  StackState state;             // is the stack attached, root, detached or moribund
  ptrPo stkMem;                 // Memory block used for stack
  tryPo tryFp;                  // Innermost live TryFrame on this stack, or Null
} StackRecord;

#define StackCellCount CellCount(sizeof(StackRecord))

extern void initStacks();
extern tracingLevel traceStack;    // stack operation tracing

#define MINMINSTACKSIZE (64)

extern integer minStackSize;       /* How big is a stack */
extern integer defaultStackSize;
extern integer stackRegionSize;    // How much space for stacks

void dumpStackStats(ioPo out);

static inline ptrPo stackLimit(stackPo stk) {
  return stk->stkMem + stk->sze;
}

static inline framePo stackFrameBase(stackPo stk) {
  return (framePo)(stk->stkMem);
}

// Relies on try token being a tagged integer ...
static inline logical isTryFrameTop(framePo fp) {
  return ((((uinteger*)fp)[-1]) & 1u) != 0;
}

static inline framePo topCallFrame(framePo fp) {
  assert(!isTryFrameTop(fp));
  return (framePo)((char*)fp - sizeof(StackFrame));
}

static inline tryPo topTryFrame(framePo fp) {
  assert(isTryFrameTop(fp));
  return (tryPo)((char*)fp - sizeof(TryFrame));
}

// Return FP normalized past any enclosing TryFrames on top of the current CallFrame.
static inline framePo currCallFrame(stackPo stk) {
  framePo fp = stk->fp;
  while (fp > stackFrameBase(stk) && isTryFrameTop(fp))
    fp = (framePo)topTryFrame(fp);
  return fp;
}

static inline logical validFP(stackPo stk, framePo fp) {
  return fp <= stk->fp && fp >= stackFrameBase(stk) && (ptrPo)fp <= stk->sp;
}

static inline logical validStkPtr(stackPo stk, ptrPo p) {
  return p >= stk->stkMem && p >= stk->sp && p <= stackLimit(stk);
}

static inline logical stackHasSpace(stackPo stk, integer amount) {
  assert(amount >= 0);
  return stk->sp >= (ptrPo)(stk->fp) && (stk->sp - (ptrPo)(stk->fp)) >= amount;
}

framePo dropFrame(stackPo stk);

void stackSanityCheck(stackPo stk);
void verifyStack(stackPo stk);
logical isAttachedStack(stackPo base, stackPo tgt);

static inline ptrPo stackVarble(ptrPo args, integer arg) {
  return &args[arg];
}

char *stackStateName(StackState ste);

void propagateHwm(stackPo stk);

typedef enum {
  showPrognames,
  showArguments,
  showLocalVars
} StackTraceLevel;

void
showStackCall(ioPo out, integer depth, ptrPo args, integer frameNo, StackTraceLevel tracing, ssaInsPo pc);
void stackTrace(enginePo p, ioPo out, stackPo stk, integer depth, StackTraceLevel tracing, integer maxDepth);

retCode scanStack(stackPo stk, termHelper helper, void *cl);

#endif //STAR_STACKP_H
