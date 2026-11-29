//
// Created by Francis McCabe on 2/19/21.
//

#ifndef STAR_STACKP_H
#define STAR_STACKP_H

#include <assert.h>
#include "stack.h"
#include "engine.h"
#include "heap.h"
#include "labelsP.h"

/* A Stack memory has a value stack growing down from the top, and
 * activation frames growing from the base.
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
 * |-----------|
 * |  ARGS     |
 * |  PROG     |
 * |  PC       |  <- FP
 * |===========|
 *
 */
typedef struct stack_frame_ *framePo;
typedef struct stack_frame_ {
  ssaInsPo link;                // The return program counter
  methodPo prog;                // The return program
  ptrPo args;                   // The arg/local split point
} StackFrame;

#define FrameCellCount (CellCount(sizeof(StackFrame)))

// Records enough to dynamically unwind to a live `try` block's handler, by
// token, from anywhere in its dynamic extent.
typedef struct try_frame_ {
  // Untagged, and the kind depends on how the activation that pushed the frame
  // is running: an ssaInsPo for interpreted code, a native code address for
  // JIT'd code (StackRecord.pc is overloaded the same way). The thrower reads
  // it and either sets PC or `br`s to it, so both must agree. They do today
  // because JIT'ing is all-or-nothing per method and the opcodes that push and
  // read a try frame are lowered together on ARM64 and not at all on x86_64 -
  // but a method that fails to lower for any other reason while its
  // throwing/catching partner lowers would jump to the wrong kind of address.
  // Tagging it, or keying off the catching method's hasJit, is the real fix.
  ssaInsPo catchPc;             // address right after the Try block
  framePo  savedFp;             // FP as it was when Try executed
  ptrPo    savedArgs;           // ARGS as it was when Try executed
  methodPo savedProg;           // PROG as it was when Try executed (interpreter only)
  ptrPo    savedSp;             // SP as it was when Try executed
  integer  index;               // the token: an engine-global counter value
} TryFrame;
typedef struct try_frame_ *tryPo;

#define MaxTryDepth 64  // v1: a simple fixed-size array, no growth path

typedef struct StackStructure {
  TermHead clss;                // == stackClass
  integer hash;                 // Hash code of stack (== count of created stacks)
  integer sze;                  // Size of stack
  integer hwm;                  // High watermark of stack sizes rooted off this stack
  ssaInsPo pc;                  // Current program counter
  ptrPo args;                   // Current argument pointer
  methodPo prog;                // Currently running function
  ptrPo sp;                     // Current stack pointer
  framePo fp;                   // Current frame pointer
  stackPo attachment;           // Where is the stack attached
  stackPo bottom;               // What is the actual innermost stack
  StackState state;             // is the stack attached, root, detached or moribund
  ptrPo stkMem;                 // Memory block used for stack
  integer tp;                   // Index of the next free tryMem slot (0 == empty)
  TryFrame tryMem[MaxTryDepth]; // Fixed-size try-frame stack, for dynamic throw/catch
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
  return ((framePo) (stk->stkMem)) - 1;
}

static inline logical validFP(stackPo stk, framePo fp) {
  return fp <= stk->fp && fp >= stackFrameBase(stk) && ((ptrPo) (fp + 1)) <= stk->sp;
}

static inline logical validStkPtr(stackPo stk, ptrPo p) {
  return p >= stk->stkMem && p >= stk->sp && p <= stackLimit(stk);
}

static inline logical stackHasSpace(stackPo stk, integer amount) {
  assert(amount >= 0);
  return stk->sp - amount > ((ptrPo)(stk->fp+1));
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
