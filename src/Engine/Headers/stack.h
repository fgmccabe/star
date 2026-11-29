//
// Created by Francis McCabe on 2/19/21.
//

#ifndef STAR_STACK_H
#define STAR_STACK_H

#include "heap.h"
#include "term.h"
#include "code.h"
#include "closure.h"
#include "engine.h"

typedef struct StackStructure *stackPo;

extern int32 stackIndex;

static inline logical isStack(termPo p) {
  return hasIndex(p, stackIndex);
}

typedef enum {
  suspended,
  active,
  moribund
} StackState;

typedef struct stack_frame_ *framePo;

stackPo allocateStack(enginePo P, integer sze, labelPo underFlow, logical execJit, StackState state, stackPo attachment);

StackState stackState(stackPo tsk);

stackPo newStack(enginePo P, logical execJit, termPo lam);
void attachStack(enginePo P, stackPo top);
void detachStack(enginePo P, stackPo top);
stackPo dropStack(stackPo tsk);
void detachDropStack(enginePo P, stackPo top);

framePo currFrame(stackPo stk);
framePo previousFrame(stackPo stk, framePo fp);
framePo pushFrame(stackPo stk, logical execJit, methodPo mtd);

termPo stackVariable(stackPo stk, integer lclNo);

void handleStackOverflow(enginePo P, integer delta, int32 saveCnt);

void pushStack(stackPo stk, termPo ptr);

stackPo glueOnStack(enginePo P, logical execJit, integer size, integer arity);
stackPo spinupStack(enginePo P, logical execJit, integer size);

// Push/unwind a token-identified try-frame on P->stk, hopping stack-growth
// and fiber boundaries as needed. findAndUnwindTry returns the caught value
// rather than writing it into the handler's local directly - the caller
// delivers it via RSLT/RTV like any call result, and the compiler emits an
// ordinary RSP right after the Try block to land it in the handler's local.
integer pushTryFrame(enginePo P, ssaInsPo catchPc);
termPo findAndUnwindTry(enginePo P, integer token, termPo value);

// Pop every try-frame down to and including the one carrying this token - the
// static mirror of findAndUnwindTry, so a jump that leaves several try scopes at
// once needs one PopTry rather than one per frame. The current stack only: one
// activation lives entirely in one segment (glueOnStack splits at a call, leaving
// the caller's frame behind), so a frame's own PopTry always runs where it was
// pushed. Not finding the token is a code generation bug, not a runtime case.
void popTryFrame(enginePo P, integer token);

// Report the live frames and abort. Not a runtime condition a program can
// handle: either the trys are genuinely nested past MaxTryDepth, or a PopTry
// was lost.
void tryDepthExceeded(enginePo P);

// Resume a suspended fiber and immediately throw into it: the unwind search
// starts inside the fiber, so its own handlers get first refusal, and hops
// outward from there as usual. One call so that token and value do not have
// to survive the stack switch in JIT'd code.
termPo resumeThrow(enginePo P, stackPo fiber, integer token, termPo value);

integer stackHwm(stackPo stk);
integer stackNo(stackPo stk);

extern stackPo C_STACK(termPo t);

#endif //STAR_STACK_H
