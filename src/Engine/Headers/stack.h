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

// Push/unwind a token-identified try-frame interleaved on P->stk.
integer pushTryFrame(enginePo P, ssaInsPo catchPc);
termPo findAndUnwindTry(enginePo P, integer token, termPo value);

// Pop every try-frame down to and including the one carrying this tagged token.
void popTryFrame(enginePo P, termPo tokTerm);

// Resume a suspended fiber and immediately unwind into it.
termPo resumeThrow(enginePo P, stackPo fiber, integer token, termPo value);

integer stackHwm(stackPo stk);
integer stackNo(stackPo stk);

extern stackPo C_STACK(termPo t);

#endif //STAR_STACK_H
