//
// Created by Francis McCabe on 5/22/25.
//

#ifndef EVALP_H
#define EVALP_H

#include <arithP.h>
#include "engineP.h"
#include "debugP.h"
#include "cellP.h"
#include "closureP.h"
#include "singleP.h"

#ifdef TRACESTACK
#define checkAlloc(Count) STMT_WRAP({  \
  if (reserveSpace(Count) != Ok) {     \
    saveRegisters();                   \
    retCode ret = gcCollect(Count);    \
    if (ret != Ok)                     \
      return ((ValueReturn){.value=voidEnum,.status=Abnormal});                 \
    if (traceStack > noTracing){       \
      verifyStack(P->stk);             \
      verifyHeap();                    \
    }                                  \
    restoreRegisters();                \
    check(reserveSpace(Count)==Ok,"could not reserve space");\
  }                                    \
})
#else
#define checkAlloc(Count) STMT_WRAP({  \
  if (reserveSpace(Count) != Ok) {     \
    saveRegisters();                   \
    retCode ret = gcCollect(Count); \
    if (ret != Ok)                     \
      return ((ValueReturn){.value=voidEnum,.status=Abnormal});                 \
    restoreRegisters();                \
    check(reserveSpace(H,Count)==Ok,"could not reserve space");\
  }                                    \
})
#endif

#define varble(aix) (ARGS[aix])
#define stackRoom(amnt) (SP - (amnt) > ((ptrPo)(FP+1)))
#define saveRegisters() STMT_WRAP({ \
  STK->prog = PROG;                 \
  STK->pc = PC;                     \
  STK->sp = SP;                     \
  STK->args = ARGS;                 \
  STK->fp = FP;                     \
  })
#define restoreRegisters() STMT_WRAP({ \
  STK = P->stk;                        \
  FP = STK->fp;                        \
  PROG = STK->prog;                    \
  ARGS = STK->args;                    \
  PC = STK->pc;                        \
  SP = STK->sp;                        \
  })

#define bail() STMT_WRAP({\
  saveRegisters();\
  stackTrace(P, logFile, STK,displayDepth,showLocalVars,100);\
  return ((ValueReturn){.value=eFAIL,.status=Abnormal});\
  })

#define stackGrow(Amnt, SaveArity) STMT_WRAP({\
  saveRegisters();\
  P->stk = glueOnStack(H, False, STK, maximum(stackHwm(STK),(STK->sze * 3) / 2 + (Amnt)),SaveArity); \
  restoreRegisters();\
  if (!stackRoom(Amnt)) {\
    logMsg(logFile, "cannot extend stack sufficiently");\
    bail();\
  }\
  })

#define breakBlock(o) STMT_WRAP({                   \
  PC += operand(o);                                 \
  assert(PC->op.op==sBlock);                        \
  PC += operand(2);                                 \
})

#define returnBlock(o,vl) STMT_WRAP({               \
PC += operand(o);                                   \
assert(PC->op.op==sBlock);                          \
assert(operand(1)==1);                              \
varble(operand(2)) = vl;                            \
PC += operand(3);                                   \
})

#define operand(i) ((PC+(i))->op.ltrl)
#define tgtOp(PC,i) ((PC+(i))->op.ltrl)

// Exception handling: `pushTryFrame`/`findAndUnwindTry` (declared in
// stack.h, defined in stack.c, operating on P->stk directly so they're
// callable from JIT-generated code too - same pattern as
// attachStack/detachStack) implement a dynamic token-identified throw/catch:
// a `Try` pushes a token-identified try-frame; `Throw`/an abnormal `RSX`/a
// throwing arithmetic op dynamically unwind to the matching one from
// anywhere in its dynamic extent - including from a deeper call that never
// itself declares "I throw" - rather than the old per-frame,
// lexically-resolved `RSX`/`XRet` status-check chain. From the interpreter,
// wrap each call in saveRegisters()/restoreRegisters(), exactly like
// sSuspend/sResume already do around detachStack/attachStack.

#endif //EVALP_H
