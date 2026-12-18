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
    check(reserveSpace(Count)==Ok,"could not reserve space");\
  }                                    \
})
#endif

#define varble(aix) (ARGS[aix])
#define stackRoom(amnt) ((SP >= (ptrPo)(FP)) && (SP - (ptrPo)(FP) >= (amnt)))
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

// Store canonical integer into dst, reserving GC space only when boxing is needed.
#define evalMakeInteger(dst, val) STMT_WRAP({                \
  integer _iv = (val);                                       \
  if (isSmallInt(_iv))                                       \
    (dst) = ((termPo)(((uinteger)_iv << 2ul) | intTg));      \
  else {                                                     \
    checkAlloc(IntegerCellCount);                            \
    (dst) = makeBoxedInteger(_iv);                           \
  }                                                          \
})

// Store canonical float into dst, reserving GC space only when boxing is needed.
#define evalMakeFloat(dst, val) STMT_WRAP({                  \
  uinteger _fu = float_bits(val);                            \
  if (isSmallFloatBits(_fu))                                 \
    (dst) = tagSmallFloatBits(_fu);                          \
  else {                                                     \
    checkAlloc(FloatCellCount);                              \
    (dst) = makeBoxedFloatBits(_fu);                         \
  }                                                          \
})

// Dynamic token-identified exception handling via pushTryFrame/findAndUnwindTry (stack.c).

#endif //EVALP_H
