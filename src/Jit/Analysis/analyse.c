//
// Created by Francis McCabe on 11/4/25.
//

#include "code.h"
#include "analyse.h"
#include "analyseP.h"
#include "debugP.h"
#include "ssaOps.h"
#include "codeP.h"
#include "array.h"
#include "hash.h"
#include "constants.h"
#include "intervalSet.h"

#ifdef TRACEJIT
tracingLevel traceSSA = noTracing;
#endif

static scopePo checkScope(scopePo scope, int32 tgt);

#define operand(x) (code[pc+(x)].op.ltrl)

static retCode analyseBlock(analysisPo analysis, scopePo scope, ssaInsPo code, int32 pc, int32 limit) {
  retCode ret = Ok;

  while (ret == Ok && pc < limit) {
    switch (code[pc].op.op) {
    case sHalt: {
      int32 nextPc = pc + 2;
      ret = recordVariableUse(analysis, scope, operand(1), nextPc);
      pc = nextPc;
      continue;
    }
    case sAbort: {
      int32 nextPc = pc + 3;
      ret = recordVariableUse(analysis, scope, operand(2), nextPc);
      pc = nextPc;
      continue;
    }
    case sCall: {
      int32 arity = operand(2);
      int32 nextPc = pc + arity + 3;

      for (int32 ax = 0; ret == Ok && ax < arity; ax++)
        ret = recordVariableUse(analysis, scope, operand(3+ax), nextPc);

      setSafePoint(analysis, nextPc);
      pc = nextPc;
      continue;
    }
    case sEscape: {
      int32 arity = operand(3);
      int32 nextPc = pc + arity + 4;

      for (int32 ax = 0; ret == Ok && ax < arity; ax++)
        ret = recordVariableUse(analysis, scope, operand(4 + ax), nextPc);

      recordVariableStart(analysis, scope, operand(2), local, nextPc, nextPc);
      setSafePoint(analysis, nextPc);
      pc = nextPc;
      continue;
    }
    case sEscapeX: {
      int32 arity = operand(4);
      int32 nextPc = pc + arity + 5;

      ret = recordVariableUse(analysis, scope, operand(2), nextPc);
      for (int32 ax = 0; ret == Ok && ax < arity; ax++)
        ret = recordVariableUse(analysis, scope, operand(5 + ax), nextPc);

      recordVariableStart(analysis, scope, operand(3), local, nextPc, nextPc);
      setSafePoint(analysis, nextPc);
      pc = nextPc;
      continue;
    }
    case sOCall: {
      int32 arity = operand(2);
      int32 nextPc = pc + arity + 3;
      ret = recordVariableUse(analysis, scope, operand(1), nextPc);
      for (int32 ax = 0; ret == Ok && ax < arity; ax++)
        ret = recordVariableUse(analysis, scope, operand(3+ax), nextPc);

      setSafePoint(analysis, nextPc);
      pc = nextPc;
      continue;
    }
    case sTCall: {
      int32 arity = operand(2);
      int32 nextPc = pc + arity + 3;
      for (int32 ax = 0; ret == Ok && ax < arity; ax++)
        ret = recordVariableUse(analysis, scope, operand(3+ax), nextPc);
      setSafePoint(analysis, nextPc);
      pc = nextPc;
      continue;
    }
    case sTOCall: {
      int32 arity = operand(2);
      int32 nextPc = pc + arity + 3;
      ret = recordVariableUse(analysis, scope, operand(1), nextPc);
      for (int32 ax = 0; ret == Ok && ax < arity; ax++)
        ret = recordVariableUse(analysis, scope, operand(3+ax), nextPc);
      setSafePoint(analysis, nextPc);
      pc = nextPc;
      continue;
    }
    case sRSP: {
      int32 nextPc = pc + 2;
      recordVariableStart(analysis, scope, operand(1), local, nextPc, nextPc);
      pc = nextPc;
      continue;
    }
    case sTry: {
      // operand(1)=errSlot: declared by the RSP the compiler emits as the
      // handler's first instruction, not here. operand(2)=token.
      int32 blockLen = operand(3);
      int32 nextPc = pc + blockLen;
      int32 bodyStart = pc + 4;

      // The token is live for the whole protected body by construction - the
      // PopTry that closes the frame can be anywhere in it, and a call in
      // between has to preserve it. A zero-width range here leaves liveVar's
      // `end > pc` false at exactly the call that must stash it.
      recordVariableStart(analysis, scope, operand(2), local, bodyStart, nextPc);

      // The handler lands here, branched to from the runtime with the registers
      // of whatever activation threw. Anything it can read must therefore live
      // in memory, which a safe point in its range is what forces.
      setSafePoint(analysis, nextPc);
      ret = analyseBlock(analysis, scope, code, bodyStart, nextPc);
      pc = nextPc;
      continue;
    }
    case sThrow: {
      int32 nextPc = pc + 3;
      ret = recordVariableUse(analysis, scope, operand(1), nextPc);
      if (ret == Ok)
        ret = recordVariableUse(analysis, scope, operand(2), nextPc);
      setSafePoint(analysis, nextPc);
      pc = nextPc;
      continue;
    }
    case sEntry: {
      int32 arity = operand(1);
      for (int32 ax = 0; ax < arity; ax++) {
        newArgVar(analysis, scope, ax);
      }

      int32 count = operand(2);
      for (int32 lx = 0; lx < count; lx++) {
        newLocalVar(analysis, -(lx + 1));
      }
      pc += 3;
      continue;
    }
    case sRet: {
      int32 nextPc = pc + 2;
      ret = recordVariableUse(analysis, scope, operand(1), nextPc);
      pc = nextPc;
      continue;
    }
    case sRtn: {
      pc++;
      continue;
    }
    case sBlock: {
      int32 arity = operand(1);
      int32 blockLen = operand(arity+2);
      int32 nextPc = pc + blockLen;
      varDescPo phiVars[arity > 0 ? arity : 1];
      ScopeBlock block = {
        .start = pc, .bodyStart = pc + arity + 3, .end = nextPc, .parent = scope, .kind = sBlock, .phiCnt = arity, .phiVars = phiVars
      };

      for (int32 px = 0; px < arity; px++) {
        phiVars[px] = newPhiVar(analysis, operand(px+2), &block);
      }

      ret = analyseBlock(analysis, &block, code, pc + arity + 3, nextPc);

      for (int32 px = 0; px < arity; px++) {
        recordVariableStart(analysis, scope, phiVars[px]->varNo, valof, pc, nextPc);
      }
      pc = nextPc;
      continue;
    }
    case sBreak: {
      pc += 2;
      continue;
    }
    case sLoop: {
      int32 arity = operand(1);
      int32 blockLen = operand(2 * arity + 3);
      int32 nextPc = pc + blockLen;
      int32 bodyStart = pc + 2 * arity + 4;
      varDescPo phiVars[arity > 0 ? arity : 1];

      // Keep init vars live through sLoop without pinning them across the loop body.
      for (int32 ax = 0; ret == Ok && ax < arity; ax++)
        ret = recordVariableUse(analysis, scope, operand(arity + 3 + ax), pc + 1);

      ScopeBlock block = {
        .start = pc, .bodyStart = bodyStart, .end = nextPc, .parent = scope, .kind = sLoop, .phiCnt = arity, .phiVars = phiVars
      };

      for (int32 px = 0; px < arity; px++) {
        phiVars[px] = newPhiVar(analysis, operand(2 + px), &block);
      }

      ret = analyseBlock(analysis, &block, code, bodyStart, nextPc);
      markLoopVariables(analysis, &block);
      pc = nextPc;
      continue;
    }
    case sLoopCont: {
      int32 arity = operand(2);
      int32 nextPc = pc + arity + 3;
      scopePo tgtScope = checkScope(scope, pc + operand(1));
      assert(tgtScope != Null && tgtScope->kind == sLoop && tgtScope->phiCnt == arity);

      for (int32 ax = 0; ret == Ok && ax < arity; ax++)
        ret = recordVariableUse(analysis, scope, operand(3 + ax), nextPc);

      markLoopVariables(analysis, tgtScope);
      pc = nextPc;
      continue;
    }
    case sPopTry: {
      // operand(1) is the try-token local, read (not consumed statically -
      // the try-frame it names is popped dynamically) purely to verify at
      // runtime that it's closing the frame it thinks it is.
      int32 nextPc = pc + 2;
      ret = recordVariableUse(analysis, scope, operand(1), nextPc);
      pc = nextPc;
      continue;
    }
    case sResult: {
      int32 arity = operand(2);
      int32 nextPc = pc + arity + 3;

      scopePo tgtScope = checkScope(scope, pc + operand(1));
      assert(tgtScope->phiCnt==arity); // Already verified

      for (int32 ax = 0; ret == Ok && ax < arity; ax++) {
        ret = recordVariableUse(analysis, scope, operand(ax+3), nextPc);
      }
      pc = nextPc;
      continue;
    }
    case sCase: {
      int32 caseLimit = operand(2);
      int32 nextPc = pc + caseLimit;
      setPreSafePoint(analysis, pc);
      ret = recordVariableUse(analysis, scope, operand(1), nextPc);
      analyseBlock(analysis, scope, code, pc + 3, nextPc);
      pc = nextPc;
      continue;
    }
    case sICase: {
      int32 caseLimit = operand(2);
      int32 nextPc = pc + caseLimit;
      ret = recordVariableUse(analysis, scope, operand(1), nextPc);
      analyseBlock(analysis, scope, code, pc + 3, nextPc);
      pc = nextPc;
      continue;
    }
    case sIxCase: {
      int32 caseLimit = operand(2);
      int32 nextPc = pc + caseLimit + 3;
      ret = recordVariableUse(analysis, scope, operand(1), nextPc);
      analyseBlock(analysis, scope, code, pc + 3, nextPc);
      setSafePoint(analysis, nextPc);
      pc = nextPc;
      continue;
    }
    case sCLit:
    case sCFlt: {
      int32 nextPc = pc + 4;
      ret = recordVariableUse(analysis, scope, operand(3), nextPc);
      setSafePoint(analysis, nextPc);
      pc = nextPc;
      continue;
    }
    case sCChar:
    case sCInt:
    case sCLbl: {
      int32 nextPc = pc + 4;
      ret = recordVariableUse(analysis, scope, operand(3), nextPc);
      pc = nextPc;
      continue;
    }
    case sMC: {
      int32 nextPc = pc + 3;
      recordVariableStart(analysis, scope, operand(1), local, nextPc, nextPc);
      pc = nextPc;
      continue;
    }
    case sMv: {
      int32 nextPc = pc + 3;
      recordVariableStart(analysis, scope, operand(1), local, nextPc, nextPc);
      ret = recordVariableUse(analysis, scope, operand(2), nextPc);
      pc = nextPc;
      continue;
    }
    case sLG: {
      int32 nextPc = pc + 2;
      setSafePoint(analysis, nextPc);
      pc = nextPc;
      continue;
    }
    case sSG: {
      int32 nextPc = pc + 3;
      ret = recordVariableUse(analysis, scope, operand(2), nextPc);
      pc = nextPc;
      continue;
    }
    case sSav: {
      int32 nextPc = pc + 2;
      setSafePoint(analysis, nextPc);
      recordVariableStart(analysis, scope, operand(1), local, nextPc, nextPc);
      pc = nextPc;
      continue;
    }
    case sLdSav: {
      int32 nextPc = pc + 4;
      recordVariableStart(analysis, scope, operand(1), local, nextPc, nextPc);
      ret = recordVariableUse(analysis, scope, operand(3), nextPc);
      pc += 4;
      continue;
    }
    case sTstSav: {
      int32 nextPc = pc + 3;
      recordVariableStart(analysis, scope, operand(1), local, nextPc, nextPc);
      ret = recordVariableUse(analysis, scope, operand(2), nextPc);
      pc += 3;
      continue;
    }
    case sStSav: {
      int32 nextPc = pc + 4;
      recordVariableStart(analysis, scope, operand(1), local, nextPc, nextPc);
      tryRet(recordVariableUse(analysis, scope, operand(2), nextPc));
      ret = recordVariableUse(analysis, scope, operand(3), nextPc);
      pc += 4;
      continue;
    }
    case sCell: {
      int32 nextPc = pc + 3;
      setSafePoint(analysis, nextPc);
      recordVariableStart(analysis, scope, operand(1), local, nextPc, nextPc);
      ret = recordVariableUse(analysis, scope, operand(2), nextPc);
      pc = nextPc;
      continue;
    }
    case sGet: {
      int32 nextPc = pc + 3;
      recordVariableStart(analysis, scope, operand(1), local, nextPc, nextPc);
      ret = recordVariableUse(analysis, scope, operand(2), nextPc);
      pc += 3;
      continue;
    }
    case sAssign: {
      int32 nextPc = pc + 3;
      tryRet(recordVariableUse(analysis, scope, operand(1), nextPc));
      ret = recordVariableUse(analysis, scope, operand(2), nextPc);
      pc += 3;
      continue;
    }
    case sNth: {
      int32 nextPc = pc + 4;
      recordVariableStart(analysis, scope, operand(1), local, nextPc, nextPc);
      ret = recordVariableUse(analysis, scope, operand(3), nextPc);
      pc += 4;
      continue;
    }
    case sStNth: {
      int32 nextPc = pc + 4;
      tryRet(recordVariableUse(analysis, scope, operand(1), nextPc));
      ret = recordVariableUse(analysis, scope, operand(3), nextPc);
      pc = nextPc;
      continue;
    }
    case sIAdd:
    case sISub:
    case sIMul: {
      int32 nextPc = pc + 4;
      recordVariableStart(analysis, scope, operand(1), local, nextPc, nextPc);
      tryRet(recordVariableUse(analysis, scope, operand(2), nextPc));
      ret = recordVariableUse(analysis, scope, operand(3), nextPc);
      pc += 4;
      continue;
    }
    case sIDiv:
    case sIMod: {
      // operand(1) is the try-token local
      int32 nextPc = pc + 5;
      recordVariableStart(analysis, scope, operand(2), local, nextPc, nextPc);
      tryRet(recordVariableUse(analysis, scope, operand(1), nextPc));
      tryRet(recordVariableUse(analysis, scope, operand(3), nextPc));
      ret = recordVariableUse(analysis, scope, operand(4), nextPc);
      pc += 5;
      continue;
    }
    case sIAbs: {
      int32 nextPc = pc + 3;
      recordVariableStart(analysis, scope, operand(1), local, nextPc, nextPc);
      ret = recordVariableUse(analysis, scope, operand(2), nextPc);
      pc += 3;
      continue;
    }
    case sIEq:
    case sILt:
    case sIGe:
    case sCEq:
    case sCLt:
    case sCGe: {
      int32 nextPc = pc + 4;
      recordVariableStart(analysis, scope, operand(1), local, nextPc, nextPc);
      tryRet(recordVariableUse(analysis, scope, operand(2), nextPc));
      ret = recordVariableUse(analysis, scope, operand(3), nextPc);
      pc += 4;
      continue;
    }
    case sBAnd:
    case sBOr:
    case sBXor:
    case sBLsl:
    case sBLsr:
    case sBAsr: {
      int32 nextPc = pc + 4;
      recordVariableStart(analysis, scope, operand(1), local, nextPc, nextPc);
      tryRet(recordVariableUse(analysis, scope, operand(2), nextPc));
      ret = recordVariableUse(analysis, scope, operand(3), nextPc);
      pc = nextPc;
      continue;
    }
    case sBNot: {
      int32 nextPc = pc + 3;
      recordVariableStart(analysis, scope, operand(1), local, nextPc, nextPc);
      ret = recordVariableUse(analysis, scope, operand(2), nextPc);
      pc = nextPc;
      continue;
    }
    case sFAdd:
    case sFSub:
    case sFMul: {
      int32 nextPc = pc + 4;
      recordVariableStart(analysis, scope, operand(1), local, nextPc, nextPc);
      tryRet(recordVariableUse(analysis, scope, operand(2), nextPc));
      ret = recordVariableUse(analysis, scope, operand(3), nextPc);
      pc = nextPc;
      continue;
    }
    case sFMAdd: {
      int32 nextPc = pc + 5;
      recordVariableStart(analysis, scope, operand(1), local, nextPc, nextPc);
      tryRet(recordVariableUse(analysis, scope, operand(2), nextPc));
      tryRet(recordVariableUse(analysis, scope, operand(3), nextPc));
      ret = recordVariableUse(analysis, scope, operand(4), nextPc);
      pc = nextPc;
      continue;
    }
    case sFDiv: {
      // operand(1) is the try-token local
      int32 nextPc = pc + 5;
      recordVariableStart(analysis, scope, operand(2), local, nextPc, nextPc);
      tryRet(recordVariableUse(analysis, scope, operand(1), nextPc));
      tryRet(recordVariableUse(analysis, scope, operand(3), nextPc));
      ret = recordVariableUse(analysis, scope, operand(4), nextPc);
      pc = nextPc;
      continue;
    }
    case sFMod: {
      // operand(1) is the try-token local
      int32 nextPc = pc + 5;
      recordVariableStart(analysis, scope, operand(2), local, nextPc, nextPc);
      tryRet(recordVariableUse(analysis, scope, operand(1), nextPc));
      tryRet(recordVariableUse(analysis, scope, operand(3), nextPc));
      ret = recordVariableUse(analysis, scope, operand(4), nextPc);
      setSafePoint(analysis, nextPc);
      pc = nextPc;
      continue;
    }
    case sFAbs: {
      int32 nextPc = pc + 3;
      recordVariableStart(analysis, scope, operand(1), local, nextPc, nextPc);
      ret = recordVariableUse(analysis, scope, operand(2), nextPc);
      pc = nextPc;
      continue;
    }
    case sFEq:
    case sFLt:
    case sFGe: {
      int32 nextPc = pc + 4;
      recordVariableStart(analysis, scope, operand(1), local, nextPc, nextPc);
      tryRet(recordVariableUse(analysis, scope, operand(2), nextPc));
      ret = recordVariableUse(analysis, scope, operand(3), nextPc);
      pc = nextPc;
      continue;
    }
    case sAlloc: {
      int32 arity = operand(3);
      int32 nextPc = pc + arity + 4;
      recordVariableStart(analysis, scope, operand(2), local, nextPc, nextPc);

      for (int32 ax = 0; ret == Ok && ax < arity; ax++)
        ret = recordVariableUse(analysis, scope, operand(ax+4), nextPc);
      if (arity > 2)
        setPreSafePoint(analysis, pc);
      else
        setSafePoint(analysis, nextPc);
      pc = nextPc;
      continue;
    }
    case sClosure: {
      int32 nextPc = pc + 4;
      recordVariableStart(analysis, scope, operand(2), local, nextPc, nextPc);
      ret = recordVariableUse(analysis, scope, operand(3), nextPc);
      setSafePoint(analysis, nextPc);
      pc = nextPc;
      continue;
    }
    case sFiber: {
      int32 nextPc = pc + 3;
      recordVariableStart(analysis, scope, operand(1), local, nextPc, nextPc);
      ret = recordVariableUse(analysis, scope, operand(2), nextPc);
      setSafePoint(analysis, nextPc);
      pc = nextPc;
      continue;
    }
    case sResume:
    case sSuspend: {
      int32 nextPc = pc + 3;
      tryRet(recordVariableUse(analysis, scope, operand(1), nextPc));
      ret = recordVariableUse(analysis, scope, operand(2), nextPc);
      setSafePoint(analysis, nextPc);
      pc = nextPc;
      continue;
    }
    case sUnderflow: {
      pc++;
      continue;
    }
    case sLine: {
      if (lineDebugging > generalTracing) {
        setPreSafePoint(analysis, pc);
      }
      pc += 2;
      continue;
    }
    case sBind: {
      int32 nextPc = pc + 4;
      ret = recordVariableUse(analysis, scope, operand(3), nextPc);
      if (lineDebugging > generalTracing) {
        setPreSafePoint(analysis, pc);
      }
      pc = nextPc;
      continue;
    }
    case sdBug: {
      if (lineDebugging > noTracing) {
        setPreSafePoint(analysis, pc);
      }
      pc += 2;
      continue;
    }
    default:
      return Error;
    }
  }
  return ret;
}

scopePo checkScope(scopePo scope, int32 tgt) {
  while (scope != Null) {
    if (tgt == scope->start) {
      return scope;
    }
    scope = scope->parent;
  }
  return Null;
}

static void markVarSlots(analysisPo analysis);

retCode analyseMethod(methodPo mtd, analysisPo analysis) {
  setupAnalysis(analysis);
  int32 endPc = codeSize(mtd);
  ScopeBlock block = {
    .start = 0, .end = endPc, .parent = Null, .kind = sBlock, .phiCnt = 0, .phiVars = Null
  };
  retCode ret = analyseBlock(analysis, &block, entryPoint(mtd), 0, endPc);
  markVarSlots(analysis);

#ifdef TRACEJIT
  if (traceJit > noTracing) {
    showAnalysis(logFile, analysis);
  }
#endif
  return ret;
}

void markVarSlots(analysisPo analysis) {
  arrayPo ranges = varRanges(analysis);

  intervalSetPo allocMap = newIntervalSet();

  int32 start = 0;
  int32 tableSize = arrayCount(ranges);

  while (start < tableSize) {
    varDescPo var = *(varDescPo*)nthEntry(ranges, start);
    if (var->end < 0) // Variable never read
      var->end = var->start;

    if (isSafe(analysis, var))
      markVarAsRegister(var);
    else
      markVarAsMemory(var);
    start++;
  }

  assert(intervalSetIsEmpty(allocMap));

  deleteIntervalSet(allocMap);
  eraseArray(ranges,Null,Null);
}

int32 slotCount(analysisPo analysis) {
  return (int32)hashSize(analysis->vars);
}
