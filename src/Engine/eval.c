/*
 * Run-time evaluation for STAR programs.
 *
 * It is expected that this is for fall-back purposes only. Normally, code is JITed during package load.
 */

#include "config.h"
#include "globals.h"
#include "constants.h"
#include "char.h"
#include <math.h>
#include <stdint.h>

#include "abort.h"
#include "analyse.h"
#include "errorCodes.h"
#include "escapeP.h"
#include "evalP.h"
#include "normalP.h"

logical collectStats = False;

/*
 * Execute program on a given engine structure
 */
ValueReturn run(enginePo P) {
  stackPo STK = P->stk;
  framePo FP = STK->fp;
  register ssaInsPo PC = STK->pc; /* Program counter */
  register ptrPo SP = STK->sp;    /* Current 'top' of stack (grows down) */
  register methodPo PROG = STK->prog;
  register ptrPo ARGS = STK->args;
  termPo RSLT = voidEnum; // Result register

  for (;;) {
    pcCount++; /* increment total number of executed */

    if (insDebugging) {
      saveRegisters();
      insDebug(P);
      restoreRegisters();
    }

    switch (PC->op.op) {
    case sHalt: {
      termPo val = varble(operand(1));
      star_exit(integerVal(val));
      return (ValueReturn){.value = varble(operand(1)), .status = Normal}; // Never taken
    }
    case sAbort: {
      termPo lc = getConstant(operand(1));
      termPo msg = varble(operand(2));
      saveRegisters();
      abort_star(P, lc, msg);
      return (ValueReturn){.value = msg, .status = Abnormal};
    }
    case sCall: {
      labelPo nProg = C_LBL(getConstant(operand(1)));
      methodPo mtd = labelMtd(nProg); // Which program do we want?
      int32 arity = mtdArity(mtd);
      int32 insSize = arity + 3;
      ssaInsPo nextPc = PC + insSize;

      if (mtd == Null) {
        logMsg(logFile, "label %A not defined", nProg);
        bail();
      }

      int32 firstFree = -(lclCount(PROG) + 1); // first free slot below the caller's own locals

      FP->prog = PROG;
      FP->link = nextPc;
      FP->args = ARGS;
      FP++;

      PROG = mtd;

      if (profileCalls)
        mtd->callCount++;

      for (int32 ax = arity - 1; ax >= 0; ax--) {
        varble(firstFree--) = varble(operand(ax+3));
      }
      ARGS = &ARGS[firstFree + 1];
      SP = ARGS;

#ifndef NOJIT
      if (hasJit(mtd)) {
#ifdef TRACEJIT
        if (traceJit) {
          logMsg(logFile, "entering jitted code %T", mtd);
        }
#endif

        saveRegisters();
        RSLT = invokeJitMethod(P, mtd).value;
        restoreRegisters();
        PC = nextPc;
      }
      else
#endif
        PC = entryPoint(mtd);
      continue;
    }

    case sOCall: {
      /* Call tos a1 .. an -->   */
      termPo cl = varble(operand(1));
      check(isClosure(cl), "calling non-closure");

      closurePo lam = C_CLOSURE(cl);
      labelPo lb = closureLabel(lam);

      int32 arity = lblArity(lb);
      int32 numArgs = operand(2);

      assert(numArgs+1 == arity);
      int32 insSize = numArgs + 3;

      if (lblArity(lb) != operand(2) + 1) {
        logMsg(logFile, "closure %T does not have correct arity %d", lam, arity);
        bail();
      }

      methodPo mtd = labelMtd(lb); /* set up for object call */

      if (mtd == Null) {
        logMsg(logFile, "no definition for %T", lb);
        bail();
      }

      int32 firstFree = -(lclCount(PROG) + 1); // first free slot below the caller's own locals

      FP->prog = PROG;
      FP->link = PC + insSize;
      FP->args = ARGS;
      FP++; // Guaranteed to have room for the frame

      for (int32 ax = numArgs - 1; ax >= 0; ax--) {
        varble(firstFree--) = varble(operand(ax+3));
      }
      varble(firstFree--) = closureFree(lam); // Put the free term as the first argument

      PROG = mtd;

      if (profileCalls)
        mtd->callCount++;

      ARGS = &ARGS[firstFree + 1];
      SP = ARGS;
      PC = entryPoint(mtd);
      continue;
    }

    case sEscape: {
      /* call non-throwing escape */
      int32 escNo = operand(1);
      int32 dst = operand(2);
      int32 arity = operand(3);
      int32 insSize = arity + 4;

#ifndef NDEBUG
      if (collectStats)
        recordEscape(escNo);
#endif

      escapePo esc = getEscape(escNo);
      saveRegisters();
      assert(heap.topRoot == 0);

      ValueReturn res;
      switch (arity) {
      case 6:
        res = ((escValue6)(esc->direct))(P, varble(operand(4)), varble(operand(5)), varble(operand(6)),
                                         varble(operand(7)), varble(operand(8)), varble(operand(9)));
        break;
      case 5:
        res = ((escValue5)(esc->direct))(P, varble(operand(4)), varble(operand(5)), varble(operand(6)),
                                         varble(operand(7)), varble(operand(8)));
        break;
      case 4:
        res = ((escValue4)(esc->direct))(P, varble(operand(4)), varble(operand(5)), varble(operand(6)),
                                         varble(operand(7)));
        break;
      case 3:
        res = ((escValue3)(esc->direct))(P, varble(operand(4)), varble(operand(5)), varble(operand(6)));
        break;
      case 2:
        res = ((escValue2)(esc->direct))(P, varble(operand(4)), varble(operand(5)));
        break;
      case 1:
        res = ((escValue1)(esc->direct))(P, varble(operand(4)));
        break;
      case 0:
        res = (esc->direct)(P);
        break;
      default:
        logMsg(logFile, "unsupported escape arity %d", arity);
        bail();
      }

      restoreRegisters();
      assert(heap.topRoot == 0);
      if (res.status == Normal) {
        varble(dst) = res.value;
        PC += insSize;
      }
      else {
        logMsg(logFile, "uncaught exception %T", res.value);
        bail();
      }
      continue;
    }
    case sEscapeX: {
      /* call throwing escape */
      int32 escNo = operand(1);
      int32 tok = operand(2);
      int32 dst = operand(3);
      int32 arity = operand(4);
      int32 insSize = arity + 5;

#ifndef NDEBUG
      if (collectStats)
        recordEscape(escNo);
#endif

      escapePo esc = getEscape(escNo);
      saveRegisters();
      assert(heap.topRoot == 0);

      ValueReturn res;
      switch (arity) {
      case 6:
        res = ((escValue6)(esc->direct))(P, varble(operand(5)), varble(operand(6)), varble(operand(7)),
                                         varble(operand(8)), varble(operand(9)), varble(operand(10)));
        break;
      case 5:
        res = ((escValue5)(esc->direct))(P, varble(operand(5)), varble(operand(6)), varble(operand(7)),
                                         varble(operand(8)), varble(operand(9)));
        break;
      case 4:
        res = ((escValue4)(esc->direct))(P, varble(operand(5)), varble(operand(6)), varble(operand(7)),
                                         varble(operand(8)));
        break;
      case 3:
        res = ((escValue3)(esc->direct))(P, varble(operand(5)), varble(operand(6)), varble(operand(7)));
        break;
      case 2:
        res = ((escValue2)(esc->direct))(P, varble(operand(5)), varble(operand(6)));
        break;
      case 1:
        res = ((escValue1)(esc->direct))(P, varble(operand(5)));
        break;
      case 0:
        res = (esc->direct)(P);
        break;
      default:
        logMsg(logFile, "unsupported escape arity %d", arity);
        bail();
      }

      restoreRegisters();
      assert(heap.topRoot == 0);
      if (res.status == Normal) {
        varble(dst) = res.value;
        PC += insSize;
      }
      else {
        termPo tokTerm = varble(tok);
        saveRegisters();
        termPo caught = findAndUnwindTry(P, tokTerm, res.value);
        restoreRegisters();
        RSLT = caught;
      }
      continue;
    }
    case sRSP: {
      // Receive result of a call, throw, or fiber transition
      varble(operand(1)) = RSLT;
      PC += 2;
      continue;
    }
    case sTCall: {
      /* Tail call of explicit program */
      labelPo lbl = C_LBL(getConstant(operand(1)));
      int32 arity = lblArity(lbl);
      methodPo mtd = labelMtd(lbl);
      if (mtd == Null) {
        logMsg(logFile, "no definition for %T", lbl);
        bail();
      }
      assert(arity==operand(2));

      // Overwrite existing arguments and locals
      ptrPo tgt = &varble(mtdArity(PROG));

      // We have to make sure we don't overwrite arguments
      // So, we have to copy. (In jit code, this does not involve a copy)
      termPo buffer[arity];
      for (int32 ax = 0; ax < arity; ax++) {
        buffer[ax] = varble(operand(ax+3));
      }

      for (int32 ax = arity - 1; ax >= 0; ax--) {
        *--tgt = buffer[ax];
      }

      PC = entryPoint(mtd);
      PROG = mtd;
      ARGS = SP = tgt;
      continue; /* Were done */
    }
    case sTOCall: {
      /* Tail lambda call */
      termPo cl = varble(operand(1));
      check(isClosure(cl), "calling non-closure");

      closurePo lam = C_CLOSURE(cl);
      labelPo lb = closureLabel(lam);

      int32 arity = lblArity(lb);
      int32 numArgs = operand(2);

      assert(numArgs+1==arity);

      if (lblArity(lb) != operand(2) + 1) {
        logMsg(logFile, "closure %T does not have correct arity %d", lam, arity);
        bail();
      }

      methodPo mtd = labelMtd(lb); /* set up for object call */

      if (mtd == Null) {
        logMsg(logFile, "no definition for %T", lb);
        bail();
      }

      // Overwrite existing arguments and locals
      ptrPo tgt = &varble(mtdArity(PROG));

      // We have to make sure we don't overwrite arguments
      // So, we have to copy. (In jit code, this does not involve a copy)
      termPo buffer[numArgs];
      for (int32 ax = 0; ax < numArgs; ax++) {
        buffer[ax] = varble(operand(ax+3));
      }

      for (int32 ax = numArgs - 1; ax >= 0; ax--) {
        *--tgt = buffer[ax];
      }
      *--tgt = closureFree(lam); // Put the free term as the first argument

      PC = entryPoint(mtd);
      PROG = mtd;
      ARGS = SP = tgt;
      continue; /* Were done */
    }
    case sEntry: {
      int32 insSize = 3;
      int32 arity = operand(1);
      int32 lclCount = operand(2);
      int32 amnt = (int32)(stackDelta(PROG) + arity + lclCount + FrameCellCount);
      if (!stackRoom(amnt)) {
        saveRegisters();
        glueOnStack(P, False, maximum(stackHwm(STK), (STK->sze * 3) / 2 + (amnt)), mtdArity(PROG));
        restoreRegisters();
        if (!stackRoom(amnt)) {
          logMsg(logFile, "cannot extend stack sufficiently");
          bail();
        }

#ifdef TRACESTACK
        if (traceStack > noTracing)
          verifyStack(STK);
#endif
      }
      for (int32 lx = 1; lx <= lclCount; lx++) {
        varble(-lx) = voidEnum;
      }
      SP = &ARGS[-lclCount];
      PC += insSize;
      continue;
    };
    case sRtn: {
      /* return from procedure */
      RSLT = voidEnum; /* no return value */

      assert(FP > stackFrameBase(STK) && !isTryFrameTop(FP));

      SP = &varble(mtdArity(PROG)); // Just above arguments to current call
      FP--;
      PROG = FP->prog;
      ARGS = FP->args;
      PC = FP->link;

      assert(SP<=ARGS);

      continue; /* and carry on regardless */
    }
    case sRet: {
      /* return from function */
      RSLT = varble(operand(1)); /* return value */

      assert(FP > stackFrameBase(STK) && !isTryFrameTop(FP));

      SP = &varble(mtdArity(PROG)); // Just above arguments to current call
      FP--;
      PROG = FP->prog;
      ARGS = FP->args;
      PC = FP->link;

      assert(SP<=ARGS);

      continue; /* and carry on regardless */
    }

    case sBlock: {
      int32 arity = operand(1);
      PC += arity + 3; // Skip over the arity & size markers
      continue;
    }
    case sBreak: {
      PC += operand(1);
      assert(PC->op.op==sBlock);
      PC += operand(2);
      continue;
    }
    case sResult: {
      /* return a vector of values from a block */
      ssaInsPo tgtPc = PC + operand(1);
      int32 resCnt = operand(2);
      for (int32 ix = 0; ix < resCnt; ix++) {
        varble(tgtOp(tgtPc,ix+2)) = varble(operand(ix+3));
      }
      PC = tgtPc;
      PC += operand(resCnt+2);
      continue;
    }
    case sPopTry: {
      STK->fp = FP;
      popTryFrame(P, varble(operand(1)));
      FP = STK->fp;
      PC += 2;
      continue;
    }
    case sTry: {
      /* Push a try-frame, then fall into the protected block like sBlock.
         operand(1) (errSlot) is compiler-only now - see findAndUnwindTry. */
      ssaInsPo catchPc = PC + operand(3);
      saveRegisters();
      integer token = pushTryFrame(P, catchPc);
      restoreRegisters();
      varble(operand(2)) = makeInteger(token);
      PC += 4; // Skip over the lcl/oUt/bLk-offset markers, entering the block
      continue;
    }
    case sThrow: {
      termPo tokTerm = varble(operand(1));
      termPo value = varble(operand(2));
      saveRegisters();
      RSLT = findAndUnwindTry(P, tokTerm, value);
      restoreRegisters();
      assert(SP<=ARGS);
      continue;
    }
    case sLoop: {
      int32 arity = operand(1);
      for (int32 ix = 0; ix < arity; ix++) {
        varble(operand(2 + ix)) = varble(operand(arity + 3 + ix));
      }
      PC += 2 * arity + 4;
      continue;
    }
    case sLoopCont: {
      ssaInsPo tgtPc = PC + operand(1);
      int32 arity = operand(2);
      assert(tgtPc->op.op == sLoop && tgtOp(tgtPc, 1) == arity);
      if (arity > 0) {
        termPo tmp[arity];
        for (int32 ix = 0; ix < arity; ix++) {
          tmp[ix] = varble(operand(3 + ix));
        }
        for (int32 ix = 0; ix < arity; ix++) {
          varble(tgtOp(tgtPc, 2 + ix)) = tmp[ix];
        }
      }
      PC = tgtPc + 2 * arity + 4;
      continue;
    }
    case sICase: {
      int32 insSize = 3;
      // This calculation undoes the effects introduced during decoding.
      int32 mx = (operand(2) - insSize) / 2;

      integer hx = hash61(integerVal(varble(operand(1)))) % mx;

      PC = PC + hx * 2 + 3;
      continue;
    }
    case sCase: {
      /* case instruction */
      int32 insSize = 3;
      int32 mx = (operand(2) - insSize) / 2;

      integer hx = hashTerm(varble(operand(1))) % mx;

      PC = PC + hx * 2 + 3;
      continue;
    }
    case sIxCase: {
      // Branch based on index of constructor term
      int32 insSize = 3;
      int32 mx = (operand(2) - insSize) / 2;

      termPo gov = varble(operand(1));
      assert(isNormalPo(gov));
      labelPo lbl = termLbl(C_NORMAL(gov));
      integer hx = constructorIndex(lbl) % mx;

      PC = PC + hx * 2 + insSize;
      continue;
    }
    case sCLbl: {
      labelPo l = C_LBL(getConstant(operand(1)));
      termPo t = varble(operand(3));
      int32 insSize = 4;

      if (isNormalPo(t)) {
        normalPo cl = C_NORMAL(t);
        if (sameLabel(l, termLbl(cl))) {
          PC += insSize;
          continue;
        }
      }
      breakBlock(2); // Jump out of the right block
      continue;
    }
    case sCInt: {
      int32 insSize = 4;
      termPo lt = getConstant(operand(1));
      termPo tx = varble(operand(3));

      if (lt != tx && !(isPointer(lt) && hasIndex(tx, integerIndex) &&
                        boxedIntVal(lt) == boxedIntVal(tx))) {
        breakBlock(2);
        continue;
      }
      else {
        PC += insSize;
        continue;
      }
    }
    case sCChar: {
      int32 insSize = 4;
      termPo lt = getConstant(operand(1));
      termPo tx = varble(operand(3));

      if (lt != tx) {
        breakBlock(2);
        continue;
      }
      else {
        PC += insSize;
        continue;
      }
    }
    case sCFlt:
    case sCLit: {
      int32 insSize = 4;
      termPo lt = getConstant(operand(1));
      termPo tx = varble(operand(3));

      if (!sameTerm(lt, tx)) {
        breakBlock(2);
        continue;
      }
      else {
        PC += insSize;
        continue;
      }
    }
    case sMC: {
      /* load constant value */
      int32 insSize = 3;
      varble(operand(1)) = getConstant(operand(2));
      PC += insSize;
      continue;
    }
    case sMv: {
      int32 insSize = 3;
      varble(operand(1)) = varble(operand(2));
      PC += insSize;
      continue;
    }
    case sLG: {
      globalPo glb = findGlobalVar(operand(1));
      int32 insSize = 2;

      if (glbIsSet(glb)) {
        termPo gval = getGlobal(glb);

        check(gval != Null, "undefined global");
        check(stackRoom(1), "unexpected stack overflow");

        RSLT = gval;
        PC += insSize;
        continue;
      }
      else {
        labelPo glbLbl = globalInitLbl(glb);
        if (glbLbl == Null)
          glbLbl = findLbl(globalVarName(glb), 0);
        if (glbLbl == Null) {
          logMsg(logFile, "no definition for global %s", globalVarName(glb));
          bail();
        }
        methodPo glbThnk = labelMtd(glbLbl); /* set up for object call */

        if (glbThnk == Null) {
          logMsg(logFile, "no definition for global %s", globalVarName(glb));
          bail();
        }

        FP->prog = PROG;
        FP->link = PC + insSize;
        FP->args = ARGS;
        FP++;

        PROG = glbThnk;
        ARGS = SP;
        PC = entryPoint(glbThnk);
        continue;
      }
    }
    case sSG: {
      int32 insSize = 3;
      termPo val = varble(operand(2));
      globalPo glb = findGlobalVar(operand(1));
      setGlobalVar(glb, val); // Update the global variable
      PC += insSize;
      continue;
    }
    case sSav: {
      int32 insSize = 2;
      // Create a new single assignment variable
      checkAlloc(SingleCellCount);
      singlePo sav = newSingleVar();
      varble(operand(1)) = (termPo)sav;
      PC += insSize;
      continue;
    }
    case sLdSav: {
      int32 insSize = 4;
      singlePo savVr = C_SINGLE(varble(operand(3)));

      if (singleIsSet(savVr)) {
        termPo vl = singleVal(savVr);

        check(vl != Null, "undefined single assignment value");
        varble(operand(1)) = vl;
        PC += insSize;
        continue;
      }
      else {
        breakBlock(2);
        continue;
      }
    }
    case sTstSav: {
      int32 insSize = 3;
      singlePo savVr = C_SINGLE(varble(operand(2)));

      varble(operand(1)) = singleIsSet(savVr) ? trueEnum : falseEnum;
      PC += insSize;
      continue;
    }
    case sStSav: {
      // Store into single
      int32 insSize = 4;
      singlePo savVr = C_SINGLE(varble(operand(2)));

      if (singleIsSet(savVr)) {
        logMsg(logFile, "single %T already set", savVr);
        bail();
      }

      setSingle(savVr, varble(operand(3))); // Update the single variable
      varble(operand(1)) = varble(operand(3));
      PC += insSize;
      continue;
    }
    case sCell: {
      int32 insSize = 3;
      checkAlloc(CellCellCount);
      varble(operand(1)) = (termPo)newCell(varble(operand(2)));
      PC += insSize;
      continue;
    }
    case sGet: {
      int32 insSize = 3;
      varble(operand(1)) = getCell(C_CELL(varble(operand(2))));
      PC += insSize;
      continue;
    }
    case sAssign: {
      int32 insSize = 3;
      cellPo cell = C_CELL(varble(operand(1)));
      setCell(cell,varble(operand(2)));
      PC += insSize;
      continue;
    }
    case sNth: {
      int32 insSize = 4;
      normalPo t = C_NORMAL(varble(operand(3)));
      varble(operand(1)) = nthElem(t,operand(2));
      PC += insSize;
      continue;
    }
    case sStNth: {
      int32 insSize = 4;
      normalPo t = C_NORMAL(varble(operand(1)));
      setNth(t,operand(2),varble(operand(3)));
      PC += insSize;
      continue;
    }
    case sIAdd: {
      int32 insSize = 4;
      integer Lhs = integerVal(varble(operand(2)));
      integer Rhs = integerVal(varble(operand(3)));

      evalMakeInteger(varble(operand(1)), (integer)((uinteger)Lhs + (uinteger)Rhs));
      PC += insSize;
      continue;
    }
    case sISub: {
      int32 insSize = 4;
      integer Lhs = integerVal(varble(operand(2)));
      integer Rhs = integerVal(varble(operand(3)));

      evalMakeInteger(varble(operand(1)), (integer)((uinteger)Lhs - (uinteger)Rhs));
      PC += insSize;
      continue;
    }
    case sIMul: {
      int32 insSize = 4;
      integer Lhs = integerVal(varble(operand(2)));
      integer Rhs = integerVal(varble(operand(3)));

      evalMakeInteger(varble(operand(1)), (integer)((uinteger)Lhs * (uinteger)Rhs));
      PC += insSize;
      continue;
    }
    case sIDiv: {
      int32 insSize = 5;
      integer Lhs = integerVal(varble(operand(3)));
      integer Rhs = integerVal(varble(operand(4)));

      if (Rhs == 0) {
        termPo tokTerm = varble(operand(1));
        saveRegisters();
        RSLT = findAndUnwindTry(P, tokTerm, divZero);
        restoreRegisters();
        continue;
      }
      else {
        integer res = (Lhs == INT64_MIN && Rhs == -1) ? INT64_MIN : Lhs / Rhs;
        evalMakeInteger(varble(operand(2)), res);
      }
      PC += insSize;
      continue;
    }
    case sIMod: {
      int32 insSize = 5;
      integer Lhs = integerVal(varble(operand(3)));
      integer Rhs = integerVal(varble(operand(4)));

      if (Rhs == 0) {
        termPo tokTerm = varble(operand(1));
        saveRegisters();
        RSLT = findAndUnwindTry(P, tokTerm, divZero);
        restoreRegisters();
        continue;
      }
      else {
        integer res = (Lhs == INT64_MIN && Rhs == -1) ? 0 : Lhs % Rhs;
        evalMakeInteger(varble(operand(2)), res);
      }
      PC += insSize;
      continue;
    }
    case sIAbs: {
      int32 insSize = 3;
      integer Lhs = integerVal(varble(operand(2)));
      if (Lhs < 0)
        evalMakeInteger(varble(operand(1)), (integer)(-(uinteger)Lhs));
      else
        varble(operand(1)) = varble(operand(2));
      PC += insSize;
      continue;
    }
    case sIEq: {
      int32 insSize = 4;
      integer Lhs = integerVal(varble(operand(2)));
      integer Rhs = integerVal(varble(operand(3)));

      varble(operand(1)) = (Lhs == Rhs ? trueEnum : falseEnum);
      PC += insSize;
      continue;
    }
    case sILt: {
      int32 insSize = 4;
      integer Lhs = integerVal(varble(operand(2)));
      integer Rhs = integerVal(varble(operand(3)));

      varble(operand(1)) = (Lhs < Rhs ? trueEnum : falseEnum);
      PC += insSize;
      continue;
    }
    case sIGe: {
      int32 insSize = 4;
      integer Lhs = integerVal(varble(operand(2)));
      integer Rhs = integerVal(varble(operand(3)));

      varble(operand(1)) = (Lhs >= Rhs ? trueEnum : falseEnum);
      PC += insSize;
      continue;
    }
    case sCEq: {
      int32 insSize = 4;
      termPo Lhs = varble(operand(2));
      termPo Rhs = varble(operand(3));

      varble(operand(1)) = (charVal(Lhs) == charVal(Rhs) ? trueEnum : falseEnum);
      PC += insSize;
      continue;
    }
    case sCLt: {
      int32 insSize = 4;
      termPo Lhs = varble(operand(2));
      termPo Rhs = varble(operand(3));

      varble(operand(1)) = (charVal(Lhs) < charVal(Rhs) ? trueEnum : falseEnum);
      PC += insSize;
      continue;
    }
    case sCGe: {
      int32 insSize = 4;
      termPo Lhs = varble(operand(2));
      termPo Rhs = varble(operand(3));

      varble(operand(1)) = (charVal(Lhs) >= charVal(Rhs) ? trueEnum : falseEnum);
      PC += insSize;
      continue;
    }
    case sBAnd: {
      int32 insSize = 4;
      integer Lhs = integerVal(varble(operand(2)));
      integer Rhs = integerVal(varble(operand(3)));

      evalMakeInteger(varble(operand(1)), (integer)((uinteger)Lhs & (uinteger)Rhs));
      PC += insSize;
      continue;
    }
    case sBOr: {
      int32 insSize = 4;
      integer Lhs = integerVal(varble(operand(2)));
      integer Rhs = integerVal(varble(operand(3)));

      evalMakeInteger(varble(operand(1)), (integer)((uinteger)Lhs | (uinteger)Rhs));
      PC += insSize;
      continue;
    }
    case sBXor: {
      int32 insSize = 4;
      integer Lhs = integerVal(varble(operand(2)));
      integer Rhs = integerVal(varble(operand(3)));

      evalMakeInteger(varble(operand(1)), (integer)((uinteger)Lhs ^ (uinteger)Rhs));
      PC += insSize;
      continue;
    }
    case sBLsl: {
      int32 insSize = 4;
      integer Lhs = integerVal(varble(operand(2)));
      uinteger Rhs = (uinteger)integerVal(varble(operand(3))) & 63u;

      evalMakeInteger(varble(operand(1)), (integer)((uinteger)Lhs << Rhs));
      PC += insSize;
      continue;
    }
    case sBLsr: {
      int32 insSize = 4;
      integer Lhs = integerVal(varble(operand(2)));
      uinteger Rhs = (uinteger)integerVal(varble(operand(3))) & 63u;

      evalMakeInteger(varble(operand(1)), (integer)((uinteger)Lhs >> Rhs));
      PC += insSize;
      continue;
    }
    case sBAsr: {
      int32 insSize = 4;
      integer Lhs = integerVal(varble(operand(2)));
      uinteger Rhs = (uinteger)integerVal(varble(operand(3))) & 63u;

      evalMakeInteger(varble(operand(1)), Lhs >> Rhs);
      PC += insSize;
      continue;
    }
    case sBNot: {
      int32 insSize = 3;
      integer Rhs = integerVal(varble(operand(2)));

      evalMakeInteger(varble(operand(1)), (integer)~(uinteger)Rhs);
      PC += insSize;
      continue;
    }
    case sFAdd: {
      int32 insSize = 4;
      double Lhs = floatVal(varble(operand(2)));
      double Rhs = floatVal(varble(operand(3)));

      evalMakeFloat(varble(operand(1)), Lhs + Rhs);
      PC += insSize;
      continue;
    }
    case sFSub: {
      int32 insSize = 4;
      double Lhs = floatVal(varble(operand(2)));
      double Rhs = floatVal(varble(operand(3)));

      evalMakeFloat(varble(operand(1)), Lhs - Rhs);
      PC += insSize;
      continue;
    }
    case sFMul: {
      int32 insSize = 4;
      double Lhs = floatVal(varble(operand(2)));
      double Rhs = floatVal(varble(operand(3)));

      evalMakeFloat(varble(operand(1)), Lhs * Rhs);
      PC += insSize;
      continue;
    }
    case sFMAdd: {
      int32 insSize = 5;
      double a = floatVal(varble(operand(2)));
      double b = floatVal(varble(operand(3)));
      double c = floatVal(varble(operand(4)));

      evalMakeFloat(varble(operand(1)), fma(a, b, c));
      PC += insSize;
      continue;
    }
    case sFDiv: {
      int32 insSize = 5;
      double Lhs = floatVal(varble(operand(3)));
      double Rhs = floatVal(varble(operand(4)));

      if (Rhs == 0) {
        termPo tokTerm = varble(operand(1));
        saveRegisters();
        RSLT = findAndUnwindTry(P, tokTerm, divZero);
        restoreRegisters();
        continue;
      }
      else {
        evalMakeFloat(varble(operand(2)), Lhs / Rhs);
      }
      PC += insSize;
      continue;
    }
    case sFMod: {
      int32 insSize = 5;
      double Lhs = floatVal(varble(operand(3)));
      double Rhs = floatVal(varble(operand(4)));

      if (Rhs == 0) {
        termPo tokTerm = varble(operand(1));
        saveRegisters();
        RSLT = findAndUnwindTry(P, tokTerm, divZero);
        restoreRegisters();
        continue;
      }
      else {
        evalMakeFloat(varble(operand(2)), fmod(Lhs, Rhs));
      }
      PC += insSize;
      continue;
    }
    case sFAbs: {
      int32 insSize = 3;
      double Rhs = floatVal(varble(operand(2)));

      evalMakeFloat(varble(operand(1)), fabs(Rhs));
      PC += insSize;
      continue;
    }
    case sFEq: {
      int32 insSize = 4;
      double Lhs = floatVal(varble(operand(2)));
      double Rhs = floatVal(varble(operand(3)));

      varble(operand(1)) = (Lhs == Rhs ? trueEnum : falseEnum);
      PC += insSize;
      continue;
    }
    case sFLt: {
      int32 insSize = 4;
      double Lhs = floatVal(varble(operand(2)));
      double Rhs = floatVal(varble(operand(3)));

      varble(operand(1)) = (Lhs < Rhs ? trueEnum : falseEnum);
      PC += insSize;
      continue;
    }
    case sFGe: {
      int32 insSize = 4;
      double Lhs = floatVal(varble(operand(2)));
      double Rhs = floatVal(varble(operand(3)));

      varble(operand(1)) = (Lhs >= Rhs ? trueEnum : falseEnum);
      PC += insSize;
      continue;
    }
    case sAlloc: {
      int32 insSize = 4;
      /* heap allocate term */
      labelPo lbl = C_LBL(getConstant(operand(1)));
      int32 arity = lblArity(lbl);

      checkAlloc(NormalCellCount(arity));
      normalPo cl = allocateStruct(lbl); /* allocate a closure on the heap */
      for (int32 ix = 0; ix < arity; ix++)
        cl->args[ix] = varble(operand(ix+4)); /* fill in free variables by getting from locals */
      varble(operand(2)) = (termPo)cl;        /* put the structure back on the stack */
      PC += arity + 4;
      continue;
    }
    case sClosure: {
      /* heap allocate closure */
      checkAlloc(ClosureCellCount);
      int32 insSize = 4;
      labelPo lbl = C_LBL(getConstant(operand(1)));
      if (!labelDefined(lbl)) {
        logMsg(logFile, "label %A not defined", lbl);
        bail();
      }
      closurePo cl = newClosure(lbl, varble(operand(3)));
      varble(operand(2)) = (termPo)cl; /* put the structure back on the stack */
      PC += insSize;
      continue;
    }
    case sFiber: {
      int32 insSize = 3;
      termPo fiberLambda = varble(operand(2));
      saveRegisters();
      stackPo child = newStack(P, False, fiberLambda);
      restoreRegisters();
      varble(operand(1)) = (termPo)child;
      PC += insSize;
      continue;
    }
    case sSuspend: {
      // Suspend identified fiber.
      int32 insSize = 3;
      stackPo stack = C_STACK(varble(operand(1)));
      termPo event = varble(operand(2));

      if (stackState(stack) != active) {
        logMsg(logFile, "tried to suspend %s fiber %T", stackStateName(stackState(stack)), stack);
        bail();
      }
      else {
        PC += insSize;
        saveRegisters();
        detachStack(P, stack);
        restoreRegisters();
        RSLT = event;
        continue;
      }
    }
    case sResume: {
      int32 insSize = 3;
      stackPo stack = C_STACK(varble(operand(1)));
      termPo event = varble(operand(2));

      if (stackState(stack) != suspended) {
        logMsg(logFile, "tried to resume %s stack %T", stackStateName(stackState(stack)), stack);
        bail();
      }
      else {
        PC += insSize;
        saveRegisters();
        attachStack(P, stack);
        restoreRegisters();
        RSLT = event;
        continue;
      }
    }
    case sUnderflow: {
      saveRegisters(); // Seal off the current stack
      assert(stackState(STK) == active);
      P->stk = dropStack(STK);
      restoreRegisters();
      continue;
    }
    case sLine: {
      int32 insSize = 2;
      if (lineDebugging > generalTracing) {
        termPo loc = getConstant(operand(1));
        PC += insSize; // We aim to continue at the next instruction
        saveRegisters();
        lineDebug(P, loc);
        restoreRegisters();
        continue;
      }
      else {
        PC += insSize;
        continue;
      }
    }
    case sdBug: {
      int32 insSize = 2;
      if (lineDebugging > noTracing) {
        termPo loc = getConstant(operand(1));
        PC += insSize; // We aim to continue at the next instruction
        saveRegisters();
        enterDebugger(P, loc);
        restoreRegisters();
        continue;
      }
      else {
        PC += insSize;
        continue;
      }
    }
    case sBind: {
      int32 insSize = 4;
      if (lineDebugging > generalTracing) {
        termPo vrNm = getConstant(operand(1));
        termPo loc = getConstant(operand(2));
        PC += insSize; // We aim to continue at the next instruction
        saveRegisters();
        bindDebug(P, vrNm, loc, varble(operand(3)));
        restoreRegisters();
        continue;
      }
      else {
        PC += insSize;
        continue;
      }
    }
    default:
      syserr("Illegal instruction");
    }
    syserr("PC case issues");
  }
}

#ifndef NOJIT
// Directly enter jitted code
ValueReturn exec(enginePo P) {
  stackPo STK = P->stk;
  register methodPo PROG = STK->prog;

#ifdef TRACEJIT
  if (traceJit) {
    logMsg(logFile, "entering jitted code %T", PROG);
  }
#endif

  return invokeJitMethod(P, PROG);
}
#endif
