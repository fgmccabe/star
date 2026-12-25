//
// Created by Francis McCabe on 7/26/18.
//

#include <stdlib.h>
#include <globals.h>

#include "analyseP.h"
#include "constants.h"
#include "debugP.h"
#include "verifyP.h"
#include "arith.h"
#include "escapeP.h"
#include "stackP.h"
#include "char.h"
#include "disass.h"
#include "Headers/code.h"

logical enableVerify = True;          // True if we verify code as it is loaded
tracingLevel traceVerify = noTracing; // Set if tracing code verification

#define operand(i) (code[pc+(i)].op.ltrl)

typedef struct {
  logical inited; //  True if cell has real value
  logical read;   //  Has this cell been read?
  int32 pc;
} Var, *varPo;

typedef struct verify_context_* verifyCtxPo;

typedef struct verify_context_ {
  methodPo mtd;
  int32 from;
  int32 limit;
  int32* maxArgCnt;
  int32 resltCnt;
  varPo locals;
  int32 lclCount;
  int32 argPnt;
  int32 entryTryDepth;
  int32 activeTryDepth;
  int32* tryTokens;
  logical isTryBody;
  logical isLoop;
  int32 loopArity;
  verifyCtxPo parent;
  char* errorMsg;
  long msgLen;
} VerifyContext;

static retCode verifyError(verifyCtxPo ctx, char* msg, ...);
static retCode verifyBlock(int32 from,
                           int32 pc,
                           int32 limit,
                           verifyCtxPo verifyCtx,
                           int32 resltCnt,
                           logical isTryBody);
static retCode verifyBlockEx(int32 from,
                             int32 pc,
                             int32 limit,
                             verifyCtxPo verifyCtx,
                             int32 resltCnt,
                             logical isTryBody,
                             logical isLoop,
                             int32 loopArity);

retCode verifyMethod(methodPo mtd, char* errorMsg, long msgLen) {
  if (traceVerify > noTracing)
    showMethodCode(logFile, "Verify", mtd);

  int32 lclCnt = lclCount(mtd) + mtdArity(mtd);
  Var locals[lclCnt];
  int32 argPnt = lclCount(mtd);
  int32 maxArgCnt = 0;
  int32 tryTokens[mtdTryDepth(mtd) + 1];

  VerifyContext mtdCtx = {
    .errorMsg = errorMsg, .msgLen = msgLen,
    .mtd = mtd, .from = 0, .limit = codeSize(mtd),
    .parent = Null,
    .maxArgCnt = &maxArgCnt,
    .locals = locals,
    .lclCount = lclCnt,
    .argPnt = argPnt,
    .entryTryDepth = 0,
    .activeTryDepth = 0,
    .tryTokens = tryTokens,
    .isTryBody = False,
    .resltCnt = 0
  };

  if (argPnt < 0 || argPnt > lclCnt)
    return verifyError(&mtdCtx, "invalid argPnt: %d", argPnt);

  for (int32 ix = 0; ix < lclCnt; ix++) {
    locals[ix].inited = False;
    locals[ix].read = False;
    locals[ix].pc = -1;
  }

  for (int32 ax = 0; ax < mtdArity(mtd); ax++) {
    locals[ax + argPnt].inited = True;
    locals[ax + argPnt].pc = 0;
  }

  return verifyBlock(0, 0, codeSize(mtd), &mtdCtx, 0, False);
}

static retCode checkBreak(verifyCtxPo ctx, int32 pc, int32 tgt, int32 returnCount) {
  verifyCtxPo tgtCtx = ctx;

  while (tgtCtx != Null && tgtCtx->from != tgt) {
    tgtCtx = tgtCtx->parent;
  }

  if (tgtCtx != Null) {
    if (tgtCtx->isTryBody)
      return verifyError(ctx, ".%d: cannot break to Try block at %d", pc, tgt);
    if (tgtCtx->isLoop)
      return verifyError(ctx, ".%d: cannot break to Loop block at %d", pc, tgt);
    if (returnCount != tgtCtx->resltCnt)
      return verifyError(tgtCtx, ".%d: exiting block incorrect number of returns (%d actual  vs %d expected)", pc,
                         returnCount, tgtCtx->resltCnt);
    if (ctx->activeTryDepth != tgtCtx->entryTryDepth)
      return verifyError(ctx, ".%d: exiting block with mismatched try depth (%d actual vs %d expected)", pc,
                         ctx->activeTryDepth, tgtCtx->entryTryDepth);
  }
  else
    return verifyError(ctx, ".%d: break target not found", pc);

  return Ok;
}

static logical isLastPC(int32 pc, int32 limit) {
  return pc >= limit;
}

static logical validLocal(verifyCtxPo ctx, int32 vrNo) {
  return vrNo + ctx->argPnt >= 0 && vrNo < ctx->lclCount - ctx->argPnt;
}

static logical initedLocal(verifyCtxPo ctx, int32 vrNo) {
  return validLocal(ctx, vrNo) && ctx->locals[ctx->argPnt + vrNo].inited;
}

static void initLocal(verifyCtxPo ctx, int32 pc, int32 vrNo) {
  ctx->locals[ctx->argPnt + vrNo].inited = True;
  ctx->locals[ctx->argPnt + vrNo].pc = pc;
}

static logical validTarget(verifyCtxPo ctx, int32 vrNo) {
  return validLocal(ctx, vrNo) && !initedLocal(ctx, vrNo);
}

static int32 localInitedPC(verifyCtxPo ctx, int32 vrNo) {
  return validLocal(ctx, vrNo) ? ctx->locals[ctx->argPnt + vrNo].pc : -1;
}

retCode verifyBlock(int32 from, int32 pc, int32 limit, verifyCtxPo verifyCtx, int32 resltCnt, logical isTryBody) {
  return verifyBlockEx(from, pc, limit, verifyCtx, resltCnt, isTryBody, False, 0);
}

static retCode verifyBlockEx(int32 from, int32 pc, int32 limit, verifyCtxPo verifyCtx, int32 resltCnt,
                             logical isTryBody, logical isLoop, int32 loopArity) {
  ssaInsPo code = verifyCtx->mtd->instructions;

  int32 startTryDepth = verifyCtx->activeTryDepth + (isTryBody ? 1 : 0);
  VerifyContext ctx = {
    .errorMsg = verifyCtx->errorMsg, .msgLen = verifyCtx->msgLen,
    .mtd = verifyCtx->mtd,
    .from = from,
    .limit = limit,
    .parent = verifyCtx,
    .argPnt = verifyCtx->argPnt,
    .maxArgCnt = verifyCtx->maxArgCnt,
    .resltCnt = resltCnt,
    .locals = verifyCtx->locals,
    .lclCount = verifyCtx->lclCount,
    .entryTryDepth = startTryDepth,
    .activeTryDepth = startTryDepth,
    .tryTokens = verifyCtx->tryTokens,
    .isTryBody = isTryBody,
    .isLoop = isLoop,
    .loopArity = loopArity,
  };

  while (pc < limit) {
    if (traceVerify > generalTracing) {
      showIns(logFile, ctx.mtd, Null, &code[pc]);
      outMsg(logFile, "\n%_");
    }

    switch (code[pc].op.op) {
    case sHalt: {
      if (!isLastPC(pc + 2, limit))
        return verifyError(&ctx, ".%d: Halt should be last instruction in block", pc);

      if (!initedLocal(&ctx, operand(1)))
        return verifyError(&ctx, ".%d: var %d not initialized", pc, operand(1));
      return Ok;
    }
    case sAbort: {
      int32 constant = operand(1);
      if (!isDefinedConstant(constant))
        return verifyError(&ctx, ".%d: invalid constant number: %d ", pc, constant);

      if (!isLastPC(pc + 3, limit))
        return verifyError(&ctx, ".%d: Abort should be last instruction in block", pc);
      else {
        int32 srcVr = operand(2);
        if (!initedLocal(&ctx, srcVr))
          return verifyError(&ctx, ".%d: var %d not initialized", pc, srcVr);
        return Ok;
      }
    }
    case sCall: {
      int32 constant = operand(1);
      if (!isDefinedConstant(constant))
        return verifyError(&ctx, ".%d: invalid constant number: %d ", pc, constant);

      termPo lit = getConstant(constant);
      if (!isALabel(lit))
        return verifyError(&ctx, ".%d: invalid call label: %t", pc, lit);

      int32 arity = lblArity(C_LBL(lit));
      int32 argCnt = operand(2);

      if (argCnt != arity)
        return verifyError(&ctx, ".%d: argument count mismatch", pc);

      for (int32 ix = 0; ix < arity; ix++) {
        int32 argVr = code[pc + 3 + ix].op.ltrl;
        if (!initedLocal(&ctx, argVr))
          return verifyError(&ctx, ".%d: argument %d (local %d) not initialized", pc, ix, argVr);
      }

      if (*ctx.maxArgCnt <= argCnt)
        *ctx.maxArgCnt = argCnt;

      int32 insSize = argCnt + 3;

      if (isLastPC(pc + insSize, limit))
        return verifyError(&ctx, ".%d: Call should not be last instruction in block", pc);
      pc += insSize;
      continue;
    }
    case sRSP: {
      int32 insWidth = 2;
      int32 nextPc = pc + insWidth;
      int32 callRsltVr = operand(1);
      if (!validLocal(&ctx, callRsltVr))
        return verifyError(&ctx, ".%d: result variable %d not valid", pc, callRsltVr);
      if (!validTarget(&ctx, callRsltVr))
        return verifyError(&ctx, "%d: result variable %d already assigned at %d", pc, callRsltVr,
                           localInitedPC(&ctx, callRsltVr));
      initLocal(&ctx, pc, callRsltVr);
      if (isLastPC(nextPc, limit))
        return verifyError(&ctx, ".%d: RSP should not be last instruction in block", pc);
      pc = nextPc;
      continue;
    }
    case sTCall: {
      if (ctx.activeTryDepth > 0)
        return verifyError(&ctx, ".%d: TCall not allowed inside Try block", pc);
      int32 constant = operand(1);
      if (!isDefinedConstant(constant))
        return verifyError(&ctx, ".%d: invalid constant number: %d ", pc, constant);

      termPo lit = getConstant(constant);
      if (!isALabel(lit))
        return verifyError(&ctx, ".%d: invalid call label: %t", pc, lit);

      int32 arity = lblArity(C_LBL(lit));
      int32 argCnt = operand(2);
      int32 insWidth = arity + 3;

      if (argCnt != arity)
        return verifyError(&ctx, ".%d: argument count mismatch", pc);

      for (int32 ix = 0; ix < arity; ix++) {
        int32 argVr = code[pc + 3 + ix].op.ltrl;
        if (!initedLocal(&ctx, argVr))
          return verifyError(&ctx, ".%d: argument %d (local %d) not initialized", pc, ix, argVr);
      }

      if (*ctx.maxArgCnt <= argCnt)
        *ctx.maxArgCnt = argCnt;

      if (!isLastPC(pc + insWidth, limit))
        return verifyError(&ctx, ".%d: TCall should be last instruction in block", pc);

      return Ok;
    }
    case sOCall: {
      int32 lamVr = operand(1);
      int32 arity = operand(2);
      int32 insSize = arity + 3;

      if (!initedLocal(&ctx, lamVr))
        return verifyError(&ctx, ".%d: lambda var %d not initialized", pc, lamVr);

      for (int32 ix = 0; ix < arity; ix++) {
        int32 argVr = code[pc + 3 + ix].op.ltrl;
        if (!initedLocal(&ctx, argVr))
          return verifyError(&ctx, ".%d: argument %d (local %d) not initialized", pc, ix, argVr);
      }

      if (*ctx.maxArgCnt < arity)
        *ctx.maxArgCnt = arity;

      if (isLastPC(pc + insSize, limit))
        return verifyError(&ctx, ".%d: OCall should not be last instruction in block", pc);
      pc += insSize;
      continue;
    }
    case sTOCall: {
      if (ctx.activeTryDepth > 0)
        return verifyError(&ctx, ".%d: TOCall not allowed inside Try block", pc);
      int32 lamVr = operand(1);
      int32 arity = operand(2);
      int32 insWidth = arity + 3;

      if (!initedLocal(&ctx, lamVr))
        return verifyError(&ctx, ".%d: lambda var %d not initialized", pc, lamVr);

      for (int32 ix = 0; ix < arity; ix++) {
        int32 argVr = code[pc + 3 + ix].op.ltrl;
        if (!initedLocal(&ctx, argVr))
          return verifyError(&ctx, ".%d: argument %d (local %d) not initialized", pc, ix, argVr);
      }

      if (*ctx.maxArgCnt < arity)
        *ctx.maxArgCnt = arity;

      if (!isLastPC(pc + insWidth, limit))
        return verifyError(&ctx, ".%d: TOCall should be last instruction in block", pc);
      return Ok;
    }
    case sEscape: {
      int32 escNo = operand(1);
      escapePo esc = getEscape(escNo);

      if (esc == Null)
        return verifyError(&ctx, ".%d: invalid escape code: %d", pc, escNo);
      int32 dstVr = operand(2);
      int32 arity = escapeArity(esc);
      if (arity != operand(3))
        return verifyError(&ctx, ".%d: invalid number of arguments: %d (expected %d)", pc, operand(3), arity);

      int32 insWidth = arity + 4;

      for (int32 ix = 0; ix < arity; ix++) {
        int32 argVr = code[pc + 4 + ix].op.ltrl;
        if (!initedLocal(&ctx, argVr))
          return verifyError(&ctx, ".%d: argument %d (local %d) not initialized", pc, ix, argVr);
      }

      if (!validLocal(&ctx, dstVr))
        return verifyError(&ctx, ".%d: result variable %d not valid", pc, dstVr);
      if (!validTarget(&ctx, dstVr))
        return verifyError(&ctx, "%d: result variable %d already assigned at %d", pc, dstVr,
                           localInitedPC(&ctx, dstVr));
      initLocal(&ctx, pc, dstVr);

      if (isLastPC(pc + insWidth, limit))
        return verifyError(&ctx, ".%d: Escape should not be last instruction in block", pc);
      pc += insWidth;
      continue;
    }
    case sEscapeX: {
      int32 escNo = operand(1);
      escapePo esc = getEscape(escNo);

      if (esc == Null)
        return verifyError(&ctx, ".%d: invalid escape code: %d", pc, escNo);
      int32 tokVr = operand(2);
      if (!initedLocal(&ctx, tokVr))
        return verifyError(&ctx, ".%d: try token var %d not inited", pc, tokVr);
      int32 dstVr = operand(3);
      int32 arity = escapeArity(esc);
      if (arity != operand(4))
        return verifyError(&ctx, ".%d: invalid number of arguments: %d (expected %d)", pc, operand(4), arity);

      int32 insWidth = arity + 5;

      for (int32 ix = 0; ix < arity; ix++) {
        int32 argVr = code[pc + 5 + ix].op.ltrl;
        if (!initedLocal(&ctx, argVr))
          return verifyError(&ctx, ".%d: argument %d (local %d) not initialized", pc, ix, argVr);
      }

      if (!validLocal(&ctx, dstVr))
        return verifyError(&ctx, ".%d: result variable %d not valid", pc, dstVr);
      if (!validTarget(&ctx, dstVr))
        return verifyError(&ctx, "%d: result variable %d already assigned at %d", pc, dstVr,
                           localInitedPC(&ctx, dstVr));
      initLocal(&ctx, pc, dstVr);

      if (isLastPC(pc + insWidth, limit))
        return verifyError(&ctx, ".%d: EscapeX should not be last instruction in block", pc);
      pc += insWidth;
      continue;
    }
    case sEntry: {
      int32 insWidth = 3;
      // TODO: Check the arity/localcount
      int32 arity = operand(1);
      for (int32 ax = 0; ax < arity; ax++) {
        initLocal(&ctx,pc,ax);
      }
      if (arity!=mtdArity(verifyCtx->mtd))
        return verifyError(&ctx,".%d: var count %d does not match arity %d", pc, arity, mtdArity(verifyCtx->mtd));
      pc += insWidth;
      continue;
    }
    case sRet: {
      if (ctx.activeTryDepth > 0)
        return verifyError(&ctx, ".%d: Ret not allowed inside Try block", pc);
      int32 rtnVr = operand(1);
      int32 insWidth = 2;

      if (!initedLocal(&ctx, rtnVr))
        return verifyError(&ctx, ".%d: return var %d not initialized", pc, rtnVr);
      if (!isLastPC(pc + insWidth, limit))
        return verifyError(&ctx, ".%d: Ret should be last instruction in block", pc);
      return Ok;
    }
    case sThrow: {
      int32 insWidth = 3;
      if (!initedLocal(&ctx, operand(1)))
        return verifyError(&ctx, ".%d: try token var %d not inited", pc, operand(1));
      if (!initedLocal(&ctx, operand(2)))
        return verifyError(&ctx, ".%d: thrown value var %d not inited", pc, operand(2));
      if (!isLastPC(pc + insWidth, limit))
        return verifyError(&ctx, ".%d: Throw should be last instruction in block", pc);
      return Ok;
    }
    case sRtn: {
      if (ctx.activeTryDepth > 0)
        return verifyError(&ctx, ".%d: Rtn not allowed inside Try block", pc);
      int32 insWidth = 1;

      if (!isLastPC(pc + insWidth, limit))
        return verifyError(&ctx, ".%d: Ret/XRet should be last instruction in block", pc);
      return Ok;
    }
    case sBlock: {
      int32 arity = operand(1);
      int32 blockLen = operand(arity+2);
      int32 nextPc = pc + blockLen;

      for (int32 ix = 0; ix < arity; ix++) {
        int32 argVr = operand(ix+2);
        if (!validLocal(&ctx, argVr))
          return verifyError(&ctx, ".%d: result variable[%d] %d not valid", pc, ix, argVr);
        if (initedLocal(&ctx, argVr)) {
          return verifyError(&ctx, ".%d: result variable[%d] %d already used, last written at %d", pc, ix, argVr,
                             localInitedPC(&ctx, argVr));
        }
      }

      if (blockLen < arity + 3 || nextPc > limit)
        return verifyError(&ctx, "%d: valof block length: %d out of bounds", pc, blockLen);

      if (verifyBlock(pc, pc + arity + 3, nextPc, &ctx, arity, False) == Ok) {
        for (int32 ix = 0; ix < arity; ix++) {
          int32 argVr = operand(ix+2);
          initLocal(&ctx, pc, argVr);
        }

        pc = nextPc;
        continue;
      }
      return Error;
    }
    case sTry: {
      int32 errSlot = operand(1);
      int32 tokVr = operand(2);
      int32 blockLen = operand(3);
      int32 nextPc = pc + blockLen;

      if (!validLocal(&ctx, errSlot))
        return verifyError(&ctx, ".%d: error variable %d not valid", pc, errSlot);
      if (initedLocal(&ctx, errSlot))
        return verifyError(&ctx, ".%d: error variable %d already used, last written at %d", pc, errSlot,
                           localInitedPC(&ctx, errSlot));
      if (!validLocal(&ctx, tokVr))
        return verifyError(&ctx, ".%d: token variable %d not valid", pc, tokVr);
      if (!validTarget(&ctx, tokVr))
        return verifyError(&ctx, ".%d: token variable %d already inited", pc, tokVr);

      if (blockLen < 4 || nextPc >= limit)
        return verifyError(&ctx, "%d: try block length: %d out of bounds", pc, blockLen);

      if (ctx.activeTryDepth >= mtdTryDepth(ctx.mtd))
        return verifyError(&ctx, ".%d: try nesting exceeds method tryDepth %d", pc, mtdTryDepth(ctx.mtd));

      initLocal(&ctx, pc, tokVr);

      // errSlot is initialized by RSP(errSlot) at nextPc, not by Try itself.
      int32 prevTok = ctx.tryTokens[ctx.activeTryDepth];
      ctx.tryTokens[ctx.activeTryDepth] = tokVr;
      retCode tryRet = verifyBlock(pc, pc + 4, nextPc, &ctx, 0, True);
      ctx.tryTokens[ctx.activeTryDepth] = prevTok;
      if (tryRet == Ok) {
        pc = nextPc;
        continue;
      }
      return Error;
    }
    case sBreak: {
      if (checkBreak(&ctx, pc, pc + operand(1), 0) != Ok)
        return Error;
      int32 insSize = 2;
      if (!isLastPC(pc + insSize, limit))
        return verifyError(&ctx, ".%d: Break should be last instruction in block", pc);
      return Ok;
    }
    case sLoop: {
      if (pc + 4 > limit)
        return verifyError(&ctx, ".%d: Loop instruction truncated", pc);
      int32 arity = operand(1);
      if (arity < 0 || arity > (limit - pc - 4) / 2)
        return verifyError(&ctx, ".%d: Loop arity %d out of bounds", pc, arity);
      int32 initArity = operand(arity + 2);
      if (initArity != arity)
        return verifyError(&ctx, ".%d: Loop init arity mismatch (%d vs %d)", pc, initArity, arity);
      int32 blockLen = operand(2 * arity + 3);
      int32 nextPc = pc + blockLen;

      if (blockLen < 2 * arity + 4 || nextPc > limit)
        return verifyError(&ctx, ".%d: Loop block length %d out of bounds", pc, blockLen);

      for (int32 ix = 0; ix < arity; ix++) {
        int32 initVr = operand(arity + 3 + ix);
        if (!initedLocal(&ctx, initVr))
          return verifyError(&ctx, ".%d: Loop init var[%d] %d not initialized", pc, ix, initVr);
      }
      for (int32 ix = 0; ix < arity; ix++) {
        int32 phiVr = operand(2 + ix);
        if (!validLocal(&ctx, phiVr))
          return verifyError(&ctx, ".%d: Loop phi var[%d] %d not valid", pc, ix, phiVr);
        if (initedLocal(&ctx, phiVr))
          return verifyError(&ctx, ".%d: Loop phi var[%d] %d already used, last written at %d", pc, ix, phiVr,
                             localInitedPC(&ctx, phiVr));
        initLocal(&ctx, pc, phiVr);
      }

      if (verifyBlockEx(pc, pc + 2 * arity + 4, nextPc, &ctx, 0, False, True, arity) == Ok) {
        pc = nextPc;
        continue;
      }
      return Error;
    }
    case sLoopCont: {
      if (pc + 3 > limit)
        return verifyError(&ctx, ".%d: LoopCont instruction truncated", pc);
      int32 tgt = pc + operand(1);
      int32 arity = operand(2);
      if (arity < 0 || arity > limit - pc - 3)
        return verifyError(&ctx, ".%d: LoopCont arity %d out of bounds", pc, arity);
      verifyCtxPo tgtCtx = &ctx;
      while (tgtCtx != Null && tgtCtx->from != tgt)
        tgtCtx = tgtCtx->parent;
      if (tgtCtx == Null || !tgtCtx->isLoop)
        return verifyError(&ctx, ".%d: LoopCont target %d is not an enclosing Loop", pc, tgt);
      if (arity != tgtCtx->loopArity)
        return verifyError(&ctx, ".%d: LoopCont arity mismatch (%d vs %d)", pc, arity, tgtCtx->loopArity);
      if (ctx.activeTryDepth != tgtCtx->entryTryDepth)
        return verifyError(&ctx, ".%d: LoopCont try depth mismatch (%d vs %d)", pc, ctx.activeTryDepth,
                           tgtCtx->entryTryDepth);
      for (int32 ix = 0; ix < arity; ix++) {
        int32 argVr = operand(3 + ix);
        if (!initedLocal(&ctx, argVr))
          return verifyError(&ctx, ".%d: LoopCont arg[%d] (local %d) not initialized", pc, ix, argVr);
      }
      int32 insSize = arity + 3;
      if (!isLastPC(pc + insSize, limit))
        return verifyError(&ctx, ".%d: LoopCont should be last instruction in block", pc);
      return Ok;
    }
    case sResult: {
      int32 arity = operand(2);
      int32 insSize = arity + 3;

      if (checkBreak(&ctx, pc, pc + operand(1), arity) != Ok)
        return Error;

      for (int32 ix = 0; ix < arity; ix++) {
        int32 argVr = code[pc + 3 + ix].op.ltrl;
        if (!initedLocal(&ctx, argVr))
          return verifyError(&ctx, ".%d: argument %d (local %d) not initialized", pc, ix, argVr);
      }

      if (!isLastPC(pc + insSize, limit))
        return verifyError(&ctx, ".%d: Result should be last instruction in block", pc);

      return Ok;
    }
    case sPopTry: {
      int32 insSize = 2;
      int32 tokVr = operand(1);

      if (!initedLocal(&ctx, tokVr))
        return verifyError(&ctx, ".%d: try token var %d not inited", pc, tokVr);

      int32 foundIx = -1;
      for (int32 ix = ctx.activeTryDepth - 1; ix >= 0; ix--) {
        if (ctx.tryTokens[ix] == tokVr) {
          foundIx = ix;
          break;
        }
      }
      if (foundIx < 0)
        return verifyError(&ctx, ".%d: try token var %d is not an active local try frame", pc, tokVr);

      ctx.activeTryDepth = foundIx;
      // Not a block terminator - the try's own Result/Break still follows.
      pc += insSize;
      continue;
    }
    case sCLbl: {
      int32 insSize = 4;
      int32 srcVr = operand(3);

      int32 constant = operand(1);
      if (!isDefinedConstant(constant))
        return verifyError(&ctx, ".%d: invalid constant number: %d ", pc, constant);

      termPo lit = getConstant(constant);
      if (!isALabel(lit))
        return verifyError(&ctx, ".%d: invalid label: %t", pc, lit);

      if (checkBreak(&ctx, pc, pc + operand(2), 0) != Ok)
        return Error;

      if (!initedLocal(&ctx, srcVr))
        return verifyError(&ctx, ".%d: var %d not initialized", pc, srcVr);

      pc += insSize;
      continue;
    }
    case sCInt: {
      int32 insSize = 4;
      int32 cmpVr = operand(3);

      int32 constant = operand(1);
      if (!isDefinedConstant(constant))
        return verifyError(&ctx, ".%d: invalid constant number: %d ", pc, constant);

      termPo lit = getConstant(constant);
      assert(lit != Null);
      if (!isInteger(lit))
        return verifyError(&ctx, ".%d: invalid constant: %t", pc, lit);

      if (checkBreak(&ctx, pc, pc + operand(2), 0) != Ok)
        return Error;

      if (!initedLocal(&ctx, cmpVr))
        return verifyError(&ctx, ".%d: var %d not initialized", pc, cmpVr);

      pc += insSize;
      continue;
    }
    case sCFlt: {
      int32 insSize = 4;
      int32 cmpVr = operand(3);

      int32 constant = operand(1);
      if (!isDefinedConstant(constant))
        return verifyError(&ctx, ".%d: invalid constant number: %d ", pc, constant);

      termPo lit = getConstant(constant);
      assert(lit != Null);
      if (!isFloat(lit))
        return verifyError(&ctx, ".%d: invalid constant: %t", pc, lit);

      if (checkBreak(&ctx, pc, pc + operand(2), 0) != Ok)
        return Error;

      if (!initedLocal(&ctx, cmpVr))
        return verifyError(&ctx, ".%d: var %d not initialized", pc, cmpVr);

      pc += insSize;
      continue;
    }
    case sCChar: {
      int32 insSize = 4;
      int32 cmpVr = operand(3);

      int32 constant = operand(1);
      if (!isDefinedConstant(constant))
        return verifyError(&ctx, ".%d: invalid constant number: %d ", pc, constant);

      termPo lit = getConstant(constant);
      assert(lit != Null);
      if (!isChar(lit))
        return verifyError(&ctx, ".%d: invalid constant: %t", pc, lit);

      if (checkBreak(&ctx, pc, pc + operand(2), 0) != Ok)
        return Error;

      if (!initedLocal(&ctx, cmpVr))
        return verifyError(&ctx, ".%d: var %d not initialized", pc, cmpVr);

      pc += insSize;
      continue;
    }
    case sCLit: {
      int32 insSize = 4;
      int32 cmpVr = operand(3);

      int32 constant = operand(1);
      if (!isDefinedConstant(constant))
        return verifyError(&ctx, ".%d: invalid constant number: %d ", pc, constant);

      if (checkBreak(&ctx, pc, pc + operand(2), 0) != Ok)
        return Error;

      if (!initedLocal(&ctx, cmpVr))
        return verifyError(&ctx, ".%d: var %d not initialized", pc, cmpVr);

      pc += insSize;
      continue;
    }
    case sICase:
    case sCase:
    case sIxCase: {
      int32 gvVr = operand(1);
      int32 insSize = 3;
      int32 caseCount = (operand(2) - insSize) / 2;

      if (!initedLocal(&ctx, gvVr))
        return verifyError(&ctx, ".%d: case governing var %d not initialized", pc, gvVr);

      pc += insSize;

      for (int32 ix = 0; ix < caseCount; ix++) {
        if (traceVerify > generalTracing) {
          showIns(logFile, ctx.mtd, Null, &code[pc]);
          outMsg(logFile, "\n%_");
        }
        switch (code[pc].op.op) {
        case sBreak:
          if (checkBreak(&ctx, pc, pc + operand(1), 0) != Ok)
            return Error;
          pc += 2;
          continue;
        default:
          return verifyError(&ctx, ".%d: invalid case instruction", pc);
        }
      }
      if (!isLastPC(pc, limit))
        return verifyError(&ctx, ".%d: Case should be last instruction in block", pc);
      return Ok;
    }
    case sMC: {
      int32 insSize = 3;
      int32 nextPc = pc + insSize;
      int32 tgtVr = operand(1);
      int32 constant = operand(2);
      if (!isDefinedConstant(constant))
        return verifyError(&ctx, ".%d: invalid constant number: %d ", pc, constant);

      termPo lit = getConstant(constant);
      assert(lit != Null);

      if (!validLocal(&ctx, tgtVr))
        return verifyError(&ctx, ".%d: result var %d not valid", pc, tgtVr);
      if (!validTarget(&ctx, tgtVr))
        return verifyError(&ctx, "%d: result var %d already initialized at %d", pc, tgtVr, localInitedPC(&ctx, tgtVr));

      initLocal(&ctx, pc, tgtVr);
      pc = nextPc;
      continue;
    }
    case sMv: {
      int32 insSize = 3;
      int32 nextPc = pc + insSize;
      int32 tgtVr = operand(1);
      int32 srcVr = operand(2);
      if (!initedLocal(&ctx, srcVr))
        return verifyError(&ctx, ".%d: source var %d not inited", pc, srcVr);

      if (!validLocal(&ctx, tgtVr))
        return verifyError(&ctx, ".%d: result var %d not valid", pc, tgtVr);
      if (!validTarget(&ctx, tgtVr))
        return verifyError(&ctx, "%d: result var %d already assigned at %d", pc, tgtVr, localInitedPC(&ctx, tgtVr));

      initLocal(&ctx, pc, tgtVr);
      pc = nextPc;
      continue;
    }
    case sLG: {
      int32 insSize = 2;
      int32 glbNo = operand(1);

      globalPo glb = findGlobalVar(glbNo);
      if (glb == Null)
        return verifyError(&ctx, ".%d unknown global variable: %d", pc, glbNo);

      pc += insSize;
      continue;
    }
    case sSG: {
      int32 insSize = 3;
      int32 glbNo = operand(1);
      int32 srcVr = operand(2);

      globalPo glb = findGlobalVar(glbNo);
      if (glb == Null)
        return verifyError(&ctx, ".%d unknown global variable: %d", pc, glbNo);

      if (!initedLocal(&ctx, srcVr))
        return verifyError(&ctx, ".%d: source var %d not inited", pc, srcVr);

      pc += insSize;
      continue;
    }
    case sSav: {
      int32 insSize = 2;
      int32 nextPc = pc + insSize;
      int32 tgtVr = operand(1);

      if (!validTarget(&ctx, tgtVr))
        return verifyError(&ctx, "%d: result var %d not valid", pc, tgtVr);

      initLocal(&ctx, pc, tgtVr);
      pc = nextPc;
      continue;
    }
    case sTstSav: {
      int32 insSize = 3;
      int32 nextPc = pc + insSize;
      int32 tgtVr = operand(1);
      int32 srcVr = operand(2);
      if (!initedLocal(&ctx, srcVr))
        return verifyError(&ctx, ".%d: source var %d not inited", pc, srcVr);

      if (!validLocal(&ctx, tgtVr))
        return verifyError(&ctx, "%d: result variable %d not valid", pc, tgtVr);

      initLocal(&ctx, pc, tgtVr);
      pc = nextPc;
      continue;
    }
    case sLdSav: {
      int32 insSize = 4;
      int32 nextPc = pc + insSize;
      int32 tgtVr = operand(1);
      int32 srcVr = operand(3);
      if (!initedLocal(&ctx, srcVr))
        return verifyError(&ctx, ".%d: source var %d not inited", pc, srcVr);

      if (!validLocal(&ctx, tgtVr))
        return verifyError(&ctx, "%d: result variable %d not valid", pc, tgtVr);

      if (checkBreak(&ctx, pc, pc + operand(2), 0) != Ok)
        return Error;

      initLocal(&ctx, pc, tgtVr);
      pc = nextPc;
      continue;
    }
    case sStSav: {
      int32 insSize = 4;
      int32 nextPc = pc + insSize;
      int32 tgtVr = operand(1);
      int32 srcVr = operand(3);
      int32 vlVr = operand(2);
      if (!initedLocal(&ctx, srcVr))
        return verifyError(&ctx, ".%d: source var %d not inited", pc, srcVr);

      if (!initedLocal(&ctx, vlVr))
        return verifyError(&ctx, ".%d: source var %d not inited", pc, vlVr);

      if (!validLocal(&ctx, tgtVr))
        return verifyError(&ctx, "%d: result variable %d not valid", pc, tgtVr);

      initLocal(&ctx, pc, tgtVr);
      pc = nextPc;
      continue;
    }
    case sCell: {
      int32 insSize = 3;
      int32 nextPc = pc + insSize;
      int32 tgtVr = operand(1);
      int32 srcVr = operand(2);
      if (!initedLocal(&ctx, srcVr))
        return verifyError(&ctx, ".%d: source var %d not inited", pc, srcVr);

      if (!validTarget(&ctx, tgtVr))
        return verifyError(&ctx, "%d: result var %d not valid", pc, tgtVr);

      initLocal(&ctx, pc, tgtVr);
      pc = nextPc;
      continue;
    }
    case sGet: {
      int32 insSize = 3;
      int32 nextPc = pc + insSize;
      int32 tgtVr = operand(1);
      int32 srcVr = operand(2);
      if (!initedLocal(&ctx, srcVr))
        return verifyError(&ctx, ".%d: source var %d not inited", pc, srcVr);

      if (!validTarget(&ctx, tgtVr))
        return verifyError(&ctx, "%d: result var %d not valid", pc, tgtVr);

      initLocal(&ctx, pc, tgtVr);
      pc = nextPc;
      continue;
    }
    case sAssign: {
      int32 insSize = 3;
      int32 tgtVr = operand(1);
      int32 srcVr = operand(2);
      if (!initedLocal(&ctx, srcVr))
        return verifyError(&ctx, ".%d: source var %d not inited", pc, srcVr);

      if (!initedLocal(&ctx, tgtVr))
        return verifyError(&ctx, "%d: result variable %d not inited", pc, tgtVr);
      pc += insSize;
      continue;
    }
    case sNth: {
      int32 insSize = 4;
      int32 nextPc = pc + insSize;
      int32 tgtVr = operand(1);
      int32 srcVr = operand(3);
      if (!initedLocal(&ctx, srcVr))
        return verifyError(&ctx, ".%d: source var %d not inited", pc, srcVr);

      if (!validTarget(&ctx, tgtVr))
        return verifyError(&ctx, "%d: result var %d not valid", pc, tgtVr);

      initLocal(&ctx, pc, tgtVr);
      pc = nextPc;
      continue;
    }
    case sStNth: {
      int32 insSize = 4;
      int32 nextPc = pc + insSize;
      int32 tgtVr = operand(1);
      int32 srcVr = operand(3);
      if (!initedLocal(&ctx, srcVr))
        return verifyError(&ctx, ".%d: source var %d not inited", pc, srcVr);

      if (!initedLocal(&ctx, tgtVr))
        return verifyError(&ctx, "%d: result variable %d not inited", pc, tgtVr);

      initLocal(&ctx, pc, tgtVr);
      pc = nextPc;
      continue;
    }
    case sIAdd:
    case sISub:
    case sIMul: {
      int32 insSize = 4;
      int32 nextPc = pc + insSize;
      int32 tgtVr = operand(1);
      int32 srcVr1 = operand(2);
      int32 srcVr2 = operand(3);
      if (!initedLocal(&ctx, srcVr1))
        return verifyError(&ctx, ".%d: source var %d not inited", pc, srcVr1);
      if (!initedLocal(&ctx, srcVr2))
        return verifyError(&ctx, ".%d: source var %d not inited", pc, srcVr2);

      if (!validTarget(&ctx, tgtVr))
        return verifyError(&ctx, "%d: result variable %d already inited", pc, tgtVr);

      initLocal(&ctx, pc, tgtVr);
      pc = nextPc;
      continue;
    }
    case sIDiv:
    case sIMod: {
      int32 insSize = 5;
      int32 nextPc = pc + insSize;
      int32 tgtVr = operand(2);
      int32 srcVr1 = operand(3);
      int32 srcVr2 = operand(4);

      if (!initedLocal(&ctx, operand(1)))
        return verifyError(&ctx, ".%d: try token var %d not inited", pc, operand(1));

      if (!initedLocal(&ctx, srcVr1))
        return verifyError(&ctx, ".%d: source var %d not inited", pc, srcVr1);
      if (!initedLocal(&ctx, srcVr2))
        return verifyError(&ctx, ".%d: source var %d not inited", pc, srcVr2);

      if (!validTarget(&ctx, tgtVr))
        return verifyError(&ctx, "%d: result variable %d already inited", pc, tgtVr);

      initLocal(&ctx, pc, tgtVr);
      pc = nextPc;
      continue;
    }
    case sIAbs: {
      int32 insSize = 3;
      int32 nextPc = pc + insSize;
      int32 tgtVr = operand(1);
      int32 srcVr = operand(2);
      if (!initedLocal(&ctx, srcVr))
        return verifyError(&ctx, ".%d: source var %d not inited", pc, srcVr);

      if (!validTarget(&ctx, tgtVr))
        return verifyError(&ctx, "%d: result variable %d already inited", pc, tgtVr);

      initLocal(&ctx, pc, tgtVr);
      pc = nextPc;
      continue;
    }
    case sIEq:
    case sILt:
    case sIGe:
    case sCEq:
    case sCLt:
    case sCGe:
    case sBAnd:
    case sBOr:
    case sBXor:
    case sBLsl:
    case sBLsr:
    case sBAsr:
    case sFEq:
    case sFLt:
    case sFGe: {
      int32 insSize = 4;
      int32 nextPc = pc + insSize;
      int32 tgtVr = operand(1);
      int32 srcVr1 = operand(2);
      int32 srcVr2 = operand(3);
      if (!initedLocal(&ctx, srcVr1))
        return verifyError(&ctx, ".%d: source var %d not inited", pc, srcVr1);
      if (!initedLocal(&ctx, srcVr2))
        return verifyError(&ctx, ".%d: source var %d not inited", pc, srcVr2);

      if (!validTarget(&ctx, tgtVr))
        return verifyError(&ctx, "%d: result variable %d already inited", pc, tgtVr);

      initLocal(&ctx, pc, tgtVr);
      pc = nextPc;
      continue;
    }
    case sBNot: {
      int32 insSize = 3;
      int32 nextPc = pc + insSize;
      int32 tgtVr = operand(1);
      int32 srcVr = operand(2);
      if (!initedLocal(&ctx, srcVr))
        return verifyError(&ctx, ".%d: source var %d not inited", pc, srcVr);

      if (!validTarget(&ctx, tgtVr))
        return verifyError(&ctx, "%d: result variable %d already inited", pc, tgtVr);;

      initLocal(&ctx, pc, tgtVr);
      pc = nextPc;
      continue;
    }
    case sFAdd:
    case sFSub:
    case sFMul: {
      int32 insSize = 4;
      int32 nextPc = pc + insSize;
      int32 tgtVr = operand(1);
      int32 srcVr1 = operand(2);
      int32 srcVr2 = operand(3);
      if (!initedLocal(&ctx, srcVr1))
        return verifyError(&ctx, ".%d: source var %d not inited", pc, srcVr1);
      if (!initedLocal(&ctx, srcVr2))
        return verifyError(&ctx, ".%d: source var %d not inited", pc, srcVr2);

      if (!validTarget(&ctx, tgtVr))
        return verifyError(&ctx, "%d: result variable %d already inited", pc, tgtVr);

      initLocal(&ctx, pc, tgtVr);
      pc = nextPc;
      continue;
    }
    case sFMAdd: {
      int32 insSize = 5;
      int32 nextPc = pc + insSize;
      int32 tgtVr = operand(1);
      int32 srcVr1 = operand(2);
      int32 srcVr2 = operand(3);
      int32 srcVr3 = operand(4);
      if (!initedLocal(&ctx, srcVr1))
        return verifyError(&ctx, ".%d: source var %d not inited", pc, srcVr1);
      if (!initedLocal(&ctx, srcVr2))
        return verifyError(&ctx, ".%d: source var %d not inited", pc, srcVr2);
      if (!initedLocal(&ctx, srcVr3))
        return verifyError(&ctx, ".%d: source var %d not inited", pc, srcVr3);

      if (!validTarget(&ctx, tgtVr))
        return verifyError(&ctx, "%d: result variable %d already inited", pc, tgtVr);

      initLocal(&ctx, pc, tgtVr);
      pc = nextPc;
      continue;
    }
    case sFDiv:
    case sFMod: {
      int32 insSize = 5;
      int32 nextPc = pc + insSize;
      int32 tgtVr = operand(2);
      int32 srcVr1 = operand(3);
      int32 srcVr2 = operand(4);

      if (!initedLocal(&ctx, operand(1)))
        return verifyError(&ctx, ".%d: try token var %d not inited", pc, operand(1));

      if (!initedLocal(&ctx, srcVr1))
        return verifyError(&ctx, ".%d: source var %d not inited", pc, srcVr1);
      if (!initedLocal(&ctx, srcVr2))
        return verifyError(&ctx, ".%d: source var %d not inited", pc, srcVr2);

      if (!validTarget(&ctx, tgtVr))
        return verifyError(&ctx, "%d: result variable %d already inited", pc, tgtVr);

      initLocal(&ctx, pc, tgtVr);
      pc = nextPc;
      continue;
    }
    case sFAbs: {
      int32 insSize = 3;
      int32 nextPc = pc + insSize;
      int32 tgtVr = operand(1);
      int32 srcVr = operand(2);
      if (!initedLocal(&ctx, srcVr))
        return verifyError(&ctx, ".%d: source var %d not inited", pc, srcVr);

      if (!validTarget(&ctx, tgtVr))
        return verifyError(&ctx, "%d: result variable %d already inited", pc, tgtVr);

      initLocal(&ctx, pc, tgtVr);
      pc = nextPc;
      continue;
    }
    case sAlloc: {
      int32 insSize = 4;
      int32 constant = operand(1);
      if (!isDefinedConstant(constant))
        return verifyError(&ctx, ".%d: invalid constant number: %d ", pc, constant);

      termPo lit = getConstant(constant);
      if (!isALabel(lit))
        return verifyError(&ctx, ".%d: invalid alloc label: %t", pc, lit);

      int32 arity = lblArity(C_LBL(lit));
      int32 allocVr = operand(2);
      int32 argCnt = operand(3);
      int32 nextPc = pc + insSize + argCnt;

      if (argCnt != arity)
        return verifyError(&ctx, ".%d: argument count mismatch", pc);

      for (int32 ix = 0; ix < arity; ix++) {
        int32 argVr = code[pc + insSize + ix].op.ltrl;
        if (!initedLocal(&ctx, argVr))
          return verifyError(&ctx, ".%d: argument %d (local %d) not initialized", pc, ix, argVr);
      }

      if (*ctx.maxArgCnt <= argCnt)
        *ctx.maxArgCnt = argCnt;

      if (!validTarget(&ctx, allocVr))
        return verifyError(&ctx, "%d: result variable %d not valid", pc, allocVr);

      initLocal(&ctx, pc, allocVr);

      if (isLastPC(pc + argCnt + insSize, limit))
        return verifyError(&ctx, ".%d: Call should not be last instruction in block", pc);
      pc = nextPc;
      continue;
    }
    case sClosure: {
      int32 insSize = 4;
      int32 nextPc = pc + insSize;
      int32 constant = operand(1);
      if (!isDefinedConstant(constant))
        return verifyError(&ctx, ".%d: invalid constant number: %d ", pc, constant);

      termPo lit = getConstant(constant);
      if (!isALabel(lit))
        return verifyError(&ctx, ".%d: invalid alloc label: %t", pc, lit);

      int32 tgtVr = operand(2);
      int32 freeVr = operand(3);

      if (!initedLocal(&ctx, freeVr))
        return verifyError(&ctx, ".%d: source var %d not inited", pc, freeVr);

      if (!validTarget(&ctx, tgtVr))
        return verifyError(&ctx, "%d: result variable %d not valid", pc, tgtVr);

      initLocal(&ctx, pc, tgtVr);
      pc = nextPc;
      continue;
    }
    case sFiber: {
      int32 insSize = 3;
      int32 nextPc = pc + insSize;
      int32 tgtVr = operand(1);
      int32 srcVr = operand(2);
      if (!initedLocal(&ctx, srcVr))
        return verifyError(&ctx, ".%d: source var %d not inited", pc, srcVr);

      if (!validTarget(&ctx, tgtVr))
        return verifyError(&ctx, "%d: result variable %d not valid", pc, tgtVr);

      initLocal(&ctx, pc, tgtVr);
      pc = nextPc;
      continue;
    }
    case sResume:
    case sSuspend: {
      int32 insSize = 3;
      int32 srcVr1 = operand(1);
      int32 srcVr2 = operand(2);
      if (!initedLocal(&ctx, srcVr1))
        return verifyError(&ctx, ".%d: source var %d not inited", pc, srcVr1);
      if (!initedLocal(&ctx, srcVr2))
        return verifyError(&ctx, ".%d: source var %d not inited", pc, srcVr2);
      pc += insSize;
      continue;
    }
    case sUnderflow: {
      if (!isLastPC(pc + 1, limit))
        return verifyError(&ctx, ".%d: Underflow should be last instruction in block", pc);
      pc++;
      continue;
    }
    case sLine: {
      int32 insSize = 2;
      int32 key = operand(1);
      if (!isDefinedConstant(key))
        return verifyError(&ctx, ".%d: invalid constant number: %d ", pc, key);

      pc += insSize;
      continue;
    }
    case sdBug: {
      int32 insSize = 2;
      int32 constant = operand(1);
      if (!isDefinedConstant(constant))
        return verifyError(&ctx, ".%d: invalid constant number: %d ", pc, constant);

      pc += insSize;
      if (!isDebuggableOp(code[pc].op.op))
        return verifyError(&ctx, ".%d: not a debuggable instruction: %d ", pc, code[pc].op.op);

      continue;
    }
    case sBind: {
      int32 insSize = 4;
      int32 constant = operand(1);
      if (!isDefinedConstant(constant))
        return verifyError(&ctx, ".%d: invalid constant number: %d ", pc, constant);

      int32 loc = operand(2);
      if (!isDefinedConstant(loc))
        return verifyError(&ctx, ".%d: invalid constant number: %d ", pc, loc);

      int32 srcVr = operand(3);
      if (!initedLocal(&ctx, srcVr))
        return verifyError(&ctx, ".%d: source var %d not inited", pc, srcVr);

      pc += insSize;
      continue;
    }
    default:
      return verifyError(&ctx, ".%d: unknown instruction", pc);
    }
  }
  if (isTryBody)
    return verifyError(&ctx, ".%d: Try block cannot fall through", from);
  if (ctx.activeTryDepth != ctx.entryTryDepth)
    return verifyError(&ctx, ".%d: block falls through with mismatched try depth (%d actual vs %d expected)",
                       limit, ctx.activeTryDepth, ctx.entryTryDepth);
  return Ok;
}

retCode verifyError(verifyCtxPo ctx, char* msg, ...) {
  char buff[MAXLINE];
  strBufferPo f = fixedStringBuffer(buff, NumberOf(buff));

  va_list args;        /* access the generic arguments */
  va_start(args, msg); /* start the variable argument sequence */

  __voutMsg(O_IO(f), msg, args); /* Display into the string buffer */

  va_end(args);
  outByte(O_IO(f), 0); /* Terminate the string */

  closeIo(O_IO(f));

  strMsg(ctx->errorMsg, ctx->msgLen, RED_ESC_ON "%s"RED_ESC_OFF, buff);
  return Error;
}
