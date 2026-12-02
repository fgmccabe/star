#include <unistd.h>
#include "decode.h"
#include <globals.h>
#include "constants.h"
#include <consP.h>
#include <stdlib.h>
#include "arithP.h"
#include "signature.h"
#include "codeP.h"
#include "escapeP.h"
#include "ssaOps.h"
#include "pkgP.h"
#include "stackP.h"
#include "verify.h"

// Used to support decoding
typedef struct break_level_* breakLevelPo;

typedef struct break_level_ {
  int32 pc;
  ptrPo poolRef; // Pointer to a GC-rooted termPo holding the constant pool.
                 // Must never be copied as a plain termPo/normalPo value: the
                 // referenced pool can be relocated by the moving collector
                 // during decoding, and only the rooted slot gets updated.
  breakLevelPo parent;
  int32 tryDepth;
  int32* maxTryDepth;
  char* errorMsg;
  integer msgSize;
} BreakLevel;

static retCode decodeBlock(ioPo in, arrayPo ar, int32 basePc, int32* pc, breakLevelPo brk, int32* stackHeight);
static int32 findBreak(breakLevelPo brk, int32 pc, int32 lvl);

static retCode decodeInstructions(ioPo in, int32* codeCount, ssaInsPo* code, char* errorMsg, long msgSize,
                                  termPo constantPool, int32* stackHeight, int32* maxTryDepth) {
  arrayPo ar = allocArray(sizeof(int32), 256, True);
  int root = gcAddRoot(&constantPool); // Keep constantPool valid across any GC during decoding.
  BreakLevel brk = {
    .pc = 0, .parent = Null, .poolRef = &constantPool,
    .tryDepth = 0, .maxTryDepth = maxTryDepth,
    .errorMsg = errorMsg, .msgSize = msgSize
  };
  int32 pc = 0;

  retCode ret = decodeBlock(in, ar, 0, &pc, &brk, stackHeight);
  if (ret == Ok) {
    *codeCount = pc;
    *code = (ssaInsPo)malloc(sizeof(int32) * (size_t)*codeCount);
    ret = copyOutData(ar, (void *) *code, sizeof(int32) * (size_t) *codeCount);
  }
  if (ret == Ok)
    eraseArray(ar, Null, Null);

  gcReleaseRoot(root);
  return ret;
}

static retCode decodeOp(ioPo in, breakLevelPo brk, ssaOp* op) {
  integer val;
  retCode ret = decodeInteger(in, &val);
  if (ret == Ok) {
    if (val >= 0 && val < maxCode) {
      *op = val;
      return ret;
    }
  }
  strMsg(brk->errorMsg, brk->msgSize, "invalid opcode: %d", (int32)val);
  return Error;
}

static retCode decodeConstant(ioPo in, int32* tgt, breakLevelPo brk) {
  int32 litNo;
  retCode ret = decodeI32(in, &litNo);
  if (ret == Ok) {
    normalPo pool = C_NORMAL(*brk->poolRef);
    if (litNo >= 0 && litNo < termArity(pool)) {
      termPo literal = nthArg(pool, litNo);
      *tgt = defineConstantLiteral(literal);
      return Ok;
    }
    else {
      strMsg(brk->errorMsg, brk->msgSize, "invalid literal number: %d not in range [0..%d)", litNo,
             termArity(pool));
      return Error;
    }
  }
  else
    return ret;
}

static retCode decodeOperands(ioPo in, arrayPo ar, int32 basePc, int32* pc, int32* count, int32* stackHeight,
                              breakLevelPo brk, char* mt);

static retCode decodeIns(ioPo in, arrayPo ar, int32* pc, int32* count, int32* stackHeight, breakLevelPo brk) {
  retCode ret = Ok;

  ssaOp op;
  int32 basePc = *pc;
  if ((ret = decodeOp(in, brk, &op)) == Ok) {
    (*pc)++;
    appendEntry(ar, &op);
    (*count)--; // Increment decode counter
    if (op == sTry) {
      brk->tryDepth++;
      if (brk->tryDepth > *brk->maxTryDepth)
        *brk->maxTryDepth = brk->tryDepth;
    }
    switch (op) {
#undef instr
#define sym "s"
#define lcl "v"
#define lcls "V"
#define oUt "o"
#define oUts "O"
#define pHi "p"
#define pHis "P"
#define lcm "m"
#define lit "l"
#define glb "g"
#define art "a"
#define i32 "i"
#define Es "e"
#define bLk "k"
#define lVl "b"
#define none ""
#define instr(M, Fmt) \
  case s##M:\
      ret = decodeOperands(in, ar, basePc, pc, count, stackHeight, brk, Fmt); \
      break;

#include "instructions.h"

    default: {
      strMsg(brk->errorMsg, brk->msgSize, "invalid instruction");
      return Error;
    }
    }
    if (op == sTry)
      brk->tryDepth--;
  }
  return ret;
}

#undef sym
#undef lcl
#undef lcls
#undef oUt
#undef oUts
#undef pHi
#undef pHis
#undef lit
#undef lcm
#undef glb
#undef art
#undef i32
#undef Es
#undef bLk
#undef lVl

#define sym 's'
#define lcl 'v'
#define lcls 'V'
#define oUt 'o'
#define oUts 'O'
#define pHi 'p'
#define pHis 'P'
#define lcm 'm'
#define lit 'l'
#define glb 'g'
#define art 'a'
#define i32 'i'
#define Es 'e'
#define bLk 'k'
#define lVl 'b'

retCode decodeOperands(ioPo in, arrayPo ar, int32 basePc, int32* pc, int32* count, int32* stackHeight, breakLevelPo brk,
                       char* fmt) {
  while (*fmt != '\0') {
    switch (*fmt++) {
    case sym:
    case lit: {
      int32 litNo;
      retCode ret = decodeConstant(in, &litNo, brk);
      if (ret == Ok) {
        appendEntry(ar, &litNo);
        (*pc)++;
        (*count)--;
        continue;
      }
      return ret;
    }
    case lcl:
    case oUt:
    case pHi:
    case art:
    case i32:
    case lcm: {
      int32 vNo;
      retCode ret = decodeI32(in, &vNo);
      if (ret == Ok) {
        appendEntry(ar, &vNo);
        (*pc)++;
        (*count)--;
        continue;
      }
      return ret;
    }
    case lcls:
    case oUts:
    case pHis: {
      int32 vrCount;
      retCode ret = decodeTplCount(in, &vrCount, brk->errorMsg, brk->msgSize);
      if (ret == Ok) {
        if (*stackHeight < vrCount + 1)
          *stackHeight = vrCount + 1;
        appendEntry(ar, &vrCount);
        (*pc)++;
        (*count)--;

        for (int32 ix = 0; ix < vrCount; ix++) {
          int32 vNo;
          ret = decodeI32(in, &vNo);
          if (ret == Ok) {
            appendEntry(ar, &vNo);
            (*pc)++;
          }
          else {
            strMsg(brk->errorMsg, brk->msgSize, "invalid variable number");
            return ret;
          }
        }
        continue;
      }
      return ret;
    }
    case glb: {
      char glbNm[MAX_SYMB_LEN];
      retCode ret = decodeString(in, glbNm,NumberOf(glbNm));
      if (ret == Ok) {
        int32 glbNo = (int32)globalVarNo(glbNm);
        appendEntry(ar, &glbNo);
        (*pc)++;
        (*count)--;
        continue;
      }
      return ret;
    }
    case Es: {
      char escNm[MAX_SYMB_LEN];
      retCode ret = decodeString(in, escNm,NumberOf(escNm));
      if (ret == Ok) {
        int32 escNo = (int32)lookupEscape(escNm);
        appendEntry(ar, &escNo);
        (*pc)++;
        (*count)--;
        continue;
      }
      return ret;
    }
    case bLk: {
      int32 fix = arrayCount(ar);
      newEntry(ar); // Set up for the skip forward
      (*pc)++;
      (*count)--;
      retCode ret = decodeBlock(in, ar, basePc, pc, brk, stackHeight);
      if (ret == Ok) {
        int32 offset = (*pc) - basePc;
        setEntry(ar, fix, &offset);
        continue;
      }
      return ret;
    }
    case lVl: {
      int32 lvl;
      retCode ret = decodeI32(in, &lvl);
      if (ret == Ok) {
        int32 lvlPc = findBreak(brk, basePc, lvl);
        appendEntry(ar, &lvlPc);
        (*pc)++;
        (*count)--;
        continue;
      }
      return ret;
    }
    default:
      strMsg(brk->errorMsg, brk->msgSize, "invalid instruction operand");
      return Error;
    }
  }
  return Ok;
}

retCode decodeBlock(ioPo in, arrayPo ar, int32 basePc, int32* pc, breakLevelPo brk, int32* stackHeight) {
  BreakLevel blkBrk = {
    .pc = basePc, .parent = brk, .poolRef = brk->poolRef,
    .tryDepth = brk->tryDepth, .maxTryDepth = brk->maxTryDepth,
    .errorMsg = brk->errorMsg, .msgSize = brk->msgSize
  };
  int32 count;

  retCode ret = decodeTplCount(in, &count, brk->errorMsg, brk->msgSize);

  if (ret == Ok) {
    while (ret == Ok && count > 0) {
      ret = decodeIns(in, ar, pc, &count, stackHeight, &blkBrk);
      assert(*pc==arrayCount(ar));
    }
  }
  assert(arrayCount(ar) == *pc);
  return ret;
}

int32 findBreak(breakLevelPo brk, int32 pc, int32 lvl) {
  for (int l = 1; l < lvl && brk != Null; l++)
    brk = brk->parent;
  if (brk != Null) {
    return brk->pc - pc;
  }
  else
    return 0;
}

retCode decodePolicies(ioPo in, DefinitionMode* redefine, char* errorMsg, long msgSize) {
  int32 policyCount;
  retCode ret = decodeTplCount(in, &policyCount, errorMsg, msgSize);
  for (integer ix = 0; ret == Ok && ix < policyCount; ix++) {
    char nameBuff[MAX_SYMB_LEN];
    if (decodeString(in, nameBuff, NumberOf(nameBuff)) == Ok) {
      if (uniIsLit(nameBuff, "soft")) {
        *redefine = softDef;
      }
      else; // ignore unknown policies
    }
    else {
      strMsg(errorMsg, msgSize, "problem in loading policy");
      return Error;
    }
  }
  return ret;
}

retCode loadCode(ioPo in, packagePo owner, char* errorMsg, long msgSize) {
  char prgName[MAX_SYMB_LEN];
  int32 arity;
  int32 lclCount = 0;
  int32 sigIndex;
  DefinitionMode redefine = hardDef;

  retCode ret = decodeLbl(in, prgName, NumberOf(prgName), &arity, errorMsg, msgSize);

#ifdef TRACEPKG
  if (tracePkg >= detailedTracing)
    logMsg(logFile, "loading function %s/%d", &prgName, arity);
#endif

  if (ret == Ok)
    ret = decodePolicies(in, &redefine, errorMsg, msgSize);

  if (ret == Ok)
    ret = decodeI32(in, &sigIndex);

  if (ret == Ok)
    ret = decodeI32(in, &lclCount);

  if (ret == Ok) {
    termPo pool = voidEnum;
    int root = gcAddRoot(&pool);
    EncodeSupport support = {errorMsg, msgSize};
    strBufferPo tmpBuffer = newStringBuffer();

    ret = decode(in, &support, &pool, tmpBuffer);

    if (ret == Ok) {
      int32 insCount = 0;
      ssaInsPo instructions = Null;
      int32 stackHeight = 0;
      int32 maxTryDepth = 0;
      ret = decodeInstructions(in, &insCount, &instructions, errorMsg, msgSize, pool, &stackHeight, &maxTryDepth);

      if (ret == Ok) {
        termPo locals = voidEnum;
        gcAddRoot(&locals);
        ret = decode(in, &support, &locals, tmpBuffer);

        if (ret == Ok) {
          labelPo lbl = declareLbl(prgName, arity, -1);

          if (labelMtd(lbl) != Null) {
            if (redefine != softDef) {
              strMsg(errorMsg, msgSize, "attempt to redeclare method %A", lbl);
              ret = Error;
            } // Otherwise don't redefine
          }
          else {
            gcAddRoot((ptrPo)&lbl);

            int32 stkLimit = stackHeight + lclCount + (int32)FrameCellCount + maxTryDepth * (int32)TryFrameCellCount;
            methodPo mtd = defineMtd(insCount, instructions, lclCount, maxTryDepth, stackHeight, stkLimit, lbl);
            if (enableVerify) {
              char errMsg[MAXLINE];
              if (verifyMethod(mtd, errMsg, NumberOf(errMsg)) != Ok) {
                logMsg(logFile, "problem in loading %A: %s", lbl, errMsg);
                syserr("error in creating method");
              };
            }

            recordMethodCode(mtd);

#ifndef NOJIT
            if (jitOnLoad) {
              retCode jitRet = jitMethod(mtd, errorMsg, msgSize);
              if (jitRet != Ok) {
                logMsg(logFile, "warning: JIT compilation failed for %A: %s (falling back to interpreter)\n", lbl, errorMsg);
                errorMsg[0] = '\0';
              }
            }
#endif
          }
        }
      }
      gcReleaseRoot(root);
    }
  }

  if (ret == Error)
    logMsg(logFile, "problem in loading %s/%d: %s", prgName, arity, errorMsg);

  return ret;
}
