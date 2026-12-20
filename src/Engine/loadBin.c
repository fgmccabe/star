#include <assert.h>
#include <limits.h>
#include <stdlib.h>
#include <string.h>
#include "loadBinP.h"
#include "binCodec.h"
#include "arithP.h"
#include "bignumP.h"
#include "charP.h"
#include "closureP.h"
#include "codeP.h"
#include "consP.h"
#include "constants.h"
#include "engine.h"
#include "escapeP.h"
#include "globals.h"
#include "labelsP.h"
#include "signature.h"
#include "ssaOps.h"
#include "stackP.h"
#include "stringsP.h"
#include "verify.h"

typedef struct {
  BinTables tables;
  labelPo *lblRemap;
  int32 *escRemap;
  uint32_t escCount;
  int32 *glbRemap;
  uint32_t glbCount;
  int32 *constRemap;
  uint32_t constCount;
  int32 *scratch;
  size_t scratchCap;
  uint32_t seenSections;
  char *errorMsg;
  long msgSize;
} BinLoadCtx;

static inline logical hasErrMsg(const BinLoadCtx *ctx) {
  return (logical)(ctx->errorMsg != Null && ctx->msgSize > 0 && ctx->errorMsg[0] != '\0');
}

static retCode copyCtxCStr(BinLoadCtx *ctx, uint64_t idx, char *dst, size_t cap) {
  if (binCopyCStr(&ctx->tables, idx, dst, cap) != 0) {
    strMsg(ctx->errorMsg, ctx->msgSize, "invalid string index %ld", (long)idx);
    return Error;
  }
  return Ok;
}

static retCode ensureScratch(BinLoadCtx *ctx, size_t need) {
  if (need <= ctx->scratchCap)
    return Ok;
  if (need > MAX_BIN_CODE_WORDS) {
    strMsg(ctx->errorMsg, ctx->msgSize, "method bytecode exceeds maximum word limit");
    return Error;
  }
  size_t cap = ctx->scratchCap ? ctx->scratchCap : 1024;
  while (cap < need)
    cap = (cap <= (MAX_BIN_CODE_WORDS / 2)) ? cap * 2 : MAX_BIN_CODE_WORDS;
  int32 *nb = (int32 *)realloc(ctx->scratch, cap * sizeof(int32));
  if (nb == Null) {
    strMsg(ctx->errorMsg, ctx->msgSize, "out of memory decoding bytecode");
    return Error;
  }
  ctx->scratch = nb;
  ctx->scratchCap = cap;
  return Ok;
}

static inline retCode emitWord(BinLoadCtx *ctx, int32 *pc, int32 word) {
  if ((uint32_t)*pc >= MAX_BIN_CODE_WORDS) {
    strMsg(ctx->errorMsg, ctx->msgSize, "method bytecode exceeds maximum word limit");
    return Error;
  }
  if ((size_t)(*pc + 1) > ctx->scratchCap) {
    retCode ret = ensureScratch(ctx, (size_t)(*pc + 1));
    if (ret != Ok)
      return ret;
  }
  ctx->scratch[(*pc)++] = word;
  return Ok;
}

typedef struct bin_break_level_ *binBreakPo;

typedef struct bin_break_level_ {
  int32 pc;
  binBreakPo parent;
  int32 tryDepth;
  int32 *maxTryDepth;
} BinBreakLevel;

static int32 findBinBreak(binBreakPo brk, int32 pc, int32 lvl) {
  for (int l = 1; l < lvl && brk != Null; l++)
    brk = brk->parent;
  return brk != Null ? brk->pc - pc : 0;
}

static retCode decodeBinBlock(BinReader *r, BinLoadCtx *ctx, int32 basePc, int32 *pc,
                              binBreakPo brk, int32 *stackHeight, int32 depth);

static retCode decodeBinOperands(BinReader *r, BinLoadCtx *ctx, int32 basePc, int32 *pc,
                                 int32 *stackHeight, binBreakPo brk, const char *fmt, int32 depth) {
  while (*fmt != '\0') {
    switch (*fmt++) {
    case 's':
    case 'l': {
      uint64_t idx;
      if (binReadULeb(r, &idx) != 0 || idx >= ctx->constCount) {
        strMsg(ctx->errorMsg, ctx->msgSize, "invalid constant index in bytecode");
        return Error;
      }
      if (emitWord(ctx, pc, ctx->constRemap[idx]) != Ok)
        return Error;
      continue;
    }
    case 'v':
    case 'o':
    case 'p':
    case 'm':
    case 'a':
    case 'i': {
      int64_t v;
      if (binReadSLeb(r, &v) != 0 || v < INT32_MIN || v > INT32_MAX) {
        strMsg(ctx->errorMsg, ctx->msgSize, "invalid integer operand");
        return Error;
      }
      if (emitWord(ctx, pc, (int32)v) != Ok)
        return Error;
      continue;
    }
    case 'V':
    case 'O':
    case 'P': {
      uint64_t cnt;
      if (binReadULeb(r, &cnt) != 0 || cnt > MAX_BIN_LOCALS || cnt > (size_t)(r->end - r->cur)) {
        strMsg(ctx->errorMsg, ctx->msgSize, "invalid local list count");
        return Error;
      }
      int32 vrCount = (int32)cnt;
      if (*stackHeight < vrCount + 1)
        *stackHeight = vrCount + 1;
      if (emitWord(ctx, pc, vrCount) != Ok)
        return Error;
      for (int32 ix = 0; ix < vrCount; ix++) {
        int64_t v;
        if (binReadSLeb(r, &v) != 0 || v < INT32_MIN || v > INT32_MAX) {
          strMsg(ctx->errorMsg, ctx->msgSize, "invalid local variable number");
          return Error;
        }
        if (emitWord(ctx, pc, (int32)v) != Ok)
          return Error;
      }
      continue;
    }
    case 'g': {
      uint64_t idx;
      if (binReadULeb(r, &idx) != 0 || idx >= ctx->glbCount) {
        strMsg(ctx->errorMsg, ctx->msgSize, "invalid global index in bytecode");
        return Error;
      }
      if (emitWord(ctx, pc, ctx->glbRemap[idx]) != Ok)
        return Error;
      continue;
    }
    case 'e': {
      uint64_t idx;
      if (binReadULeb(r, &idx) != 0 || idx >= ctx->escCount) {
        strMsg(ctx->errorMsg, ctx->msgSize, "invalid escape index in bytecode");
        return Error;
      }
      if (emitWord(ctx, pc, ctx->escRemap[idx]) != Ok)
        return Error;
      continue;
    }
    case 'b': {
      uint64_t lvl;
      if (binReadULeb(r, &lvl) != 0 || lvl == 0 || lvl > INT32_MAX) {
        strMsg(ctx->errorMsg, ctx->msgSize, "invalid break level");
        return Error;
      }
      if (emitWord(ctx, pc, findBinBreak(brk, basePc, (int32)lvl)) != Ok)
        return Error;
      continue;
    }
    case 'k': {
      int32 fix = *pc;
      if (emitWord(ctx, pc, 0) != Ok)
        return Error;
      retCode ret = decodeBinBlock(r, ctx, basePc, pc, brk, stackHeight, depth + 1);
      if (ret != Ok)
        return ret;
      ctx->scratch[fix] = (*pc) - basePc;
      continue;
    }
    default:
      strMsg(ctx->errorMsg, ctx->msgSize, "unknown instruction operand format");
      return Error;
    }
  }
  return Ok;
}

static retCode decodeBinIns(BinReader *r, BinLoadCtx *ctx, int32 *pc, int32 *stackHeight,
                            binBreakPo brk, int32 depth) {
  uint8_t opByte = 0;
  if (binReadU8(r, &opByte) != 0) {
    strMsg(ctx->errorMsg, ctx->msgSize, "truncated instruction opcode");
    return Error;
  }
  if (opByte >= maxCode) {
    strMsg(ctx->errorMsg, ctx->msgSize, "invalid opcode %u", (unsigned)opByte);
    return Error;
  }
  ssaOp op = (ssaOp)opByte;
  int32 basePc = *pc;
  if (emitWord(ctx, pc, (int32)op) != Ok)
    return Error;

  if (op == sTry) {
    brk->tryDepth++;
    if (brk->tryDepth > *brk->maxTryDepth)
      *brk->maxTryDepth = brk->tryDepth;
  }

  retCode ret = Ok;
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
  case s##M: \
    ret = decodeBinOperands(r, ctx, basePc, pc, stackHeight, brk, Fmt, depth); \
    break;

#include "instructions.h"

#undef sym
#undef lcl
#undef lcls
#undef oUt
#undef oUts
#undef pHi
#undef pHis
#undef lcm
#undef lit
#undef glb
#undef art
#undef i32
#undef Es
#undef bLk
#undef lVl
#undef none
#undef instr

  default:
    strMsg(ctx->errorMsg, ctx->msgSize, "invalid instruction %d", (int)op);
    ret = Error;
  }

  if (op == sTry)
    brk->tryDepth--;
  return ret;
}

static retCode decodeBinBlock(BinReader *r, BinLoadCtx *ctx, int32 basePc, int32 *pc,
                              binBreakPo brk, int32 *stackHeight, int32 depth) {
  if (depth > MAX_BIN_BLOCK_DEPTH) {
    strMsg(ctx->errorMsg, ctx->msgSize, "block nesting depth exceeded");
    return Error;
  }
  BinBreakLevel blkBrk = {
    .pc = basePc,
    .parent = brk,
    .tryDepth = brk->tryDepth,
    .maxTryDepth = brk->maxTryDepth,
  };
  uint64_t insCount;
  if (binReadULeb(r, &insCount) != 0 || insCount > (size_t)(r->end - r->cur)) {
    strMsg(ctx->errorMsg, ctx->msgSize, "invalid block instruction count");
    return Error;
  }
  for (uint64_t i = 0; i < insCount; i++) {
    retCode ret = decodeBinIns(r, ctx, pc, stackHeight, &blkBrk, depth);
    if (ret != Ok)
      return ret;
  }
  return Ok;
}

static retCode loadPkgInfoSec(BinReader *r, BinLoadCtx *ctx, packagePo expectedPkg,
                              packagePo lddPkg, logical *alreadyLoaded) {
  uint64_t opSig = 0, nmIdx = 0, vrIdx = 0;
  if (binReadU64(r, &opSig) != 0 || binReadULeb(r, &nmIdx) != 0 || binReadULeb(r, &vrIdx) != 0) {
    strMsg(ctx->errorMsg, ctx->msgSize, "truncated package info section");
    return Error;
  }
  if ((integer)opSig != OPCODE_SIGNATURE) {
    strMsg(ctx->errorMsg, ctx->msgSize, "package has invalid instruction signature");
    return Error;
  }
  if (copyCtxCStr(ctx, nmIdx, lddPkg->packageName, NumberOf(lddPkg->packageName)) != Ok ||
      copyCtxCStr(ctx, vrIdx, lddPkg->version, NumberOf(lddPkg->version)) != Ok)
    return Error;
  if (lddPkg->packageName[0] == '\0' || lddPkg->version[0] == '\0' || uniIsLit(lddPkg->version, "*")) {
    strMsg(ctx->errorMsg, ctx->msgSize, "package binary requires a concrete version");
    return Error;
  }
  if (expectedPkg != Null) {
    if (uniCmp(lddPkg->packageName, expectedPkg->packageName) != same ||
        !compatiblVersion(expectedPkg->version, lddPkg->version)) {
      strMsg(ctx->errorMsg, ctx->msgSize, "loaded package: %P not what was expected %P", lddPkg, expectedPkg);
      return Error;
    }
  } else {
    char *existing = loadedVersion(lddPkg->packageName);
    if (existing != Null) {
      if (!compatiblVersion(lddPkg->version, existing)) {
        strMsg(ctx->errorMsg, ctx->msgSize, "invalid version of package already loaded: %P, version %s expected",
               lddPkg, existing);
        return Error;
      }
      *alreadyLoaded = True;
    }
  }
  return Ok;
}

static retCode loadImportsSec(BinReader *r, BinLoadCtx *ctx, pickupPkg pickup, void *cl) {
  uint64_t cnt;
  if (binReadULeb(r, &cnt) != 0 || cnt > (size_t)(r->end - r->cur)) {
    strMsg(ctx->errorMsg, ctx->msgSize, "invalid imports count");
    return Error;
  }
  for (uint64_t i = 0; i < cnt; i++) {
    uint64_t nmIdx, vrIdx;
    if (binReadULeb(r, &nmIdx) != 0 || binReadULeb(r, &vrIdx) != 0) {
      strMsg(ctx->errorMsg, ctx->msgSize, "truncated import entry");
      return Error;
    }
    PackageRec impPkg = {0};
    if (copyCtxCStr(ctx, nmIdx, impPkg.packageName, NumberOf(impPkg.packageName)) != Ok ||
        copyCtxCStr(ctx, vrIdx, impPkg.version, NumberOf(impPkg.version)) != Ok)
      return Error;
    if (pickup != Null) {
      retCode ret = pickup(&impPkg, ctx->errorMsg, ctx->msgSize, cl);
      if (ret != Ok)
        return ret;
    }
  }
  return Ok;
}

static retCode resolveLabels(BinLoadCtx *ctx) {
  if (ctx->tables.lblCount == 0)
    return Ok;
  ctx->lblRemap = (labelPo *)malloc(ctx->tables.lblCount * sizeof(labelPo));
  if (ctx->lblRemap == Null) {
    strMsg(ctx->errorMsg, ctx->msgSize, "out of memory loading label table");
    return Error;
  }
  char nm[MAX_SYMB_LEN];
  for (uint32_t i = 0; i < ctx->tables.lblCount; i++) {
    const BinLabelEntry *e = &ctx->tables.labels[i];
    if (copyCtxCStr(ctx, e->nameIdx, nm, sizeof(nm)) != Ok)
      return Error;
#ifdef TRACEPKG
    if (tracePkg >= detailedTracing)
      logMsg(logFile, "defining label %s/%u @ %d", nm, e->arity, e->ctorIx);
#endif
    ctx->lblRemap[i] = declareLbl(nm, (int32)e->arity, e->ctorIx);
  }
  return Ok;
}

static retCode loadEscapesSec(BinReader *r, BinLoadCtx *ctx) {
  uint64_t cnt;
  if (binReadULeb(r, &cnt) != 0 || cnt > (1ULL << 20) || cnt > (size_t)(r->end - r->cur)) {
    strMsg(ctx->errorMsg, ctx->msgSize, "invalid escapes table count");
    return Error;
  }
  ctx->escCount = (uint32_t)cnt;
  if (cnt == 0)
    return Ok;
  ctx->escRemap = (int32 *)malloc(cnt * sizeof(int32));
  if (ctx->escRemap == Null) {
    strMsg(ctx->errorMsg, ctx->msgSize, "out of memory loading escapes table");
    return Error;
  }
  char nm[MAX_SYMB_LEN];
  for (uint32_t i = 0; i < ctx->escCount; i++) {
    uint64_t nmIdx;
    if (binReadULeb(r, &nmIdx) != 0 || copyCtxCStr(ctx, nmIdx, nm, sizeof(nm)) != Ok) {
      if (!hasErrMsg(ctx))
        strMsg(ctx->errorMsg, ctx->msgSize, "truncated escape entry");
      return Error;
    }
    ctx->escRemap[i] = (int32)lookupEscape(nm);
  }
  return Ok;
}

static retCode loadGlobalsSec(BinReader *r, BinLoadCtx *ctx) {
  uint64_t cnt;
  if (binReadULeb(r, &cnt) != 0 || cnt > (1ULL << 20) || cnt > (size_t)(r->end - r->cur)) {
    strMsg(ctx->errorMsg, ctx->msgSize, "invalid globals table count");
    return Error;
  }
  ctx->glbCount = (uint32_t)cnt;
  if (cnt == 0)
    return Ok;
  ctx->glbRemap = (int32 *)malloc(cnt * sizeof(int32));
  if (ctx->glbRemap == Null) {
    strMsg(ctx->errorMsg, ctx->msgSize, "out of memory loading globals table");
    return Error;
  }
  char nm[MAX_SYMB_LEN];
  for (uint32_t i = 0; i < ctx->glbCount; i++) {
    uint64_t nmIdx, initLblIdx;
    if (binReadULeb(r, &nmIdx) != 0 || binReadULeb(r, &initLblIdx) != 0 ||
        copyCtxCStr(ctx, nmIdx, nm, sizeof(nm)) != Ok) {
      if (!hasErrMsg(ctx))
        strMsg(ctx->errorMsg, ctx->msgSize, "truncated global entry");
      return Error;
    }
    if (initLblIdx >= ctx->tables.lblCount) {
      strMsg(ctx->errorMsg, ctx->msgSize, "global initializer label index out of bounds");
      return Error;
    }
    labelPo initLbl = ctx->lblRemap[initLblIdx];
    if (lblArity(initLbl) != 0) {
      strMsg(ctx->errorMsg, ctx->msgSize, "global initializer label %A must have arity 0", initLbl);
      return Error;
    }
    ctx->glbRemap[i] = declareGlobalVar(nm, initLbl);
  }
  return Ok;
}

static retCode decodeValueTerm(BinReader *r, BinLoadCtx *ctx, uint32_t maxValRef, uint32_t depth, termPo *outVal) {
  if (depth > MAX_BIN_DATA_DEPTH) {
    strMsg(ctx->errorMsg, ctx->msgSize, "constant value nesting depth exceeded");
    return Error;
  }
  uint8_t tag = 0;
  if (binReadU8(r, &tag) != 0) {
    strMsg(ctx->errorMsg, ctx->msgSize, "truncated value tag");
    return Error;
  }

  switch ((BinDataTag)tag) {
  case dtVoid:
    *outVal = voidEnum;
    return Ok;
  case dtInt: {
    int64_t iv;
    if (binReadSLeb(r, &iv) != 0) {
      strMsg(ctx->errorMsg, ctx->msgSize, "truncated integer value");
      return Error;
    }
    *outVal = makeInteger((integer)iv);
    return Ok;
  }
  case dtFlt: {
    uint64_t bits;
    if (binReadU64(r, &bits) != 0) {
      strMsg(ctx->errorMsg, ctx->msgSize, "truncated float value");
      return Error;
    }
    *outVal = makeFloat(bits_float(bits));
    return Ok;
  }
  case dtChr: {
    uint64_t cp;
    if (binReadULeb(r, &cp) != 0 || cp > 0x10ffffULL) {
      strMsg(ctx->errorMsg, ctx->msgSize, "invalid char value");
      return Error;
    }
    *outVal = makeChar((codePoint)cp);
    return Ok;
  }
  case dtStr: {
    uint64_t sIdx;
    if (binReadULeb(r, &sIdx) != 0 || sIdx >= ctx->tables.strCount) {
      strMsg(ctx->errorMsg, ctx->msgSize, "invalid string index");
      return Error;
    }
    *outVal = allocateString((const char *)ctx->tables.strPtr[sIdx], (long)ctx->tables.strLen[sIdx]);
    return Ok;
  }
  case dtBig: {
    uint64_t sIdx;
    if (binReadULeb(r, &sIdx) != 0 || sIdx >= ctx->tables.strCount) {
      strMsg(ctx->errorMsg, ctx->msgSize, "invalid bigint string index");
      return Error;
    }
    if (!binValidBigDigits(ctx->tables.strPtr[sIdx], ctx->tables.strLen[sIdx])) {
      strMsg(ctx->errorMsg, ctx->msgSize, "malformed bigint value");
      return Error;
    }
    *outVal = bignumFromString((char *)ctx->tables.strPtr[sIdx], (integer)ctx->tables.strLen[sIdx]);
    return Ok;
  }
  case dtLbl: {
    uint64_t lIdx;
    if (binReadULeb(r, &lIdx) != 0 || lIdx >= ctx->tables.lblCount) {
      strMsg(ctx->errorMsg, ctx->msgSize, "invalid label index");
      return Error;
    }
    *outVal = (termPo)ctx->lblRemap[lIdx];
    return Ok;
  }
  case dtEnum: {
    uint64_t sIdx;
    char nm[MAX_SYMB_LEN];
    if (binReadULeb(r, &sIdx) != 0 || copyCtxCStr(ctx, sIdx, nm, sizeof(nm)) != Ok) {
      if (!hasErrMsg(ctx))
        strMsg(ctx->errorMsg, ctx->msgSize, "truncated enum value");
      return Error;
    }
    *outVal = declareEnum(nm, -1);
    return Ok;
  }
  case dtRef: {
    uint64_t vIdx;
    if (binReadULeb(r, &vIdx) != 0 || vIdx >= maxValRef) {
      strMsg(ctx->errorMsg, ctx->msgSize, "invalid value reference index");
      return Error;
    }
    *outVal = getConstant(ctx->constRemap[vIdx]);
    return Ok;
  }
  case dtTuple: {
    uint64_t arity;
    if (binReadULeb(r, &arity) != 0 || arity > MAX_BIN_ARITY || arity > (uint64_t)(r->end - r->cur)) {
      strMsg(ctx->errorMsg, ctx->msgSize, "invalid tuple arity");
      return Error;
    }
    char nm[32];
    strMsg(nm, NumberOf(nm), "()%lu", (unsigned long)arity);
    labelPo lbl = declareLbl(nm, (int32)arity, 0);
    termPo stackArgs[16];
    termPo *args = arity <= 16 ? stackArgs : (termPo *)malloc((size_t)arity * sizeof(termPo));
    int stackRoots[16];
    int *roots = arity <= 16 ? stackRoots : (int *)malloc((size_t)arity * sizeof(int));
    if (args == Null || roots == Null) {
      if (args != stackArgs) free(args);
      if (roots != stackRoots) free(roots);
      strMsg(ctx->errorMsg, ctx->msgSize, "out of memory decoding tuple");
      return Error;
    }
    uint64_t decoded = 0;
    retCode ret = Ok;
    for (; ret == Ok && decoded < arity; decoded++) {
      args[decoded] = voidEnum;
      roots[decoded] = gcAddRoot(&args[decoded]);
      ret = decodeValueTerm(r, ctx, maxValRef, depth + 1, &args[decoded]);
    }
    if (ret == Ok) {
      normalPo obj = allocateStruct(lbl);
      for (uint64_t a = 0; a < arity; a++)
        setArg(obj, (int64)a, args[a]);
      *outVal = (termPo)obj;
    }
    for (int64_t a = (int64_t)decoded - 1; a >= 0; a--)
      gcReleaseRoot(roots[a]);
    if (args != stackArgs) free(args);
    if (roots != stackRoots) free(roots);
    return ret;
  }
  case dtTerm: {
    uint64_t lIdx;
    if (binReadULeb(r, &lIdx) != 0 || lIdx >= ctx->tables.lblCount) {
      strMsg(ctx->errorMsg, ctx->msgSize, "invalid term label index");
      return Error;
    }
    labelPo lbl = ctx->lblRemap[lIdx];
    uint32_t arity = ctx->tables.labels[lIdx].arity;
    if (arity > (uint64_t)(r->end - r->cur)) {
      strMsg(ctx->errorMsg, ctx->msgSize, "truncated term arguments");
      return Error;
    }
    termPo stackArgs[16];
    termPo *args = arity <= 16 ? stackArgs : (termPo *)malloc((size_t)arity * sizeof(termPo));
    int stackRoots[16];
    int *roots = arity <= 16 ? stackRoots : (int *)malloc((size_t)arity * sizeof(int));
    if (args == Null || roots == Null) {
      if (args != stackArgs) free(args);
      if (roots != stackRoots) free(roots);
      strMsg(ctx->errorMsg, ctx->msgSize, "out of memory decoding term");
      return Error;
    }
    uint32_t decoded = 0;
    retCode ret = Ok;
    for (; ret == Ok && decoded < arity; decoded++) {
      args[decoded] = voidEnum;
      roots[decoded] = gcAddRoot(&args[decoded]);
      ret = decodeValueTerm(r, ctx, maxValRef, depth + 1, &args[decoded]);
    }
    if (ret == Ok) {
      normalPo obj = allocateStruct(lbl);
      for (uint32_t a = 0; a < arity; a++)
        setArg(obj, (int64)a, args[a]);
      *outVal = (termPo)obj;
    }
    for (int64_t a = (int64_t)decoded - 1; a >= 0; a--)
      gcReleaseRoot(roots[a]);
    if (args != stackArgs) free(args);
    if (roots != stackRoots) free(roots);
    return ret;
  }
  case dtClos: {
    uint64_t lIdx;
    if (binReadULeb(r, &lIdx) != 0 || lIdx >= ctx->tables.lblCount) {
      strMsg(ctx->errorMsg, ctx->msgSize, "invalid closure label index");
      return Error;
    }
    termPo env = voidEnum;
    int root = gcAddRoot(&env);
    retCode ret = decodeValueTerm(r, ctx, maxValRef, depth + 1, &env);
    if (ret == Ok)
      *outVal = (termPo)newClosure(ctx->lblRemap[lIdx], env);
    gcReleaseRoot(root);
    return ret;
  }
  case dtList: {
    uint64_t lCnt;
    if (binReadULeb(r, &lCnt) != 0 || lCnt > (1ULL << 20) || lCnt > (uint64_t)(r->end - r->cur)) {
      strMsg(ctx->errorMsg, ctx->msgSize, "invalid list value length");
      return Error;
    }
    termPo *els = lCnt > 0 ? (termPo *)malloc((size_t)lCnt * sizeof(termPo)) : Null;
    int *roots = lCnt > 0 ? (int *)malloc((size_t)lCnt * sizeof(int)) : Null;
    if (lCnt > 0 && (els == Null || roots == Null)) {
      free(els);
      free(roots);
      strMsg(ctx->errorMsg, ctx->msgSize, "out of memory decoding list");
      return Error;
    }
    uint64_t decoded = 0;
    retCode ret = Ok;
    for (; ret == Ok && decoded < lCnt; decoded++) {
      els[decoded] = voidEnum;
      roots[decoded] = gcAddRoot(&els[decoded]);
      ret = decodeValueTerm(r, ctx, maxValRef, depth + 1, &els[decoded]);
    }
    if (ret == Ok) {
      termPo list = nilEnum;
      int listRoot = gcAddRoot(&list);
      for (int64_t k = (int64_t)lCnt - 1; k >= 0; k--)
        list = (termPo)allocateCons(els[k], list);
      gcReleaseRoot(listRoot);
      *outVal = list;
    }
    for (int64_t k = (int64_t)decoded - 1; k >= 0; k--)
      gcReleaseRoot(roots[k]);
    free(els);
    free(roots);
    return ret;
  }
  default:
    strMsg(ctx->errorMsg, ctx->msgSize, "unknown data tag %u", (unsigned)tag);
    return Error;
  }
}

static retCode loadValuesSec(BinReader *r, BinLoadCtx *ctx) {
  uint64_t cnt;
  if (binReadULeb(r, &cnt) != 0 || cnt > MAX_BIN_COUNT || cnt > (size_t)(r->end - r->cur)) {
    strMsg(ctx->errorMsg, ctx->msgSize, "invalid values table count");
    return Error;
  }
  ctx->constCount = (uint32_t)cnt;
  if (cnt == 0)
    return Ok;
  ctx->constRemap = (int32 *)malloc(cnt * sizeof(int32));
  if (ctx->constRemap == Null) {
    strMsg(ctx->errorMsg, ctx->msgSize, "out of memory loading values table");
    return Error;
  }
  for (uint32_t i = 0; i < ctx->constCount; i++) {
    termPo val = voidEnum;
    retCode ret = decodeValueTerm(r, ctx, i, 0, &val);
    if (ret != Ok)
      return ret;
    ctx->constRemap[i] = defineConstantLiteral(val);
  }
  return Ok;
}

static retCode loadCodeSec(BinReader *r, BinLoadCtx *ctx, packagePo owner) {
  uint64_t methodCount;
  if (binReadULeb(r, &methodCount) != 0 || methodCount > (size_t)(r->end - r->cur)) {
    strMsg(ctx->errorMsg, ctx->msgSize, "invalid method count");
    return Error;
  }

#ifndef NOJIT
  integer initCap = methodCount > 4096 ? 4096 : (methodCount > 32 ? (integer)methodCount : 32);
  arrayPo pkgMethods = allocArray(sizeof(methodPo), initCap, True);
#else
  arrayPo pkgMethods = Null;
#endif

  retCode ret = Ok;
  for (uint64_t m = 0; ret == Ok && m < methodCount; m++) {
    uint64_t lIdx, lclCount;
    uint8_t policy = 0;
    if (binReadULeb(r, &lIdx) != 0 || binReadU8(r, &policy) != 0 || binReadULeb(r, &lclCount) != 0 ||
        lIdx >= ctx->tables.lblCount || policy > binPolicySoft || lclCount > MAX_BIN_LOCALS) {
      strMsg(ctx->errorMsg, ctx->msgSize, "invalid method header");
      ret = Error;
      break;
    }

    labelPo lbl = ctx->lblRemap[lIdx];
#ifdef TRACEPKG
    if (tracePkg >= detailedTracing)
      logMsg(logFile, "loading function %A", lbl);
#endif

    int32 pc = 0;
    int32 stackHeight = 0;
    int32 maxTryDepth = 0;
    BinBreakLevel brk = {.pc = 0, .parent = Null, .tryDepth = 0, .maxTryDepth = &maxTryDepth};

    ret = decodeBinBlock(r, ctx, 0, &pc, &brk, &stackHeight, 0);
    if (ret != Ok) {
      logMsg(logFile, "problem in loading %A: %s", lbl, hasErrMsg(ctx) ? ctx->errorMsg : "decode error");
      break;
    }
    if (pc == 0) {
      strMsg(ctx->errorMsg, ctx->msgSize, "empty method body for %A", lbl);
      ret = Error;
      break;
    }

    if (labelMtd(lbl) != Null) {
      if (policy != binPolicySoft) {
        strMsg(ctx->errorMsg, ctx->msgSize, "attempt to redeclare method %A", lbl);
        ret = Error;
        break;
      }
      continue;
    }

    ssaInsPo instructions = (ssaInsPo)malloc(sizeof(int32) * (size_t)pc);
    if (instructions == Null) {
      strMsg(ctx->errorMsg, ctx->msgSize, "out of memory allocating method code");
      ret = Error;
      break;
    }
    memcpy(instructions, ctx->scratch, sizeof(int32) * (size_t)pc);

    int64_t stkLimit64 = (int64_t)stackHeight + (int64_t)lclCount + (int64_t)FrameCellCount +
                         (int64_t)maxTryDepth * (int64_t)TryFrameCellCount;
    if (stkLimit64 > INT32_MAX) {
      free(instructions);
      strMsg(ctx->errorMsg, ctx->msgSize, "method stack limit overflow");
      ret = Error;
      break;
    }
    methodPo mtd = defineMtd(pc, instructions, (int32)lclCount, maxTryDepth, stackHeight, (int32)stkLimit64, lbl);
    if (enableVerify) {
      char errMsg[MAXLINE];
      if (verifyMethod(mtd, errMsg, NumberOf(errMsg)) != Ok) {
        logMsg(logFile, "problem in loading %A: %s", lbl, errMsg);
        syserr("error in creating method");
      }
    }
    recordMethodCode(mtd);
    if (pkgMethods != Null)
      appendEntry(pkgMethods, &mtd);
  }

#ifndef NOJIT
  if (ret == Ok && jitOnLoad && arrayCount(pkgMethods) > 0)
    ret = jitPackage(owner, pkgMethods, ctx->errorMsg, ctx->msgSize);
  eraseArray(pkgMethods, Null, Null);
#endif
  return ret;
}

static void freeBinCtx(BinLoadCtx *ctx) {
  binTablesFree(&ctx->tables);
  free(ctx->lblRemap);
  free(ctx->escRemap);
  free(ctx->glbRemap);
  free(ctx->constRemap);
  free(ctx->scratch);
}

retCode loadBinaryPackage(const uint8_t *buf, size_t len, packagePo expectedPkg,
                          char *errorMsg, long msgSize, pickupPkg pickup, void *cl) {
  static const uint8_t magic[4] = {STCO_MAGIC_0, STCO_MAGIC_1, STCO_MAGIC_2, STCO_MAGIC_3};
  if (errorMsg != Null && msgSize > 0)
    errorMsg[0] = '\0';

  BinReader r = {.cur = buf, .end = buf + len};
  uint64_t secCount = 0;
  if (binParseHeader(&r, magic, NULL, &secCount) != 0) {
    strMsg(errorMsg, msgSize, "invalid binary package header");
    return Error;
  }

  PackageRec lddPkg = {0};
  BinLoadCtx ctx = {.errorMsg = errorMsg, .msgSize = msgSize};
  logical alreadyLoaded = False;
  retCode ret = Ok;

  for (uint64_t s = 0; ret == Ok && s < secCount; s++) {
    uint8_t secId = 0;
    uint64_t secLen = 0;
    BinReader sr = {0};
    if (binReadSectionHeader(&r, &secId, &secLen, &sr) != 0) {
      strMsg(errorMsg, msgSize, "truncated binary section header");
      ret = Error;
      break;
    }
    if (secId < 32) {
      uint32_t bit = 1u << secId;
      if ((ctx.seenSections & bit) != 0) {
        strMsg(errorMsg, msgSize, "duplicate binary section %u", (unsigned)secId);
        ret = Error;
        break;
      }
      ctx.seenSections |= bit;
    }

    switch ((BinSectionId)secId) {
    case secStrings:
      if (binLoadStringsSec(&sr, &ctx.tables) != 0) {
        strMsg(errorMsg, msgSize, "invalid string table section");
        ret = Error;
      }
      break;
    case secLabels:
      if ((ctx.seenSections & (1u << secStrings)) == 0 || binLoadLabelsSec(&sr, &ctx.tables) != 0) {
        strMsg(errorMsg, msgSize, "invalid label table section");
        ret = Error;
        break;
      }
      ret = resolveLabels(&ctx);
      break;
    case secPkgInfo:
      if ((ctx.seenSections & (1u << secStrings)) == 0 ||
          (ctx.seenSections & ((1u << secImports) | (1u << secCode))) != 0) {
        strMsg(errorMsg, msgSize, "misplaced package info section");
        ret = Error;
        break;
      }
      ret = loadPkgInfoSec(&sr, &ctx, expectedPkg, &lddPkg, &alreadyLoaded);
      if (ret == Ok && alreadyLoaded) {
        freeBinCtx(&ctx);
        return Ok;
      }
      break;
    case secImports:
      if ((ctx.seenSections & (1u << secPkgInfo)) == 0 || (ctx.seenSections & (1u << secCode)) != 0) {
        strMsg(errorMsg, msgSize, "misplaced imports section");
        ret = Error;
        break;
      }
      ret = loadImportsSec(&sr, &ctx, pickup, cl);
      break;
    case secEscapes:
      if ((ctx.seenSections & (1u << secStrings)) == 0) {
        strMsg(errorMsg, msgSize, "escapes section before strings section");
        ret = Error;
        break;
      }
      ret = loadEscapesSec(&sr, &ctx);
      break;
    case secGlobals:
      if ((ctx.seenSections & (1u << secLabels)) == 0) {
        strMsg(errorMsg, msgSize, "globals section before labels section");
        ret = Error;
        break;
      }
      ret = loadGlobalsSec(&sr, &ctx);
      break;
    case secValues:
      if ((ctx.seenSections & (1u << secStrings)) == 0) {
        strMsg(errorMsg, msgSize, "values section before strings section");
        ret = Error;
        break;
      }
      ret = loadValuesSec(&sr, &ctx);
      break;
    case secCode:
      if ((ctx.seenSections & (1u << secPkgInfo)) == 0) {
        strMsg(errorMsg, msgSize, "code section before package info section");
        ret = Error;
        break;
      }
      ret = loadCodeSec(&sr, &ctx, &lddPkg);
      break;
    case secDebug:
    default:
      sr.cur = sr.end;
      break;
    }
    if (ret == Ok && sr.cur != sr.end) {
      strMsg(errorMsg, msgSize, "trailing bytes in binary section %u", (unsigned)secId);
      ret = Error;
    }
  }

  if (ret == Ok && (ctx.seenSections & (1u << secPkgInfo)) == 0) {
    strMsg(errorMsg, msgSize, "missing package info section");
    ret = Error;
  }

  if (ret == Ok && r.cur != r.end) {
    strMsg(errorMsg, msgSize, "trailing bytes after binary package sections");
    ret = Error;
  }

  if (ret == Ok) {
    packagePo loaded = markLoaded(lddPkg.packageName, lddPkg.version);
    if (loaded == Null) {
      strMsg(errorMsg, msgSize, "package %P version conflict", &lddPkg);
      ret = Error;
    } else if (lddPkg.jitBase != Null) {
      assert(loaded->jitBase == Null);
      loaded->jitBase = lddPkg.jitBase;
      loaded->jitSize = lddPkg.jitSize;
    }
  }

  if (ret != Ok && errorMsg != Null && msgSize > 0 && errorMsg[0] == '\0')
    strMsg(errorMsg, msgSize, "error loading binary package %P", &lddPkg);

  freeBinCtx(&ctx);
  return ret;
}
