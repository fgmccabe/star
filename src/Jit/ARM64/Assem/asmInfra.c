//
// Created by Francis McCabe on 2/12/23.
//

#include "jit.h"
#include <string.h>
#include <errno.h>
#include <sys/mman.h>
#include "jitP.h"
#include <stdlib.h>
#include <assert.h>

#include "arm64P.h"
#include "assem.h"

#include "formioP.h"

#ifdef TRACEJIT
tracingLevel traceAssem = noTracing;
#endif

#ifdef TRACEJIT
#define TRACE(Op) { if(traceAssem>noTracing) Op; }
#else
#define TRACE(Op)
#endif

static poolPo lblPool = Null;
static poolPo asmPool = Null;

integer undefinedPc = -1;

typedef struct lbl_ref {
  lblRefUpdater updater;
  integer pc;
} AssemLblRefRecord;

typedef struct reloc_entry {
  relocUpdater updater;
  integer pc;
  codeLblPo lbl;
  void* target;
} AssemRelocRecord;

static retCode showFlexOp(ioPo f, void* data, long depth, long precision, logical alt) {
  FlexOp* flex = (FlexOp*)data;
  switch (flex->mode) {
  case imm: // Immediate value
    return outMsg(f, "#%d", flex->immediate);
  case shft: {
    switch (flex->shift) {
    case LSL:
      return outMsg(f, "%R lsl #%d", flex->reg, flex->immediate);
    case LSR:
      return outMsg(f, "%R lsr #%d", flex->reg, flex->immediate);
    case ASR:
      return outMsg(f, "%R asr #%d", flex->reg, flex->immediate);
    case ROR:
      return outMsg(f, "%R ror #%d", flex->reg, flex->immediate);
    }
  }
  case reg: // register
    return outMsg(f, "X%d", flex->reg);
  case fp: // floating point register
    return outMsg(f, "F%d", flex->reg);
  case extnd: {
    switch (flex->ext) {
    case U_XTB:
      return outMsg(f, "[%R, %R, uxtb]", flex->reg, flex->rgm);
    case U_XTH:
      return outMsg(f, "[%R, %R, uxth]", flex->reg, flex->rgm);
    case U_XTW:
      return outMsg(f, "[%R, %R, uxtw]", flex->reg, flex->rgm);
    case U_XTX:
      return outMsg(f, "[%R, %R, lsl]", flex->reg, flex->rgm);
    case S_XTB:
      return outMsg(f, "[%R, %R, sxtb]", flex->reg, flex->rgm);
    case S_XTH:
      return outMsg(f, "[%R, %R, sxth]", flex->reg, flex->rgm);
    case S_XTW:
      return outMsg(f, "[%R, %R, sxtw]", flex->reg, flex->rgm);
    case S_XTX:
      return outMsg(f, "[%R, %R, sxtx]", flex->reg, flex->rgm);
    }
    return outMsg(f, "[%R, %R, unknown]", flex->reg, flex->rgm);
  }
  case postX: // post increment
    return outMsg(f, "[%R], #%d", flex->reg, flex->immediate);
  case preX: // predecrement
    return outMsg(f, "[%R, #%d]!", flex->reg, flex->immediate);
  case sOff: // signed offset
    return outMsg(f, "X%d[%d]", flex->reg, flex->immediate);
  case pcRel: // relative to PC
    return outMsg(f, "[pc, #%x]", flex->immediate);
  default:
    return outMsg(f, "unknown addressing mode");
  }
}

static retCode showAssemLbl(ioPo f, void* data, long depth, long precision, logical alt) {
  codeLblPo lbl = (codeLblPo)data;
  if (isLabelDefined(lbl)) {
    return outMsg(f, "L%d:@0x%x", lbl->lblNo, lbl->pc);
  }
  else
    return outMsg(f, "L%d", lbl->lblNo);
}

retCode showArmReg(ioPo f, void* data, long depth, long precision, logical alt) {
  int reg = (int)(long)data;
  if (alt)
    return outMsg(f, "D%d", reg);
  else
    return outMsg(f, "X%d", reg);
}

void initAssem() {
  if (asmPool == Null) {
    lblPool = newPool(sizeof(AssemLblRecord), 128);
    asmPool = newPool(sizeof(AssemCtxRecord), 128);

#ifdef TRACEJIT
    installMsgProc('F', showFlexOp);
    installMsgProc('R', showArmReg);
    installMsgProc('E', showAssemLbl);
#endif
  }
}

assemCtxPo createCtxWithSize(uint32 initSize) {
  initAssem();

  if (initSize < 16)
    initSize = 16;

  assemCtxPo ctx = (assemCtxPo)allocPool(asmPool);
  ctx->bytes = malloc(initSize);
  if (ctx->bytes == Null)
    syserr("Could not allocate buffer for code generation");
  ctx->size = initSize;
  ctx->pc = 0;
  ctx->lblCnt = 0;
  ctx->labels = allocArray(sizeof(codeLblPo), 16, True);
  ctx->relocs = Null;

  clearCodeCtxMaps(ctx);
  return ctx;
}

assemCtxPo createCtx() {
  return createCtxWithSize(1024);
}

void discardCtx(assemCtxPo ctx) {
  cleanupLabels(ctx);
  if (ctx->relocs != Null) {
    ctx->relocs = eraseArray(ctx->relocs, NULL, NULL);
  }
  if (ctx->bytes != Null) {
    free(ctx->bytes);
    ctx->bytes = Null;
  }
  freePool(asmPool, ctx);
}

uint32 currentPc(assemCtxPo ctx) {
  return ctx->pc;
}

void alignCode(assemCtxPo ctx, uint32 align) {
  assert(align >= 4 && (align & (align - 1)) == 0);
  assert((ctx->pc & 3) == 0);
  while ((ctx->pc & (align - 1)) != 0) {
    nop(ctx);
  }
}

static retCode clearLbl(codeLblPo lbl) {
  if (lbl->refs != Null)
    lbl->refs = eraseArray(lbl->refs, NULL, NULL);
  freePool(lblPool, lbl);
  return Ok;
}

static retCode clrLblProc(void *l, int32 ix, void *cl) {
  return clearLbl(*(codeLblPo*)l);
}

static retCode verifyLblDefined(void *l, int32 ix, void *cl) {
  codeLblPo lbl = *(codeLblPo*)l;
  if (!isLabelDefined(lbl))
    syserr("undefined label in code generation");
  return Ok;
}

retCode cleanupLabels(assemCtxPo ctx) {
  if (ctx->labels != Null) {
    ctx->labels = eraseArray(ctx->labels, clrLblProc, ctx);
  }
  return Ok;
}

typedef struct {
  assemCtxPo ctx;
  codeLblPo lbl;
} ClInfo;

static retCode updateLblEntry(void* entry, int32 ix, void* cl) {
  AssemLblRefRecord* refEntry = (AssemLblRefRecord*)entry;
  ClInfo* info = (ClInfo*)cl;
  refEntry->updater(info->ctx, info->lbl, refEntry->pc);
  return Ok;
}

codeLblPo here_(assemCtxPo ctx) {
  return defineLabel(ctx, ctx->pc);
}

codeLblPo defineLabel(assemCtxPo ctx, integer pc) {
  codeLblPo lbl = newLabel(ctx);
  lbl->pc = pc;
  return lbl;
}

codeLblPo newLabel(assemCtxPo ctx) {
  codeLblPo lbl = (codeLblPo)allocPool(lblPool);

  lbl->lblNo = ctx->lblCnt++;
  lbl->pc = undefinedPc;
  lbl->refs = Null;

  appendEntry(ctx->labels,&lbl);

  return lbl;
}

codeLblPo setLabel_(assemCtxPo ctx, codeLblPo lbl) {
  lbl->pc = ctx->pc;
  TRACE(outMsg(logFile,"bind %E\n%_",lbl));
  ClInfo info = {.ctx = ctx, .lbl = lbl};
  if (lbl->refs != Null) {
    processArray(lbl->refs, updateLblEntry, &info);
    lbl->refs = eraseArray(lbl->refs, NULL, NULL);
  }
  return lbl;
}

retCode addLabelReference(assemCtxPo ctx, codeLblPo lbl, integer pc, lblRefUpdater updater) {
  check(!isLabelDefined(lbl), "label should not be defined");
  if (lbl->refs == Null) {
    lbl->refs = allocArray(sizeof(AssemLblRefRecord), 4, True);
  }
  AssemLblRefRecord ref = {.updater = updater, .pc = pc};
  return appendEntry(lbl->refs, &ref) >= 0 ? Ok : Space;
}

typedef struct {
  void* base;
  uint32 codeSize;
} RelocApplyCtx;

retCode addRelocation(assemCtxPo ctx, integer pc, codeLblPo lbl, void* target, relocUpdater updater) {
  assert(updater != Null);
  if (ctx->relocs == Null) {
    ctx->relocs = allocArray(sizeof(AssemRelocRecord), 16, True);
  }
  AssemRelocRecord rel = {.updater = updater, .pc = pc, .lbl = lbl, .target = target};
  return appendEntry(ctx->relocs, &rel) >= 0 ? Ok : Space;
}

static retCode applyRelocEntry(void* entry, int32 ix, void* cl) {
  AssemRelocRecord* rel = (AssemRelocRecord*)entry;
  RelocApplyCtx* rctx = (RelocApplyCtx*)cl;
  if (rel->pc < 0 || rel->pc >= (integer)rctx->codeSize)
    syserr("relocation pc out of bounds");
  if (rel->lbl != Null && !isLabelDefined(rel->lbl))
    syserr("relocation references undefined label");
  return rel->updater(rctx->base, rel->pc, rel->lbl, rel->target);
}

logical isLabelDefined(codeLblPo lbl) {
  return lbl->pc != undefinedPc;
}

uint64 labelTgt(codeLblPo lbl) {
  assert(isLabelDefined(lbl));
  return lbl->pc;
}

void labelConst(codeLblPo lbl, assemCtxPo ctx) {
  emitU64(ctx, labelTgt(lbl));
}

#define UNDEF_LBL_LANDING_PAD 0x12244

void labelDisp32(assemCtxPo ctx, codeLblPo lbl, integer pc) {
  check(readCtxAtPc(ctx, pc) == UNDEF_LBL_LANDING_PAD, "bad label reference");

  integer delta = (integer)labelTgt(lbl) - (pc + PLATFORM_PC_DELTA);
  if (isI32(delta)) {
    updateU32(ctx, pc, (uint32)delta);
  }
  else {
    check(False, "adjusted displacement too large");
  }
}

integer lblDeltaRef(assemCtxPo ctx, codeLblPo tgt) {
  if (isLabelDefined(tgt))
    return (integer)labelTgt(tgt) - (ctx->pc + PLATFORM_PC_DELTA);
  else
    return UNDEF_LBL_LANDING_PAD;
}

void emitLblRef(assemCtxPo ctx, codeLblPo tgt) {
  if (isLabelDefined(tgt)) {
    integer delta = (integer)labelTgt(tgt) - (ctx->pc + PLATFORM_PC_DELTA);
    if (!isI32(delta)) {
      check(False, "label displacement too large");
      return;
    }
    emitU32(ctx, (uint32)delta);
  }
  else {
    addLabelReference(ctx, tgt, ctx->pc, labelDisp32);
    emitU32(ctx, UNDEF_LBL_LANDING_PAD);
  }
}

void emitU8(assemCtxPo ctx, uint8 byte) {
  if (ctx->pc + 1 >= ctx->size) {
    uint32 newSize = (ctx->size * 3) / 2;
    void* newBuffer = realloc(ctx->bytes, newSize);
    if (newBuffer != Null) {
      ctx->bytes = newBuffer;
      ctx->size = newSize;
    }
    else {
      syserr("Could not allocate buffer for code generation");
    }
  }
  assert(ctx->pc < ctx->size);
  ctx->bytes[ctx->pc++] = byte;
}

void emitU16(assemCtxPo ctx, uint16 word) {
  emitU8(ctx, word & 0xffu);
  emitU8(ctx, (uint8)(word >> 8u));
}

void emitU32(assemCtxPo ctx, uint32 word) {
  emitU16(ctx, word & 0xffffu);
  emitU16(ctx, (uint16)(word >> 16u));
}

void emitU64(assemCtxPo ctx, uint64 word) {
  emitU32(ctx, word & 0xffffffffu);
  emitU32(ctx, (uint32)(word >> 32u));
}

void updateU32(assemCtxPo ctx, integer pc, uint32 word) {
  ctx->bytes[pc++] = (word & 0xffu);
  ctx->bytes[pc++] = (word >> 8u) & 0xffu;
  ctx->bytes[pc++] = (word >> 16u) & 0xffu;
  ctx->bytes[pc] = (word >> 24u) & 0xffu;
}

uint32 readCtxAtPc(assemCtxPo ctx, integer pc) {
  check(pc >= 0 && pc <= ctx->pc, "pc out of bounds");
  return ((unsigned)ctx->bytes[pc]) | (unsigned)(ctx->bytes[pc + 1] << 8u) | (unsigned)(ctx->bytes[pc + 2] << 16u) |
    (unsigned)(ctx->bytes[pc + 3] << 24u);
}

logical isByte(int64 x) {
  return x >= -128 && x < 128;
}

#define MAX_I32 0x7fffffffl
#define MIN_I32 (-0x80000000l)

logical isI32(int64 x) {
  return x >= MIN_I32 && x <= MAX_I32;
}

jittedCode createCode(assemCtxPo ctx) {
  if (ctx->pc == 0)
    syserr("cannot create empty JIT code block");

  if (ctx->labels != Null)
    processArray(ctx->labels, verifyLblDefined, Null);

  extern int errno;
  errno = 0;
  void* code = mmap(Null, ctx->pc, PROT_READ | PROT_WRITE, MAP_ANON | MAP_PRIVATE, -1, 0);

  if (code == MAP_FAILED) {
    switch (errno) {
    case EACCES:
      syserr("could not allocate JIT memory");
    case EBADF:
      syserr("The fd argument is not a valid open file descriptor");
    case EINVAL:
      syserr("flags includes bits that are not part of any valid flags value.");
    case ENOMEM:
      syserr("out of memory allocating JIT code");
    case ENXIO:
      syserr("Addresses in the specified range are invalid for fd.");
    case EOVERFLOW:
      syserr("Addresses in the specified range exceed the maximum offset set for fd.");
    default:
      syserr("could not allocate JIT memory");
    }
  }
  memcpy(code, ctx->bytes, ctx->pc);

  if (ctx->relocs != Null) {
    RelocApplyCtx rctx = {.base = code, .codeSize = ctx->pc};
    if (processArray(ctx->relocs, applyRelocEntry, &rctx) != Ok)
      syserr("failed to apply JIT relocation");
    ctx->relocs = eraseArray(ctx->relocs, NULL, NULL);
  }

  __builtin___clear_cache((char*)code, (char*)code + ctx->pc);

  if (mprotect(code, ctx->pc, PROT_READ | PROT_EXEC) != 0) {
    switch (errno) {
    case EACCES:
      syserr(
        "The requested protection conflicts with the access permissions of the process on the specified address range");
    case EINVAL:
      syserr("addr is not a multiple of the page size (i.e.  addr is not page-aligned).");
    case ENOMEM:
      syserr("The specified address range is outside of the address range of the process or includes an unmapped page");
    case ENOTSUP:
      syserr("The combination of accesses requested in prot is not supported.");
    default:
      syserr("mprotect failed on JIT code");
    }
  }

  free(ctx->bytes);
  ctx->bytes = Null;
  return (jittedCode)code;
}
