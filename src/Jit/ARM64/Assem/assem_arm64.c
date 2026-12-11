/*
 * Arm 64 assembler
 * Intended to be called from C code
 */

#include "utils.h"

#include "arm64P.h"
#include "assem_encode.h"
#include "macros.h"

#ifdef TRACEJIT
#define TRACE(Op) { if(traceAssem>noTracing) Op; }
#else
#define TRACE(Op)
#endif

char* registerName(armReg Rg) {
  switch (Rg) {
  case X0: return "X0";
  case X1: return "X1";
  case X2: return "X2";
  case X3: return "X3";
  case X4: return "X4";
  case X5: return "x5";
  case X6: return "x6";
  case X7: return "x7";
  case X8: return "x8";
  case X9: return "x9";
  case X10: return "x10";
  case X11: return "x11";
  case X12: return "x12";
  case X13: return "x13";
  case X14: return "x14";
  case X15: return "x15";
  case X16: return "x16";
  case X17: return "x17";
  case X18: return "x18";
  case X19: return "x19";
  case X20: return "x20";
  case X21: return "x21";
  case X22: return "x22";
  case X23: return "x23";
  case X24: return "x24";
  case X25: return "x25";
  case X26: return "x26";
  case X27: return "x27";
  case X28: return "x28";
  case X29: return "x29";
  case X30: return "x30";
  case XZR: return "XZR";
  }
}

char* armShiftName(armShift sh) {
  switch (sh) {
  case LSL:
    return "LSL";
  case LSR:
    return "LSR";
  case ASR:
    return "ASR";
  case ROR:
    return "ROR";
  }
}

codeLblPo preamble(assemCtxPo ctx, int32 lclSize) {
  codeLblPo entry = defineLabel(ctx, ctx->pc);
  int32 stkAdjustment = ALIGNVALUE(lclSize, 16);
  stp(FP, X30, PRX(SP, -16));
  mov(FP, RG(SP));
  if (stkAdjustment != 0)
    sub(SP, SP, IM(stkAdjustment));
  return entry;
}

retCode postamble(assemCtxPo ctx) {
  mov(SP, RG(X29));
  ldp(X29, X30, PSX(SP, 16));
  ret(X30);
  return Ok;
}

void clearCodeCtxMaps(assemCtxPo ctx) {}

void adc_(uint1 wide, armReg rd, armReg Rn, armReg Rm, assemCtxPo ctx) {
  encodeReg2Src(wide, 0, 0, 0xd0, Rm, 0x0, Rn, rd, ctx);
}

void adcs_(uint1 wide, armReg rd, armReg Rn, armReg Rm, assemCtxPo ctx) {
  encodeReg2Src(wide, 0, 1, 0xd0, Rm, 0x0, Rn, rd, ctx);
}

void add_(uint1 w, armReg Rd, armReg Rn, FlexOp S2, assemCtxPo ctx) {
  TRACE(outMsg(logFile,"add %R,%R,%F\n%_",Rd,Rn,&S2));
  switch (S2.mode) {
  case imm: {
    // Immediate value
    encodeAddSubImm(w, 0, 0, 0x22, (int32)S2.immediate, Rn, Rd, ctx);
    return;
  }
  case shft: // Shift mode
    encode3Reg7Imm(w, 0, 0, 0xb, S2.shift, 0, S2.reg, S2.immediate, Rn, Rd, ctx);
    return;
  case reg: // register
    encode3Reg7Imm(w, 0, 0, 0xb, 0, 0, S2.reg, 0, Rn, Rd, ctx);
    return;
  case extnd:
    encode2SrcExt(w, 0, 0, 0x59, S2.reg, S2.ext, S2.immediate, Rn, Rd, ctx);
    return;
  default:
    check(False, "unsupported address mode (add)");
  }
}

void adds_(uint1 w, armReg Rd, armReg Rn, FlexOp S2, assemCtxPo ctx) {
  TRACE(outMsg(logFile,"adds %R,%R,%F\n%_",Rd,Rn,&S2));
  switch (S2.mode) {
  case imm: {
    // Immediate value
    encodeAddSubImm(w, 0, 1, 0x22, (int32)S2.immediate, Rn, Rd, ctx);
    return;
  }
  case shft: // Shifting mode
    encode3Reg7Imm(w, 0, 1, 0xb, S2.shift, 0, S2.reg, S2.immediate, Rn, Rd, ctx);
    return;
  case reg: // register
    encode3Reg7Imm(w, 0, 1, 0xb, 0, 0, S2.reg, 0, Rn, Rd, ctx);
    return;
  case extnd:
    encode2SrcExt(w, 0, 1, 0x59, S2.reg, S2.ext, S2.immediate, Rn, Rd, ctx);
    return;
  default:
    check(False, "unsupported address mode (adds)");
  }
}

void adr_(armReg Rd, codeLblPo lbl, assemCtxPo ctx) {
  TRACE(outMsg(logFile,"adr %R,%E\n%_",Rd,lbl));
  encodePCRel(0, lbl, Rd, ctx);
}

void adrp_(armReg Rd, codeLblPo lbl, assemCtxPo ctx) {
  TRACE(outMsg(logFile,"adrp %R,%E\n%_",Rd,lbl));
  encodePCRel(1, lbl, Rd, ctx);
}

void and_(uint1 w, armReg Rd, armReg Rn, FlexOp S2, assemCtxPo ctx) {
  TRACE(outMsg(logFile,"and %R,%R,%F\n%_",Rd,Rn,&S2));
  switch (S2.mode) {
  case imm: // Immediate value
    encodeLogImm(w, 0, S2.immediate, Rn, Rd, ctx);
    return;
  case shft:
    encode3Reg7Imm(w, 0, 0, 0xa, S2.shift, 0, S2.reg, S2.immediate, Rn, Rd, ctx);
    return;
  case reg: // register
    encodeShift3Reg(w, 0, 0, 0xa, 0, 0, S2.reg, 0, Rn, Rd, ctx);
    return;
  default:
    check(False, "unsupported address mode (and)");
  }
}

void ands_(uint1 w, armReg Rd, armReg Rn, FlexOp S2, assemCtxPo ctx) {
  TRACE(outMsg(logFile,"ands %R,%R,%F\n%_",Rd,Rn,&S2));
  switch (S2.mode) {
  case imm: // Immediate value
    encodeLogImm(w, 3, S2.immediate, Rn, Rd, ctx);
    return;
  case shft:
    encodeShift3Reg(w, 1, 1, 0xa, S2.shift, 0, S2.reg, S2.immediate, Rn, Rd, ctx);
    return;
  case reg: // register
    encodeShift3Reg(w, 1, 1, 0xa, 0, 0, S2.reg, 0, Rn, Rd, ctx);
    return;
  default:
    check(False, "unsupported address mode (ands)");
  }
}

void asr_(uint1 w, armReg Rd, armReg Rn, FlexOp S2, assemCtxPo ctx) {
  TRACE(outMsg(logFile,"asr %R,%R,%F\n%_",Rd,Rn,&S2));
  switch (S2.mode) {
  case imm:
    encodeImmRegReg(w, 0, w, S2.immediate, 0x1f | (w << 5), Rn, Rd, ctx);
    return;
  case reg:
    encodeReg2Src(w, 0, 0, 0xd6, S2.reg, 0x0a, Rn, Rd, ctx);
    return;
  default:
    check(False, "unsupported address mode (asr)");
  }
}

#ifdef TRACEJIT
static char* armCondNames[] = {
  "eq", "ne", "cs", "cc", "mi", "pl", "vs", "vc", "hi", "ls", "ge", "lt", "gt", "le", "al", "nv"
};
#endif

void b_cond_(armCond cond, codeLblPo lbl, assemCtxPo ctx) {
  TRACE(outMsg(logFile,"b%s %E\n%_",armCondNames[cond],lbl));
  encodeCondBrnch(0x2a, 0, lbl, cond, ctx);
}

void b_(codeLblPo lbl, assemCtxPo ctx) {
  TRACE(outMsg(logFile,"b %E\n%_",lbl));
  encodeBranchImm(0, lbl, ctx);
}

void bfc_(uint1 w, armReg RD, uint8 bit, uint8 width, assemCtxPo ctx) {
  encode2Imm1Src(w, 0x66, 64 - bit, width - 1, 0x1f, RD, ctx);
}

void bfi_(uint1 w, armReg RD, armReg Rn, uint8 bit, uint8 width, assemCtxPo ctx) {
  encode2Imm1Src(w, 0x66, 64 - bit, width - 1, Rn, RD, ctx);
}

void bfxil_(uint1 w, armReg RD, armReg Rn, uint8 bit, uint8 width, assemCtxPo ctx) {
  encode2Imm1Src(w, 0x66, bit, width + bit - 1, Rn, RD, ctx);
}

void bfm_(uint1 w, armReg Rd, armReg Rn, uint8 immr, uint8 imms, assemCtxPo ctx) {
  encode2Imm1Src(w, 0x66, immr, imms, Rn, Rd, ctx);
}

void bic_(uint1 w, armReg Rd, armReg Rn, FlexOp S2, assemCtxPo ctx) {
  switch (S2.mode) {
  case reg:
    encodeShift3Reg(w, 0, 0, 0xa, LSL, 1, S2.reg, 0, Rn, Rd, ctx);
    return;
  case shft:
    encodeShift3Reg(w, 0, 0, 0xa, S2.shift, 1, S2.reg, S2.immediate, Rn, Rd, ctx);
    return;
  default:
    check(False, "unsupported address mode (bic)");
  }
}

void bics_(uint1 w, armReg Rd, armReg Rn, FlexOp S2, assemCtxPo ctx) {
  switch (S2.mode) {
  case reg:
    encodeShift3Reg(w, 1, 1, 0xa, LSL, 1, S2.reg, 0, Rn, Rd, ctx);
    return;
  case shft:
    encodeShift3Reg(w, 1, 1, 0xa, S2.shift, 1, S2.reg, S2.immediate, Rn, Rd, ctx);
    return;
  default:
    check(False, "unsupported address mode (bics)");
  }
}

void bl_(codeLblPo lbl, assemCtxPo ctx) {
  TRACE(outMsg(logFile,"bl %E\n%_",lbl));
  encodeBranchImm(1, lbl, ctx);
}

void blr_(armReg Rn, assemCtxPo ctx) {
  TRACE(outMsg(logFile,"blr %R\n%_",Rn));
  encodeBranch(1, 0x1f, 0, Rn, 0, ctx);
}

void br_(armReg Rn, assemCtxPo ctx) {
  TRACE(outMsg(logFile,"br %R\n%_",Rn));
  encodeBranch(0, 0x1f, 0, Rn, 0, ctx);
}

void brk_(uint16 bkpt, assemCtxPo ctx) {
  TRACE(outMsg(logFile,"brk %d\n%_",bkpt));
  uint32 ins = ayt_bt(0xd4, 24) | one_bt(1, 21) |
    sxt_bt(bkpt, 5);
  emitU32(ctx, ins);
}

void casab_(armReg Rs, armReg Rt, armReg Rn, assemCtxPo ctx) {
  encodeCas(0, 1, Rs, 0, XZR, Rn, Rt, ctx);
}

void casalb_(armReg Rs, armReg Rt, armReg Rn, assemCtxPo ctx) {
  encodeCas(0, 1, Rs, 1, XZR, Rn, Rt, ctx);
}

void casb_(armReg Rs, armReg Rt, armReg Rn, assemCtxPo ctx) {
  encodeCas(0, 0, Rs, 0, XZR, Rn, Rt, ctx);
}

void caslb_(armReg Rs, armReg Rt, armReg Rn, assemCtxPo ctx) {
  encodeCas(0, 0, Rs, 1, XZR, Rn, Rt, ctx);
}

void casah_(armReg Rs, armReg Rt, armReg Rn, assemCtxPo ctx) {
  encodeCas(1, 1, Rs, 0, XZR, Rn, Rt, ctx);
}

void casalh_(armReg Rs, armReg Rt, armReg Rn, assemCtxPo ctx) {
  encodeCas(1, 1, Rs, 1, XZR, Rn, Rt, ctx);
}

void cash_(armReg Rs, armReg Rt, armReg Rn, assemCtxPo ctx) {
  encodeCas(1, 0, Rs, 0, XZR, Rn, Rt, ctx);
}

void caslh_(armReg Rs, armReg Rt, armReg Rn, assemCtxPo ctx) {
  encodeCas(1, 0, Rs, 1, XZR, Rn, Rt, ctx);
}

void casp_(uint1 w, armReg Rs, armReg Rt, armReg Rn, assemCtxPo ctx) {
  encodeCasPr(w, 0, Rs, 0, XZR, Rn, Rt, ctx);
}

void caspa_(uint1 w, armReg Rs, armReg Rt, armReg Rn, assemCtxPo ctx) {
  encodeCasPr(w, 1, Rs, 0, XZR, Rn, Rt, ctx);
}

void caspal_(uint1 w, armReg Rs, armReg Rt, armReg Rn, assemCtxPo ctx) {
  encodeCasPr(w, 1, Rs, 1, XZR, Rn, Rt, ctx);
}

void caspl_(uint1 w, armReg Rs, armReg Rt, armReg Rn, assemCtxPo ctx) {
  encodeCasPr(w, 0, Rs, 1, XZR, Rn, Rt, ctx);
}

void casa_(uint1 w, armReg Rs, armReg Rt, armReg Rn, assemCtxPo ctx) {
  encodeCas((2 | w), 1, Rs, 0, XZR, Rn, Rt, ctx);
}

void casal_(uint1 w, armReg Rs, armReg Rt, armReg Rn, assemCtxPo ctx) {
  encodeCas((2 | w), 1, Rs, 1, XZR, Rn, Rt, ctx);
}

void cas_(uint1 w, armReg Rs, armReg Rt, armReg Rn, assemCtxPo ctx) {
  encodeCas((2 | w), 0, Rs, 0, XZR, Rn, Rt, ctx);
}

void casl_(uint1 w, armReg Rs, armReg Rt, armReg Rn, assemCtxPo ctx) {
  encodeCas((2 | w), 0, Rs, 1, XZR, Rn, Rt, ctx);
}

void cbnz_(uint1 w, armReg Rt, codeLblPo lbl, assemCtxPo ctx) {
  TRACE(outMsg(logFile,"cbnz %R,%E\n%_",Rt,lbl));
  encodeCmpBr(w, 1, lbl, Rt, ctx);
}

void cbz_(uint1 w, armReg Rt, codeLblPo lbl, assemCtxPo ctx) {
  TRACE(outMsg(logFile,"cbz %R,%E\n%_",Rt,lbl));
  encodeCmpBr(w, 0, lbl, Rt, ctx);
}

void ccmn_(uint1 w, armReg Rn, armCond cnd, uint8 nzcv, FlexOp S2, assemCtxPo ctx) {
  switch (S2.mode) {
  case imm: {
    uint32 ins = one_bt(w, 31) | two_bt(1, 29) | ayt_bt(0xd2, 21) | fiv_bt(imm, 16) |
      for_bt(cnd, 12) | one_bt(1, 11) | fiv_bt(Rn, 5) | for_bt(nzcv, 0);
    emitU32(ctx, ins);
    return;
  }
  case reg: {
    uint32 ins = one_bt(w, 31) | two_bt(1, 29) | ayt_bt(0xd2, 21) | fiv_bt(S2.reg, 16) |
      for_bt(cnd, 12) | fiv_bt(Rn, 5) | for_bt(nzcv, 0);
    emitU32(ctx, ins);
    return;
  }
  default:
    check(False, "unsupported address mode (ccmn)");
  }
}

void ccmp_(uint1 w, armReg Rn, armCond cnd, uint8 nzcv, FlexOp S2, assemCtxPo ctx) {
  TRACE(outMsg(logFile,"ccmp%s %R, 0x%x, %F, %s\n%_",(w?"l":"w"),Rn, nzcv, &S2,armCondNames[cnd]));
  switch (S2.mode) {
  case imm: {
    uint32 ins = one_bt(w, 31) | two_bt(3, 29) | ayt_bt(0xd2, 21) | fiv_bt(imm, 16) |
      for_bt(cnd, 12) | one_bt(1, 11) | fiv_bt(Rn, 5) | for_bt(nzcv, 0);
    emitU32(ctx, ins);
    return;
  }
  case reg: {
    uint32 ins = one_bt(w, 31) | two_bt(3, 29) | ayt_bt(0xd2, 21) | fiv_bt(S2.reg, 16) |
      for_bt(cnd, 12) | fiv_bt(Rn, 5) | for_bt(nzcv, 0);
    emitU32(ctx, ins);
    return;
  }
  default:
    check(False, "unsupported address mode (ccmp)");
  }
}

static uint8 twistCond(armCond cond) {
  return (((uint8)cond) & 0xfe) | ((~(uint8)cond) & 0x1);
}

void cinc_(uint1 w, armReg Rd, armCond cond, armReg Rn, assemCtxPo ctx) {
  TRACE(outMsg(logFile,"cinc%s %R, %R\n%_",armCondNames[cond],Rd, Rn));
  check(Rn != XZR, "invalid register");
  check((cond & 0xe0) != 0xe0, "invalid condition");

  encodeCnd3Reg(w, 0, 0, 0xd4, Rn, twistCond(cond), 1, Rn, Rd, ctx);
}

void cinv_(uint1 w, armReg Rd, armCond cond, armReg Rn, assemCtxPo ctx) {
  TRACE(outMsg(logFile,"cinv%s %R, %R\n%_",armCondNames[cond],Rd, Rn));
  check(Rn != XZR, "invalid register");
  check((cond & 0xe0) != 0xe0, "invalid condition");

  encodeCnd3Reg(w, 1, 0, 0xd4, Rn, twistCond(cond), 0, Rn, Rd, ctx);
}

void cls_(uint1 w, armReg Rd, armReg Rn, assemCtxPo ctx) {
  TRACE(outMsg(logFile,"cls %R, %R\n%_",Rd,Rn));
  uint32 ins = one_bt(w, 31) | two_bt(2, 29) | ayt_bt(0xd6, 21) | thr_bt(5, 10) |
    fiv_bt(Rn, 5) | fiv_bt(Rd, 0);
  emitU32(ctx, ins);
}

void clz_(uint1 w, armReg Rd, armReg Rn, assemCtxPo ctx) {
  TRACE(outMsg(logFile,"clz %R, %R\n%_",Rd,Rn));
  uint32 ins = one_bt(w, 31) | two_bt(2, 29) | ayt_bt(0xd6, 21) | thr_bt(4, 10) |
    fiv_bt(Rn, 5) | fiv_bt(Rd, 0);
  emitU32(ctx, ins);
}

void cmn_(uint1 w, armReg Rn, FlexOp S2, assemCtxPo ctx) {
  TRACE(outMsg(logFile,"cmn %R, %F\n%_",Rn,&S2));
  switch (S2.mode) {
  case reg:
    encode3Reg7Imm(w, 0, 1, 0xb, 0, 0, S2.reg, 0, Rn, 0x1f, ctx);
    return;
  case imm: {
    uint16 shifted = ((S2.immediate & 0xfff) == 0) ? S2.immediate >> 12 : (S2.immediate & 0xfff);
    encodeDPRegImm(w, 1, 0x22, (S2.immediate & 0xfff) == 0, shifted, Rn, 0x1f, ctx);
    return;
  }
  case shft:
    encode3Reg7Imm(w, 0, 1, 0xb, S2.shift, 0, S2.reg, S2.immediate, Rn, 0x1f, ctx);
    return;
  case extnd:
    encode2SrcExt(w, 0, 1, 0x59, S2.reg, S2.ext, S2.immediate, Rn, 0x1f, ctx);
    return;
  default:
    check(False, "unsupported address mode (cmn)");
  }
}

void cmp_(uint1 w, armReg Rn, FlexOp S2, assemCtxPo ctx) {
  TRACE(outMsg(logFile,"cmp%s %R,%F\n%_",(w?"":"w"),Rn,&S2));
  switch (S2.mode) {
  case reg:
    encode3Reg7Imm(w, 1, 1, 0xb, 0, 0, S2.reg, 0, Rn, 0x1f, ctx);
    return;
  case imm: {
    uint16 shifted = ((S2.immediate & 0xfff) == 0) ? S2.immediate >> 12 : (S2.immediate & 0xfff);
    encodeDPRegImm(w, 3, 0x22, (S2.immediate & 0xfff) == 0, shifted, Rn, 0x1f, ctx);
    return;
  }
  case shft:
    encode3Reg7Imm(w, 1, 1, 0xb, S2.shift, 0, S2.reg, S2.immediate, Rn, 0x1f, ctx);
    return;
  case extnd:
    encode2SrcExt(w, 1, 1, 0x59, S2.reg, S2.ext, S2.immediate, Rn, 0x1f, ctx);
    return;
  default:
    check(False, "unsupported address mode (cmp)");
  }
}

void cmpp_(armReg Rn, armReg Rm, assemCtxPo ctx) {
  TRACE(outMsg(logFile,"cmpp %R,%R\n%_",Rn,Rm));
  encodeReg2Src(1, 0, 1, 0xd6, Rn, 0, Rm, 0x1f, ctx);
}

void cneg_(uint1 w, armReg Rd, armCond cond, armReg Rn, assemCtxPo ctx) {
  TRACE(outMsg(logFile,"cneg%s %R, %R\n%_",armCondNames[cond],Rd, Rn));
  encodeCnd3Reg(w, 1, 0, 0xd4, Rn, twistCond(cond), 1, Rn, Rd, ctx);
}

void csel_(uint1 w, armReg Rd, armReg Rn, armReg Rm, armCond cond, assemCtxPo ctx) {
  TRACE(outMsg(logFile,"csel%s %R, %R\n%_",armCondNames[cond],Rd, Rn));
  encodeCnd3Reg(w, 0, 0, 0xd4, Rm, cond, 0, Rn, Rd, ctx);
}

void cset_(uint1 w, armReg Rd, armCond cond, assemCtxPo ctx) {
  TRACE(outMsg(logFile,"cset%s %R\n%_",armCondNames[cond],Rd));
  encodeCnd3Reg(w, 0, 0, 0xd4, 0x1f, twistCond(cond), 1, 0x1f, Rd, ctx);
}

void csetm_(uint1 w, armReg Rd, armCond cond, assemCtxPo ctx) {
  TRACE(outMsg(logFile,"csetm%s %R\n%_",armCondNames[cond],Rd));
  encodeCnd3Reg(w, 1, 0, 0xd4, 0x1f, twistCond(cond), 0, 0x1f, Rd, ctx);
}

void csinc_(uint1 w, armReg Rd, armReg Rn, armReg Rm, armCond cond, assemCtxPo ctx) {
  TRACE(outMsg(logFile,"csinc%s %R,%R,%R\n%_",armCondNames[cond],Rd,Rn,Rm));
  encodeCnd3Reg(w, 0, 0, 0xd4, Rm, cond, 1, Rn, Rd, ctx);
}

void csinv_(uint1 w, armReg Rd, armReg Rn, armReg Rm, armCond cond, assemCtxPo ctx) {
  TRACE(outMsg(logFile,"csinv%s %R,%R,%R\n%_",armCondNames[cond],Rd,Rn,Rm));
  encodeCnd3Reg(w, 1, 0, 0xd4, Rm, cond, 0, Rn, Rd, ctx);
}

void csneg_(uint1 w, armReg Rd, armReg Rn, armReg Rm, armCond cond, assemCtxPo ctx) {
  TRACE(outMsg(logFile,"csneg%s %R,%R,%R\n%_",armCondNames[cond],Rd,Rn,Rm));
  encodeCnd3Reg(w, 1, 0, 0xd4, Rm, cond, 1, Rn, Rd, ctx);
}

void eon_sh_(uint1 w, armReg Rd, armReg Rm, armReg Rn, armShift sh, uint8 imm, assemCtxPo ctx) {
  encodeShift3Reg(w, 1, 0, 0xa, sh, 1, Rm, imm, Rn, Rd, ctx);
}

void eor_(uint1 w, armReg Rd, armReg Rn, FlexOp S2, assemCtxPo ctx) {
  TRACE(outMsg(logFile,"eor %R,%R,%F\n%_",Rd,Rn,&S2));
  switch (S2.mode) {
  case imm:
    encodeLogImm(w, 2, S2.immediate, Rn, Rd, ctx);
    return;
  case reg:
    encodeShift3Reg(w, 1, 0, 0xa, LSL, 0, S2.reg, 0, Rn, Rd, ctx);
    return;
  case shft:
    encodeShift3Reg(w, 1, 0, 0xa, S2.shift, 0, S2.reg, (uint8)(S2.immediate), Rn, Rd, ctx);
    return;
  default:
    check(False, "unsupported address mode (eor)");
  }
}

void extr_(uint1 w, armReg Rd, armReg Rn, armReg Rm, uint8 lsb, assemCtxPo ctx) {
  encodeExtrct(w, 0, w, 0, Rm, lsb, Rn, Rd, ctx);
}

void ldaddab_(armReg Rs, armReg Rt, armReg Rn, assemCtxPo ctx) {
  encodeALd3Reg(0, 0, one, zero, one, Rs, 0, Rn, Rt, ctx);
}

void ldaddalb_(armReg Rs, armReg Rt, armReg Rn, assemCtxPo ctx) {
  encodeALd3Reg(0, 0, one, one, one, Rs, 0, Rn, Rt, ctx);
}

void ldaddb_(armReg Rs, armReg Rt, armReg Rn, assemCtxPo ctx) {
  encodeALd3Reg(0, 0, zero, zero, one, Rs, 0, Rn, Rt, ctx);
}

void ldaddlb_(armReg Rs, armReg Rt, armReg Rn, assemCtxPo ctx) {
  encodeALd3Reg(0, 0, zero, one, one, Rs, 0, Rn, Rt, ctx);
}

void ldadd_(uint1 w, armReg Rs, armReg Rt, armReg Rn, assemCtxPo ctx) {
  encodeALd3Reg(2 | w, 0, zero, zero, one, Rs, 0, Rn, Rt, ctx);
}

void ldadda_(uint1 w, armReg Rs, armReg Rt, armReg Rn, assemCtxPo ctx) {
  encodeALd3Reg(2 | w, 0, one, zero, one, Rs, 0, Rn, Rt, ctx);
}

void ldaddal_(uint1 w, armReg Rs, armReg Rt, armReg Rn, assemCtxPo ctx) {
  encodeALd3Reg(2 | w, 0, one, one, one, Rs, 0, Rn, Rt, ctx);
}

void ldaddl_(uint1 w, armReg Rs, armReg Rt, armReg Rn, assemCtxPo ctx) {
  encodeALd3Reg(2 | w, 0, zero, one, one, Rs, 0, Rn, Rt, ctx);
}

void ld64b_(armReg Rn, armReg Rt, assemCtxPo ctx) {
  uint32 ins = fiv_bt(0x1f, 27) | ayt_bt(0xff, 14) | one_bt(1, 12) |
    fiv_bt(Rn, 5) | fiv_bt(Rt, 0);
  emitU32(ctx, ins);
}

void ldnp(uint1 w, armReg Rt, armReg Rt2, armReg Rn, uint8 imm, assemCtxPo ctx) {
  encodeLd3Reg(0, one_bt(w, 1), 0, 0, 0, 1, imm, Rt2, Rn, Rt, ctx);
}

void ldp_(uint1 w, armReg Rt, armReg Rt2, FlexOp Sn, assemCtxPo ctx) {
  TRACE(outMsg(logFile,"ldp %R, %R, %F\n%_",Rt,Rt2,&Sn));
  switch (Sn.mode) {
  case postX:
    encodeLd3Reg(w, 0, 0x5, 0, 1, 1, Sn.immediate >> (w + 2), Rt2, Sn.reg, Rt, ctx);
    return;
  case preX:
    encodeLd3Reg(w, 0, 0x5, 0, 3, 1, Sn.immediate >> (w + 2), Rt2, Sn.reg, Rt, ctx);
    return;
  case sOff:
    encodeLd3Reg(w, 0, 0x5, 0, 2, 1, Sn.immediate >> (w + 2), Rt2, Sn.reg, Rt, ctx);
    return;
  default:
    check(False, "unsupported address mode (ldp)");
  }
}

void ldpsw_(armReg Rt, armReg Rt2, FlexOp Sn, assemCtxPo ctx) {
  TRACE(outMsg(logFile,"ldpsw %R,%R,%F\n%_",Rt,Rt2,&Sn));
  switch (Sn.mode) {
  case postX:
    encodeLd3Reg(0, 1, 0x5, 0, 1, 1, Sn.immediate >> 2, Rt2, Sn.reg, Rt, ctx);
    return;
  case preX:
    encodeLd3Reg(0, 1, 0x5, 0, 3, 1, Sn.immediate >> 2, Rt2, Sn.reg, Rt, ctx);
    return;
  case sOff:
    encodeLd3Reg(0, 1, 0x5, 0, 2, 1, Sn.immediate >> 2, Rt2, Sn.reg, Rt, ctx);
    return;
  default:
    check(False, "unsupported address mode (ldpsw)");
  }
}

void ldpf_(uint1 w, fpReg Rt, fpReg Rt2, FlexOp Sn, assemCtxPo ctx) {
  TRACE(outMsg(logFile,"ldpf %#R, %#R, %F\n%_",Rt,Rt2,&Sn));
  check(Rt!=Rt2, "Cannot load identical pairs");
  switch (Sn.mode) {
  case postX: {
    encodeLdStPrFpIx(w, 0b11, (int8)(Sn.immediate >> (w + 2)), Rt2, Sn.reg, Rt, ctx);
    return;
  }
  case preX:
    encodeLdStPrFpIx(w, 0b111, (int8)(Sn.immediate >> (w + 2)), Rt2, Sn.reg, Rt, ctx);
    return;
  case sOff:
    encodeLdStFpPrOffset(w, 1, (int8)(Sn.immediate >> (w + 2)), Rt2, Sn.reg, Rt, ctx);
    return;
  default:
    check(False, "unsupported address mode (ldp)");
  }
}

void ldr_(uint1 w, armReg Rt, FlexOp Sn, assemCtxPo ctx) {
  TRACE(outMsg(logFile,"ldr%s %R, %F\n%_",(w?"":"w"),Rt,&Sn));
  switch (Sn.mode) {
  case postX:
    encodeLdStRegX((2 | w), 0, 1, (int16)(Sn.immediate), 1, Sn.reg, Rt, ctx);
    return;
  case preX:
    encodeLdStRegX((2 | w), 0, 1, (int16)(Sn.immediate), 3, Sn.reg, Rt, ctx);
    return;
  case sOff: {
    int32 alignMask = (1 << (w + 2)) - 1;
    if (Sn.immediate >= 0 && (Sn.immediate & alignMask) == 0 && (Sn.immediate >> (w + 2)) <= 0xfff) {
      encodeLdSt((2 | w), 0xe5, Sn.immediate >> (w + 2), Sn.reg, Rt, ctx);
    }
    else {
      check(is9bit(Sn.immediate), "invalid offset (ldr)");
      encodeLdStRegUnscaled((2 | w), 0, 1, (int16)Sn.immediate, Sn.reg, Rt, ctx);
    }
    return;
  }
  case pcRel:
    encodeLdPcLit(w, 0, Sn.lbl, Rt, ctx);
    return;
  case extnd:
    encodeSz2OpcImm3Reg((2 | w), 0x38, 1, 1, Sn.rgm, Sn.ext, (Sn.immediate != 0 ? one : zero), 2, Sn.reg,
                        Rt, ctx);
    return;
  case reg:
    encodeLdStUnPriv((2 | w), 0, 1, 0, Sn.reg, Rt, ctx);
    return;
  default:
    check(False, "unsupported address mode in ldr");
  }
}

void ldrb_(armReg Rt, FlexOp S2, assemCtxPo ctx) {
  TRACE(outMsg(logFile,"ldrb %R,%F\n%_",Rt,&S2));
  switch (S2.mode) {
  case postX:
    encode2SrcIxImmPrePost(0, 0xe, 0x1, postIndex, S2.immediate, S2.reg, Rt, ctx);
    return;
  case preX:
    encode2SrcIxImmPrePost(0, 0xe, 0x1, preIndex, S2.immediate, S2.reg, Rt, ctx);
    return;
  case sOff:
    encodeLdSt(0, 0xe5, S2.immediate, S2.reg, Rt, ctx);
    return;
  case extnd:
    encodeSz2OpcImm3Reg(0, 0x38, 1, 1, S2.rgm, S2.ext, (S2.immediate != 0 ? one : zero), 2, S2.reg, Rt, ctx);
    return;
  default:
    check(False, "unsupported address mode in ldrb");
  }
}

void ldrh_(armReg Rt, FlexOp S2, assemCtxPo ctx) {
  TRACE(outMsg(logFile,"ldrh %R,%F\n%_",Rt,&S2));
  switch (S2.mode) {
  case postX:
    encode2SrcIxImmPrePost(1, 0xe, 0x1, postIndex, S2.immediate, S2.reg, Rt, ctx);
    return;
  case preX:
    encode2SrcIxImmPrePost(1, 0xe, 0x1, preIndex, S2.immediate, S2.reg, Rt, ctx);
    return;
  case sOff:
    encodeLdSt(1, 0xe5, S2.immediate >> 1, S2.reg, Rt, ctx);
    return;
  case extnd:
    encodeSz2OpcImm3Reg(1, 0x38, 1, 1, S2.rgm, S2.ext, (S2.immediate != 0 ? one : zero), 2, S2.reg, Rt, ctx);
    return;
  default:
    check(False, "unsupported address mode in ldrh");
  }
}

void ldrsb_(uint1 w, armReg Rt, FlexOp S2, assemCtxPo ctx) {
  TRACE(outMsg(logFile,"ldrsb %R,%F\n%_",Rt,&S2));
  switch (S2.mode) {
  case postX:
    encode2SrcIxImmPrePost(0, 0xe, (2 | w), postIndex, S2.immediate, S2.reg, Rt, ctx);
    return;
  case preX:
    encode2SrcIxImmPrePost(0, 0xe, (2 | w), preIndex, S2.immediate, S2.reg, Rt, ctx);
    return;
  case sOff:
    encode2SrcIxImmPrePost(0, 0xe, (2 | w), unsignedOff, S2.immediate, S2.reg, Rt, ctx);
    return;
  case extnd:
    encodeSz2OpcImm3Reg(0, 0x38, (2 | w), 1, S2.rgm, S2.ext, (S2.immediate != 0 ? one : zero), 2, S2.reg, Rt, ctx);
    return;
  default:
    check(False, "unsupported address mode in ldrsb");
  }
}

void ldrsh_(uint1 w, armReg Rt, FlexOp S2, assemCtxPo ctx) {
  TRACE(outMsg(logFile,"ldrsh %R,%F\n%_",Rt,&S2));
  switch (S2.mode) {
  case postX:
    encode2SrcIxImmPrePost(1, 0xe, (2 | w), postIndex, S2.immediate, S2.reg, Rt, ctx);
    return;
  case preX:
    encode2SrcIxImmPrePost(1, 0xe, (2 | w), preIndex, S2.immediate, S2.reg, Rt, ctx);
    return;
  case sOff:
    encode2SrcIxImmPrePost(1, 0xe, (2 | w), unsignedOff, S2.immediate >> 1, S2.reg, Rt, ctx);
    return;
  case extnd:
    encodeSz2OpcImm3Reg(1, 0x38, (2 | w), 1, S2.rgm, S2.ext, (S2.immediate != 0 ? one : zero), 2, S2.reg, Rt, ctx);
    return;
  default:
    check(False, "unsupported address mode in ldrsh");
  }
}

void ldrsw_(armReg Rt, FlexOp S2, assemCtxPo ctx) {
  TRACE(outMsg(logFile,"ldrsw %R,%F\n%_",Rt,&S2));
  switch (S2.mode) {
  case postX:
    encode2SrcIxImmPrePost(2, 0xe, 0x2, postIndex, S2.immediate, S2.reg, Rt, ctx);
    return;
  case preX:
    encode2SrcIxImmPrePost(2, 0xe, 0x2, preIndex, S2.immediate, S2.reg, Rt, ctx);
    return;
  case sOff:
    encodeLdSt(2, 0xe6, S2.immediate >> 2, S2.reg, Rt, ctx);
    return;
  case extnd:
    encodeSz2OpcImm3Reg(2, 0x38, 2, 1, S2.rgm, S2.ext, (S2.immediate != 0 ? one : zero), 2, S2.reg, Rt, ctx);
    return;
  case pcRel:
    encodeLdPcLit(2, 0, S2.lbl, Rt, ctx);
    return;
  default:
    check(False, "unsupported address mode in ldrsw");
  }
}

void ldur_(uint1 w, armReg Rt, armReg Rn, int16 imm, assemCtxPo ctx) {
  TRACE(outMsg(logFile,"ldur %R, %R[%d]\n%_",Rt,Rn,imm));
  check(imm>=-256 && imm<=255, "immediate does not fit in nine bits");
  encodeLdStRegUnscaled((2 | w), 0, 1, imm, Rn, Rt, ctx);
}

void ldurb_(armReg Rt, armReg Rn, int16 imm, assemCtxPo ctx) {
  TRACE(outMsg(logFile,"ldurb %R, %R[%d]\n%_",Rt,Rn,imm));
  encodeLdStRegUnscaled(0, 0, 1, imm, Rn, Rt, ctx);
}

void ldurh_(armReg Rt, armReg Rn, int16 imm, assemCtxPo ctx) {
  TRACE(outMsg(logFile,"ldurh %R, %R[%d]\n%_",Rt,Rn,imm));
  encodeLdStRegUnscaled(1, 0, 1, imm, Rn, Rt, ctx);
}

void ldursb_(uint1 w, armReg Rt, armReg Rn, int16 imm, assemCtxPo ctx) {
  TRACE(outMsg(logFile,"ldursb %R, %R[%d]\n%_",Rt,Rn,imm));
  encodeLdStRegUnscaled(0, 0, (2 | ~w), imm, Rn, Rt, ctx);
}

void ldursh_(uint1 w, armReg Rt, armReg Rn, int16 imm, assemCtxPo ctx) {
  TRACE(outMsg(logFile,"ldursh %R, %R[%d]\n%_",Rt,Rn,imm));
  encodeLdStRegUnscaled(1, 0, (2 | ~w), imm, Rn, Rt, ctx);
}

void ldursw_(armReg Rt, armReg Rn, int16 imm, assemCtxPo ctx) {
  TRACE(outMsg(logFile,"ldursw %R, %R[%d]\n%_",Rt,Rn,imm));
  encodeLdStRegUnscaled(2, 0, 2, imm, Rn, Rt, ctx);
}

void ldxap_(uint1 w, armReg Rd, armReg Rt2, armReg Rn, assemCtxPo ctx) {
  TRACE(outMsg(logFile,"ldxap %R, %R, %R\n%_",Rd,Rt2,Rn));
  encodeExLdStPr(w, 1, one, XZR, 1, Rt2, Rn, Rd, ctx);
}

void ldxp_(uint1 w, armReg Rd, armReg Rt2, armReg Rn, assemCtxPo ctx) {
  TRACE(outMsg(logFile,"ldxp %R, %R, %R\n%_",Rd,Rt2,Rn));
  encodeExLdStPr(w, 1, one, XZR, 0, Rt2, Rn, Rd, ctx);
}

void ldxr_(uint1 w, armReg Rd, armReg Rn, assemCtxPo ctx) {
  TRACE(outMsg(logFile,"ldxr %R, %R\n%_",Rd,Rn));
  encodeExLdStPr(w, 1, 0, XZR, 0, XZR, Rn, Rd, ctx);
}

void ldapur_(uint1 w, armReg Rd, armReg Rn, int16 imm, assemCtxPo ctx) {
  encodeLdStUnscaled(w, 1, imm, Rn, Rd, ctx);
}

void ldapurb_(armReg Rd, armReg Rn, int16 imm, assemCtxPo ctx) {
  encodeLdRegLit(0, 1, imm, Rn, Rd, ctx);
}

void ldapursb_(uint1 w, armReg Rd, armReg Rn, int16 imm, assemCtxPo ctx) {
  encodeLdRegLit(0, (2 | ~w), imm, Rn, Rd, ctx);
}

void ldapursw_(armReg Rd, armReg Rn, int16 imm, assemCtxPo ctx) {
  encodeLdStUnscaled(2, 2, imm, Rn, Rd, ctx);
}

void ldapurh_(armReg Rd, armReg Rn, int16 imm, assemCtxPo ctx) {
  encodeLdRegLit(1, 1, imm, Rn, Rd, ctx);
}

void ldapursh_(uint1 w, armReg Rd, armReg Rn, int16 imm, assemCtxPo ctx) {
  encodeLdRegLit(0, (2 | ~w), imm, Rn, Rd, ctx);
}

void ldaxr_(uint1 w, armReg Rd, armReg Rn, assemCtxPo ctx) {
  encodeExLdStPr((2 | w), 1, one, XZR, 1, XZR, Rn, Rd, ctx);
}

void ldxrb_(armReg Rt, armReg Rn, assemCtxPo ctx) {
  encodeExLdStRg(0, 1, XZR, 0, XZR, Rn, Rt, ctx);
}

void ldaxrb_(armReg Rt, armReg Rn, assemCtxPo ctx) {
  encodeExLdStRg(0, 1, XZR, 1, XZR, Rn, Rt, ctx);
}

void ldxrh_(armReg Rt, armReg Rn, assemCtxPo ctx) {
  encodeExLdStRg(1, 1, XZR, 0, XZR, Rn, Rt, ctx);
}

void ldaxrh_(armReg Rt, armReg Rn, assemCtxPo ctx) {
  encodeExLdStRg(1, 1, XZR, 1, XZR, Rn, Rt, ctx);
}

void ldarb_(armReg Rt, armReg Rn, assemCtxPo ctx) {
  encodeLdStOrd(0, 1, XZR, 1, XZR, Rn, Rt, ctx);
}

void ldlar_(uint1 w, armReg Rt, armReg Rn, assemCtxPo ctx) {
  encodeLdStOrd((2 | w), 1, XZR, 1, XZR, Rn, Rt, ctx);
}

void ldlarb_(armReg Rt, armReg Rn, assemCtxPo ctx) {
  encodeLdStOrd(0, 1, XZR, 0, XZR, Rn, Rt, ctx);
}

void ldarh_(armReg Rt, armReg Rn, assemCtxPo ctx) {
  encodeLdStOrd(1, 1, XZR, 1, XZR, Rn, Rt, ctx);
}

void ldlarh_(armReg Rt, armReg Rn, assemCtxPo ctx) {
  encodeLdStOrd(1, 1, XZR, 0, XZR, Rn, Rt, ctx);
}

void lsl_(uint1 w, armReg Rd, armReg Rn, FlexOp S2, assemCtxPo ctx) {
  TRACE(outMsg(logFile,"lsl %R, %R, %F\n%_",Rd,Rn, &S2));
  switch (S2.mode) {
  case reg:
    encodeReg2Src(w, 0, 0, 0xd6, S2.reg, 0x8, Rn, Rd, ctx);
    return;
  case imm: {
    uint8 mod = (w ? 64 : 32);
    ubfm_(w, Rd, Rn, (-S2.immediate % mod), (mod - 1 - S2.immediate), ctx);
    return;
  }
  default:
    check(False, "unsupported address mode in lsl");
  }
}

void lsr_(uint1 w, armReg Rd, armReg Rn, FlexOp S2, assemCtxPo ctx) {
  TRACE(outMsg(logFile,"lsr %R, %R, %F\n%_",Rd,Rn, &S2));
  switch (S2.mode) {
  case reg:
    encodeReg2Src(w, 0, 0, 0xd6, S2.reg, 0x9, Rn, Rd, ctx);
    return;
  case imm: {
    ubfm_(w, Rd, Rn, S2.immediate, (0x1f | one_bt(w, 5)), ctx);
    return;
  }
  default:
    check(False, "unsupported address mode in lsr");
  }
}

void madd_(uint1 w, armReg Rd, armReg Rn, armReg Rm, armReg Ra, assemCtxPo ctx) {
  TRACE(outMsg(logFile,"madd %R, %R, %R, %R\n%_",Rd, Rn, Rm, Ra));
  encode4Reg(w, 0, 0xd8, Rm, 0, Ra, Rn, Rd, ctx);
}

void mneg_(uint1 w, armReg Rd, armReg Rm, armReg Rn, assemCtxPo ctx) {
  TRACE(outMsg(logFile,"mneg %R, %R, %R\n%_",Rd, Rn, Rm));
  encode4Reg(w, 0, 0xd8, Rm, 1, XZR, Rn, Rd, ctx);
}

void mov_(uint1 w, armReg Rd, FlexOp S1, assemCtxPo ctx) {
  TRACE(outMsg(logFile,"mov %R, %F\n%_",Rd,&S1));
  switch (S1.mode) {
  case reg:
    encodeDPRegImm(w, 0, 0x22, 0, 0, S1.reg, Rd, ctx);
    return;
  case imm: {
    if (S1.immediate < 0 && S1.immediate != -S1.immediate) {
      FlexOp Ng = {.mode = imm, .immediate = -S1.immediate};
      mov_(w, Rd, Ng, ctx); // Positive immediates are typically done is fewer instructions
      neg_(w, Rd, Rd, LSL, 0, ctx);
    }
    else {
      uint8 sh;
      uint16 imm16;
      if ((S1.immediate & 0xffffffffffff) == 0) {
        imm16 = S1.immediate >> 48;
        sh = 3;
      }
      else if ((S1.immediate & 0xffffffff) == 0 && (S1.immediate & 0xffff00000000) == S1.immediate) {
        imm16 = S1.immediate >> 32;
        sh = 2;
      }
      else if ((S1.immediate & 0xffff) == 0 && (S1.immediate & 0xffff0000) == S1.immediate) {
        imm16 = S1.immediate >> 16;
        sh = 1;
      }
      else if ((S1.immediate & 0xffff) == S1.immediate) {
        imm16 = S1.immediate;
        sh = 0;
      }
      else {
        uint16 chunk1 = (S1.immediate >> 48);
        uint16 chunk2 = (S1.immediate >> 32) & 0xffff;
        uint16 chunk3 = (S1.immediate >> 16) & 0xffff;
        uint16 chunk4 = S1.immediate & 0xffff;

        encodeImm1Reg(w, 2, 0x25, 0, chunk4, Rd, ctx);
        if (chunk3 != 0)
          encodeImm1Reg(w, 3, 0x25, 1, chunk3, Rd, ctx);
        if (chunk2 != 0)
          encodeImm1Reg(w, 3, 0x25, 2, chunk2, Rd, ctx);
        if (chunk1 != 0)
          encodeImm1Reg(w, 3, 0x25, 3, chunk1, Rd, ctx);
        return;
      }

      encodeImm1Reg(w, 2, 0x25, sh, (int16)imm16, Rd, ctx);
    }
    return;
  }
  default:
    check(False, "unsupported address mode in mov");
  }
}

void msub_(uint1 w, armReg Rd, armReg Rn, armReg Rm, armReg Ra, assemCtxPo ctx) {
  TRACE(outMsg(logFile,"msub %R, %R, %R, %R\n%_",Rd, Rm, Rn,Ra));
  encode4Reg(w, 0, 0xd8, Rm, 1, Ra, Rn, Rd, ctx);
}

void mul_(uint1 w, armReg Rd, armReg Rn, armReg Rm, assemCtxPo ctx) {
  TRACE(outMsg(logFile,"mul %R, %R, %R\n%_",Rd, Rm, Rn));
  encode4Reg(w, 0, 0xd8, Rm, 0, XZR, Rn, Rd, ctx);
}

void mvn_(uint1 w, armReg Rd, armReg Rm, armShift sh, int8 amnt, assemCtxPo ctx) {
  encodeShift3Reg(w, 0, 1, 0xa, sh, 1, Rm, amnt, XZR, Rd, ctx);
}

void neg_(uint1 w, armReg Rd, armReg Rm, armShift sh, int8 amnt, assemCtxPo ctx) {
  TRACE(outMsg(logFile,"neg %R, %R, %s 0x%x\n%_",Rd, Rm, armShiftName(sh), amnt));
  encodeShift3Reg(w, 1, 0, 0xb, sh, 0, Rm, amnt, XZR, Rd, ctx);
}

void negs_(uint1 w, armReg Rd, armReg Rm, armShift sh, int8 amnt, assemCtxPo ctx) {
  encodeShift3Reg(w, 1, 1, 0xb, sh, 0, Rm, amnt, XZR, Rd, ctx);
}

void ngc_(uint1 w, armReg Rd, armReg Rm, assemCtxPo ctx) {
  encodeImm3Reg(w, 2, 0xd0, Rm, 0, XZR, Rd, ctx);
}

void ngcs_(uint1 w, armReg Rd, armReg Rm, assemCtxPo ctx) {
  encodeImm3Reg(w, 3, 0xd0, Rm, 0, XZR, Rd, ctx);
}

void nop(assemCtxPo ctx) {
  encodeImm3Reg(1, 2, 0xa8, 0x3, 0x8, 0, 0x1f, ctx);
}

void orn_(uint1 w, armReg Rd, armReg Rn, armReg Rm, armShift sh, int8 amnt, assemCtxPo ctx) {
  encodeShift3Reg(w, 0, 1, 0xa, sh, 1, Rm, amnt, Rn, Rd, ctx);
}

void orr_(uint1 w, armReg Rd, armReg Rn, FlexOp S2, assemCtxPo ctx) {
  switch (S2.mode) {
  case imm:
    encodeLogImm(w, 1, S2.immediate, Rn, Rd, ctx);
    return;
  case reg:
    encodeShift3Reg(w, 0, 1, 0xa, LSL, 0, S2.reg, 0, Rn, Rd, ctx);
    return;
  case shft:
    encodeShift3Reg(w, 0, 1, 0xa, S2.shift, 0, S2.reg, S2.immediate, Rn, Rd, ctx);
    return;
  default:
    check(False, "unsupported address mode in mov");
  }
}

void rbit_(uint1 w, armReg Rd, armReg Rn, assemCtxPo ctx) {
  encode4Reg(w, 2, 0xd6, 0, 0, 0, Rn, Rd, ctx);
}

void ret_(armReg Rn, assemCtxPo ctx) {
  encodeBranch(2, 0x1f, 0, Rn, 0, ctx);
}

void rev_(uint1 w, armReg Rd, armReg Rn, assemCtxPo ctx) {
  encode2SrcExt(w, 1, 0, 0xd6, 0, 0, (2 | w), Rn, Rd, ctx);
}

void rev16_(uint1 w, armReg Rd, armReg Rn, assemCtxPo ctx) {
  encode2SrcExt(w, 1, 0, 0xd6, 0, 0, 1, Rn, Rd, ctx);
}

void rev32_(armReg Rd, armReg Rn, assemCtxPo ctx) {
  encode2SrcExt(1, 1, 0, 0xd6, 0, 0, 2, Rn, Rd, ctx);
}

void ror_(uint1 w, armReg Rd, armReg Rn, FlexOp S2, assemCtxPo ctx) {
  switch (S2.mode) {
  case imm:
    encodeExtrct(w, 0, w, 0, Rn, S2.immediate, Rn, Rd, ctx);
    return;
  case reg:
    encodeReg2Src(w, 0, 0, 0xd6, S2.reg, 0x0b, Rn, Rd, ctx);
    return;
  default:
    check(False, "unsupported address mode (asr)");
  }
}

void rorv_(uint1 w, armReg Rd, armReg Rn, armReg Rm, assemCtxPo ctx) {
  encodeImm3Reg(w, 0, 0xd6, Rm, 0xb, Rn, Rd, ctx);
}

void sbc_(uint1 w, armReg Rd, armReg Rn, armReg Rm, assemCtxPo ctx) {
  encodeImm3Reg(w, 2, 0xd0, Rm, 0, Rn, Rd, ctx);
}

void sbcs_(uint1 w, armReg Rd, armReg Rn, armReg Rm, assemCtxPo ctx) {
  encodeImm3Reg(w, 3, 0xd0, Rm, 0, Rn, Rd, ctx);
}

void sbfiz_(uint1 w, armReg Rd, armReg Rn, int8 lsb, int8 width, assemCtxPo ctx) {
  encodeDPReg2Imm(w, 0, 0x26, w, (-lsb % 64), width - 1, Rn, Rd, ctx);
}

void sbfm_(uint1 w, armReg Rd, armReg Rn, uint8 immr, uint8 imms, assemCtxPo ctx) {
  encodeImmRegReg(w, 0, w, immr, imms, Rn, Rd, ctx);
}

void ubfm_(uint1 w, armReg Rd, armReg Rn, uint8 immr, uint8 imms, assemCtxPo ctx) {
  encodeImmRegReg(w, 2, w, immr, imms, Rn, Rd, ctx);
}

void sbfx_(uint1 w, armReg Rd, armReg Rn, int8 lsb, int8 width, assemCtxPo ctx) {
  encodeDPReg2Imm(w, 0, 0x26, w, lsb, (lsb + width - 1), Rn, Rd, ctx);
}

void sdiv_(uint1 w, armReg Rd, armReg Rn, armReg Rm, assemCtxPo ctx) {
  encodeReg2Src(w, 0, 0, 0xd6, Rm, 3, Rn, Rd, ctx);
}

void smaddl_(armReg Rd, armReg Rn, armReg Rm, armReg Ra, assemCtxPo ctx) {
  encode4Reg(1, 0, 0xd9, Rm, 0, Ra, Rn, Rd, ctx);
}

void smnegl_(armReg Rd, armReg Rn, armReg Rm, assemCtxPo ctx) {
  encode4Reg(1, 0, 0xd9, Rm, 1, XZR, Rn, Rd, ctx);
}

void smsubl_(armReg Rd, armReg Rn, armReg Rm, armReg Ra, assemCtxPo ctx) {
  encode4Reg(1, 0, 0xd9, Rm, 1, Ra, Rn, Rd, ctx);
}

void smulh_(armReg Rd, armReg Rn, armReg Rm, assemCtxPo ctx) {
  encode4Reg(1, 0, 0xda, Rm, 0, XZR, Rn, Rd, ctx);
}

void smull_(armReg Rd, armReg Rn, armReg Rm, assemCtxPo ctx) {
  encode4Reg(1, 0, 0xd9, Rm, 0, XZR, Rn, Rd, ctx);
}

void stllrb_(armReg Rt, armReg Rn, assemCtxPo ctx) {
  encodeLdStOrd(0, 0, XZR, 0, XZR, Rn, Rt, ctx);
}

void stllrh_(armReg Rt, armReg Rn, assemCtxPo ctx) {
  encodeLdStOrd(1, 0, XZR, 0, XZR, Rn, Rt, ctx);
}

void stllr_(uint1 w, armReg Rt, armReg Rn, assemCtxPo ctx) {
  encodeLdStOrd((2 | w), 0, XZR, 0, XZR, Rn, Rt, ctx);
}

void stlr_(uint1 w, armReg Rt, armReg Rn, assemCtxPo ctx) {
  encodeLdStOrd((2 | w), 0, XZR, 1, XZR, Rn, Rt, ctx);
}

void stlrb_(armReg Rt, armReg Rn, assemCtxPo ctx) {
  encodeLdStOrd(0, 0, XZR, 1, XZR, Rn, Rt, ctx);
}

void stlrh_(armReg Rt, armReg Rn, assemCtxPo ctx) {
  encodeLdStOrd(1, 0, XZR, 1, XZR, Rn, Rt, ctx);
}

void stlur_(uint1 w, armReg Rd, armReg Rn, uint16 imm, assemCtxPo ctx) {
  TRACE(outMsg(logFile,"stlur %R, %R[%d]\n%_",Rd,Rn,imm));
  encodeLdRegLit((2 | w), 0, (int16)imm, Rn, Rd, ctx);
}

void stlurb_(armReg Rd, armReg Rn, uint16 imm, assemCtxPo ctx) {
  TRACE(outMsg(logFile,"stlurb %R, %R[%d]\n%_",Rd,Rn,imm));
  encodeLdRegLit(0, 0, (int16)imm, Rn, Rd, ctx);
}

void stlurh_(armReg Rd, armReg Rn, uint16 imm, assemCtxPo ctx) {
  TRACE(outMsg(logFile,"stlurh %R, %R[%d]\n%_",Rd,Rn,imm));
  encodeLdRegLit(1, 0, (int16)imm, Rn, Rd, ctx);
}

void stlxr_(uint1 w, armReg Rs, armReg Rt, armReg Rn, assemCtxPo ctx) {
  TRACE(outMsg(logFile,"stlxr %R, %R, %R\n%_",Rs,Rt,Rn));
  encodeSz4Reg((2 | w), 0x8, 0, Rs, 1, 0x1f, Rn, Rt, ctx);
}

void stlxrb_(armReg Rs, armReg Rt, armReg Rn, assemCtxPo ctx) {
  TRACE(outMsg(logFile,"stlxrb %R, %R, %R\n%_",Rs,Rt,Rn));
  encodeExLdStPr(0, 0, one, Rs, 0, XZR, Rn, Rt, ctx);
}

void stxrh_(armReg Rs, armReg Rt, armReg Rn, assemCtxPo ctx) {
  TRACE(outMsg(logFile,"stxrh %R, %R, %R\n%_",Rs,Rt,Rn));
  encodeExLdStPr(1, 0, one, Rs, 1, XZR, Rn, Rt, ctx);
}

void stlxrh_(armReg Rs, armReg Rt, armReg Rn, assemCtxPo ctx) {
  TRACE(outMsg(logFile,"stlxrh %R, %R, %R\n%_",Rs,Rt,Rn));
  encodeExLdStPr(1, 0, one, Rs, 1, XZR, Rn, Rt, ctx);
}

void stnp_(uint1 w, armReg Rt, armReg Rt2, armReg Rn, uint8 imm, assemCtxPo ctx) {
  TRACE(outMsg(logFile,"stnp %R, %R, %R, #%d\n%_",Rt,Rt2,Rn,imm));
  encodeLd3Reg(0, one_bt(w, 1), 0, 0, 0, 0, imm, Rt2, Rn, Rt, ctx);
}

void stp_(uint1 w, armReg Rt, armReg Rt2, FlexOp Sn, assemCtxPo ctx) {
  TRACE(outMsg(logFile,"stp %R, %R, %F\n%_",Rt,Rt2,&Sn));
  switch (Sn.mode) {
  case postX:
    encodeLdStPrPostIx(one, 0, 0, 0, (int8)(Sn.immediate >> (w + 2)), Rt2, Sn.reg, Rt, ctx);
    return;
  case preX:
    encodeLdStPrPreIx(w << 1, 0, 0, (int8)(Sn.immediate >> (w + 2)), Rt2, Sn.reg, Rt, ctx);
    return;
  case sOff:
    encodeLdStPrOffset(w << 1, 2, 0, (int8)(Sn.immediate >> (w + 2)), Rt2, Sn.reg, Rt, ctx);
    return;
  default:
    check(False, "unsupported address mode (ldp)");
  }
}

void stpf_(uint1 w, fpReg Rt, fpReg Rt2, FlexOp Sn, assemCtxPo ctx) {
  TRACE(outMsg(logFile,"stpf %#R, %#R, %F\n%_",Rt,Rt2,&Sn));
  switch (Sn.mode) {
  case postX: {
    encodeLdStPrFpIx(w, 0b010, (int8)(Sn.immediate >> (w + 2)), Rt2, Sn.reg, Rt, ctx);
    return;
  }
  case preX:
    encodeLdStPrFpIx(w, 0b110, (int8)(Sn.immediate >> (w + 2)), Rt2, Sn.reg, Rt, ctx);
    return;
  case sOff:
    encodeLdStFpPrOffset(w, 0, (int8)(Sn.immediate >> (w + 2)), Rt2, Sn.reg, Rt, ctx);
    return;
  default:
    check(False, "unsupported address mode (ldp)");
  }
}

void str_(uint1 w, armReg Rt, FlexOp Sn, assemCtxPo ctx) {
  TRACE(outMsg(logFile,"str %R,%F\n%_",Rt,&Sn));
  switch (Sn.mode) {
  case extnd:
    encodeSz2OpcImm3Reg((2 | w), 0x38, 0, 1, Sn.rgm, Sn.ext, Sn.immediate != 0, 2, Sn.reg, Rt, ctx);
    return;
  case postX:
    encodeLdStRegX((2 | w), 0, 0, (int16)Sn.immediate, 1, Sn.reg, Rt, ctx);
    return;
  case preX:
    encodeLdStRegX((2 | w), 0, 0, (int16)Sn.immediate, 3, Sn.reg, Rt, ctx);
    return;
  case sOff: {
    int32 alignMask = (1 << (w + 2)) - 1;
    if (Sn.immediate >= 0 && (Sn.immediate & alignMask) == 0 && (Sn.immediate >> (w + 2)) <= 0xfff) {
      encodeLdSt((2 | w), 0xe4, Sn.immediate >> (w + 2), Sn.reg, Rt, ctx);
    }
    else {
      check(is9bit(Sn.immediate), "invalid offset (str)");
      encodeLdStRegUnscaled((2 | w), 0, 0, (int16)Sn.immediate, Sn.reg, Rt, ctx);
    }
    return;
  }
  default:
    check(False, "unsupported address mode (str)");
  }
}

void strb_(armReg Rt, FlexOp Sn, assemCtxPo ctx) {
  TRACE(outMsg(logFile,"strb %R,%F\n%_",Rt,&Sn));
  switch (Sn.mode) {
  case extnd:
    encodeSz2OpcImm3Reg(0, 0x38, 0, 1, Sn.rgm, Sn.ext, Sn.immediate != 0, 2, Sn.reg, Rt, ctx);
    return;
  case postX:
    encodeLdStRegX(0, 0, 0, (int16)Sn.immediate, 1, Sn.reg, Rt, ctx);
    return;
  case preX:
    encodeLdStRegX(0, 0, 0, (int16)Sn.immediate, 3, Sn.reg, Rt, ctx);
    return;
  case sOff:
    encodeLdSt(0, 0xe4, Sn.immediate, Sn.reg, Rt, ctx);
    return;
  default:
    check(False, "unsupported address mode (strb)");
  }
}

void strh_(armReg Rt, FlexOp Sn, assemCtxPo ctx) {
  TRACE(outMsg(logFile,"strh %R,%F\n%_",Rt,&Sn));
  switch (Sn.mode) {
  case extnd:
    encodeSz2OpcImm3Reg(1, 0x38, 0, 1, Sn.rgm, Sn.ext, Sn.immediate != 0, 2, Sn.reg, Rt, ctx);
    return;
  case postX:
    encodeLdStRegX(1, 0, 0, (int16)Sn.immediate, 1, Sn.reg, Rt, ctx);
    return;
  case preX:
    encodeLdStRegX(1, 0, 0, (int16)Sn.immediate, 3, Sn.reg, Rt, ctx);
    return;
  case sOff:
    encodeLdSt(1, 0xe4, Sn.immediate >> 1, Sn.reg, Rt, ctx);
    return;
  default:
    check(False, "unsupported address mode (strb)");
  }
}

void strf_(uint1 w, fpReg Rt, FlexOp Sn, assemCtxPo ctx) {
  TRACE(outMsg(logFile,"strf %R,%F\n%_",Rt,&Sn));
  switch (Sn.mode) {
  case postX:
    encodeFpLdStPostX((2 | w), 0x0, Sn.immediate, Sn.reg, Rt, ctx);
    return;
  case preX:
    encodeFpLdStPreX((2 | w), 0x0, Sn.immediate, Sn.reg, Rt, ctx);
    return;
  case sOff: {
    int32 alignMask = (1 << (w + 2)) - 1;
    if (Sn.immediate >= 0 && (Sn.immediate & alignMask) == 0 && (Sn.immediate >> (w + 2)) <= 0xfff) {
      encodeFpLdStOffX((2 | w), 0x0, Sn.immediate >> (w + 2), Sn.reg, Rt, ctx);
    }
    else {
      check(is9bit(Sn.immediate), "invalid offset (strf)");
      encodeFpLdStUnscaled((2 | w), 0x0, (int16)Sn.immediate, Sn.reg, Rt, ctx);
    }
    return;
  }
  default:
    check(False, "unsupported address mode (strf)");
  }
}

void ldrf_(uint1 w, fpReg Rt, FlexOp Sn, assemCtxPo ctx) {
  TRACE(outMsg(logFile,"ldrf %#R,%F\n%_",Rt,&Sn));
  switch (Sn.mode) {
  case postX:
    encodeFpLdStPostX((2 | w), 0x1, Sn.immediate, Sn.reg, Rt, ctx);
    return;
  case preX:
    encodeFpLdStPreX((2 | w), 0x1, Sn.immediate, Sn.reg, Rt, ctx);
    return;
  case sOff: {
    int32 alignMask = (1 << (w + 2)) - 1;
    if (Sn.immediate >= 0 && (Sn.immediate & alignMask) == 0 && (Sn.immediate >> (w + 2)) <= 0xfff) {
      encodeFpLdStOffX((2 | w), 0x1, Sn.immediate >> (w + 2), Sn.reg, Rt, ctx);
    }
    else {
      check(is9bit(Sn.immediate), "invalid offset (ldrf)");
      encodeFpLdStUnscaled((2 | w), 0x1, (int16)Sn.immediate, Sn.reg, Rt, ctx);
    }
    return;
  }
  default:
    check(False, "unsupported address mode (ldrf)");
  }
}

void ldtr_(uint1 w, armReg Rt, armReg Rn, int16 imm, assemCtxPo ctx) {
  TRACE(outMsg(logFile,"ldtr %R,%R[%d]\n%_",Rt,Rn,imm));
  encodeLdStUnPriv((2 | w), 0, 1, imm, Rn, Rt, ctx);
}

void ldtrb_(armReg Rt, armReg Rn, int16 imm, assemCtxPo ctx) {
  TRACE(outMsg(logFile,"ldtrb %R,%R[%d]\n%_",Rt,Rn,imm));
  encodeLdStUnPriv(0, 0, 1, imm, Rn, Rt, ctx);
}

void ldtrh_(armReg Rt, armReg Rn, int16 imm, assemCtxPo ctx) {
  TRACE(outMsg(logFile,"ldtrh %R,%R[%d]\n%_",Rt,Rn,imm));
  encodeLdStUnPriv(1, 0, 1, imm, Rn, Rt, ctx);
}

void ldtrsh_(uint1 w, armReg Rt, armReg Rn, int16 imm, assemCtxPo ctx) {
  TRACE(outMsg(logFile,"ldtrsh %R,%R[%d]\n%_",Rt,Rn,imm));
  encodeLdStUnPriv(1, 0, (2 | ~w), imm, Rn, Rt, ctx);
}

void sttr_(uint1 w, armReg Rt, armReg Rn, int16 imm, assemCtxPo ctx) {
  TRACE(outMsg(logFile,"sttr %R,%R[%d]\n%_",Rt,Rn,imm));
  encodeLdStUnPriv((2 | w), 0, 0, imm, Rn, Rt, ctx);
}

void sttrb_(armReg Rt, armReg Rn, int16 imm, assemCtxPo ctx) {
  TRACE(outMsg(logFile,"sttrb %R,%R[%d]\n%_",Rt,Rn,imm));
  encodeLdStUnPriv(0, 0, 0, imm, Rn, Rt, ctx);
}

void sttrh_(armReg Rt, armReg Rn, int16 imm, assemCtxPo ctx) {
  TRACE(outMsg(logFile,"sttrh %R,%R[%d]\n%_",Rt,Rn,imm));
  encodeLdStUnPriv(1, 0, 0, imm, Rn, Rt, ctx);
}

void stur_(uint1 w, armReg Rt, armReg Rn, int16 imm, assemCtxPo ctx) {
  TRACE(outMsg(logFile,"stur %R,%R[%d]\n%_",Rt,Rn,imm));
  encodeLdStRegUnscaled((2 | w), 0, 0, imm, Rn, Rt, ctx);
}

void sturb_(armReg Rt, armReg Rn, int16 imm, assemCtxPo ctx) {
  TRACE(outMsg(logFile,"sturb %R,%R[%d]\n%_",Rt,Rn,imm));
  encodeLdStRegUnscaled(0, 0, 0, imm, Rn, Rt, ctx);
}

void sturh_(armReg Rt, armReg Rn, int16 imm, assemCtxPo ctx) {
  TRACE(outMsg(logFile,"sturh %R,%R[%d]\n%_",Rt,Rn,imm));
  encodeLdStRegUnscaled(1, 0, 0, imm, Rn, Rt, ctx);
}

void sub_(uint1 w, armReg Rd, armReg Rn, FlexOp S2, assemCtxPo ctx) {
  TRACE(outMsg(logFile,"sub %R,%R,%F\n%_",Rd,Rn,&S2));
  switch (S2.mode) {
  case imm: {
    // Immediate value
    encodeAddSubImm(w, 1, 0, 0x22, (int32)S2.immediate, Rn, Rd, ctx);
    return;
  }
  case shft: // Shift mode
    encode3Reg7Imm(w, 1, 0, 0xb, S2.shift, 0, S2.reg, S2.immediate, Rn, Rd, ctx);
    return;
  case reg: // register
    encode3Reg7Imm(w, 1, 0, 0xb, 0, 0, S2.reg, 0, Rn, Rd, ctx);
    return;
  case extnd:
    encode2SrcExt(w, 1, 0, 0x59, S2.reg, S2.ext, S2.immediate, Rn, Rd, ctx);
    return;
  default:
    check(False, "unsupported address mode (add)");
  }
}

void subs_(uint1 w, armReg Rd, armReg Rn, FlexOp S2, assemCtxPo ctx) {
  TRACE(outMsg(logFile,"subs %R,%R,%F\n%_",Rd,Rn,&S2));
  switch (S2.mode) {
  case imm: {
    // Immediate value
    encodeAddSubImm(w, 1, 1, 0x22, (int32)S2.immediate, Rn, Rd, ctx);
    return;
  }
  case shft: // Shift mode
    encode3Reg7Imm(w, 1, 1, 0xb, S2.shift, 0, S2.reg, S2.immediate, Rn, Rd, ctx);
    return;
  case reg: // register
    encode3Reg7Imm(w, 1, 1, 0xb, 0, 0, S2.reg, 0, Rn, Rd, ctx);
    return;
  case extnd:
    encode2SrcExt(w, 1, 1, 0x59, S2.reg, S2.ext, S2.immediate, Rn, Rd, ctx);
    return;
  default:
    check(False, "unsupported address mode (add)");
  }
}

void sxtb(uint1 w, armReg Rd, armReg Rn, assemCtxPo ctx) {
  TRACE(outMsg(logFile,"sxtb %R,%R\n%_",Rd,Rn));
  sbfm_(w, Rd, Rn, 0, 7, ctx);
}

void sxth(uint1 w, armReg Rd, armReg Rn, assemCtxPo ctx) {
  TRACE(outMsg(logFile,"sxth %R,%R\n%_",Rd,Rn));
  sbfm_(w, Rd, Rn, 0, 15, ctx);
}

void sxtw_(armReg Rd, armReg Rn, assemCtxPo ctx) {
  TRACE(outMsg(logFile,"sxtw %R,%R\n%_",Rd,Rn));
  sbfm_(1, Rd, Rn, 0, 31, ctx);
}

void stlxp_(uint1 w, armReg Rd, armReg Rt2, armReg Rn, assemCtxPo ctx) {
  TRACE(outMsg(logFile,"stlxp %R, %R, %R\n%_",Rd,Rt2,Rn));
  encodeExLdStPr(w, 0, one, XZR, 1, Rt2, Rn, Rd, ctx);
}

void stxp_(uint1 w, armReg Rd, armReg Rt2, armReg Rn, assemCtxPo ctx) {
  TRACE(outMsg(logFile,"stxp %R, %R, %R\n%_",Rd,Rt2,Rn));
  encodeExLdStPr(w, 0, one, XZR, 0, Rt2, Rn, Rd, ctx);
}

void stxr_(uint1 w, armReg Rs, armReg Rt, armReg Rn, assemCtxPo ctx) {
  TRACE(outMsg(logFile,"stxr %R, %R, %R\n%_",Rs,Rt,Rn));
  encodeExLdStPr((2 | w), 0, one, Rs, 0, Rn, Rn, Rt, ctx);
}

void stxrb_(armReg Rs, armReg Rt, armReg Rn, assemCtxPo ctx) {
  TRACE(outMsg(logFile,"stxrb %R, %R, %R\n%_",Rs,Rt,Rn));
  encodeExLdStPr(0, 0, one, Rs, 0, XZR, Rn, Rt, ctx);
}

void tbnz_(uint1 w, armReg Rt, uint8 pos, codeLblPo lbl, assemCtxPo ctx) {
  TRACE(outMsg(logFile,"tbnz %R, %d, %E\n%_",Rt,pos,lbl));
  encodeTstBr(w, 1, pos, lbl, Rt, ctx);
}

void tbz_(uint1 w, armReg Rt, uint8 pos, codeLblPo lbl, assemCtxPo ctx) {
  TRACE(outMsg(logFile,"tbz %R, %d, %E\n%_",Rt,pos,lbl));
  encodeTstBr(w, 0, pos, lbl, Rt, ctx);
}

void tst_(uint1 w, armReg Rn, FlexOp S2, assemCtxPo ctx) {
  ands_(w, XZR, Rn, S2, ctx);
}

void udiv_(uint1 w, armReg Rd, armReg Rn, armReg Rm, assemCtxPo ctx) {
  TRACE(outMsg(logFile,"udiv %R,%R,%R\n%_",Rd,Rn,Rm));
  encodeReg2Src(w, 0, 0, 0xd6, Rm, 2, Rn, Rd, ctx);
}

void umaddl_(armReg Rd, armReg Rn, armReg Rm, armReg Ra, assemCtxPo ctx) {
  TRACE(outMsg(logFile,"umaddl %R, %R, %R, %R\n%_",Rd,Rn,Rm,Ra));
  encode4Reg(1, 0, 0xdd, Rm, 0, Ra, Rn, Rd, ctx);
}

void umnegl_(armReg Rd, armReg Rn, armReg Rm, assemCtxPo ctx) {
  TRACE(outMsg(logFile,"umnegl %R, %R, %R\n%_",Rd,Rn,Rm));
  encode4Reg(1, 0, 0xdd, Rm, 1, XZR, Rn, Rd, ctx);
}

void umsubl_(armReg Rd, armReg Rn, armReg Rm, armReg Ra, assemCtxPo ctx) {
  TRACE(outMsg(logFile,"umsubl %R, %R, %R, %R\n%_",Rd,Rn,Rm,Ra));
  encode4Reg(1, 0, 0xdd, Rm, 1, Ra, Rn, Rd, ctx);
}

void umulh_(armReg Rd, armReg Rn, armReg Rm, assemCtxPo ctx) {
  TRACE(outMsg(logFile,"umulh %R, %R, %R\n%_",Rd,Rn,Rm));
  encode4Reg(1, 0, 0xde, Rm, 0, XZR, Rn, Rd, ctx);
}

void umull_(armReg Rd, armReg Rn, armReg Rm, assemCtxPo ctx) {
  TRACE(outMsg(logFile,"umull %R, %R, %R\n%_",Rd,Rn,Rm));
  encode4Reg(1, 0, 0xdd, Rm, 0, XZR, Rn, Rd, ctx);
}

void fabs_(Precision p, fpReg Rd, fpReg Rn, assemCtxPo ctx) {
  TRACE(outMsg(logFile,"fabs %#R, %#R\n%_",Rd,Rn));
  encodeScalarOp(p, 0b110000, 0, Rn, Rd, ctx);
}

// Round to integral, toward zero (truncate). encodeScalarOp's `Rm` parameter is reused
// here as the top bits of the real 1-source opcode (0b00101_110000 = FRINTZ's encoding,
// verified against `as`'s actual output for `frintz d0,d1`/`frintz s2,s3` -- this is not
// the general 1-source pattern fabs_ uses (which happens to have those bits at zero).
void frintz_(Precision p, fpReg Rd, fpReg Rn, assemCtxPo ctx) {
  TRACE(outMsg(logFile,"frintz %#R, %#R\n%_",Rd,Rn));
  encodeScalarOp(p, 0b110000, 0b00101, Rn, Rd, ctx);
}

void fadd_(Precision p, fpReg Rd, fpReg Rn, fpReg Rm, assemCtxPo ctx) {
  TRACE(outMsg(logFile,"fadd %#R, %#R, %#R\n%_",Rd,Rn,Rm));
  encodeScalarOp(p, 0b001010, Rm, Rn, Rd, ctx);
}

void fsub_(Precision p, fpReg Rd, fpReg Rn, fpReg Rm, assemCtxPo ctx) {
  TRACE(outMsg(logFile,"fsub %#R, %#R, %#R\n%_",Rd,Rn,Rm));
  encodeScalarOp(p, 0b001110, Rm, Rn, Rd, ctx);
}

void fmul_(Precision p, fpReg Rd, fpReg Rn, fpReg Rm, assemCtxPo ctx) {
  TRACE(outMsg(logFile,"mul %#R, %#R, %#R\n%_",Rd,Rn,Rm));
  encodeScalarOp(p, 0b000010, Rm, Rn, Rd, ctx);
}

void fdiv_(Precision p, fpReg Rd, fpReg Rn, fpReg Rm, assemCtxPo ctx) {
  TRACE(outMsg(logFile,"fdiv %#R, %#R, %#R\n%_",Rd,Rn,Rm));
  encodeScalarOp(p, 0b000110, Rm, Rn, Rd, ctx);
}

void fmadd_(Precision p, fpReg Rd, fpReg Rn, fpReg Rm, fpReg Ra, assemCtxPo ctx) {
  TRACE(outMsg(logFile,"fmadd %#R, %#R, %#R, %#R\n%_",Rd,Rn,Rm,Ra));
  uint32 ins = ayt_bt(0b11111, 24) | two_bt(p, 22) | fiv_bt(Rm, 16) |
    one_bt(0, 15) | fiv_bt(Ra, 10) |
    fiv_bt(Rn, 5) | fiv_bt(Rd, 0);
  emitU32(ctx, ins);
}

void fmsub_(Precision p, fpReg Rd, fpReg Rn, fpReg Rm, fpReg Ra, assemCtxPo ctx) {
  TRACE(outMsg(logFile,"fmsub %#R, %#R, %#R, %#R\n%_",Rd,Rn,Rm,Ra));
  uint32 ins = ayt_bt(0b11111, 24) | two_bt(p, 22) | fiv_bt(Rm, 16) |
    one_bt(1, 15) | fiv_bt(Ra, 10) |
    fiv_bt(Rn, 5) | fiv_bt(Rd, 0);
  emitU32(ctx, ins);
}

void fcmp_(Precision p, fpReg Rn, fpReg Rm, assemCtxPo ctx) {
  TRACE(outMsg(logFile,"fcmp %#R, %#R\n%_",Rn,Rm));
  uint32 ins = ayt_bt(0b11110, 24) | two_bt(p, 22) | one_bt(1, 21) | fiv_bt(Rm, 16) |
    one_bt(1, 13) | fiv_bt(Rn, 5);
  emitU32(ctx, ins);
}

void fmov_(Precision p, FlexOp d, FlexOp s, assemCtxPo ctx) {
  TRACE(outMsg(logFile,"fmov %F, %F\n%_",&d,&s));
  switch (d.mode) {
  case reg: {
    switch (s.mode) {
    case fp: {
      encodeFpMovOp(1, p, 0, 0b11000, s.fpReg, d.reg, ctx);
      return;
    }
    case imm:
    default:
      check(False, "unsupported address mode (fmov)");
    }
  }
  case fp: {
    switch (s.mode) {
    case reg: {
      encodeFpMovOp(1, p, 0, 0b11100, s.reg, d.fpReg, ctx);
      return;
    }
    case fp: {
      encodeFpMovOp(0, p, 0, 1, s.fpReg, d.fpReg, ctx);
      return;
    }
    case imm: {
      uint32 ins = ayt_bt(0b0011110, 24) | two_bt(p, 22) | one_bt(0b1, 21) |
        ayt_bt(s.immediate, 13) | one_bt(1, 12) | fiv_bt(d.fpReg, 0);
      emitU32(ctx, ins);
      return;
    }
    default:
      check(False, "unsupported address mode (fmov)");
    }
  }
  default:
    check(False, "unsupported address mode (fmov)");
  }
}

logical sameFlexOp(FlexOp a, FlexOp b) {
  return a.mode == b.mode && a.rgm == b.rgm && a.ext == b.ext && a.shift == b.shift && a.immediate == b.immediate && a.
    reg == b.reg;
}

logical isRegisterOp(FlexOp a) {
  return a.mode == reg;
}

logical isOffsetOp(FlexOp a) {
  return a.mode == sOff;
}
