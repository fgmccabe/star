//
// Created by Francis McCabe on 9/8/24.
//

#include "arm64P.h"
#include "macros.h"
#include "jitP.h"

registerMap defltAvailRegSet() {
  return 1u << X0 | 1u << X1 | 1u << X2 | 1u << X3 | 1u << X4 | 1u << X5 | 1u << X6 | 1u << X7 | 1u << X8 | 1u << X9 |
    1u << X10 | 1u << X11;
}

registerMap emptyRegSet() {
  return 0;
}

registerMap fixedRegSet(armReg Rg) {
  return 1u << Rg;
}

registerMap mapUnion(registerMap a, registerMap b) {
  return a | b;
}

registerMap allocReg(registerMap from, armReg Rg) {
  check((from & ((uint64)1u << Rg)) != 0, "register not free");
  return (from & (~((uint64)1u << Rg)));
}

registerMap freeReg(registerMap from, armReg Rg) {
  // check((from & ((uint64)1u << Rg)) == 0, "register already free");
  return (from | ((uint64)1u << Rg));
}

registerMap dropReg(registerMap map, armReg Rg) {
  return (map & (~((uint64)1u << Rg)));
}

registerMap addReg(registerMap from, armReg Rg) {
  return (from | ((uint64)1u << Rg));
}

logical isRegInMap(registerMap from, armReg Rg) {
  return ((from & ((uint64)1u << Rg)) != 0);
}

armReg nxtAvailReg(registerMap from) {
  for (uint32 ix = 0; ix < 64u; ix++) {
    uint64 mask = (uint64)1u << ix;
    if ((from & mask) != 0)
      return ix;
  }
  return XZR;
}

void processRegisterMap(registerMap set, regProc proc, void* cl) {
  for (uint32 ix = 0; ix < 64u; ix++) {
    uint64 mask = (uint64)1u << ix;
    if ((set & mask) != 0)
      proc((armReg)ix, cl);
  }
}

void revProcessRegisterMap(registerMap set, regProc proc, void* cl) {
  for (uint32 ix = 64u; ix > 0;) {
    ix--;
    uint64 mask = (uint64)1u << ix;
    if ((set & mask) != 0)
      proc((armReg)ix, cl);
  }
}

static void svRegisters(assemCtxPo ctx, registerMap regs, armReg Rg) {
  armReg nxt = nxtAvailReg(regs);

  if (nxt == XZR) {
    if (Rg != XZR)
      stp(Rg, XZR, PRX(SP, -16));
  }
  else if (Rg == XZR)
    svRegisters(ctx, dropReg(regs, nxt), nxt);
  else {
    stp(Rg, nxt, PRX(SP, -16));
    svRegisters(ctx, dropReg(regs, nxt), XZR);
  }
}

void saveRegisters(assemCtxPo ctx, registerMap regs) {
  svRegisters(ctx, regs, XZR);
}

static void restRegisters(assemCtxPo ctx, registerMap regs, armReg Rg) {
  armReg nxt = nxtAvailReg(regs);

  if (nxt == XZR) {
    if (Rg != XZR)
      ldp(Rg, XZR, PSX(SP, 16));
  }
  else if (Rg == XZR)
    restRegisters(ctx, dropReg(regs, nxt), nxt);
  else {
    restRegisters(ctx, dropReg(regs, nxt), XZR);
    ldp(Rg, nxt, PSX(SP, 16));
  }
}

void restoreRegisters(assemCtxPo ctx, registerMap regs) {
  restRegisters(ctx, regs, XZR);
}

typedef struct {
  ioPo out;
  char* sep;
} ShowRegInfo;

static void showReg(armReg rg, void* cl) {
  ShowRegInfo* info = (ShowRegInfo*)cl;
  outMsg(info->out, "%s%R", info->sep, rg);
  info->sep = ", ";
}

void dRegisterMap(registerMap regs) {
  showRegisterMap(logFile, regs);
}

void showRegisterMap(ioPo out, registerMap regs) {
  outMsg(logFile, "registers: {");
  ShowRegInfo info = {.out = out, .sep = ""};
  processRegisterMap(regs, showReg, &info);
  outMsg(logFile, "}\n%_");
}

retCode loadCGlobal(assemCtxPo ctx, armReg reg, void* address) {
  mov(reg, IM((integer) address));
  ldr(reg, OF(reg, 0));
  return Ok;
}

void load(assemCtxPo ctx, armReg dst, armReg src, int64 offset) {
  if (is9bit(offset))
    ldur(dst, src, offset);
  else {
    mov(dst, IM(offset));
    ldr(dst, EX2(src, dst, U_XTX, 0));
  }
}

void store(assemCtxPo ctx, armReg src, armReg dst, int64 offset, registerMap freeRegs) {
  if (is9bit(offset))
    stur(src, dst, offset);
  else {
    registerMap avail = dropReg(dropReg(freeRegs, src), dst);
    armReg tmp = nxtAvailReg(avail);
    if (tmp != XZR) {
      mov(tmp, IM(offset));
      str(src, EX2(dst, tmp, U_XTX, 0));
    }
    else {
      check(dst != SP, "cannot spill via SP when dst is SP");
      armReg save = (src != X0 && dst != X0) ? X0 : (src != X1 && dst != X1) ? X1 : X2;
      stp(save, XZR, PRX(SP, -16));
      mov(save, IM(offset));
      str(src, EX2(dst, save, U_XTX, 0));
      ldp(save, XZR, PSX(SP, 16));
    }
  }
}

void move(assemCtxPo ctx, FlexOp dst, FlexOp src, registerMap freeRegs) {
  switch (dst.mode) {
  case reg: {
    switch (src.mode) {
    case reg:
    case imm:
      mov(dst.reg, src);
      return;
    case fp:
      fmov(dst, src);
      return;
    case sOff:
      load(ctx, dst.reg, src.reg, src.immediate);
      return;
    default:
      check(False, "unsupported source mode");
      return;
    }
  }
  case fp: {
    switch (src.mode) {
    case reg:
    case fp:
      fmov(dst, src);
      return;
    case sOff:
      fldr(dst.fpReg, src);
      return;
    default:
      check(False, "unsupported source mode");
      return;
    }
  }
  case sOff: {
    switch (src.mode) {
    case reg:
      store(ctx, src.reg, dst.reg, dst.immediate, freeRegs);
      return;
    case fp:
      fstr(src.fpReg, dst);
      return;
    case sOff: {
      if (src.immediate != dst.immediate || src.reg != dst.reg) {
        registerMap avail = dropReg(dropReg(freeRegs, src.reg), dst.reg);
        armReg tmp = nxtAvailReg(avail);
        if (tmp != XZR) {
          load(ctx, tmp, src.reg, src.immediate);
          store(ctx, tmp, dst.reg, dst.immediate, dropReg(freeRegs, tmp));
        }
        else {
          check(src.reg != SP && dst.reg != SP, "cannot spill via SP for SP-based move");
          armReg save = (src.reg != X0 && dst.reg != X0) ? X0
                      : (src.reg != X1 && dst.reg != X1) ? X1 : X2;
          stp(save, XZR, PRX(SP, -16));
          load(ctx, save, src.reg, src.immediate);
          store(ctx, save, dst.reg, dst.immediate, emptyRegSet());
          ldp(save, XZR, PSX(SP, 16));
        }
      }
      return;
    }
    case imm: {
      armReg tmp = nxtAvailReg(dropReg(freeRegs, dst.reg));
      if (tmp != XZR) {
        mov(tmp, src);
        store(ctx, tmp, dst.reg, dst.immediate, dropReg(freeRegs, tmp));
      }
      else {
        check(dst.reg != SP, "cannot spill via SP for SP-based move");
        armReg save = (dst.reg == X0) ? X1 : X0;
        stp(save, XZR, PRX(SP, -16));
        mov(save, src);
        store(ctx, save, dst.reg, dst.immediate, emptyRegSet());
        ldp(save, XZR, PSX(SP, 16));
      }
      return;
    }
    default: {
      check(False, "unsupported source mode");
      return;
    }
    }
  }
  default:
    check(False, "unsupported destination mode");
  }
}

static logical powerOf2(int64 val) {
  return val > 0 && (val & (val - 1)) == 0;
}

void immModulo(assemCtxPo ctx, armReg rg, int64 modulo, registerMap freeRegs) {
  if (powerOf2(modulo) && modulo > 1) {
    int32 mask = (int32)(modulo - 1);
    and(rg, rg, IM(mask));
  }
  else {
    armReg divisor = nxtAvailReg(freeRegs);
    armReg quotient = nxtAvailReg(dropReg(freeRegs, divisor));
    mov(divisor, IM(modulo));
    udiv(quotient, rg, divisor);
    msub(rg, divisor, quotient, rg);
  }
}
