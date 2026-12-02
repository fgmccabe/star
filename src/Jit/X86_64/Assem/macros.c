//
// Created by Francis McCabe on 9/30/25.
//

#include "x86_64P.h"
#include "macros.h"


registerMap emptyRegSet() {
  return 0;
}

registerMap allRegisters(){
  return 1u << RAX | 1u << RCX | 1u << RDX | 1u << RBX | 1u<< RSP | 1u << RBP | 1u << RSI | 1u << RDI
  | 1u << R8 | 1u << R9 | 1u << R10  | 1u << R11 | 1u << R12 | 1u << R13 | 1u << R14 | 1u << R15;
}

registerMap defltAvailRegSet() {
  return 1u << RAX | 1u << RCX | 1u << RDX | 1u << RBX | 1u << RSI | 1u << RDI | 1u << R8 | 1u << R9 |
         1u << R10 | 1u << R11;
}

registerMap fixedRegSet(mcRegister Rg) {
  return 1u << Rg;
}

registerMap allocReg(registerMap from, mcRegister Rg) {
  check((from & ((uint64)1u << Rg)) != 0, "register not free");
  return (from & (~((uint64) 1u << Rg)));
}

registerMap freeReg(registerMap from, mcRegister Rg) {
  check((from & ((uint64)1u << Rg)) == 0, "register already free");
  return (from | ((uint64) 1u << Rg));
}

registerMap dropReg(registerMap map, mcRegister Rg) {
  return (map & (~((uint64) 1u << Rg)));
}

registerMap addReg(registerMap from, mcRegister Rg) {
  return (from | ((uint64) 1u << Rg));
}

logical isRegInMap(registerMap from, mcRegister Rg) {
  return ((from & ((uint64) 1u << Rg)) != 0);
}

mcRegister nxtAvailReg(registerMap from) {
  for (uint32 ix = 0; ix < 64u; ix++) {
    uint64 mask = (uint64) 1u << ix;
    if ((from & mask) != 0)
      return ix;
  }
  return XZR;
}

void processRegisterMap(registerMap set, regProc proc, void *cl) {
  for (uint32 ix = 0; ix < 64u; ix++) {
    uint64 mask = (uint64) 1u << ix;
    if ((set & mask) != 0)
      proc((mcRegister) ix, cl);
  }
}

void revProcessRegisterMap(registerMap set, regProc proc, void *cl) {
  for (uint32 ix = 64u; ix > 0;) {
    ix--;
    uint64 mask = (uint64) 1u << ix;
    if ((set & mask) != 0)
      proc((mcRegister) ix, cl);
  }
}

void saveRegisters(assemCtxPo ctx, registerMap regs) {
  for (int ix = 0; ix < 64; ix++) {
    uint64 mask = (uint64) 1u << ix;
    if ((regs & mask) != 0) {
      push(RG((x64Reg)ix));
    }
  }
}

void restoreRegisters(assemCtxPo ctx, registerMap regs) {
  for (int ix = 63; ix >= 0; ix--) {
    uint64 mask = (uint64) 1u << ix;
    if ((regs & mask) != 0) {
      pop(RG((x64Reg)ix));
    }
  }
}

void showReg(mcRegister rg, void *cl) {
  outMsg((ioPo) cl, "%R ", &rg);
}

void showRegisterMap(ioPo out, registerMap regs) {
  outMsg(out, "registers: {");
  processRegisterMap(regs, showReg, out);
  outMsg(out, "}\n");
  flushOut();
}

void dRegisterMap(registerMap regs) {
  showRegisterMap(logFile, regs);
}

retCode loadCGlobal(assemCtxPo ctx, mcRegister reg, void *address) {
  mov(RG(reg), IM((integer) address));
  mov(RG(reg), BS(reg, 0));
  return Ok;
}

void load(assemCtxPo ctx, mcRegister dst, mcRegister src, int64 offset) {
  if (isI32(offset)) {
    mov(RG(dst), BS(src, offset));
  } else {
    mov(RG(dst), IM(offset));
    mov(RG(dst), IX(src, dst, 1, 0));
  }
}

void store(assemCtxPo ctx, mcRegister src, mcRegister dst, int64 offset, registerMap freeRegs) {
  if (isI32(offset)) {
    mov(BS(dst, offset), RG(src));
  } else {
    mcRegister tmp = nxtAvailReg(dropReg(dropReg(freeRegs, src), dst));
    if (tmp != XZR) {
      mov(RG(tmp), IM(offset));
      mov(IX(dst, tmp, 1, 0), RG(src));
    } else {
      check(dst != RSP && src != RSP, "cannot spill via RSP when operand uses RSP");
      mcRegister save = (src != RAX && dst != RAX) ? RAX : (src != RCX && dst != RCX) ? RCX : RDX;
      push(RG(save));
      mov(RG(save), IM(offset));
      mov(IX(dst, save, 1, 0), RG(src));
      pop(RG(save));
    }
  }
}

void move(assemCtxPo ctx, FlexOp dst, FlexOp src, registerMap freeRegs) {
  switch (dst.mode) {
    case Reg: {
      switch (src.mode) {
        case Reg:
        case Immediate:
          mov(dst, src);
          return;
        case Based:
          load(ctx, dst.op.reg, src.op.based.base, src.op.based.disp);
          return;
        default:
          check(False, "unsupported source mode");
          return;
      }
    }
    case Based: {
      switch (src.mode) {
        case Reg:
          store(ctx, src.op.reg, dst.op.based.base, dst.op.based.disp, freeRegs);
          return;
        case Based: {
          if (src.op.based.disp != dst.op.based.disp || src.op.based.base != dst.op.based.base) {
            registerMap avail = dropReg(dropReg(freeRegs, src.op.based.base), dst.op.based.base);
            mcRegister tmp = nxtAvailReg(avail);
            if (tmp != XZR) {
              load(ctx, tmp, src.op.based.base, src.op.based.disp);
              store(ctx, tmp, dst.op.based.base, dst.op.based.disp, dropReg(avail, tmp));
            }
            else {
              check(src.op.based.base != RSP && dst.op.based.base != RSP,
                    "cannot spill via RSP when operand uses RSP");
              mcRegister save = (src.op.based.base != RAX && dst.op.based.base != RAX) ? RAX
                              : (src.op.based.base != RCX && dst.op.based.base != RCX) ? RCX : RDX;
              push(RG(save));
              load(ctx, save, src.op.based.base, src.op.based.disp);
              store(ctx, save, dst.op.based.base, dst.op.based.disp, emptyRegSet());
              pop(RG(save));
            }
          }
          return;
        }
        case Immediate: {
          if (isI32(src.op.imm) && isI32(dst.op.based.disp)) {
            mov(dst, src);
          } else {
            mcRegister tmp = nxtAvailReg(dropReg(freeRegs, dst.op.based.base));
            if (tmp != XZR) {
              mov(RG(tmp), src);
              store(ctx, tmp, dst.op.based.base, dst.op.based.disp, dropReg(freeRegs, tmp));
            } else {
              check(dst.op.based.base != RSP, "cannot spill via RSP when operand uses RSP");
              mcRegister save = (dst.op.based.base == RAX) ? RCX : RAX;
              push(RG(save));
              mov(RG(save), src);
              store(ctx, save, dst.op.based.base, dst.op.based.disp, emptyRegSet());
              pop(RG(save));
            }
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

void immModulo(assemCtxPo ctx, mcRegister rg, int64 modulo, registerMap freeRegs) {
  if (powerOf2(modulo) && modulo > 1) {
    int32 mask = (int32)(modulo - 1);
    and(RG(rg), IM(mask));
  }
  else {
    registerMap safeFree = dropReg(dropReg(freeRegs, RAX), RDX);
    mcRegister divisor = nxtAvailReg(safeFree);
    check(divisor != XZR, "no free registers for modulo");

    logical saveRAX = (rg != RAX) && !isRegInMap(freeRegs, RAX);
    logical saveRDX = (rg != RDX) && !isRegInMap(freeRegs, RDX);

    if (saveRAX) push(RG(RAX));
    if (saveRDX) push(RG(RDX));

    mov(RG(divisor), IM(modulo));

    if (rg != RAX) {
      mov(RG(RAX), RG(rg));
    }

    xor(RG(RDX), RG(RDX));

    idiv(RG(divisor));

    if (rg != RDX) {
      mov(RG(rg), RG(RDX));
    }

    if (saveRDX) pop(RG(RDX));
    if (saveRAX) pop(RG(RAX));
  }
}
