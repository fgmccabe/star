//
// Created by Francis McCabe on 10/24/25.
//

#include <config.h>

#include "sort.h"
#include "lowerP.h"
#include "shuffle.h"

static logical usesReg(FlexOp op, mcRegister Rg) {
  switch (op.mode) {
  case reg:
  case sOff:
    return op.reg == Rg;
  case preX:
    return op.reg == Rg || op.rgm == Rg;
  default:
    return False;
  }
}

logical affects(FlexOp src, FlexOp dst) {
  switch (src.mode) {
  case reg:
    return usesReg(dst, src.reg);
  case sOff: {
    switch (dst.mode) {
    case reg:
      return dst.reg == src.reg;
    case sOff:
      return dst.reg == src.reg && dst.immediate == src.immediate;
    default:
      return False;
    }
  }
  default:
    return False;
  }
}

static void collectGroup(argSpecPo args, int32 arity, int32 groupNo, argSpecPo* group) {
  int32 pt = 0;
  for (int32 ix = 0; ix < arity; ix++) {
    if (args[ix].group == groupNo) {
      group[pt++] = &args[ix];
    }
  }
}

static void argMove(jitCompPo jit, FlexOp dst, FlexOp src, registerMap* freeRegs) {
  move(assemCtx(jit), dst, src, *freeRegs);
}

static logical usesSP(FlexOp op) {
  switch (op.mode) {
  case sOff:
  case preX:
  case postX:
  case extnd:
    return op.reg == SP;
  default:
    return False;
  }
}

static registerMap opRegs(FlexOp op) {
  switch (op.mode) {
  case reg:
  case sOff:
  case preX:
  case postX:
  case shft:
    return (op.reg != XZR) ? fixedRegSet(op.reg) : emptyRegSet();
  case extnd: {
    registerMap map = (op.reg != XZR) ? fixedRegSet(op.reg) : emptyRegSet();
    if (op.rgm != XZR)
      map = addReg(map, op.rgm);
    return map;
  }
  default:
    return emptyRegSet();
  }
}

void shuffleVars(jitCompPo jit, argSpecPo args, int32 arity, registerMap* freeRegs) {
  assemCtxPo ctx = assemCtx(jit);
  int32 groups = sortSpecs(args, arity);

  // Never pick a scratch register that appears as a source or destination anywhere
  // in args, so cycle-breaking and memory-to-memory moves cannot clobber operands.
  registerMap safeFree = (freeRegs != Null) ? *freeRegs : emptyRegSet();
  for (int32 ix = 0; ix < arity; ix++) {
    safeFree &= ~(opRegs(args[ix].src) | opRegs(args[ix].dst));
  }

  for (int32 gx = groups; gx > 0; gx--) {
    int32 grpSize = groupSize(args, arity, gx - 1);
    argSpecPo group[grpSize];

    collectGroup(args, arity, gx - 1, group);

    if (grpSize == 1) {
      group[0]->mark = True;
      FlexOp dst = group[0]->dst;

      if (!sameFlexOp(dst, group[0]->src)) {
        argMove(jit, group[0]->dst, group[0]->src, &safeFree);
      }
      group[0]->group = -1;
    }
    else {
      mcRegister tmp = nxtAvailReg(safeFree);
      FlexOp dst = group[0]->dst;
      FlexOp src = group[0]->src;

      if (tmp != XZR) {
        safeFree = dropReg(safeFree, tmp);

        move(ctx, RG(tmp), dst, safeFree);
        argMove(jit, dst, src, &safeFree);
        do {
          for (int32 ix = 0; ix < grpSize; ix++) {
            if (sameFlexOp(src, group[ix]->dst)) {
              if (sameFlexOp(group[ix]->src, dst))
                argMove(jit, group[ix]->dst, RG(tmp), &safeFree);
              else
                argMove(jit, group[ix]->dst, group[ix]->src, &safeFree);
              src = group[ix]->src;
              break;
            }
          }
        }
        while (!sameFlexOp(src, dst));
        safeFree = addReg(safeFree, tmp);
      }
      else {
        // No spare register available: spill old dst to the 16-byte aligned hardware
        // stack (at [SP+0]), execute the cycle edges, then restore old dst into the
        // final destination without disturbing any live register.
        for (int32 ix = 0; ix < grpSize; ix++) {
          check(!usesSP(group[ix]->dst) && !usesSP(group[ix]->src),
                "cannot spill via SP when cycle operand uses SP");
        }
        if (isRegisterOp(dst)) {
          stp(dst.reg, XZR, PRX(SP, -16));
        }
        else {
          armReg save = (dst.reg == X0) ? X1 : X0;
          stp(XZR, save, PRX(SP, -16));
          load(ctx, save, dst.reg, dst.immediate);
          str(save, OF(SP, 0));
          ldr(save, OF(SP, 8));
        }

        argMove(jit, dst, src, &safeFree);
        do {
          for (int32 ix = 0; ix < grpSize; ix++) {
            if (sameFlexOp(src, group[ix]->dst)) {
              if (sameFlexOp(group[ix]->src, dst)) {
                FlexOp finalDst = group[ix]->dst;
                if (isRegisterOp(finalDst)) {
                  ldp(finalDst.reg, XZR, PSX(SP, 16));
                }
                else {
                  armReg save = (finalDst.reg == X0) ? X1 : X0;
                  str(save, OF(SP, 8));
                  ldr(save, OF(SP, 0));
                  store(ctx, save, finalDst.reg, finalDst.immediate, emptyRegSet());
                  ldp(XZR, save, PSX(SP, 16));
                }
              }
              else
                argMove(jit, group[ix]->dst, group[ix]->src, &safeFree);
              src = group[ix]->src;
              break;
            }
          }
        }
        while (!sameFlexOp(src, dst));
      }
    }
  }
}
