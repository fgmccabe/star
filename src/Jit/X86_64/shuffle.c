//
// Created by Francis McCabe on 10/24/25.
//

#include <config.h>

#include "sort.h"
#include "lowerP.h"
#include "shuffle.h"

static logical usesReg(FlexOp op, mcRegister Rg) {
  switch (op.mode) {
  case Reg:
    return op.op.reg == Rg;
  case Based:
    return op.op.based.base == Rg;
  case Indexed:
    return op.op.indexed.base == Rg || op.op.indexed.index == Rg;
  default:
    return False;
  }
}

logical affects(FlexOp src, FlexOp dst) {
  switch (src.mode) {
  case Reg:
    return usesReg(dst, src.op.reg);
  case Based: {
    switch (dst.mode) {
    case Reg:
      return dst.op.reg == src.op.based.base;
    case Based:
      return dst.op.based.base == src.op.based.base && dst.op.based.disp == src.op.based.disp;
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

static registerMap opRegs(FlexOp op) {
  switch (op.mode) {
  case Reg:
    return fixedRegSet(op.op.reg);
  case Based:
    return fixedRegSet(op.op.based.base);
  case Indexed:
    return addReg(fixedRegSet(op.op.indexed.base), op.op.indexed.index);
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
        // No spare register available: break register-only cycles with reg-reg xchg
        // (zero stack traffic, no LOCK prefix), and mixed/memory cycles via RSP.
        logical allRegs = True;
        for (int32 ix = 0; ix < grpSize; ix++) {
          if (!isRegisterOp(group[ix]->dst)) {
            allRegs = False;
            break;
          }
        }

        if (allRegs) {
          FlexOp prev = dst;
          while (!sameFlexOp(src, dst)) {
            xchg(prev, src);
            prev = src;
            for (int32 ix = 0; ix < grpSize; ix++) {
              if (sameFlexOp(src, group[ix]->dst)) {
                src = group[ix]->src;
                break;
              }
            }
          }
        }
        else {
          for (int32 ix = 0; ix < grpSize; ix++) {
            check(!usesReg(group[ix]->dst, RSP) && !usesReg(group[ix]->src, RSP),
                  "cannot spill via RSP when cycle operand uses RSP");
          }
          assert(!isOffsetOp(dst) || isI32(dst.op.based.disp));
          push(dst);
          argMove(jit, dst, src, &safeFree);
          do {
            for (int32 ix = 0; ix < grpSize; ix++) {
              if (sameFlexOp(src, group[ix]->dst)) {
                if (sameFlexOp(group[ix]->src, dst)) {
                  assert(!isOffsetOp(group[ix]->dst) || isI32(group[ix]->dst.op.based.disp));
                  pop(group[ix]->dst);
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
}
