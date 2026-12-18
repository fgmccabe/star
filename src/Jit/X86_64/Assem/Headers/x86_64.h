#ifndef X86_64_H_
#define X86_64_H_

#include "config.h"
#include "logical.h"

typedef struct assem_ctx *assemCtxPo;
typedef struct assem_lbl *codeLblPo;

typedef enum {
  RAX = 0,
  RCX = 1,
  RDX = 2,
  RBX = 3,
  RSP = 4,
  RBP = 5,
  RSI = 6,
  RDI = 7,
  R8 = 8,
  R9 = 9,
  R10 = 10,
  R11 = 11,
  R12 = 12,
  R13 = 13,
  R14 = 14,
  R15 = 15
} x64Reg;

#define XZR ((x64Reg)16)


typedef enum {
  Reg,
  Fp,
  Immediate,
  Based,
  Indexed,
  Labeled
} x64OpMode;

typedef enum {
  sz32 = 4,
  sz64 = 8
} OpSize;

typedef enum {
  XMM0 = 0,
  XMM1 = 1,
  XMM2 = 2,
  XMM3 = 3,
  XMM4 = 4,
  XMM5 = 5,
  XMM6 = 6,
  XMM7 = 7,
  XMM8 = 8,
  XMM9 = 9,
  XMM10 = 10,
  XMM11 = 11,
  XMM12 = 12,
  XMM13 = 13,
  XMM14 = 14,
  XMM15 = 15
} fpReg;

typedef struct x640p {
  x64OpMode mode;
  OpSize size;
  union {
    x64Reg reg;
    struct {
      x64Reg base;
      int disp;
    } based;
    struct {
      x64Reg base;
      x64Reg index;
      int8 scale;
      int64 disp;
    } indexed;
    int64 imm;
    fpReg fpReg;
    codeLblPo lbl;
  } op;
} FlexOp;

typedef FlexOp x64Op;

typedef x64Reg mcRegister;

logical sameFlexOp(FlexOp a, FlexOp b);

#define PLATFORM_PC_DELTA 4

#define RG(Rg) ((FlexOp){.mode=Reg, .size=sz64, .op.reg=(Rg)})
#define FLT(Rg) ((FlexOp){.mode=Fp, .size=sz64, .op.fpReg=(Rg)})
#define IM(Vl) ((FlexOp){.mode=Immediate, .size=sz64, .op.imm=(Vl)})
#define BS(Rg, Off) ((FlexOp){.mode=Based, .size=sz64, .op.based.base=(Rg), .op.based.disp=(Off)})
#define IX(Rg, Ix, Sc, Off) ((FlexOp){.mode=Indexed, .size=sz64, .op.indexed.base = (Rg), .op.indexed.index=(Ix), .op.indexed.disp=(Off), .op.indexed.scale=(Sc)})
#define LB(l)  ((FlexOp){.mode=Labeled, .size=sz64, .op.lbl = (l)})

#define RG32(Rg) ((FlexOp){.mode=Reg, .size=sz32, .op.reg=(Rg)})
#define IM32(Vl) ((FlexOp){.mode=Immediate, .size=sz32, .op.imm=(Vl)})
#define BS32(Rg, Off) ((FlexOp){.mode=Based, .size=sz32, .op.based.base=(Rg), .op.based.disp=(Off)})
#define IX32(Rg, Ix, Sc, Off) ((FlexOp){.mode=Indexed, .size=sz32, .op.indexed.base = (Rg), .op.indexed.index=(Ix), .op.indexed.disp=(Off), .op.indexed.scale=(Sc)})


void lea_(FlexOp dst, FlexOp src, assemCtxPo ctx);
#define lea(dst, src) lea_(dst,(src),ctx)

void mov_(FlexOp dst, FlexOp src, assemCtxPo ctx);
#define mov(dst, src) mov_((dst),(src),ctx)

void cmov_(FlexOp dst, FlexOp src, assemCtxPo ctx);

void movsx_(FlexOp dst, FlexOp src, uint8 scale, assemCtxPo ctx);
#define movsx(dst, src, scale) movsx_(dst, src, scale, ctx)

void xchg_(FlexOp dst, FlexOp src, assemCtxPo ctx);
#define xchg(dst, src) xchg_((dst),(src),ctx)

void bswap_(FlexOp dst, FlexOp src, assemCtxPo ctx);
void xadd_(FlexOp dst, FlexOp src, assemCtxPo ctx);
void cmpxchg_(FlexOp dst, FlexOp src, assemCtxPo ctx);
void cmpxchg8b_(FlexOp dst, FlexOp src, assemCtxPo ctx);

void cmp_(FlexOp dst, FlexOp src, assemCtxPo ctx);

void cqo_(assemCtxPo ctx); // sign extend rax into rdx:rax
void cdq_(assemCtxPo ctx); // sign extend eax into edx:eax

void push_(FlexOp src, assemCtxPo ctx);
#define push(src) push_(src,ctx)

void pop_(FlexOp dst, assemCtxPo ctx);
#define pop(dst) pop_((dst),ctx)

void leave_(assemCtxPo ctx);

void cwd_(FlexOp dst, assemCtxPo ctx);
void cbw_(FlexOp src, assemCtxPo ctx);

void movzx_(FlexOp dst, FlexOp src, assemCtxPo ctx);
#define movzx(dst, src) movzx_(dst,(src),ctx)

void movzdx_(FlexOp dst, FlexOp src, assemCtxPo ctx);
#define movzdx(dst, src) movzdx_(dst,src,ctx)

void fld(int i, assemCtxPo ctx);

void fadd_(assemCtxPo ctx);
void fsub_(assemCtxPo ctx);
void fmul_(assemCtxPo ctx);
void fdiv_(assemCtxPo ctx);

void add_(FlexOp dst, FlexOp src, assemCtxPo ctx);
#define add(dst, src) add_((dst),(src),ctx)

void adc_(FlexOp dst, FlexOp src, assemCtxPo ctx);
#define adc(dst, src) adc_((dst),(src),ctx)

void cmp_(FlexOp dst, FlexOp src, assemCtxPo ctx);
#define cmp(dst, src) cmp_((dst),(src),ctx)

void sub_(FlexOp dst, FlexOp src, assemCtxPo ctx);
#define sub(dst, src) sub_((dst),(src),ctx)

void sbb_(FlexOp dst, FlexOp src, assemCtxPo ctx);
#define sbb(dst, src) sbb_((dst),(src),ctx)

void imul_(FlexOp dst, FlexOp src, assemCtxPo ctx);
#define imul(dst, src) imul_(dst,(src),ctx)

void idiv_(FlexOp src, assemCtxPo ctx);
#define idiv(src) idiv_((src),ctx)

void inc_(FlexOp dst, assemCtxPo ctx);
#define inc(dst) inc_((dst),ctx)

void dec_(FlexOp dst, assemCtxPo ctx);
#define dec(dst) dec_((dst),ctx)

void and_(FlexOp dst, FlexOp src, assemCtxPo ctx);
#define and(dst, src) and_((dst),(src),ctx)

void or_(FlexOp dst, FlexOp src, assemCtxPo ctx);
#define or(dst, src) or_((dst),(src),ctx)

void xor_(FlexOp dst, FlexOp src, assemCtxPo ctx);
#define xor(dst, src) xor_((dst),(src),ctx)

void neg_(FlexOp dst, assemCtxPo ctx);
#define neg(dst) neg_((dst),ctx)

void not_(FlexOp dst, assemCtxPo ctx);
#define not(dst) not_((dst),ctx)

void sar_(FlexOp dst, FlexOp src, assemCtxPo ctx);
void shr_(FlexOp dst, FlexOp src, assemCtxPo ctx);
void sal_(FlexOp dst, FlexOp src, assemCtxPo ctx);
void shl_(FlexOp dst, FlexOp src, assemCtxPo ctx);
void shrd_(FlexOp dst, FlexOp src, assemCtxPo ctx);
void shld_(FlexOp dst, FlexOp src, assemCtxPo ctx);

#define sar(dst, src) sar_((dst),(src),ctx)
#define shr(dst, src) shr_((dst),(src),ctx)
#define sal(dst, src) sal_((dst),(src),ctx)
#define shl(dst, src) shl_((dst),(src),ctx)

void ror_(FlexOp dst, FlexOp src, assemCtxPo ctx);
void rol_(FlexOp dst, FlexOp src, assemCtxPo ctx);
void rcr_(FlexOp dst, FlexOp src, assemCtxPo ctx);
void rcl_(FlexOp dst, FlexOp src, assemCtxPo ctx);

#define ror(dst, src) ror_((dst),(src),ctx)
#define rol(dst, src) rol_((dst),(src),ctx)

void bt_(FlexOp src, assemCtxPo ctx);
void bts_(FlexOp src, assemCtxPo ctx);
void btr_(FlexOp src, assemCtxPo ctx);
void btc_(FlexOp src, assemCtxPo ctx);
void bsf_(FlexOp dst, FlexOp src, assemCtxPo ctx);
void bsr_(FlexOp dst, FlexOp src, assemCtxPo ctx);

#define EQ_CC 0x4
#define NE_CC 0x5
#define C_CC 0x2
#define AE_CC 0x3
#define NA_CC 0x6
#define A_CC 0x7
#define LT_CC 0xc
#define GE_CC 0xd
#define LE_CC 0xe
#define G_CC 0xf
#define OV_CC 0x0
#define NO_CC 0x1
#define PE_CC 0xa
#define PO_CC 0xb
#define S_CC 0x8
#define NS_CC 0x9

void setcc_(x64Reg dst, uint8 cc, assemCtxPo ctx);
#define setne(dst) setcc_(dst,NE_CC,ctx)
#define seta(dst) setcc_(dst,A_CC,ctx)
#define setae(dst) setcc_(dst,AE_CC,ctx)
#define setg(dst) setcc_(dst,G_CC,ctx)
#define setge(dst) setcc_(dst,GE_CC,ctx)
#define setl(dst) setcc_(dst,LT_CC,ctx)
#define setle(dst) setcc_(dst,LE_CC,ctx)
#define sets(dst) setcc_(dst,S_CC,ctx)
#define setns(dst) setcc_(dst,NS_CC,ctx)
#define seto(dst) setcc_(dst,OV_CC,ctx)
#define setno(dst) setcc_(dst,NO_CC,ctx)
#define setpe(dst) setcc_(dst,PE_CC,ctx)
#define setpo(dst) setcc_(dst,PO_CC,ctx)

void test_(FlexOp dst, FlexOp src, assemCtxPo ctx);
#define test(dst, src) test_(dst,src,ctx)

void jmp_(FlexOp dst, assemCtxPo ctx);
#define jmp(dst) jmp_(dst,ctx)

void j_cc_(codeLblPo dst, uint8 cc, assemCtxPo ctx);
#define je(dst) j_cc_(dst,EQ_CC,ctx)
#define jne(dst) j_cc_(dst,NE_CC,ctx)
#define ja(dst) j_cc_(dst,A_CC,ctx)
#define jna(dst) j_cc_(dst,NA_CC,ctx)
#define jae(dst) j_cc_(dst,AE_CC,ctx)
#define jg(dst) j_cc_(dst,G_CC,ctx)
#define jge(dst) j_cc_(dst,GE_CC,ctx)
#define jnge(dst) j_cc_(dst,GE_CC,ctx)
#define jl(dst) j_cc_(dst,LT_CC,ctx)
#define jle(dst) j_cc_(dst,LE_CC,ctx)
#define jc(dst) j_cc_(dst,C_CC,ctx)
#define jnc(dst) j_cc_(dst,AE_CC,ctx)
#define jo(dst) j_cc_(dst,OV_CC,ctx)
#define jno(dst) j_cc_(dst,NO_CC,ctx)
#define jpe(dst) j_cc_(dst,PE_CC,ctx)
#define jpo(dst) j_cc_(dst,PO_CC,ctx)
#define js(dst) j_cc_(dst,S_CC,ctx)
#define jns(dst) j_cc_(dst,NS_CC,ctx)

void loop_(FlexOp dst, FlexOp src, assemCtxPo ctx);
void loopz_(FlexOp dst, FlexOp src, assemCtxPo ctx);
void loopnz_(FlexOp dst, FlexOp src, assemCtxPo ctx);

void call_(FlexOp src, assemCtxPo ctx);
#define call(dst) call_((dst),ctx)

void ret_(int16 disp, assemCtxPo ctx);
#define ret(disp) ret_(disp,ctx)
#define rtn() ret_(0,ctx)

void stc_(assemCtxPo ctx);
void clc_(assemCtxPo ctx);
void cmc_(assemCtxPo ctx);

void std_(assemCtxPo ctx);
void cld_(assemCtxPo ctx);
void cpuid_(assemCtxPo ctx);
void hlt_();

void lahf_(assemCtxPo ctx);
void sahf_(assemCtxPo ctx);
void pushf_(assemCtxPo ctx);
void pushq_(assemCtxPo ctx);
void pushfd_(assemCtxPo ctx);
void pushfq_(assemCtxPo ctx);
void popf_(assemCtxPo ctx);
void popfd_(assemCtxPo ctx);
void popfq_(assemCtxPo ctx);
void popq_(assemCtxPo ctx);

void sti_(assemCtxPo ctx);
void cli_(assemCtxPo ctx);

void lds_(FlexOp dst, FlexOp src, assemCtxPo ctx);
void les_(FlexOp dst, FlexOp src, assemCtxPo ctx);
void lfs_(FlexOp dst, FlexOp src, assemCtxPo ctx);
void lgs_(FlexOp dst, FlexOp src, assemCtxPo ctx);
void lss_(FlexOp dst, FlexOp src, assemCtxPo ctx);

void nop_(assemCtxPo ctx);

void xlat_(FlexOp dst, FlexOp src, assemCtxPo ctx);
void xlatb_(FlexOp dst, FlexOp src, assemCtxPo ctx);

void movebe_(FlexOp dst, FlexOp src, assemCtxPo ctx);
void prefetchw_(FlexOp src, assemCtxPo ctx);
void prefetchwt1_(FlexOp src, assemCtxPo ctx);

void clflush_(FlexOp src, assemCtxPo ctx);
void clflushopt_(FlexOp src, assemCtxPo ctx);

void xsave_(FlexOp dst, assemCtxPo ctx);
void xsavec_(FlexOp dst, assemCtxPo ctx);
void xsaveopt_(FlexOp dst, assemCtxPo ctx);
void xrstor_(FlexOp dst, assemCtxPo ctx);
void xgetbv_(FlexOp dst, assemCtxPo ctx);

void rdrand_(FlexOp dst, assemCtxPo ctx);
void rdseed_(FlexOp dst, assemCtxPo ctx);

void mfence_(assemCtxPo ctx);
void lfence_(assemCtxPo ctx);
void pause_(assemCtxPo ctx);

void addsd_(FlexOp dst, FlexOp src, assemCtxPo ctx);
#define addsd(dst, src) addsd_((dst), (src), ctx)

void subsd_(FlexOp dst, FlexOp src, assemCtxPo ctx);
#define subsd(dst, src) subsd_((dst), (src), ctx)

void mulsd_(FlexOp dst, FlexOp src, assemCtxPo ctx);
#define mulsd(dst, src) mulsd_((dst), (src), ctx)

void vfmadd213sd_(FlexOp dst, FlexOp src1, FlexOp src2, assemCtxPo ctx);
#define vfmadd213sd(dst, src1, src2) vfmadd213sd_((dst), (src1), (src2), ctx)

void divsd_(FlexOp dst, FlexOp src, assemCtxPo ctx);
#define divsd(dst, src) divsd_((dst), (src), ctx)

void movsd_(FlexOp dst, FlexOp src, assemCtxPo ctx);
#define movsd(dst, src) movsd_((dst), (src), ctx)

void ucomisd_(FlexOp dst, FlexOp src, assemCtxPo ctx);
#define ucomisd(dst, src) ucomisd_((dst), (src), ctx)

void cvtsi2sd_(FlexOp dst, FlexOp src, assemCtxPo ctx);
#define cvtsi2sd(dst, src) cvtsi2sd_((dst), (src), ctx)

void cvttsd2si_(FlexOp dst, FlexOp src, assemCtxPo ctx);
#define cvttsd2si(dst, src) cvttsd2si_((dst), (src), ctx)

void movq_g2x_(FlexOp dst, FlexOp src, assemCtxPo ctx);
#define movq_g2x(dst, src) movq_g2x_((dst), (src), ctx)

void movq_x2g_(FlexOp dst, FlexOp src, assemCtxPo ctx);
#define movq_x2g(dst, src) movq_x2g_((dst), (src), ctx)

void andpd_(FlexOp dst, FlexOp src, assemCtxPo ctx);
#define andpd(dst, src) andpd_((dst), (src), ctx)

void xorpd_(FlexOp dst, FlexOp src, assemCtxPo ctx);
#define xorpd(dst, src) xorpd_((dst), (src), ctx)
#endif
