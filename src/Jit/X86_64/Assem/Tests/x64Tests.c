//
// Created by Francis McCabe on 7/17/20.
//
#include "unitTests.h"
#include "x86_64P.h"
#include "jitP.h"

static retCode checkCode(uint8 *src, integer srcLen, assemCtxPo ctx);

static retCode test_adc() {
  assemCtxPo ctx = createCtx();

  adc(RG(R10), RG(RAX));
  adc(RG(RAX), RG(R10));
  adc(RG(R10), RG(R9));
  adc(RG(R9), RG(R10));

  adc(RG(R10), IM(0x11223344));
  adc(RG(RCX), IM(0x55667788));

  adc(RG(R10), BS(RAX, 0x11223344));
  adc(BS(RAX, 0x11223344), RG(R10));
  adc(BS(RCX, 0x11223344), IM(0x55667788));
  adc(BS(R10, 0x11223344), IM(0x55667788));
  adc(BS(R9, 0x11223344), IM(0x55667788));
  adc(BS(RAX, 0x11223344), IM(0x55667788));

  adc(RG(R10), IX(RDX, R10, 8, 0x55));
  adc(IX(RDX, R10, 8, 0x55), RG(R10));
  adc(IX(RDX, R10, 8, 0x55), IM(0x11223344));

  uint8 tgt[] = {0x49, 0x11, 0xc2, // adc r10,rax
                 0x4c, 0x11, 0xd0, // adc rax,r10
                 0x4d, 0x11, 0xca, // adc r10,r9
                 0x4d, 0x11, 0xd1, // adc r9,r10
                 0x49, 0x81, 0xd2, 0x44, 0x33, 0x22, 0x11, //         	adcq	%r10,$287454020
                 0x48, 0x81, 0xd1, 0x88, 0x77, 0x66, 0x55, //         	adcq	%rcx,$1432778632,
                 0x4c, 0x13, 0x90, 0x44, 0x33, 0x22, 0x11, //         	adcq	%r10,287454020(%rax)
                 0x4c, 0x11, 0x90, 0x44, 0x33, 0x22, 0x11, //        	adcq 287454020(%rax),%r10
                 0x48, 0x81, 0x91, 0x44, 0x33, 0x22, 0x11, 0x88, 0x77, 0x66, 0x55,   // adcq	287454020(%rcx),$1432778632
                 0x49, 0x81, 0x92, 0x44, 0x33, 0x22, 0x11, 0x88, 0x77, 0x66, 0x55,   // adcq	287454020(%r10),$1432778632
                 0x49, 0x81, 0x91, 0x44, 0x33, 0x22, 0x11, 0x88, 0x77, 0x66, 0x55,   // adcq	287454020(%r9),$1432778632
                 0x48, 0x81, 0x90, 0x44, 0x33, 0x22, 0x11, 0x88, 0x77, 0x66, 0x55,   // adcq	287454020(%rax),$1432778632
                 0x4e, 0x13, 0x54, 0xd2, 0x55, //               	adcq	%rcx,85(%rdx,%r10,8)
                 0x4e, 0x11, 0x54, 0xd2, 0x55,  //             	adcq	%r10, 85(%rdx,%r10,8)
                 0x4a, 0x81, 0x54, 0xd2, 0x55, 0x44, 0x33, 0x22, 0x11, //  	adcq 85(%rdx,%r10,8),$287454020
  };
  return checkCode(tgt, NumberOf(tgt), ctx);
}

static retCode test_add() {
  assemCtxPo ctx = createCtx();

  add(RG(R10), RG(RAX));
  add(RG(RAX), RG(R10));
  add(RG(R10), RG(R9));
  add(RG(R9), RG(R10));

  add(RG(R10), IM(0x11223344));
  add(RG(RCX), IM(0x55667788));

  add(RG(R10), BS(RAX, 0x11223344));
  add(BS(RAX, 0x11223344), RG(R10));
  add(BS(RCX, 0x11223344), IM(0x55667788));
  add(BS(R10, 0x11223344), IM(0x55667788));
  add(BS(R9, 0x11223344), IM(0x55667788));
  add(BS(RAX, 0x11223344), IM(0x55667788));

  add(RG(R10), IX(RDX, R10, 8, 0x55));
  add(IX(RDX, R10, 8, 0x55), RG(R10));
  add(IX(RDX, R10, 8, 0x55), IM(0x11223344));

  uint8 tgt[] = {0x49, 0x01, 0xc2, // add r10,rax
                 0x4c, 0x01, 0xd0, // add rax,r10
                 0x4d, 0x01, 0xca, // add r10,r9
                 0x4d, 0x01, 0xd1, // add r9,r10
                 0x49, 0x81, 0xc2, 0x44, 0x33, 0x22, 0x11, //         	addq	%r10,$287454020
                 0x48, 0x81, 0xc1, 0x88, 0x77, 0x66, 0x55, //         	addq	%rcx,$1432778632,
                 0x4c, 0x03, 0x90, 0x44, 0x33, 0x22, 0x11, //         	addq	%r10,287454020(%rax)
                 0x4c, 0x01, 0x90, 0x44, 0x33, 0x22, 0x11, //        	addq 287454020(%rax),%r10
                 0x48, 0x81, 0x81, 0x44, 0x33, 0x22, 0x11, 0x88, 0x77, 0x66, 0x55,   // addq	287454020(%rcx),$1432778632
                 0x49, 0x81, 0x82, 0x44, 0x33, 0x22, 0x11, 0x88, 0x77, 0x66, 0x55,   // addq	287454020(%r10),$1432778632
                 0x49, 0x81, 0x81, 0x44, 0x33, 0x22, 0x11, 0x88, 0x77, 0x66, 0x55,   // addq	287454020(%r9),$1432778632
                 0x48, 0x81, 0x80, 0x44, 0x33, 0x22, 0x11, 0x88, 0x77, 0x66, 0x55,   // addq	287454020(%rax),$1432778632
                 0x4e, 0x03, 0x54, 0xd2, 0x55, //               	addq	%rcx,85(%rdx,%r10,8)
                 0x4e, 0x01, 0x54, 0xd2, 0x55,  //             	addq	%r10, 85(%rdx,%r10,8)
                 0x4a, 0x81, 0x44, 0xd2, 0x55, 0x44, 0x33, 0x22, 0x11, //  	addq 85(%rdx,%r10,8),$287454020
  };
  return checkCode(tgt, NumberOf(tgt), ctx);
}

static retCode test_and() {
  assemCtxPo ctx = createCtx();

  and(RG(R10), RG(RAX));
  and(RG(RAX), RG(R10));
  and(RG(R10), RG(R9));
  and(RG(R9), RG(R10));

  and(RG(R10), IM(0x11223344));
  and(RG(RCX), IM(0x55667788));

  and(RG(R10), BS(RAX, 0x11223344));
  and(BS(RAX, 0x11223344), RG(R10));
  and(BS(RCX, 0x11223344), IM(0x55667788));
  and(BS(R10, 0x11223344), IM(0x55667788));
  and(BS(R9, 0x11223344), IM(0x55667788));
  and(BS(RAX, 0x11223344), IM(0x55667788));

  and(RG(R10), IX(RDX, R10, 8, 0x55));
  and(IX(RDX, R10, 8, 0x55), RG(R10));
  and(IX(RDX, R10, 8, 0x55), IM(0x11223344));

  uint8 tgt[] = {0x49, 0x21, 0xc2, // and r10,rax
                 0x4c, 0x21, 0xd0, // and rax,r10
                 0x4d, 0x21, 0xca, // and r10,r9
                 0x4d, 0x21, 0xd1, // and r9,r10
                 0x49, 0x81, 0xe2, 0x44, 0x33, 0x22, 0x11, //         	andq	%r10,$287454020
                 0x48, 0x81, 0xe1, 0x88, 0x77, 0x66, 0x55, //         	andq	%rcx,$1432778632,
                 0x4c, 0x23, 0x90, 0x44, 0x33, 0x22, 0x11, //         	andq	%r10,287454020(%rax)
                 0x4c, 0x21, 0x90, 0x44, 0x33, 0x22, 0x11, //        	andq 287454020(%rax),%r10
                 0x48, 0x81, 0xa1, 0x44, 0x33, 0x22, 0x11, 0x88, 0x77, 0x66, 0x55,   // andq	287454020(%rcx),$1432778632
                 0x49, 0x81, 0xa2, 0x44, 0x33, 0x22, 0x11, 0x88, 0x77, 0x66, 0x55,   // andq	287454020(%r10),$1432778632
                 0x49, 0x81, 0xa1, 0x44, 0x33, 0x22, 0x11, 0x88, 0x77, 0x66, 0x55,   // andq	287454020(%r9),$1432778632
                 0x48, 0x81, 0xa0, 0x44, 0x33, 0x22, 0x11, 0x88, 0x77, 0x66, 0x55,   // andq	287454020(%rax),$1432778632
                 0x4e, 0x23, 0x54, 0xd2, 0x55, //               	andq	%rcx,85(%rdx,%r10,8)
                 0x4e, 0x21, 0x54, 0xd2, 0x55,  //             	andq	%r10, 85(%rdx,%r10,8)
                 0x4a, 0x81, 0x64, 0xd2, 0x55, 0x44, 0x33, 0x22, 0x11, //  	andq 85(%rdx,%r10,8),$287454020
  };
  return checkCode(tgt, NumberOf(tgt), ctx);
}

static retCode test_call() {
  assemCtxPo ctx = createCtx();

  codeLblPo l0 = defineLabel(ctx, ctx->pc);
  codeLblPo l1 = defineLabel(ctx, undefinedPc);
  call(LB(l0));
  call(LB(l1));
  call(RG(R12));
  call(RG(RAX));
  bind(l1);

  uint8 tgt[] = {0xe8, 0xfb, 0xff, 0xff, 0xff,
                 0xe8, 0x5, 0x0, 0x0, 0x0,
                 0x41, 0xff, 0xd4,
                 0xff, 0xd0};

  return checkCode(tgt, NumberOf(tgt), ctx);
}

static retCode test_ret() {
  assemCtxPo ctx = createCtx();

  ret(0);
  ret(0x3344);

  uint8 tgt[] = {0xc3,
                 0xc2, 0x44, 0x33
  };

  return checkCode(tgt, NumberOf(tgt), ctx);
}

static retCode test_cmp() {
  assemCtxPo ctx = createCtx();

  cmp(RG(R10), RG(RAX));
  cmp(RG(RAX), RG(R10));
  cmp(RG(R10), RG(R9));
  cmp(RG(R9), RG(R10));

  cmp(RG(R10), IM(0x11223344));
  cmp(RG(RCX), IM(0x55667788));

  cmp(RG(R10), BS(RAX, 0x11223344));
  cmp(BS(RAX, 0x11223344), RG(R10));
  cmp(BS(RCX, 0x11223344), IM(0x55667788));
  cmp(BS(R10, 0x11223344), IM(0x55667788));
  cmp(BS(R9, 0x11223344), IM(0x55667788));
  cmp(BS(RAX, 0x11223344), IM(0x55667788));

  cmp(RG(R10), IX(RDX, R10, 8, 0x55));
  cmp(IX(RDX, R10, 8, 0x55), RG(R10));
  cmp(IX(RDX, R10, 8, 0x55), IM(0x11223344));

  uint8 tgt[] = {0x49, 0x39, 0xc2, // cmp r10,rax
                 0x4c, 0x39, 0xd0, // cmp rax,r10
                 0x4d, 0x39, 0xca, // cmp r10,r9
                 0x4d, 0x39, 0xd1, // cmp r9,r10
                 0x49, 0x81, 0xfa, 0x44, 0x33, 0x22, 0x11, //         	cmpq	%r10,$287454020
                 0x48, 0x81, 0xf9, 0x88, 0x77, 0x66, 0x55, //         	cmpq	%rcx,$1432778632,
                 0x4c, 0x3b, 0x90, 0x44, 0x33, 0x22, 0x11, //         	cmpq	%r10,287454020(%rax)
                 0x4c, 0x39, 0x90, 0x44, 0x33, 0x22, 0x11, //        	cmpq 287454020(%rax),%r10
                 0x48, 0x81, 0xb9, 0x44, 0x33, 0x22, 0x11, 0x88, 0x77, 0x66, 0x55,   // cmpq	287454020(%rcx),$1432778632
                 0x49, 0x81, 0xba, 0x44, 0x33, 0x22, 0x11, 0x88, 0x77, 0x66, 0x55,   // cmpq	287454020(%r10),$1432778632
                 0x49, 0x81, 0xb9, 0x44, 0x33, 0x22, 0x11, 0x88, 0x77, 0x66, 0x55,   // cmpq	287454020(%r9),$1432778632
                 0x48, 0x81, 0xb8, 0x44, 0x33, 0x22, 0x11, 0x88, 0x77, 0x66, 0x55,   // cmpq	287454020(%rax),$1432778632
                 0x4e, 0x3b, 0x54, 0xd2, 0x55, //               	cmpq	%rcx,85(%rdx,%r10,8)
                 0x4e, 0x39, 0x54, 0xd2, 0x55,  //             	cmpq	%r10, 85(%rdx,%r10,8)
                 0x4a, 0x81, 0x7c, 0xd2, 0x55, 0x44, 0x33, 0x22, 0x11, //  	cmpq 85(%rdx,%r10,8),$287454020
  };
  return checkCode(tgt, NumberOf(tgt), ctx);
}

static retCode test_dec() {
  assemCtxPo ctx = createCtx();

  dec(RG(RAX));
  dec(RG(R10));
  dec(RG(RCX));

  dec(BS(RAX, 0x11223344));
  dec(BS(R10, 0x11223344));
  dec(BS(RCX, 0x11223344));

  dec(IX(RAX, R10, 8, 0x55));
  dec(IX(R10, R10, 8, 0x55));
  dec(IX(RCX, R9, 8, 0x55));

  uint8 tgt[] = {0x48, 0xff, 0xc8,  // dec	%rax
                 0x49, 0xff, 0xca,  // dec	%r10
                 0x48, 0xff, 0xc9,  // dec %rcx
                 0x48, 0xff, 0x88, 0x44, 0x33, 0x22, 0x11, // dec 287454020(rax)
                 0x49, 0xff, 0x8a, 0x44, 0x33, 0x22, 0x11, // dec 287454020(r10)
                 0x48, 0xff, 0x89, 0x44, 0x33, 0x22, 0x11, // dec 287454020(rcx)
                 0x4a, 0xff, 0x4c, 0xd0, 0x55, // decq	85(%rax,%r10,8)
                 0x4b, 0xff, 0x4c, 0xd2, 0x55, //  decq	85(%r10,%r10,8)
                 0x4a, 0xff, 0x4c, 0xc9, 0x55  //  decq	85(%rcx,%r9,8)
  };
  return checkCode(tgt, NumberOf(tgt), ctx);
}

static retCode test_idiv() {
  assemCtxPo ctx = createCtx();

  codeLblPo l0 = defineLabel(ctx, ctx->pc);

  idiv(RG(RAX));
  idiv(RG(R10));

  idiv(BS(R9, 0x11223344));

  idiv(IX(RDX, R10, 8, 0x55));

  idiv(LB(l0));

  uint8 tgt[] = {0x48, 0xf7, 0xf8,  // idivq	%rax
                 0x49, 0xf7, 0xfa,  // idivq	%r10
                 0x49, 0xf7, 0xb9, 0x44, 0x33, 0x22, 0x11, //      	idivq	287454020(%rax)
                 0x4a, 0xf7, 0x7c, 0xd2, 0x55, //            	idivq	85(%rdx,%r10,8)
                 0x48, 0xf7, 0x3d, 0xe7, 0xff, 0xff, 0xff, //      	idivq	l0(%rip)
  };
  return checkCode(tgt, NumberOf(tgt), ctx);
}

static retCode test_imul() {
  assemCtxPo ctx = createCtx();
  codeLblPo l0 = defineLabel(ctx, ctx->pc);

  imul(RG(R10), RG(RAX));
  imul(RG(RAX), RG(R10));
  imul(RG(R10), RG(R9));
  imul(RG(R9), RG(R10));

  imul(RG(R10), IM(0x55667788));
  imul(RG(RCX), IM(0x55667788));

  imul(RG(R10), BS(RAX, 0x11223344));

  imul(RG(R10), IX(RDX, R10, 8, 0x55));

  imul(RG(R10), LB(l0));

  uint8 tgt[] = {0x4c, 0x0f, 0xaf, 0xd0, //                  	imulq	%rax, %r10
                 0x49, 0x0f, 0xaf, 0xc2, //                	imulq	%r10, %rax
                 0x4d, 0x0f, 0xaf, 0xd1, //                  	imulq	%r9, %r10
                 0x4d, 0x0f, 0xaf, 0xca, //                  	imulq	%r10, %r9
                 0x4d, 0x69, 0xd2, 0x88, 0x77, 0x66, 0x55, //         	imulq	$1432778632, %r10, %r10
                 0x48, 0x69, 0xc9, 0x88, 0x77, 0x66, 0x55, //         	imulq	$1432778632, %rcx, %rcx
                 0x4c, 0x0f, 0xaf, 0x90, 0x44, 0x33, 0x22, 0x11, //      	imulq	287454020(%rax), %r10
                 0x4e, 0x0f, 0xaf, 0x54, 0xd2, 0x55, //            	imulq	85(%rdx,%r10,8), %r10
                 0x4c, 0x0f, 0xaf, 0x15, 0xcc, 0xff, 0xff, 0xff, //      	imulq	l0(%rip), %r10
  };
  return checkCode(tgt, NumberOf(tgt), ctx);
}

static retCode test_inc() {
  assemCtxPo ctx = createCtx();

  inc(RG(RAX));
  inc(RG(R10));
  inc(RG(RCX));

  inc(BS(RAX, 0x11223344));
  inc(BS(R10, 0x11223344));
  inc(BS(RCX, 0x11223344));

  inc(IX(RAX, R10, 8, 0x55));
  inc(IX(R10, R10, 8, 0x55));
  inc(IX(RCX, R9, 8, 0x55));

  uint8 tgt[] = {0x48, 0xff, 0xc0,  // inc	%rax
                 0x49, 0xff, 0xc2,  // inc	%r10
                 0x48, 0xff, 0xc1,  // inc %rcx
                 0x48, 0xff, 0x80, 0x44, 0x33, 0x22, 0x11, // inc 287454020(rax)
                 0x49, 0xff, 0x82, 0x44, 0x33, 0x22, 0x11, // inc 287454020(r10)
                 0x48, 0xff, 0x81, 0x44, 0x33, 0x22, 0x11, // inc 287454020(rcx)
                 0x4a, 0xff, 0x44, 0xd0, 0x55, // incq	85(%rax,%r10,8)
                 0x4b, 0xff, 0x44, 0xd2, 0x55, //  incq	85(%r10,%r10,8)
                 0x4a, 0xff, 0x44, 0xc9, 0x55  //  incq	85(%rcx,%r9,8)
  };
  return checkCode(tgt, NumberOf(tgt), ctx);
}

static retCode test_jcc() {
  assemCtxPo ctx = createCtx();

  codeLblPo l0 = defineLabel(ctx, ctx->pc);
  codeLblPo l1 = defineLabel(ctx, undefinedPc);
  ja(l0);
  ja(l1);
  bind(l1);

  uint8 tgt[] = {0x0f, 0x87, 0xfa, 0xff, 0xff, 0xff,
                 0x0f, 0x87, 0x0, 0x0, 0x0, 0x0};

  return checkCode(tgt, NumberOf(tgt), ctx);
}

static retCode test_jmp() {
  assemCtxPo ctx = createCtx();

  codeLblPo l0 = defineLabel(ctx, ctx->pc);
  codeLblPo l1 = defineLabel(ctx, undefinedPc);
  jmp(LB(l0));
  jmp(LB(l1));
  jmp(RG(R12));
  bind(l1);

  uint8 tgt[] = {0xe9, 0xfb, 0xff, 0xff, 0xff,
                 0xe9, 0x3, 0x0, 0x0, 0x0,
                 0x41, 0xff, 0xe4};

  return checkCode(tgt, NumberOf(tgt), ctx);
}

static retCode test_lea() {
  assemCtxPo ctx = createCtx();

  lea(RG(R12), BS(RAX, 0x11223344));       // lea %r12,0x123344(%rax)
  lea(RG(R10), IX(RAX, R10, 8, 0x34));    // lea %r10,0x34(rax,r10*8)
  uint8 tgt[] = {0x4c, 0x8d, 0xa0, 0x44, 0x33, 0x22, 0x11,
                 0x4e, 0x8d, 0x54, 0xd0, 0x34};
  return checkCode(tgt, NumberOf(tgt), ctx);
}

static retCode test_lbl_lea() {
  assemCtxPo ctx = createCtx();

  codeLblPo l0 = defineLabel(ctx, 0);
  codeLblPo l1 = defineLabel(ctx, undefinedPc);
  lea(RG(R12), LB(l1)); // lea %r12,l1(%rip)
  lea(RG(R10), LB(l0)); // lea %r10,l0(%rip)
  bind(l1);
  uint8 tgt[] = {0x4c, 0x8d, 0x25, 0x07, 0x0, 0x0, 0x0,
                 0x4c, 0x8d, 0x15, 0xf2, 0xff, 0xff, 0xff};
  return checkCode(tgt, NumberOf(tgt), ctx);
}

static retCode test_mov() {
  assemCtxPo ctx = createCtx();

  mov(RG(RSI), RG(RAX));
  mov(RG(RAX), RG(RSI));
  mov(RG(R12), RG(RSI));
  mov(RG(RSI), RG(R12));
  mov(RG(R12), RG(R10));

  mov(RG(R12), IM(0x55));
  mov(RG(R12), IM(0x1122334455667788));

  mov(RG(RAX), BS(RAX, 0x55));
  mov(RG(RAX), BS(RSI, 0));

  mov(RG(RAX), IX(RAX, R12, 4, 0x55));
  mov(RG(RAX), IX(RAX, RDX, 8, 0x55));
  mov(RG(RAX), IX(RBX, RDX, 8, 0x55));
  mov(RG(RAX), IX(RBX, R12, 4, 0x55));

  mov(BS(RDX, 0x0), RG(R12)); // mov (rdx),r12
  mov(BS(RDX, 0x55), RG(R12)); // mov 0x55(rdx),r12
  mov(BS(RDX, 0x11223344), RG(R12)); // mov 0x11223344(rdx),r12

  mov(BS(R12, 0x22), IM(0x11));
  mov(BS(RAX, 0x55), IM(0x11223344));

  mov(IX(RAX, RDX, 8, 0x11223344), RG(RAX));
  mov(IX(R11, RDX, 8, 0x11223344), RG(RAX));
  mov(IX(R11, RDX, 4, 0x11223344), RG(RAX));
  mov(IX(RAX, R12, 4, 0x55), RG(RAX)); // mov 0x55(rax,r12*4),rax
  mov(IX(RBX, RDX, 8, 0x55), RG(RAX)); // mov 0x55(rbx, rdx*8),rax
  mov(IX(RBX, R12, 4, 0x55), RG(RAX)); // mov 0x55(rbx, r12*4), rax

  mov(IX(R11, RDX, 8, 0x11223344), IM(0x55)); // mov $0x55,0x11223344(r11,rdx*8)
  mov(IX(RAX, R11, 8, 0x11223344), IM(0x55)); // mov $0x55,0x11223344(rax,rax*8)


  uint8 tgt[] = {0x48, 0x89, 0xc6,
                 0x48, 0x89, 0xf0,
                 0x49, 0x89, 0xf4,
                 0x4c, 0x89, 0xe6,
                 0x4d, 0x89, 0xd4,
                 0x49, 0xc7, 0xc4, 0x55, 0x00, 0x00, 0x00,
                 0x49, 0xbc, 0x88, 0x77, 0x66, 0x55, 0x44, 0x33, 0x22, 0x11,
                 0x48, 0x8b, 0x40, 0x55,
                 0x48, 0x8b, 0x06,
                 0x4a, 0x8b, 0x44, 0xa0, 0x55,
                 0x48, 0x8b, 0x44, 0xd0, 0x55,
                 0x48, 0x8b, 0x44, 0xd3, 0x55,
                 0x4a, 0x8b, 0x44, 0xa3, 0x55,
                 0x4c, 0x89, 0x22,
                 0x4c, 0x89, 0x62, 0x55,
                 0x4c, 0x89, 0xa2, 0x44, 0x33, 0x22, 0x11,
                 0x49, 0xc7, 0x44, 0x24, 0x22, 0x11, 0x00, 0x00, 0x00,
                 0x48, 0xc7, 0x40, 0x55, 0x44, 0x33, 0x22, 0x11,
                 0x48, 0x89, 0x84, 0xd0, 0x44, 0x33, 0x22, 0x11,
                 0x49, 0x89, 0x84, 0xd3, 0x44, 0x33, 0x22, 0x11,
                 0x49, 0x89, 0x84, 0x93, 0x44, 0x33, 0x22, 0x11,
                 0x4a, 0x89, 0x44, 0xa0, 0x55,
                 0x48, 0x89, 0x44, 0xd3, 0x55,
                 0x4a, 0x89, 0x44, 0xa3, 0x55,
                 0x49, 0xc7, 0x84, 0xd3, 0x44, 0x33, 0x22, 0x11, 0x55, 0x00, 0x00, 0x00,
                 0x4a, 0xc7, 0x84, 0xd8, 0x44, 0x33, 0x22, 0x11, 0x55, 0x00, 0x00, 0x00
  };

  return checkCode(tgt, NumberOf(tgt), ctx);
}

static retCode test_movsx() {
  assemCtxPo ctx = createCtx();

  codeLblPo l0 = defineLabel(ctx, ctx->pc);
  movsx(RG(RSI), RG(RAX), 1);
  movsx(RG(RAX), RG(RSI), 2);
  movsx(RG(R12), RG(RSI), 4);

  movsx(RG(R12), BS(RAX, 0x55), 2);
  movsx(RG(RAX), BS(RSI, 0), 4);

  movsx(RG(RAX), IX(RAX, R12, 4, 0x55), 1);
  movsx(RG(R10), IX(RAX, RDX, 8, 0x55), 4);

  movsx(RG(RAX), LB(l0), 4);
  movsx(RG(R9), LB(l0), 2);

  uint8 tgt[] = {0x48, 0x0f, 0xbe, 0xf0,
                 0x48, 0x0f, 0xbf, 0xc6,
                 0x4c, 0x63, 0xe6,
                 0x4c, 0x0f, 0xbf, 0x60, 0x55,
                 0x48, 0x63, 0x06,
                 0x4a, 0x0f, 0xbe, 0x44, 0xa0, 0x55,
                 0x4c, 0x63, 0x54, 0xd0, 0x55,
                 0x48, 0x63, 0x05, 0xdb, 0xff, 0xff, 0xff,
                 0x4c, 0x0f, 0xbf, 0x0d, 0xd3, 0xff, 0xff, 0xff
  };

  return checkCode(tgt, NumberOf(tgt), ctx);
}

static retCode test_neg() {
  assemCtxPo ctx = createCtx();

  neg(RG(RAX));
  neg(RG(R10));

  neg(BS(RAX, 0x11223344));
  neg(BS(R10, 0x11223344));

  neg(IX(RDX, R10, 8, 0x55));
  neg(IX(RAX, R10, 8, 0x55));
  neg(IX(RDX, RAX, 8, 0x55));
  neg(IX(RDX, RCX, 8, 0x55));

  uint8 tgt[] = {0x48, 0xf7, 0xd8, // neg rax
                 0x49, 0xf7, 0xda, // neg r10
                 0x48, 0xf7, 0x98, 0x44, 0x33, 0x22, 0x11, //         	negq	287454020(%rax)
                 0x49, 0xf7, 0x9a, 0x44, 0x33, 0x22, 0x11, //        	negq 287454020(%r10)
                 0x4a, 0xf7, 0x5c, 0xd2, 0x55, //  	negq 85(%rdx,%r10,8)
                 0x4a, 0xf7, 0x5c, 0xd0, 0x55, //    negq	85(%rax,%r10,8)
                 0x48, 0xf7, 0x5c, 0xc2, 0x55, //    negq	85(%rdx,%rax,8)
                 0x48, 0xf7, 0x5c, 0xca, 0x55, //    negq	85(%rdx,%rcx,8)
  };
  return checkCode(tgt, NumberOf(tgt), ctx);
}

static retCode test_not() {
  assemCtxPo ctx = createCtx();

  not(RG(RAX));
  not(RG(R10));

  not(BS(RAX, 0x11223344));
  not(BS(R10, 0x11223344));

  not(IX(RDX, R10, 8, 0x55));
  not(IX(RAX, R10, 8, 0x55));
  not(IX(RDX, RAX, 8, 0x55));
  not(IX(RDX, RCX, 8, 0x55));

  uint8 tgt[] = {0x48, 0xf7, 0xd0, // not rax
                 0x49, 0xf7, 0xd2, // not r10
                 0x48, 0xf7, 0x90, 0x44, 0x33, 0x22, 0x11, //         	notq	287454020(%rax)
                 0x49, 0xf7, 0x92, 0x44, 0x33, 0x22, 0x11, //        	notq 287454020(%r10)
                 0x4a, 0xf7, 0x54, 0xd2, 0x55, //  	notq 85(%rdx,%r10,8)
                 0x4a, 0xf7, 0x54, 0xd0, 0x55, //    notq	85(%rax,%r10,8)
                 0x48, 0xf7, 0x54, 0xc2, 0x55, //    notq	85(%rdx,%rax,8)
                 0x48, 0xf7, 0x54, 0xca, 0x55, //    otq	85(%rdx,%rcx,8)
  };
  return checkCode(tgt, NumberOf(tgt), ctx);
}

static retCode test_or() {
  assemCtxPo ctx = createCtx();

  or(RG(R10), RG(RAX));
  or(RG(RAX), RG(R10));
  or(RG(R10), RG(R9));
  or(RG(R9), RG(R10));

  or(RG(R10), IM(0x11223344));
  or(RG(RCX), IM(0x55667788));

  or(RG(R10), BS(RAX, 0x11223344));
  or(BS(RAX, 0x11223344), RG(R10));
  or(BS(RCX, 0x11223344), IM(0x55667788));
  or(BS(R10, 0x11223344), IM(0x55667788));
  or(BS(R9, 0x11223344), IM(0x55667788));
  or(BS(RAX, 0x11223344), IM(0x55667788));

  or(RG(R10), IX(RDX, R10, 8, 0x55));
  or(IX(RDX, R10, 8, 0x55), RG(R10));
  or(IX(RDX, R10, 8, 0x55), IM(0x11223344));

  uint8 tgt[] = {0x49, 0x09, 0xc2, // or r10,rax
                 0x4c, 0x09, 0xd0, // or rax,r10
                 0x4d, 0x09, 0xca, // or r10,r9
                 0x4d, 0x09, 0xd1, // or r9,r10
                 0x49, 0x81, 0xca, 0x44, 0x33, 0x22, 0x11, //         	orq	%r10,$287454020
                 0x48, 0x81, 0xc9, 0x88, 0x77, 0x66, 0x55, //         	orq	%rcx,$1432778632,
                 0x4c, 0x0b, 0x90, 0x44, 0x33, 0x22, 0x11, //         	orq	%r10,287454020(%rax)
                 0x4c, 0x09, 0x90, 0x44, 0x33, 0x22, 0x11, //        	orq 287454020(%rax),%r10
                 0x48, 0x81, 0x89, 0x44, 0x33, 0x22, 0x11, 0x88, 0x77, 0x66, 0x55,   // orq	287454020(%rcx),$1432778632
                 0x49, 0x81, 0x8a, 0x44, 0x33, 0x22, 0x11, 0x88, 0x77, 0x66, 0x55,   // orq	287454020(%r10),$1432778632
                 0x49, 0x81, 0x89, 0x44, 0x33, 0x22, 0x11, 0x88, 0x77, 0x66, 0x55,   // orq	287454020(%r9),$1432778632
                 0x48, 0x81, 0x88, 0x44, 0x33, 0x22, 0x11, 0x88, 0x77, 0x66, 0x55,   // orq	287454020(%rax),$1432778632
                 0x4e, 0x0b, 0x54, 0xd2, 0x55, //               	orq	%rcx,85(%rdx,%r10,8)
                 0x4e, 0x09, 0x54, 0xd2, 0x55,  //             	orq	%r10, 85(%rdx,%r10,8)
                 0x4a, 0x81, 0x4c, 0xd2, 0x55, 0x44, 0x33, 0x22, 0x11, //  	orq 85(%rdx,%r10,8),$287454020
  };
  return checkCode(tgt, NumberOf(tgt), ctx);
}

static retCode test_popr() {
  assemCtxPo ctx = createCtx();

  pop(RG(RAX));
  pop(RG(RSI));
  pop(RG(R12));

  uint8 tgt[] = {0x58,
                 0x5e,
                 0x41, 0x5c};
  return checkCode(tgt, NumberOf(tgt), ctx);
}

static retCode test_popb() {
  assemCtxPo ctx = createCtx();

  pop(BS(RAX, 0x55));
  pop(BS(RAX, 0x11223344));

  pop(BS(R10, 0x55));
  pop(BS(R10, 0x11223344));

  uint8 tgt[] = {0x8f, 0x40, 0x55,
                 0x8f, 0x80, 0x44, 0x33, 0x22, 0x11,
                 0x41, 0x8f, 0x42, 0x55,
                 0x41, 0x8f, 0x82, 0x44, 0x33, 0x22, 0x11};
  return checkCode(tgt, NumberOf(tgt), ctx);
}

static retCode test_popx() {
  assemCtxPo ctx = createCtx();

  pop(IX(RAX, RDX, 4, 0x55)); // pop 0x55(rax,r10*4)
  pop(IX(RDX, RAX, 4, 0x11223344)); // pop 0x11223344(rdx,rax*4)
  pop(IX(RAX, R10, 4, 0x55)); // pop 0x55(rax,r10*4)
  pop(IX(R12, R10, 4, 0x55)); // pop 055(r12,r10*4)
  pop(IX(R12, RAX, 4, 0x55)); // pop 0x55(r12,rax*4)

  uint8 tgt[] = {0x8f, 0x44, 0x90, 0x55,
                 0x8f, 0x84, 0x82, 0x44, 0x33, 0x22, 0x11,
                 0x42, 0x8f, 0x44, 0x90, 0x55,
                 0x43, 0x8f, 0x44, 0x94, 0x55,
                 0x41, 0x8f, 0x44, 0x84, 0x55,
  };
  return checkCode(tgt, NumberOf(tgt), ctx);
}

static retCode test_pushri() {
  assemCtxPo ctx = createCtx();

  push(RG(RAX));
  push(RG(RSI));
  push(RG(R12));

  push(IM(0x55));
  push(IM(0x11223344));

  uint8 tgt[] = {0x50,
                 0x56,
                 0x41, 0x54,
                 0x6a, 0x55,
                 0x68, 0x44, 0x33, 0x22, 0x11};
  return checkCode(tgt, NumberOf(tgt), ctx);
}

static retCode test_pushb() {
  assemCtxPo ctx = createCtx();

  push(BS(RAX, 0x55));
  push(BS(RAX, 0x11223344));

  push(BS(R10, 0x55));
  push(BS(R10, 0x11223344));

  uint8 tgt[] = {0xff, 0x70, 0x55,
                 0xff, 0xb0, 0x44, 0x33, 0x22, 0x11,
                 0x41, 0xff, 0x72, 0x55,
                 0x41, 0xff, 0xb2, 0x44, 0x33, 0x22, 0x11};
  return checkCode(tgt, NumberOf(tgt), ctx);
}

static retCode test_pushx() {
  assemCtxPo ctx = createCtx();

  push(IX(RAX, RDX, 4, 0x55));
  push(IX(RAX, RDX, 4, 0x11223344));
  push(IX(RAX, R10, 4, 0x55));
  push(IX(R12, R10, 4, 0x55));
  push(IX(R12, RAX, 4, 0x55));

  uint8 tgt[] = {0xff, 0x74, 0x90, 0x55,
                 0xff, 0xb4, 0x90, 0x44, 0x33, 0x22, 0x11,
                 0x42, 0xff, 0x74, 0x90, 0x55,
                 0x43, 0xff, 0x74, 0x94, 0x55,
                 0x41, 0xff, 0x74, 0x84, 0x55,
  };
  return checkCode(tgt, NumberOf(tgt), ctx);
}

static retCode test_setcc() {
  assemCtxPo ctx = createCtx();

  setne(RAX);
  setne(RCX);
  sets(RDX);

  uint8 tgt[] = {0x0f, 0x95, 0xc0,
                 0x0f, 0x95, 0xc1,
                 0x0f, 0x98, 0xc2};

  return checkCode(tgt, NumberOf(tgt), ctx);
}

static retCode test_sbb() {
  assemCtxPo ctx = createCtx();

  sbb(RG(R10), RG(RAX));
  sbb(RG(RAX), RG(R10));
  sbb(RG(R10), RG(R9));
  sbb(RG(R9), RG(R10));

  sbb(RG(R10), IM(0x11223344));
  sbb(RG(RCX), IM(0x55667788));

  sbb(RG(R10), BS(RAX, 0x11223344));
  sbb(BS(RAX, 0x11223344), RG(R10));
  sbb(BS(RCX, 0x11223344), IM(0x55667788));
  sbb(BS(R10, 0x11223344), IM(0x55667788));
  sbb(BS(R9, 0x11223344), IM(0x55667788));
  sbb(BS(RAX, 0x11223344), IM(0x55667788));

  sbb(RG(R10), IX(RDX, R10, 8, 0x55));
  sbb(IX(RDX, R10, 8, 0x55), RG(R10));
  sbb(IX(RDX, R10, 8, 0x55), IM(0x11223344));

  uint8 tgt[] = {0x49, 0x19, 0xc2, // sbb r10,rax
                 0x4c, 0x19, 0xd0, // sbb rax,r10
                 0x4d, 0x19, 0xca, // sbb r10,r9
                 0x4d, 0x19, 0xd1, // sbb r9,r10
                 0x49, 0x81, 0xda, 0x44, 0x33, 0x22, 0x11, //         	sbbq	%r10,$287454020
                 0x48, 0x81, 0xd9, 0x88, 0x77, 0x66, 0x55, //         	sbbq	%rcx,$1432778632,
                 0x4c, 0x1b, 0x90, 0x44, 0x33, 0x22, 0x11, //         	sbbq	%r10,287454020(%rax)
                 0x4c, 0x19, 0x90, 0x44, 0x33, 0x22, 0x11, //        	sbbq 287454020(%rax),%r10
                 0x48, 0x81, 0x99, 0x44, 0x33, 0x22, 0x11, 0x88, 0x77, 0x66, 0x55,   // sbbq	287454020(%rcx),$1432778632
                 0x49, 0x81, 0x9a, 0x44, 0x33, 0x22, 0x11, 0x88, 0x77, 0x66, 0x55,   // sbbq	287454020(%r10),$1432778632
                 0x49, 0x81, 0x99, 0x44, 0x33, 0x22, 0x11, 0x88, 0x77, 0x66, 0x55,   // sbbq	287454020(%r9),$1432778632
                 0x48, 0x81, 0x98, 0x44, 0x33, 0x22, 0x11, 0x88, 0x77, 0x66, 0x55,   // sbbq	287454020(%rax),$1432778632
                 0x4e, 0x1b, 0x54, 0xd2, 0x55, //               	sbbq	%rcx,85(%rdx,%r10,8)
                 0x4e, 0x19, 0x54, 0xd2, 0x55,  //             	sbbq	%r10, 85(%rdx,%r10,8)
                 0x4a, 0x81, 0x5c, 0xd2, 0x55, 0x44, 0x33, 0x22, 0x11, //  	sbbq 85(%rdx,%r10,8),$287454020
  };
  return checkCode(tgt, NumberOf(tgt), ctx);
}

static retCode test_sub() {
  assemCtxPo ctx = createCtx();

  sub(RG(R10), RG(RAX));
  sub(RG(RAX), RG(R10));
  sub(RG(R10), RG(R9));
  sub(RG(R9), RG(R10));

  sub(RG(R10), IM(0x11223344));
  sub(RG(RCX), IM(0x55667788));

  sub(RG(R10), BS(RAX, 0x11223344));
  sub(BS(RAX, 0x11223344), RG(R10));
  sub(BS(RCX, 0x11223344), IM(0x55667788));
  sub(BS(R10, 0x11223344), IM(0x55667788));
  sub(BS(R9, 0x11223344), IM(0x55667788));
  sub(BS(RAX, 0x11223344), IM(0x55667788));

  sub(RG(R10), IX(RDX, R10, 8, 0x55));
  sub(IX(RDX, R10, 8, 0x55), RG(R10));
  sub(IX(RDX, R10, 8, 0x55), IM(0x11223344));

  uint8 tgt[] = {0x49, 0x29, 0xc2, // sub r10,rax
                 0x4c, 0x29, 0xd0, // sub rax,r10
                 0x4d, 0x29, 0xca, // sub r10,r9
                 0x4d, 0x29, 0xd1, // sub r9,r10
                 0x49, 0x81, 0xea, 0x44, 0x33, 0x22, 0x11, //         	subq	%r10,$287454020
                 0x48, 0x81, 0xe9, 0x88, 0x77, 0x66, 0x55, //         	subq	%rcx,$1432778632,
                 0x4c, 0x2b, 0x90, 0x44, 0x33, 0x22, 0x11, //         	subq	%r10,287454020(%rax)
                 0x4c, 0x29, 0x90, 0x44, 0x33, 0x22, 0x11, //        	subq 287454020(%rax),%r10
                 0x48, 0x81, 0xa9, 0x44, 0x33, 0x22, 0x11, 0x88, 0x77, 0x66, 0x55,   // subq	287454020(%rcx),$1432778632
                 0x49, 0x81, 0xaa, 0x44, 0x33, 0x22, 0x11, 0x88, 0x77, 0x66, 0x55,   // subq	287454020(%r10),$1432778632
                 0x49, 0x81, 0xa9, 0x44, 0x33, 0x22, 0x11, 0x88, 0x77, 0x66, 0x55,   // subq	287454020(%r9),$1432778632
                 0x48, 0x81, 0xa8, 0x44, 0x33, 0x22, 0x11, 0x88, 0x77, 0x66, 0x55,   // subq	287454020(%rax),$1432778632
                 0x4e, 0x2b, 0x54, 0xd2, 0x55, //               	subq	%rcx,85(%rdx,%r10,8)
                 0x4e, 0x29, 0x54, 0xd2, 0x55,  //             	subq	%r10, 85(%rdx,%r10,8)
                 0x4a, 0x81, 0x6c, 0xd2, 0x55, 0x44, 0x33, 0x22, 0x11, //  	subq 85(%rdx,%r10,8),$287454020
  };
  return checkCode(tgt, NumberOf(tgt), ctx);
}

static retCode test_testr() {
  assemCtxPo ctx = createCtx();

  test(RG(RAX), RG(RAX));
  test(RG(RCX), RG(RAX));
  test(RG(RDX), RG(RCX));
  test(RG(R10), RG(RAX));
  test(RG(RAX), RG(R10));
  test(RG(R12), RG(R10));

  uint8 tgt[] = {0x48, 0x85, 0xc0,
                 0x48, 0x85, 0xc1,
                 0x48, 0x85, 0xca,
                 0x49, 0x85, 0xc2,
                 0x4c, 0x85, 0xd0,
                 0x4d, 0x85, 0xd4
  };
  return checkCode(tgt, NumberOf(tgt), ctx);
}

static retCode test_testrm() {
  assemCtxPo ctx = createCtx();

  test(RG(RAX), BS(RAX, 0x11223344));
  test(RG(RCX), BS(RAX, 0x11223344));
  test(RG(RDX), IX(RCX, RAX, 4, 0x55));
  test(RG(R10), IX(RCX, RAX, 4, 0x55));
  test(RG(RDX), IX(RCX, R10, 4, 0x55));

  test(RG(RAX), IM(0x11223344));
  test(RG(RDX), IM(0x55667788));
  test(RG(R10), IM(0x55667788));

  uint8 tgt[] = {0x48, 0x85, 0x80, 0x44, 0x33, 0x22, 0x11,
                 0x48, 0x85, 0x88, 0x44, 0x33, 0x22, 0x11,
                 0x48, 0x85, 0x54, 0x81, 0x55,
                 0x4c, 0x85, 0x54, 0x81, 0x55,
                 0x4a, 0x85, 0x54, 0x91, 0x55,
                 0x48, 0xa9, 0x44, 0x33, 0x22, 0x11,
                 0x48, 0xf7, 0xc2, 0x88, 0x77, 0x66, 0x55,
                 0x49, 0xf7, 0xc2, 0x88, 0x77, 0x66, 0x55
  };
  return checkCode(tgt, NumberOf(tgt), ctx);
}

static retCode test_testmr() {
  assemCtxPo ctx = createCtx();

  test(BS(RAX, 0x11223344), RG(RAX));
  test(BS(RAX, 0x11223344), RG(RCX));
  test(IX(RCX, RAX, 4, 0x55), RG(RDX));
  test(IX(RCX, RAX, 4, 0x55), RG(R10));
  test(IX(RCX, R10, 4, 0x55), RG(RDX));

  test(IM(0x11223344), RG(RAX));
  test(IM(0x55667788), RG(R10));

  uint8 tgt[] = {0x48, 0x85, 0x80, 0x44, 0x33, 0x22, 0x11, // testq	%rax, 287454020(%rax)
                 0x48, 0x85, 0x88, 0x44, 0x33, 0x22, 0x11,
                 0x48, 0x85, 0x54, 0x81, 0x55,
                 0x4c, 0x85, 0x54, 0x81, 0x55,
                 0x4a, 0x85, 0x54, 0x91, 0x55,
                 0x48, 0xa9, 0x44, 0x33, 0x22, 0x11,
                 0x49, 0xf7, 0xc2, 0x88, 0x77, 0x66, 0x55
  };
  return checkCode(tgt, NumberOf(tgt), ctx);
}

static retCode test_xchg() {
  assemCtxPo ctx = createCtx();

  xchg(RG(R10), RG(RAX));
  xchg(RG(RAX), RG(R10));
  xchg(RG(R10), RG(R9));
  xchg(RG(R9), RG(R10));

  xchg(RG(R10), BS(RAX, 0x11223344));
  xchg(BS(RAX, 0x11223344), RG(R10));

  xchg(RG(R10), IX(RDX, R10, 8, 0x55));
  xchg(IX(RDX, R10, 8, 0x55), RG(R10));

  uint8 tgt[] = {0x49, 0x92,
                 0x49, 0x92,
                 0x4d, 0x87, 0xca,
                 0x4d, 0x87, 0xd1,
                 0x4c, 0x87, 0x90, 0x44, 0x33, 0x22, 0x11,
                 0x4c, 0x87, 0x90, 0x44, 0x33, 0x22, 0x11,
                 0x4e, 0x87, 0x54, 0xd2, 0x55,
                 0x4e, 0x87, 0x54, 0xd2, 0x55,
  };
  return checkCode(tgt, NumberOf(tgt), ctx);
}

static retCode test_xor() {
  assemCtxPo ctx = createCtx();

  xor(RG(R10), RG(RAX));
  xor(RG(RAX), RG(R10));
  xor(RG(R10), RG(R9));
  xor(RG(R9), RG(R10));

  xor(RG(R10), IM(0x11223344));
  xor(RG(RCX), IM(0x55667788));

  xor(RG(R10), BS(RAX, 0x11223344));
  xor(BS(RAX, 0x11223344), RG(R10));
  xor(BS(RCX, 0x11223344), IM(0x55667788));
  xor(BS(R10, 0x11223344), IM(0x55667788));
  xor(BS(R9, 0x11223344), IM(0x55667788));
  xor(BS(RAX, 0x11223344), IM(0x55667788));

  xor(RG(R10), IX(RDX, R10, 8, 0x55));
  xor(IX(RDX, R10, 8, 0x55), RG(R10));
  xor(IX(RDX, R10, 8, 0x55), IM(0x11223344));

  uint8 tgt[] = {0x49, 0x31, 0xc2, // xor r10,rax
                 0x4c, 0x31, 0xd0, // xor rax,r10
                 0x4d, 0x31, 0xca, // xor r10,r9
                 0x4d, 0x31, 0xd1, // xor r9,r10
                 0x49, 0x81, 0xf2, 0x44, 0x33, 0x22, 0x11, //         	xorq	%r10,$287454020
                 0x48, 0x81, 0xf1, 0x88, 0x77, 0x66, 0x55, //         	xorq	%rcx,$1432778632,
                 0x4c, 0x33, 0x90, 0x44, 0x33, 0x22, 0x11, //         	xorq	%r10,287454020(%rax)
                 0x4c, 0x31, 0x90, 0x44, 0x33, 0x22, 0x11, //        	xorq 287454020(%rax),%r10
                 0x48, 0x81, 0xb1, 0x44, 0x33, 0x22, 0x11, 0x88, 0x77, 0x66, 0x55,   // xorq	287454020(%rcx),$1432778632
                 0x49, 0x81, 0xb2, 0x44, 0x33, 0x22, 0x11, 0x88, 0x77, 0x66, 0x55,   // xorq	287454020(%r10),$1432778632
                 0x49, 0x81, 0xb1, 0x44, 0x33, 0x22, 0x11, 0x88, 0x77, 0x66, 0x55,   // xorq	287454020(%r9),$1432778632
                 0x48, 0x81, 0xb0, 0x44, 0x33, 0x22, 0x11, 0x88, 0x77, 0x66, 0x55,   // xorq	287454020(%rax),$1432778632
                 0x4e, 0x33, 0x54, 0xd2, 0x55, //               	xorq	%rcx,85(%rdx,%r10,8)
                 0x4e, 0x31, 0x54, 0xd2, 0x55,  //             	xorq	%r10, 85(%rdx,%r10,8)
                 0x4a, 0x81, 0x74, 0xd2, 0x55, 0x44, 0x33, 0x22, 0x11, //  	xorq 85(%rdx,%r10,8),$287454020
  };
  return checkCode(tgt, NumberOf(tgt), ctx);
}

typedef int64 (*un_i64)(int64 x);
typedef int64 (*bin_i64)(int64 x, int64 y);
typedef int64 (*ptr2_i64)(int64 *a, int64 *b);

static retCode test_move_no_free() {
  assemCtxPo ctx = createCtx();

  preamble(ctx, 0);
  push(RG(R12));
  push(RG(R13));

  // Put bases into RAX and RCX and a canary into RDX to verify zero-free-reg move()
  // picks RDX as its save register and restores RDX intact.
  mov(RG(RAX), RG(RDI));
  mov(RG(RCX), RG(RSI));
  mov(RG(RDX), IM(0x55aacc33771199eeLL));
  move(ctx, BS(RCX, 0), BS(RAX, 0), emptyRegSet());
  move(ctx, BS(RAX, 8), IM(0x1122334455667788LL), emptyRegSet());
  // Capture RDX after zero-free-reg moves into dst[2].
  mov(BS(RCX, 16), RG(RDX));

  // Exercise high-register Based push/pop (REX.B encoding) on R8/R9 (disp=8).
  mov(RG(R8), RG(RAX));
  mov(RG(R9), RG(RCX));
  push(BS(R8, 8));
  pop(BS(R9, 8));

  // Exercise disp==0 push/pop on R13 (forced disp8=0) and R12 (SIB 0x24 + REX.B).
  lea(RG(R13), BS(RAX, 8));
  lea(RG(R12), BS(RCX, 24));
  push(BS(R13, 0));
  pop(BS(R12, 0));

  // Exercise large-offset store() with emptyRegSet() and with src/dst in freeRegs on base=R13 (disp==0 SIB).
  // Set R13 = &dst[4] - 0x100000000 so [R13 + 0x100000000] addresses dst[4].
  lea(RG(R13), BS(RCX, 32));
  mov(RG(R11), IM(0x100000000LL));
  sub(RG(R13), RG(R11));
  mov(RG(R11), IM(0x0fedcba987654321LL));
  store(ctx, R11, R13, 0x100000000LL, emptyRegSet());
  load(ctx, R10, R13, 0x100000000LL);
  mov(BS(RCX, 40), RG(R10));

  // Verify store() excludes src/dst from freeRegs and move() excludes src/dst bases from freeRegs.
  store(ctx, R11, R13, 0x100000000LL, fixedRegSet(R11) | fixedRegSet(R13));
  move(ctx, BS(RCX, 48), BS(RAX, 0), fixedRegSet(RAX) | fixedRegSet(RCX));

  // Verify RAX and RCX were preserved by returning [RAX+0] + [RCX+0].
  mov(RG(R10), BS(RAX, 0));
  add(RG(R10), BS(RCX, 0));
  mov(RG(RAX), RG(R10));

  pop(RG(R13));
  pop(RG(R12));
  postamble(ctx);

  ptr2_i64 fn = (ptr2_i64) createCode(ctx);
  int64 src[2] = {0x123456789abcdef0LL, 0};
  int64 dst[7] = {0, 0, 0, 0, 0, 0, 0};
  int64 res = fn(src, dst);
  tryRet(checkReslt(dst[0], 0x123456789abcdef0LL, "move Based<-Based zero freeRegs"));
  tryRet(checkReslt(src[1], 0x1122334455667788LL, "move Based<-Imm64 zero freeRegs"));
  tryRet(checkReslt(dst[1], 0x1122334455667788LL, "push/pop Based R8/R9"));
  tryRet(checkReslt(dst[2], 0x55aacc33771199eeLL, "RDX canary preserved across zero-free-reg move"));
  tryRet(checkReslt(dst[3], 0x1122334455667788LL, "push/pop Based R13/R12 disp==0"));
  tryRet(checkReslt(dst[4], 0x0fedcba987654321LL, "store() large offset on R13 excludes src/dst"));
  tryRet(checkReslt(dst[5], 0x0fedcba987654321LL, "load() large offset on R13"));
  tryRet(checkReslt(dst[6], 0x123456789abcdef0LL, "move Based<-Based excludes src/dst bases"));
  tryRet(checkReslt(res, 0x123456789abcdef0LL + 0x123456789abcdef0LL, "preserved base regs"));
  return Ok;
}

retCode test_addFun() {
  assemCtxPo ctx = createCtx();

  preamble(ctx, 0);
  mov(RG(RAX), RG(RDI));
  add(RG(RAX), RG(RSI));
  postamble(ctx);

  bin_i64 fn = (bin_i64) createCode(ctx);
  int64 reslt = fn(3, 5);
  return checkReslt(reslt, 8, "addFn");
}

retCode test_factFun() {
  assemCtxPo ctx = createCtx();

  codeLblPo fct = preamble(ctx, 0);
  codeLblPo l0 = defineLabel(ctx, undefinedPc);
  codeLblPo lx = defineLabel(ctx, undefinedPc);
  cmp(RG(RDI), IM(1));
  jg(l0);
  mov(RG(RAX), IM(1));
  jmp(LB(lx));
  bind(l0);
  push(RG(RDI));
  dec(RG(RDI));
  call(LB(fct));
  pop(RG(RDI));
  imul(RG(RAX), RG(RDI));
  bind(lx);
  postamble(ctx);

  un_i64 fn = (un_i64) createCode(ctx);
  tryRet(checkReslt(fn(3), 6, "fact(3)"));
  tryRet(checkReslt(fn(10), 3628800, "fact(10)"));
  return Ok;
}

retCode checkCode(uint8 *src, integer srcLen, assemCtxPo ctx) {
  retCode ret;
  if (ctx->pc != srcLen) {
    logMsg(logFile, "%d bytes expected, %d bytes generated", srcLen, ctx->pc);
    logMsg(logFile, "actual bytes: %.*X", ctx->pc, ctx->bytes);
    ret = Error;
  } else
    ret = cmpBytes(src, ctx->bytes, srcLen);
  discardCtx(ctx);
  return ret;
}

static retCode test_32bit() {
  assemCtxPo ctx = createCtx();

  // movl %eax, %ebx -> 89 c3
  mov(RG32(RBX), RG32(RAX));

  // movl %r8d, %r9d -> 45 89 c1
  mov(RG32(R9), RG32(R8));

  // addl %eax, %ebx -> 01 c3
  add(RG32(RBX), RG32(RAX));

  // addl $1, %eax -> 81 c0 01 00 00 00
  add(RG32(RAX), IM32(1));

  // movl %eax, (%rcx) -> 89 01
  mov(BS32(RCX, 0), RG32(RAX));

  // movl (%rcx), %eax -> 8b 01
  mov(RG32(RAX), BS32(RCX, 0));

  // testl %eax, %ebx -> 85 c3
  test(RG32(RBX), RG32(RAX));

  // xchgl %eax, %ebx -> 93
  xchg(RG32(RBX), RG32(RAX));

  // xchgl %r8d, %r9d -> 45 87 c1
  xchg(RG32(R9), RG32(R8));

  // subl %eax, %ebx -> 29 c3
  sub(RG32(RBX), RG32(RAX));

  // andl %eax, %ebx -> 21 c3
  and(RG32(RBX), RG32(RAX));

  // orl %eax, %ebx -> 09 c3
  or(RG32(RBX), RG32(RAX));

  // xorl %eax, %ebx -> 31 c3
  xor(RG32(RBX), RG32(RAX));

  // cmpl %eax, %ebx -> 39 c3
  cmp(RG32(RBX), RG32(RAX));

  // incl %eax -> ff c0
  inc(RG32(RAX));

  // decl %eax -> ff c8
  dec(RG32(RAX));

  // imull %eax, %ebx -> 0f af d8
  imul(RG32(RBX), RG32(RAX));

  // leal 0x12(%rax), %ebx -> 8d 58 12
  lea(RG32(RBX), BS(RAX, 0x12));

  // movsbl %al, %ebx -> 0f be d8
  movsx(RG32(RBX), RG32(RAX), 1);

  // movswl %ax, %ebx -> 0f bf d8
  movsx(RG32(RBX), RG32(RAX), 2);

  // movsxd %eax, %ebx -> 63 d8
  movsx(RG32(RBX), RG32(RAX), 4);

  uint8 tgt[] = {
    0x89, 0xc3,
    0x45, 0x89, 0xc1,
    0x01, 0xc3,
    0x81, 0xc0, 0x01, 0x00, 0x00, 0x00,
    0x89, 0x01,
    0x8b, 0x01,
    0x85, 0xc3,
    0x93,
    0x45, 0x87, 0xc1,
    0x29, 0xc3,
    0x21, 0xc3,
    0x09, 0xc3,
    0x31, 0xc3,
    0x39, 0xc3,
    0xff, 0xc0,
    0xff, 0xc8,
    0x0f, 0xaf, 0xd8,
    0x8d, 0x58, 0x12,
    0x0f, 0xbe, 0xd8,
    0x0f, 0xbf, 0xd8,
    0x63, 0xd8
  };
  return checkCode(tgt, NumberOf(tgt), ctx);
}

static retCode test_macros() {
  assemCtxPo ctx = createCtx();

  saveRegisters(ctx, 1u << RAX | 1u << RBX | 1u << R8);
  restoreRegisters(ctx, 1u << RAX | 1u << RBX | 1u << R8);

  load(ctx, RAX, RBX, 0x12);
  load(ctx, RAX, RBX, 0x11223344);
  load(ctx, RAX, RBX, 0x1122334455667788);

  store(ctx, RAX, RBX, 0x12, 1u << RCX);
  store(ctx, RAX, RBX, 0x11223344, 1u << RCX);
  store(ctx, RAX, RBX, 0x1122334455667788, 1u << RCX);

  // move Reg, Reg
  move(ctx, RG(RAX), RG(RBX), 1u << RDI);
  // move Reg, Immediate
  move(ctx, RG(RAX), IM(0x12), 1u << RDI);
  // move Reg, Based
  move(ctx, RG(RAX), BS(RBX, 0x12), 1u << RDI);
  // move Based, Reg
  move(ctx, BS(RBX, 0x12), RG(RAX), 1u << RDI);
  // move Based, Based (uses RDI as temp)
  move(ctx, BS(RBX, 0x12), BS(RCX, 0x34), 1u << RDI);
  // move Based, Immediate (large, uses RDI as temp)
  move(ctx, BS(RBX, 0x12), IM(0x1122334455667788), 1u << RDI);
  // move Based, Immediate (small, direct)
  move(ctx, BS(RBX, 0x12), IM(0x55), 1u << RDI);

  uint8 tgt[] = {
    // saveRegisters
    0x50, 0x53, 0x41, 0x50,
    // restoreRegisters
    0x41, 0x58, 0x5b, 0x58,
    // load 0x12
    0x48, 0x8b, 0x43, 0x12,
    // load 0x11223344
    0x48, 0x8b, 0x83, 0x44, 0x33, 0x22, 0x11,
    // load 0x1122334455667788
    0x48, 0xb8, 0x88, 0x77, 0x66, 0x55, 0x44, 0x33, 0x22, 0x11,
    0x48, 0x8b, 0x04, 0x03,
    // store 0x12
    0x48, 0x89, 0x43, 0x12,
    // store 0x11223344
    0x48, 0x89, 0x83, 0x44, 0x33, 0x22, 0x11,
    // store 0x1122334455667788
    0x48, 0xb9, 0x88, 0x77, 0x66, 0x55, 0x44, 0x33, 0x22, 0x11,
    0x48, 0x89, 0x04, 0x0b,
    // move Reg, Reg -> 48 89 d8
    0x48, 0x89, 0xd8,
    // move Reg, Immediate -> 48 c7 c0 12 00 00 00
    0x48, 0xc7, 0xc0, 0x12, 0x00, 0x00, 0x00,
    // move Reg, Based -> 48 8b 43 12
    0x48, 0x8b, 0x43, 0x12,
    // move Based, Reg -> 48 89 43 12
    0x48, 0x89, 0x43, 0x12,
    // move Based, Based -> 48 8b 79 34, 48 89 7b 12
    0x48, 0x8b, 0x79, 0x34,
    0x48, 0x89, 0x7b, 0x12,
    // move Based, Immediate (large) -> 48 bf ..., 48 89 7b 12
    0x48, 0xbf, 0x88, 0x77, 0x66, 0x55, 0x44, 0x33, 0x22, 0x11,
    0x48, 0x89, 0x7b, 0x12,
    // move Based, Immediate (small) -> 48 c7 44 23 12 55 00 00 00
    0x48, 0xc7, 0x44, 0x23, 0x12, 0x55, 0x00, 0x00, 0x00
  };
  return checkCode(tgt, NumberOf(tgt), ctx);
}

static retCode test_vfmadd213sd() {
  assemCtxPo ctx = createCtx();

  vfmadd213sd(FLT(XMM0), FLT(XMM1), FLT(XMM2));
  vfmadd213sd(FLT(XMM8), FLT(XMM9), FLT(XMM10));
  vfmadd213sd(FLT(XMM0), FLT(XMM1), BS(RAX, 8));

  uint8 tgt[] = {
    0xc4, 0xe2, 0xf1, 0xa9, 0xc2,
    0xc4, 0x42, 0xb1, 0xa9, 0xc2,
    0xc4, 0xe2, 0xf1, 0xa9, 0x40, 0x08,
  };
  return checkCode(tgt, NumberOf(tgt), ctx);
}

retCode all_tests() {
  tests_run = 0;

  tryRet(run_test(test_32bit));
  tryRet(run_test(test_macros));
  tryRet(run_test(test_adc));
  tryRet(run_test(test_add));
  tryRet(run_test(test_and));
  tryRet(run_test(test_call));
  tryRet(run_test(test_cmp));
  tryRet(run_test(test_dec));
  tryRet(run_test(test_idiv));
  tryRet(run_test(test_imul));
  tryRet(run_test(test_inc));
  tryRet(run_test(test_jcc));
  tryRet(run_test(test_jmp));
  tryRet(run_test(test_lea));
  tryRet(run_test(test_lbl_lea));
  tryRet(run_test(test_mov));
  tryRet(run_test(test_movsx));
  tryRet(run_test(test_neg));
  tryRet(run_test(test_not));
  tryRet(run_test(test_or));
  tryRet(run_test(test_popr));
  tryRet(run_test(test_popb));
  tryRet(run_test(test_popx));
  tryRet(run_test(test_pushri));
  tryRet(run_test(test_pushb));
  tryRet(run_test(test_pushx));
  tryRet(run_test(test_ret));
  tryRet(run_test(test_setcc));
  tryRet(run_test(test_sbb));
  tryRet(run_test(test_sub));
  tryRet(run_test(test_testr));
  tryRet(run_test(test_testrm));
  tryRet(run_test(test_testmr));
  tryRet(run_test(test_xchg));
  tryRet(run_test(test_xor));

  tryRet(run_test(test_addFun));
  tryRet(run_test(test_factFun));
  tryRet(run_test(test_move_no_free));
  tryRet(run_test(test_vfmadd213sd));

  return Ok;
}
