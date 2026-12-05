//
// Created by Francis McCabe on 2/21/25.
//

#ifndef STAR_INFRA_H
#define STAR_INFRA_H

#include "config.h"
#include "array.h"

typedef struct assem_lbl {
  arrayPo refs;
  integer pc;
  integer lblNo;
} AssemLblRecord, *codeLblPo;

typedef retCode (*relocUpdater)(void *base, integer pc, codeLblPo lbl, void *target);

typedef struct assem_ctx {
  unsigned char *bytes;
  uint32 size;
  uint32 pc;
  int32 lblCnt;
  arrayPo labels;
  arrayPo relocs;
} AssemCtxRecord, *assemCtxPo;

void initAssem();
assemCtxPo createCtx();
assemCtxPo createCtxWithSize(uint32 initSize);
void discardCtx(assemCtxPo ctx);

extern integer undefinedPc;
uint32 currentPc(assemCtxPo ctx);
void alignCode(assemCtxPo ctx, uint32 align);

typedef void (*lblRefUpdater)(assemCtxPo ctx, codeLblPo lbl, integer pc);
retCode addLabelReference(assemCtxPo ctx, codeLblPo lbl, integer pc, lblRefUpdater updater);
retCode addRelocation(assemCtxPo ctx, integer pc, codeLblPo lbl, void *target, relocUpdater updater);

void emitU8(assemCtxPo ctx, uint8 byte);
void emitU16(assemCtxPo ctx, uint16 word);
void emitU32(assemCtxPo ctx, uint32 word);
void emitU64(assemCtxPo ctx, uint64 word);
void updateU32(assemCtxPo ctx, integer pc, uint32 word);
uint32 readCtxAtPc(assemCtxPo ctx, integer pc);

#endif //STAR_INFRA_H
