#ifndef STAR_BIN_CODEC_H
#define STAR_BIN_CODEC_H

#include <stddef.h>
#include <stdint.h>
#include <stdio.h>
#include "binFormat.h"

// Pure C99 codec for STMS/STMN/STCO containers (returns 0 on success, -1 on error).

typedef struct {
  const uint8_t *cur;
  const uint8_t *end;
} BinReader;

typedef struct {
  uint32_t nameIdx;
  uint32_t arity;
  int32_t ctorIx;
} BinLabelEntry;

typedef struct {
  const uint8_t **strPtr;
  uint32_t *strLen;
  uint32_t strCount;

  BinLabelEntry *labels;
  uint32_t lblCount;
} BinTables;

typedef struct {
  uint8_t *buf;
  size_t len;
  size_t cap;
} BinWriter;

typedef struct {
  uint32_t hash;
  uint32_t idx;
  uint8_t used;
} BinHashSlot;

typedef struct {
  uint8_t *data;
  size_t len;
  size_t cap;
  uint32_t *offsets;
  uint32_t *lengths;
  uint32_t count;
  uint32_t capCount;
  BinHashSlot *slots;
  size_t slotCap;
} BinStrIntern;

typedef struct {
  uint32_t nameIdx;
  uint32_t arity;
  int32_t ctorIx;
} BinLblInternEntry;

typedef struct {
  BinLblInternEntry *entries;
  uint32_t count;
  uint32_t capCount;
  BinHashSlot *slots;
  size_t slotCap;
} BinLblIntern;

// Reader primitives
int binReadU8(BinReader *r, uint8_t *out);
int binReadU16(BinReader *r, uint16_t *out);
int binReadU64(BinReader *r, uint64_t *out);
int binReadULeb(BinReader *r, uint64_t *out);
int binReadSLeb(BinReader *r, int64_t *out);
int binReadBytes(BinReader *r, uint64_t n, const uint8_t **out);
int binReadUtf8(BinReader *r, const uint8_t **outPtr, uint32_t *outLen);

int binFileReadU8(FILE *fp, uint8_t *out);
int binFileReadU16(FILE *fp, uint16_t *out);
int binFileReadULeb(FILE *fp, uint64_t *out);

int binParseHeader(BinReader *r, const uint8_t magic[4], uint16_t *outFlags, uint64_t *outSecCount);
int binParseHeaderFile(FILE *fp, const uint8_t magic[4], uint16_t *outFlags, uint64_t *outSecCount);
int binReadSectionHeader(BinReader *r, uint8_t *outSecId, uint64_t *outSecLen, BinReader *outPayload);

// Shared table loaders
void binTablesFree(BinTables *t);
int binLoadStringsSec(BinReader *r, BinTables *t);
int binLoadLabelsSec(BinReader *r, BinTables *t);
int binCopyCStr(const BinTables *t, uint64_t idx, char *dst, size_t cap);
int binValidBigDigits(const uint8_t *s, uint32_t len);
int binSkipData(BinReader *r, const BinTables *t, uint32_t maxValRef, uint32_t depth);

// Writer primitives
void binWriterFree(BinWriter *w);
int binWriteU8(BinWriter *w, uint8_t v);
int binWriteU16(BinWriter *w, uint16_t v);
int binWriteU64(BinWriter *w, uint64_t v);
int binWriteULeb(BinWriter *w, uint64_t n);
int binWriteSLeb(BinWriter *w, int64_t n);
int binWriteBytes(BinWriter *w, const void *data, size_t len);
int binWriteUtf8(BinWriter *w, const char *s, size_t len);
int binWriteHeader(BinWriter *w, const uint8_t magic[4], uint16_t flags, uint64_t secCount);
int binWriteSection(BinWriter *w, uint8_t secId, const uint8_t *payload, size_t len);

// Interning tables
void binStrInternFree(BinStrIntern *st);
int binStrIntern(BinStrIntern *st, const char *s, size_t len, uint32_t *outIdx);
int binStrInternEmit(const BinStrIntern *st, BinWriter *outPayload);

void binLblInternFree(BinLblIntern *lt);
int binLblIntern(BinLblIntern *lt, uint32_t nameIdx, uint32_t arity, int32_t ctorIx, uint32_t *outIdx);
int binLblInternEmit(const BinLblIntern *lt, BinWriter *outPayload);

#endif // STAR_BIN_CODEC_H
