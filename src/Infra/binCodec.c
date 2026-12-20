#include "binCodec.h"
#include <limits.h>
#include <stdlib.h>
#include <string.h>

int binReadU8(BinReader *r, uint8_t *out) {
  if (r->cur >= r->end)
    return -1;
  *out = *r->cur++;
  return 0;
}

int binReadU16(BinReader *r, uint16_t *out) {
  if ((size_t)(r->end - r->cur) < 2)
    return -1;
  *out = (uint16_t)((uint16_t)r->cur[0] | ((uint16_t)r->cur[1] << 8));
  r->cur += 2;
  return 0;
}

int binReadU64(BinReader *r, uint64_t *out) {
  if ((size_t)(r->end - r->cur) < 8)
    return -1;
  uint64_t v = 0;
  for (int i = 7; i >= 0; i--)
    v = (v << 8) | r->cur[i];
  r->cur += 8;
  *out = v;
  return 0;
}

int binReadULeb(BinReader *r, uint64_t *out) {
  uint64_t result = 0;
  unsigned shift = 0;
  for (;;) {
    if (r->cur >= r->end)
      return -1;
    uint8_t b = *r->cur++;
    if (shift >= 64 || (shift == 63 && b > 1))
      return -1;
    result |= ((uint64_t)(b & 0x7fu)) << shift;
    if ((b & 0x80u) == 0) {
      *out = result;
      return 0;
    }
    shift += 7;
  }
}

int binReadSLeb(BinReader *r, int64_t *out) {
  uint64_t result = 0;
  unsigned shift = 0;
  uint8_t b = 0;
  for (;;) {
    if (r->cur >= r->end)
      return -1;
    b = *r->cur++;
    if (shift >= 64)
      return -1;
    if (shift == 63 && b != 0x00 && b != 0x7f)
      return -1;
    result |= ((uint64_t)(b & 0x7fu)) << shift;
    shift += 7;
    if ((b & 0x80u) == 0)
      break;
  }
  if (shift < 64 && (b & 0x40u) != 0)
    result |= (~0ULL) << shift;
  *out = (int64_t)result;
  return 0;
}

int binReadBytes(BinReader *r, uint64_t n, const uint8_t **out) {
  if (n > (uint64_t)(r->end - r->cur))
    return -1;
  *out = r->cur;
  r->cur += (size_t)n;
  return 0;
}

int binReadUtf8(BinReader *r, const uint8_t **outPtr, uint32_t *outLen) {
  uint64_t n = 0;
  if (binReadULeb(r, &n) != 0 || n > UINT32_MAX || binReadBytes(r, n, outPtr) != 0)
    return -1;
  *outLen = (uint32_t)n;
  return 0;
}

int binFileReadU8(FILE *fp, uint8_t *out) {
  int c = fgetc(fp);
  if (c == EOF)
    return -1;
  *out = (uint8_t)c;
  return 0;
}

int binFileReadU16(FILE *fp, uint16_t *out) {
  uint8_t b[2];
  if (fread(b, 1, 2, fp) != 2)
    return -1;
  *out = (uint16_t)((uint16_t)b[0] | ((uint16_t)b[1] << 8));
  return 0;
}

int binFileReadULeb(FILE *fp, uint64_t *out) {
  uint64_t result = 0;
  unsigned shift = 0;
  for (;;) {
    uint8_t b = 0;
    if (binFileReadU8(fp, &b) != 0)
      return -1;
    if (shift >= 64 || (shift == 63 && b > 1))
      return -1;
    result |= ((uint64_t)(b & 0x7fu)) << shift;
    if ((b & 0x80u) == 0) {
      *out = result;
      return 0;
    }
    shift += 7;
  }
}

int binParseHeader(BinReader *r, const uint8_t magic[4], uint16_t *outFlags, uint64_t *outSecCount) {
  const uint8_t *m = NULL;
  uint16_t ver = 0, flags = 0;
  uint64_t secCnt = 0;
  if (binReadBytes(r, 4, &m) != 0 || memcmp(m, magic, 4) != 0)
    return -1;
  if (binReadU16(r, &ver) != 0 || ver != BIN_FORMAT_VERSION)
    return -1;
  if (binReadU16(r, &flags) != 0 || binReadULeb(r, &secCnt) != 0)
    return -1;
  if (outFlags != NULL)
    *outFlags = flags;
  *outSecCount = secCnt;
  return 0;
}

int binParseHeaderFile(FILE *fp, const uint8_t magic[4], uint16_t *outFlags, uint64_t *outSecCount) {
  uint8_t m[4];
  uint16_t ver = 0, flags = 0;
  uint64_t secCnt = 0;
  if (fread(m, 1, 4, fp) != 4 || memcmp(m, magic, 4) != 0)
    return -1;
  if (binFileReadU16(fp, &ver) != 0 || ver != BIN_FORMAT_VERSION)
    return -1;
  if (binFileReadU16(fp, &flags) != 0 || binFileReadULeb(fp, &secCnt) != 0)
    return -1;
  if (outFlags != NULL)
    *outFlags = flags;
  *outSecCount = secCnt;
  return 0;
}

int binReadSectionHeader(BinReader *r, uint8_t *outSecId, uint64_t *outSecLen, BinReader *outPayload) {
  uint8_t secId = 0;
  uint64_t secLen = 0;
  const uint8_t *p = NULL;
  if (binReadU8(r, &secId) != 0 || binReadULeb(r, &secLen) != 0 || binReadBytes(r, secLen, &p) != 0)
    return -1;
  *outSecId = secId;
  *outSecLen = secLen;
  outPayload->cur = p;
  outPayload->end = p + (size_t)secLen;
  return 0;
}

void binTablesFree(BinTables *t) {
  free(t->strPtr);
  free(t->strLen);
  free(t->labels);
  memset(t, 0, sizeof(*t));
}

int binLoadStringsSec(BinReader *r, BinTables *t) {
  uint64_t cnt = 0;
  if (binReadULeb(r, &cnt) != 0 || cnt > MAX_BIN_COUNT || cnt > (uint64_t)(r->end - r->cur))
    return -1;
  t->strCount = (uint32_t)cnt;
  if (cnt == 0)
    return r->cur == r->end ? 0 : -1;
  t->strPtr = (const uint8_t **)malloc((size_t)cnt * sizeof(const uint8_t *));
  t->strLen = (uint32_t *)malloc((size_t)cnt * sizeof(uint32_t));
  if (t->strPtr == NULL || t->strLen == NULL)
    return -1;
  for (uint32_t i = 0; i < t->strCount; i++) {
    if (binReadUtf8(r, &t->strPtr[i], &t->strLen[i]) != 0)
      return -1;
  }
  return r->cur == r->end ? 0 : -1;
}

int binLoadLabelsSec(BinReader *r, BinTables *t) {
  uint64_t cnt = 0;
  if (binReadULeb(r, &cnt) != 0 || cnt > MAX_BIN_COUNT || cnt > (uint64_t)(r->end - r->cur))
    return -1;
  t->lblCount = (uint32_t)cnt;
  if (cnt == 0)
    return r->cur == r->end ? 0 : -1;
  t->labels = (BinLabelEntry *)malloc((size_t)cnt * sizeof(BinLabelEntry));
  if (t->labels == NULL)
    return -1;
  for (uint32_t i = 0; i < t->lblCount; i++) {
    uint64_t nmIdx = 0, arity = 0;
    int64_t ctorIx = -1;
    if (binReadULeb(r, &nmIdx) != 0 || binReadULeb(r, &arity) != 0 || binReadSLeb(r, &ctorIx) != 0)
      return -1;
    if (nmIdx >= t->strCount || arity > MAX_BIN_ARITY || ctorIx < -1 || ctorIx > INT32_MAX)
      return -1;
    t->labels[i].nameIdx = (uint32_t)nmIdx;
    t->labels[i].arity = (uint32_t)arity;
    t->labels[i].ctorIx = (int32_t)ctorIx;
  }
  return r->cur == r->end ? 0 : -1;
}

int binCopyCStr(const BinTables *t, uint64_t idx, char *dst, size_t cap) {
  if (idx >= t->strCount || cap == 0)
    return -1;
  uint32_t len = t->strLen[idx];
  if ((size_t)len >= cap)
    return -1;
  if (len > 0) {
    if (memchr(t->strPtr[idx], '\0', len) != NULL)
      return -1;
    memcpy(dst, t->strPtr[idx], len);
  }
  dst[len] = '\0';
  return 0;
}

int binValidBigDigits(const uint8_t *s, uint32_t len) {
  if (len == 0 || len > MAX_BIN_BIG_LEN)
    return 0;
  uint32_t i = (s[0] == '-' || s[0] == '+') ? 1u : 0u;
  if (i >= len)
    return 0;
  for (; i < len; i++) {
    if (s[i] < '0' || s[i] > '9')
      return 0;
  }
  return 1;
}

int binSkipData(BinReader *r, const BinTables *t, uint32_t maxValRef, uint32_t depth) {
  if (depth > MAX_BIN_DATA_DEPTH)
    return -1;
  uint8_t tag = 0;
  if (binReadU8(r, &tag) != 0)
    return -1;
  switch ((BinDataTag)tag) {
  case dtVoid:
    return 0;
  case dtInt: {
    int64_t v;
    return binReadSLeb(r, &v);
  }
  case dtFlt: {
    uint64_t bits;
    return binReadU64(r, &bits);
  }
  case dtChr: {
    uint64_t cp;
    return (binReadULeb(r, &cp) == 0 && cp <= 0x10ffffULL) ? 0 : -1;
  }
  case dtStr:
  case dtBig:
  case dtEnum: {
    uint64_t idx;
    if (binReadULeb(r, &idx) != 0 || idx >= t->strCount)
      return -1;
    if (tag == dtBig && !binValidBigDigits(t->strPtr[idx], t->strLen[idx]))
      return -1;
    return 0;
  }
  case dtLbl: {
    uint64_t idx;
    return (binReadULeb(r, &idx) == 0 && idx < t->lblCount) ? 0 : -1;
  }
  case dtTuple: {
    uint64_t ar = 0;
    if (binReadULeb(r, &ar) != 0 || ar > MAX_BIN_ARITY || ar > (uint64_t)(r->end - r->cur))
      return -1;
    for (uint64_t i = 0; i < ar; i++) {
      if (binSkipData(r, t, maxValRef, depth + 1) != 0)
        return -1;
    }
    return 0;
  }
  case dtTerm: {
    uint64_t lIdx = 0;
    if (binReadULeb(r, &lIdx) != 0 || lIdx >= t->lblCount)
      return -1;
    uint32_t ar = t->labels[lIdx].arity;
    if (ar > (uint64_t)(r->end - r->cur))
      return -1;
    for (uint32_t i = 0; i < ar; i++) {
      if (binSkipData(r, t, maxValRef, depth + 1) != 0)
        return -1;
    }
    return 0;
  }
  case dtList: {
    uint64_t cnt = 0;
    if (binReadULeb(r, &cnt) != 0 || cnt > MAX_BIN_COUNT || cnt > (uint64_t)(r->end - r->cur))
      return -1;
    for (uint64_t i = 0; i < cnt; i++) {
      if (binSkipData(r, t, maxValRef, depth + 1) != 0)
        return -1;
    }
    return 0;
  }
  case dtClos: {
    uint64_t lIdx = 0;
    if (binReadULeb(r, &lIdx) != 0 || lIdx >= t->lblCount)
      return -1;
    return binSkipData(r, t, maxValRef, depth + 1);
  }
  case dtRef: {
    uint64_t idx = 0;
    return (binReadULeb(r, &idx) == 0 && idx < maxValRef) ? 0 : -1;
  }
  default:
    return -1;
  }
}

static int ensureWriteCap(BinWriter *w, size_t extra) {
  if (extra > SIZE_MAX - w->len)
    return -1;
  size_t need = w->len + extra;
  if (need <= w->cap)
    return 0;
  size_t cap = w->cap ? w->cap : 256;
  while (cap < need) {
    if (cap > SIZE_MAX / 2) {
      cap = need;
      break;
    }
    cap *= 2;
  }
  uint8_t *nb = (uint8_t *)realloc(w->buf, cap);
  if (nb == NULL)
    return -1;
  w->buf = nb;
  w->cap = cap;
  return 0;
}

void binWriterFree(BinWriter *w) {
  free(w->buf);
  memset(w, 0, sizeof(*w));
}

int binWriteU8(BinWriter *w, uint8_t v) {
  if (ensureWriteCap(w, 1) != 0)
    return -1;
  w->buf[w->len++] = v;
  return 0;
}

int binWriteU16(BinWriter *w, uint16_t v) {
  if (ensureWriteCap(w, 2) != 0)
    return -1;
  w->buf[w->len++] = (uint8_t)(v & 0xffu);
  w->buf[w->len++] = (uint8_t)((v >> 8) & 0xffu);
  return 0;
}

int binWriteU64(BinWriter *w, uint64_t v) {
  if (ensureWriteCap(w, 8) != 0)
    return -1;
  for (int i = 0; i < 8; i++)
    w->buf[w->len++] = (uint8_t)((v >> (i * 8)) & 0xffu);
  return 0;
}

int binWriteULeb(BinWriter *w, uint64_t n) {
  while (n >= 0x80u) {
    if (binWriteU8(w, (uint8_t)((n & 0x7fu) | 0x80u)) != 0)
      return -1;
    n >>= 7;
  }
  return binWriteU8(w, (uint8_t)n);
}

int binWriteSLeb(BinWriter *w, int64_t n) {
  for (;;) {
    uint8_t b = (uint8_t)(n & 0x7f);
    int64_t next = n >> 7;
    if ((next == 0 && (b & 0x40u) == 0) || (next == -1 && (b & 0x40u) != 0))
      return binWriteU8(w, b);
    if (binWriteU8(w, (uint8_t)(b | 0x80u)) != 0)
      return -1;
    n = next;
  }
}

int binWriteBytes(BinWriter *w, const void *data, size_t len) {
  if (len == 0)
    return 0;
  if (ensureWriteCap(w, len) != 0)
    return -1;
  memcpy(w->buf + w->len, data, len);
  w->len += len;
  return 0;
}

int binWriteUtf8(BinWriter *w, const char *s, size_t len) {
  if (binWriteULeb(w, (uint64_t)len) != 0)
    return -1;
  return binWriteBytes(w, s, len);
}

int binWriteHeader(BinWriter *w, const uint8_t magic[4], uint16_t flags, uint64_t secCount) {
  if (binWriteBytes(w, magic, 4) != 0 || binWriteU16(w, BIN_FORMAT_VERSION) != 0 ||
      binWriteU16(w, flags) != 0 || binWriteULeb(w, secCount) != 0)
    return -1;
  return 0;
}

int binWriteSection(BinWriter *w, uint8_t secId, const uint8_t *payload, size_t len) {
  if (binWriteU8(w, secId) != 0 || binWriteULeb(w, (uint64_t)len) != 0)
    return -1;
  return binWriteBytes(w, payload, len);
}

static uint32_t fnv1aBytes(const uint8_t *s, size_t len) {
  uint32_t h = 2166136261u;
  for (size_t i = 0; i < len; i++) {
    h ^= s[i];
    h *= 16777619u;
  }
  return h;
}

static uint32_t hashLblKey(uint32_t nameIdx, uint32_t arity) {
  uint32_t h = 2166136261u;
  h ^= nameIdx;
  h *= 16777619u;
  h ^= arity;
  h *= 16777619u;
  return h;
}

static int growStrSlots(BinStrIntern *st) {
  size_t newCap = st->slotCap ? st->slotCap * 2 : 64;
  BinHashSlot *ns = (BinHashSlot *)calloc(newCap, sizeof(BinHashSlot));
  if (ns == NULL)
    return -1;
  size_t mask = newCap - 1;
  for (size_t i = 0; i < st->slotCap; i++) {
    if (!st->slots[i].used)
      continue;
    size_t pos = st->slots[i].hash & mask;
    while (ns[pos].used)
      pos = (pos + 1) & mask;
    ns[pos] = st->slots[i];
  }
  free(st->slots);
  st->slots = ns;
  st->slotCap = newCap;
  return 0;
}

void binStrInternFree(BinStrIntern *st) {
  free(st->data);
  free(st->offsets);
  free(st->lengths);
  free(st->slots);
  memset(st, 0, sizeof(*st));
}

int binStrIntern(BinStrIntern *st, const char *s, size_t len, uint32_t *outIdx) {
  if (len > UINT32_MAX)
    return -1;
  if (st->slotCap == 0 || (size_t)(st->count + 1) * 4 >= st->slotCap * 3) {
    if (growStrSlots(st) != 0)
      return -1;
  }
  uint32_t h = fnv1aBytes((const uint8_t *)s, len);
  size_t mask = st->slotCap - 1;
  size_t pos = h & mask;
  while (st->slots[pos].used) {
    if (st->slots[pos].hash == h) {
      uint32_t idx = st->slots[pos].idx;
      if (st->lengths[idx] == (uint32_t)len && (len == 0 || memcmp(st->data + st->offsets[idx], s, len) == 0)) {
        *outIdx = idx;
        return 0;
      }
    }
    pos = (pos + 1) & mask;
  }

  if (st->count >= st->capCount) {
    uint32_t nc = st->capCount ? st->capCount * 2 : 32;
    uint32_t *no = (uint32_t *)realloc(st->offsets, (size_t)nc * sizeof(uint32_t));
    if (no == NULL)
      return -1;
    st->offsets = no;
    uint32_t *nl = (uint32_t *)realloc(st->lengths, (size_t)nc * sizeof(uint32_t));
    if (nl == NULL)
      return -1;
    st->lengths = nl;
    st->capCount = nc;
  }
  if (len > SIZE_MAX - st->len || st->len + len > UINT32_MAX)
    return -1;
  if (st->len + len > st->cap) {
    size_t nc = st->cap ? st->cap : 256;
    while (nc < st->len + len)
      nc *= 2;
    uint8_t *nd = (uint8_t *)realloc(st->data, nc);
    if (nd == NULL)
      return -1;
    st->data = nd;
    st->cap = nc;
  }
  uint32_t idx = st->count++;
  st->offsets[idx] = (uint32_t)st->len;
  st->lengths[idx] = (uint32_t)len;
  if (len > 0) {
    memcpy(st->data + st->len, s, len);
    st->len += len;
  }
  st->slots[pos].used = 1;
  st->slots[pos].hash = h;
  st->slots[pos].idx = idx;
  *outIdx = idx;
  return 0;
}

int binStrInternEmit(const BinStrIntern *st, BinWriter *outPayload) {
  if (binWriteULeb(outPayload, st->count) != 0)
    return -1;
  for (uint32_t i = 0; i < st->count; i++) {
    if (binWriteUtf8(outPayload, (const char *)(st->data + st->offsets[i]), st->lengths[i]) != 0)
      return -1;
  }
  return 0;
}

static int growLblSlots(BinLblIntern *lt) {
  size_t newCap = lt->slotCap ? lt->slotCap * 2 : 64;
  BinHashSlot *ns = (BinHashSlot *)calloc(newCap, sizeof(BinHashSlot));
  if (ns == NULL)
    return -1;
  size_t mask = newCap - 1;
  for (size_t i = 0; i < lt->slotCap; i++) {
    if (!lt->slots[i].used)
      continue;
    size_t pos = lt->slots[i].hash & mask;
    while (ns[pos].used)
      pos = (pos + 1) & mask;
    ns[pos] = lt->slots[i];
  }
  free(lt->slots);
  lt->slots = ns;
  lt->slotCap = newCap;
  return 0;
}

void binLblInternFree(BinLblIntern *lt) {
  free(lt->entries);
  free(lt->slots);
  memset(lt, 0, sizeof(*lt));
}

int binLblIntern(BinLblIntern *lt, uint32_t nameIdx, uint32_t arity, int32_t ctorIx, uint32_t *outIdx) {
  if (lt->slotCap == 0 || (size_t)(lt->count + 1) * 4 >= lt->slotCap * 3) {
    if (growLblSlots(lt) != 0)
      return -1;
  }
  uint32_t h = hashLblKey(nameIdx, arity);
  size_t mask = lt->slotCap - 1;
  size_t pos = h & mask;
  while (lt->slots[pos].used) {
    if (lt->slots[pos].hash == h) {
      uint32_t idx = lt->slots[pos].idx;
      BinLblInternEntry *e = &lt->entries[idx];
      if (e->nameIdx == nameIdx && e->arity == arity) {
        if (ctorIx >= 0 && e->ctorIx < 0)
          e->ctorIx = ctorIx;
        *outIdx = idx;
        return 0;
      }
    }
    pos = (pos + 1) & mask;
  }
  if (lt->count >= lt->capCount) {
    uint32_t nc = lt->capCount ? lt->capCount * 2 : 32;
    BinLblInternEntry *ne = (BinLblInternEntry *)realloc(lt->entries, (size_t)nc * sizeof(BinLblInternEntry));
    if (ne == NULL)
      return -1;
    lt->entries = ne;
    lt->capCount = nc;
  }
  uint32_t idx = lt->count++;
  lt->entries[idx].nameIdx = nameIdx;
  lt->entries[idx].arity = arity;
  lt->entries[idx].ctorIx = ctorIx;
  lt->slots[pos].used = 1;
  lt->slots[pos].hash = h;
  lt->slots[pos].idx = idx;
  *outIdx = idx;
  return 0;
}

int binLblInternEmit(const BinLblIntern *lt, BinWriter *outPayload) {
  if (binWriteULeb(outPayload, lt->count) != 0)
    return -1;
  for (uint32_t i = 0; i < lt->count; i++) {
    const BinLblInternEntry *e = &lt->entries[i];
    if (binWriteULeb(outPayload, e->nameIdx) != 0 || binWriteULeb(outPayload, e->arity) != 0 ||
        binWriteSLeb(outPayload, e->ctorIx) != 0)
      return -1;
  }
  return 0;
}
