#define _POSIX_C_SOURCE 200809L

#include <inttypes.h>
#include <limits.h>
#include <math.h>
#include <stdbool.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <unistd.h>

#include "binCodec.h"
#include "ssaOps.h"

#define MAX_PRINT_DEPTH 32

typedef struct {
  const uint8_t *ptr;
  uint32_t len;
} StrSlice;

typedef struct {
  uint32_t nmIdx;
  uint32_t verIdx;
} ImpEntry;

typedef struct {
  uint32_t nmIdx;
  uint32_t initLblIdx;
} GlbEntry;

typedef struct {
  uint8_t id;
  size_t offset;
  size_t len;
  const uint8_t *data;
} SecSlice;

typedef struct {
  uint8_t magic[4];
  uint16_t flags;
  uint64_t opSig;
  StrSlice pkgName;
  StrSlice pkgVer;
  bool hasPkgInfo;

  SecSlice *secs;
  uint32_t secCount;

  BinTables tables;

  ImpEntry *imps;
  uint32_t impCount;

  uint32_t *escs;
  uint32_t escCount;

  GlbEntry *glbs;
  uint32_t glbCount;

  const uint8_t **valStart;
  const uint8_t **valEnd;
  uint32_t valCount;

  const uint8_t *codeData;
  size_t codeLen;
  bool hasCode;
} StcoFile;

typedef struct {
  bool showHeader;
  bool showTables;
  bool showCode;
  bool showIndices;
  const char *filter;
} DumpOpts;

static StrSlice strAt(const BinTables *t, uint32_t idx) {
  StrSlice s = {t->strPtr[idx], t->strLen[idx]};
  return s;
}

static const char *opFormatOf(ssaOp op) {
  switch (op) {
#undef instr
#define sym "s"
#define lcl "v"
#define lcls "V"
#define oUt "o"
#define oUts "O"
#define pHi "p"
#define pHis "P"
#define lcm "m"
#define lit "l"
#define glb "g"
#define art "a"
#define i32 "i"
#define Es "e"
#define bLk "k"
#define lVl "b"
#define none ""
#define instr(M, Fmt) case s##M: return Fmt;
#include "instructions.h"
#undef sym
#undef lcl
#undef lcls
#undef oUt
#undef oUts
#undef pHi
#undef pHis
#undef lcm
#undef lit
#undef glb
#undef art
#undef i32
#undef Es
#undef bLk
#undef lVl
#undef none
#undef instr
  default: return NULL;
  }
}

static const char *opNameOf(ssaOp op) {
  switch (op) {
#undef instr
#define instr(M, Fmt) case s##M: return #M;
#include "instructions.h"
#undef instr
  default: return "?";
  }
}

static void printEscapedStr(StrSlice s) {
  putchar('"');
  for (uint32_t i = 0; i < s.len; i++) {
    uint8_t c = s.ptr[i];
    switch (c) {
    case '"': fputs("\\\"", stdout); break;
    case '\\': fputs("\\\\", stdout); break;
    case '\n': fputs("\\n", stdout); break;
    case '\r': fputs("\\r", stdout); break;
    case '\t': fputs("\\t", stdout); break;
    default:
      if (c >= 0x20 && c < 0x7f)
        putchar((int)c);
      else
        printf("\\x%02x", (unsigned)c);
      break;
    }
  }
  putchar('"');
}

static void printRawStr(StrSlice s) {
  for (uint32_t i = 0; i < s.len; i++) {
    uint8_t c = s.ptr[i];
    if (c >= 0x20 && c != 0x7f)
      putchar((int)c);
    else
      printf("\\x%02x", (unsigned)c);
  }
}

static void printCharLit(uint64_t cp) {
  putchar('`');
  switch (cp) {
  case '\n': fputs("\\n", stdout); break;
  case '\r': fputs("\\r", stdout); break;
  case '\t': fputs("\\t", stdout); break;
  case '\\': fputs("\\\\", stdout); break;
  case '`': fputs("\\`", stdout); break;
  default:
    if (cp >= 0x20 && cp < 0x7f)
      putchar((int)cp);
    else
      printf("\\u%04" PRIx64, cp);
    break;
  }
  putchar('`');
}

static void printFloatBits(uint64_t bits) {
  double d = 0.0;
  memcpy(&d, &bits, sizeof(d));
  if (isnan(d))
    fputs("NaN", stdout);
  else if (isinf(d))
    fputs(d < 0 ? "-Inf" : "+Inf", stdout);
  else
    printf("%.17g", d);
}

static bool sliceContains(StrSlice s, const char *needle) {
  size_t nLen = strlen(needle);
  if (nLen == 0)
    return true;
  if (s.len < nLen)
    return false;
  for (size_t i = 0; i + nLen <= s.len; i++) {
    if (memcmp(s.ptr + i, needle, nLen) == 0)
      return true;
  }
  return false;
}

static void printLabel(const BinTables *t, uint32_t lIdx) {
  if (lIdx >= t->lblCount) {
    printf("<lbl?%u>", lIdx);
    return;
  }
  const BinLabelEntry *e = &t->labels[lIdx];
  printRawStr(strAt(t, e->nameIdx));
  printf("/%u", e->arity);
}

static bool printDataVal(BinReader *r, const BinTables *t,
                         const uint8_t **valStart, const uint8_t **valEnd,
                         uint32_t maxValRef, int depth) {
  if (depth > MAX_PRINT_DEPTH) {
    fputs("...", stdout);
    return binSkipData(r, t, maxValRef, (uint32_t)depth) == 0;
  }
  uint8_t tag = 0;
  if (binReadU8(r, &tag) != 0)
    return false;
  switch ((BinDataTag)tag) {
  case dtVoid:
    fputs("void", stdout);
    return true;
  case dtInt: {
    int64_t v = 0;
    if (binReadSLeb(r, &v) != 0)
      return false;
    printf("%" PRId64, v);
    return true;
  }
  case dtFlt: {
    uint64_t bits = 0;
    if (binReadU64(r, &bits) != 0)
      return false;
    printFloatBits(bits);
    return true;
  }
  case dtChr: {
    uint64_t cp = 0;
    if (binReadULeb(r, &cp) != 0 || cp > 0x10ffffULL)
      return false;
    printCharLit(cp);
    return true;
  }
  case dtStr: {
    uint64_t idx = 0;
    if (binReadULeb(r, &idx) != 0 || idx >= t->strCount)
      return false;
    printEscapedStr(strAt(t, (uint32_t)idx));
    return true;
  }
  case dtBig: {
    uint64_t idx = 0;
    if (binReadULeb(r, &idx) != 0 || idx >= t->strCount)
      return false;
    printRawStr(strAt(t, (uint32_t)idx));
    fputs("b", stdout);
    return true;
  }
  case dtEnum: {
    uint64_t idx = 0;
    if (binReadULeb(r, &idx) != 0 || idx >= t->strCount)
      return false;
    putchar('.');
    printRawStr(strAt(t, (uint32_t)idx));
    return true;
  }
  case dtLbl: {
    uint64_t idx = 0;
    if (binReadULeb(r, &idx) != 0 || idx >= t->lblCount)
      return false;
    putchar('\'');
    printLabel(t, (uint32_t)idx);
    putchar('\'');
    return true;
  }
  case dtRef: {
    uint64_t idx = 0;
    if (binReadULeb(r, &idx) != 0 || idx >= maxValRef)
      return false;
    if (valStart != NULL && valEnd != NULL) {
      BinReader rr = {.cur = valStart[idx], .end = valEnd[idx]};
      return printDataVal(&rr, t, valStart, valEnd, (uint32_t)idx, depth + 1);
    }
    printf("#%" PRIu64, idx);
    return true;
  }
  case dtTuple: {
    uint64_t ar = 0;
    if (binReadULeb(r, &ar) != 0 || ar > MAX_BIN_ARITY || ar > (uint64_t)(r->end - r->cur))
      return false;
    putchar('(');
    for (uint64_t i = 0; i < ar; i++) {
      if (i > 0) fputs(", ", stdout);
      if (!printDataVal(r, t, valStart, valEnd, maxValRef, depth + 1))
        return false;
    }
    putchar(')');
    return true;
  }
  case dtTerm: {
    uint64_t lIdx = 0;
    if (binReadULeb(r, &lIdx) != 0 || lIdx >= t->lblCount)
      return false;
    const BinLabelEntry *e = &t->labels[lIdx];
    putchar('.');
    printRawStr(strAt(t, e->nameIdx));
    if (e->arity > 0) {
      putchar('(');
      for (uint32_t i = 0; i < e->arity; i++) {
        if (i > 0) fputs(", ", stdout);
        if (!printDataVal(r, t, valStart, valEnd, maxValRef, depth + 1))
          return false;
      }
      putchar(')');
    }
    return true;
  }
  case dtList: {
    uint64_t cnt = 0;
    if (binReadULeb(r, &cnt) != 0 || cnt > MAX_BIN_COUNT || cnt > (uint64_t)(r->end - r->cur))
      return false;
    putchar('[');
    for (uint64_t i = 0; i < cnt; i++) {
      if (i > 0) fputs(", ", stdout);
      if (!printDataVal(r, t, valStart, valEnd, maxValRef, depth + 1))
        return false;
    }
    putchar(']');
    return true;
  }
  case dtClos: {
    uint64_t lIdx = 0;
    if (binReadULeb(r, &lIdx) != 0 || lIdx >= t->lblCount)
      return false;
    putchar('<');
    printLabel(t, (uint32_t)lIdx);
    fputs(": ", stdout);
    if (!printDataVal(r, t, valStart, valEnd, maxValRef, depth + 1))
      return false;
    putchar('>');
    return true;
  }
  default:
    return false;
  }
}

static void printSectionsSummary(const uint8_t magic[4], const SecSlice *secs, uint32_t secCount, size_t fileLen) {
  printf("Sections (%u):\n", secCount);
  for (uint32_t i = 0; i < secCount; i++) {
    const SecSlice *s = &secs[i];
    double pct = fileLen > 0 ? (100.0 * (double)s->len / (double)fileLen) : 0.0;
    printf("  [%2u] %-11s  offset=%-7zu  size=%-7zu (%5.1f%%)\n",
           s->id, binSectionName(magic, s->id), s->offset, s->len, pct);
  }
}

static void printStringsTable(const BinTables *t) {
  printf("\nStrings (%u):\n", t->strCount);
  for (uint32_t i = 0; i < t->strCount; i++) {
    printf("  [%u] ", i);
    printEscapedStr(strAt(t, i));
    putchar('\n');
  }
}

static void printLabelsTable(const BinTables *t) {
  printf("\nLabels (%u):\n", t->lblCount);
  for (uint32_t i = 0; i < t->lblCount; i++) {
    const BinLabelEntry *e = &t->labels[i];
    printf("  [%u] ", i);
    printRawStr(strAt(t, e->nameIdx));
    printf("/%u  ctor=%d\n", e->arity, e->ctorIx);
  }
}

static bool parseStco(const uint8_t *buf, size_t len, StcoFile *f, const char *path) {
  static const uint8_t magic[4] = {STCO_MAGIC_0, STCO_MAGIC_1, STCO_MAGIC_2, STCO_MAGIC_3};
  memcpy(f->magic, magic, 4);
  BinReader r = {.cur = buf, .end = buf + len};
  uint64_t secCount = 0;
  if (binParseHeader(&r, magic, &f->flags, &secCount) != 0 ||
      secCount > UINT32_MAX || secCount > (uint64_t)(r.end - r.cur)) {
    fprintf(stderr, "%s: invalid STCO header\n", path);
    return false;
  }
  f->secCount = (uint32_t)secCount;
  if (secCount > 0) {
    f->secs = (SecSlice *)calloc(f->secCount, sizeof(SecSlice));
    if (f->secs == NULL)
      return false;
  }

  uint32_t seen = 0;
  for (uint32_t s = 0; s < f->secCount; s++) {
    uint8_t secId = 0;
    uint64_t secLen = 0;
    BinReader sr = {0};
    if (binReadSectionHeader(&r, &secId, &secLen, &sr) != 0) {
      fprintf(stderr, "%s: truncated section %u\n", path, s);
      return false;
    }
    f->secs[s].id = secId;
    f->secs[s].offset = (size_t)(sr.cur - buf);
    f->secs[s].len = (size_t)secLen;
    f->secs[s].data = sr.cur;

    if (secId < 32) {
      uint32_t bit = 1u << secId;
      if ((seen & bit) != 0) {
        fprintf(stderr, "%s: duplicate section %s\n", path, binSectionName(magic, secId));
        return false;
      }
      seen |= bit;
    }

    switch ((BinSectionId)secId) {
    case secStrings:
      if (binLoadStringsSec(&sr, &f->tables) != 0) {
        fprintf(stderr, "%s: invalid STRINGS section\n", path);
        return false;
      }
      break;
    case secLabels:
      if (binLoadLabelsSec(&sr, &f->tables) != 0) {
        fprintf(stderr, "%s: invalid LABELS section\n", path);
        return false;
      }
      break;
    case secPkgInfo: {
      uint64_t nmIdx = 0, vrIdx = 0;
      if (binReadU64(&sr, &f->opSig) != 0 || binReadULeb(&sr, &nmIdx) != 0 || binReadULeb(&sr, &vrIdx) != 0 ||
          nmIdx >= f->tables.strCount || vrIdx >= f->tables.strCount) {
        fprintf(stderr, "%s: invalid PKGINFO section\n", path);
        return false;
      }
      f->pkgName = strAt(&f->tables, (uint32_t)nmIdx);
      f->pkgVer = strAt(&f->tables, (uint32_t)vrIdx);
      f->hasPkgInfo = true;
      break;
    }
    case secImports: {
      uint64_t cnt = 0;
      if (binReadULeb(&sr, &cnt) != 0 || cnt > (uint64_t)(sr.end - sr.cur) || cnt > UINT32_MAX) {
        fprintf(stderr, "%s: invalid IMPORTS count\n", path);
        return false;
      }
      f->impCount = (uint32_t)cnt;
      f->imps = f->impCount > 0 ? (ImpEntry *)calloc(f->impCount, sizeof(ImpEntry)) : NULL;
      for (uint32_t i = 0; i < f->impCount; i++) {
        uint64_t nmIdx = 0, vrIdx = 0;
        if (binReadULeb(&sr, &nmIdx) != 0 || binReadULeb(&sr, &vrIdx) != 0 ||
            nmIdx >= f->tables.strCount || vrIdx >= f->tables.strCount) {
          fprintf(stderr, "%s: invalid IMPORTS entry %u\n", path, i);
          return false;
        }
        f->imps[i].nmIdx = (uint32_t)nmIdx;
        f->imps[i].verIdx = (uint32_t)vrIdx;
      }
      break;
    }
    case secEscapes: {
      uint64_t cnt = 0;
      if (binReadULeb(&sr, &cnt) != 0 || cnt > (uint64_t)(sr.end - sr.cur) || cnt > UINT32_MAX) {
        fprintf(stderr, "%s: invalid ESCAPES count\n", path);
        return false;
      }
      f->escCount = (uint32_t)cnt;
      f->escs = f->escCount > 0 ? (uint32_t *)calloc(f->escCount, sizeof(uint32_t)) : NULL;
      for (uint32_t i = 0; i < f->escCount; i++) {
        uint64_t nmIdx = 0;
        if (binReadULeb(&sr, &nmIdx) != 0 || nmIdx >= f->tables.strCount) {
          fprintf(stderr, "%s: invalid ESCAPES entry %u\n", path, i);
          return false;
        }
        f->escs[i] = (uint32_t)nmIdx;
      }
      break;
    }
    case secGlobals: {
      uint64_t cnt = 0;
      if (binReadULeb(&sr, &cnt) != 0 || cnt > (uint64_t)(sr.end - sr.cur) || cnt > UINT32_MAX) {
        fprintf(stderr, "%s: invalid GLOBALS count\n", path);
        return false;
      }
      f->glbCount = (uint32_t)cnt;
      f->glbs = f->glbCount > 0 ? (GlbEntry *)calloc(f->glbCount, sizeof(GlbEntry)) : NULL;
      for (uint32_t i = 0; i < f->glbCount; i++) {
        uint64_t nmIdx = 0, initIdx = 0;
        if (binReadULeb(&sr, &nmIdx) != 0 || binReadULeb(&sr, &initIdx) != 0 ||
            nmIdx >= f->tables.strCount || initIdx >= f->tables.lblCount) {
          fprintf(stderr, "%s: invalid GLOBALS entry %u\n", path, i);
          return false;
        }
        f->glbs[i].nmIdx = (uint32_t)nmIdx;
        f->glbs[i].initLblIdx = (uint32_t)initIdx;
      }
      break;
    }
    case secValues: {
      uint64_t cnt = 0;
      if (binReadULeb(&sr, &cnt) != 0 || cnt > (uint64_t)(sr.end - sr.cur) || cnt > UINT32_MAX) {
        fprintf(stderr, "%s: invalid VALUES count\n", path);
        return false;
      }
      f->valCount = (uint32_t)cnt;
      if (f->valCount > 0) {
        f->valStart = (const uint8_t **)calloc(f->valCount, sizeof(const uint8_t *));
        f->valEnd = (const uint8_t **)calloc(f->valCount, sizeof(const uint8_t *));
        if (f->valStart == NULL || f->valEnd == NULL)
          return false;
        for (uint32_t i = 0; i < f->valCount; i++) {
          f->valStart[i] = sr.cur;
          if (binSkipData(&sr, &f->tables, i, 0) != 0) {
            fprintf(stderr, "%s: invalid VALUES[%u]\n", path, i);
            return false;
          }
          f->valEnd[i] = sr.cur;
        }
      }
      break;
    }
    case secCode:
      f->codeData = sr.cur;
      f->codeLen = (size_t)secLen;
      f->hasCode = true;
      sr.cur = sr.end;
      break;
    default:
      sr.cur = sr.end;
      break;
    }
    if (sr.cur != sr.end)
      fprintf(stderr, "%s: warning: %td trailing bytes in %s\n", path, sr.end - sr.cur, binSectionName(magic, secId));
  }
  if (!f->hasPkgInfo) {
    fprintf(stderr, "%s: missing PKGINFO section\n", path);
    return false;
  }
  return true;
}

static void freeStco(StcoFile *f) {
  free(f->secs);
  binTablesFree(&f->tables);
  free(f->imps);
  free(f->escs);
  free(f->glbs);
  free(f->valStart);
  free(f->valEnd);
}

typedef struct brk_lvl_ {
  int32_t pc;
  const struct brk_lvl_ *parent;
} BrkLvl;

static void printIndent(int depth) {
  for (int i = 0; i < depth; i++)
    fputs("  ", stdout);
}

static void printVar(int64_t v) {
  if (v < 0)
    printf("L%" PRId64, -v);
  else
    printf("a%" PRId64, v);
}

static bool resolveBreakPc(const BrkLvl *brk, int32_t lvl, int32_t *outPc) {
  const BrkLvl *cur = brk;
  for (int32_t i = 1; i < lvl && cur != NULL; i++)
    cur = cur->parent;
  if (cur == NULL)
    return false;
  *outPc = cur->pc;
  return true;
}

static bool dumpBlock(BinReader *r, const StcoFile *f, const DumpOpts *opts,
                      const BrkLvl *parent, int depth, int32_t *pc, bool emit);

static bool dumpIns(BinReader *r, const StcoFile *f, const DumpOpts *opts,
                    const BrkLvl *brk, int depth, int32_t *pc, bool emit) {
  uint8_t opByte = 0;
  if (binReadU8(r, &opByte) != 0 || opByte >= maxCode)
    return false;
  ssaOp op = (ssaOp)opByte;
  const char *fmt = opFormatOf(op);
  if (fmt == NULL)
    return false;
  int32_t basePc = (*pc)++;
  if (emit) {
    printIndent(depth);
    printf("%4d: %-10s", basePc, opNameOf(op));
  }
  bool first = true;
  for (const char *p = fmt; *p != '\0'; p++) {
    char ch = *p;
    if (ch == 'k') {
      if (emit)
        fputs(first ? "{\n" : " {\n", stdout);
      BrkLvl child = {.pc = basePc, .parent = brk};
      if (!dumpBlock(r, f, opts, &child, depth + 1, pc, emit))
        return false;
      if (emit) {
        printIndent(depth);
        putchar('}');
      }
      first = false;
      continue;
    }
    if (emit && !first)
      fputs(", ", stdout);
    else if (emit)
      putchar(' ');
    first = false;
    switch (ch) {
    case 's':
    case 'l': {
      uint64_t idx = 0;
      if (binReadULeb(r, &idx) != 0 || idx >= f->valCount)
        return false;
      if (emit) {
        if (opts->showIndices)
          printf("#%" PRIu64 "=", idx);
        BinReader vr = {.cur = f->valStart[idx], .end = f->valEnd[idx]};
        if (!printDataVal(&vr, &f->tables, f->valStart, f->valEnd, (uint32_t)idx, 0))
          return false;
      }
      break;
    }
    case 'v':
    case 'o':
    case 'p': {
      int64_t v = 0;
      if (binReadSLeb(r, &v) != 0)
        return false;
      if (emit) printVar(v);
      break;
    }
    case 'm':
    case 'a':
    case 'i': {
      int64_t v = 0;
      if (binReadSLeb(r, &v) != 0)
        return false;
      if (emit) printf("%" PRId64, v);
      break;
    }
    case 'V':
    case 'O':
    case 'P': {
      uint64_t cnt = 0;
      if (binReadULeb(r, &cnt) != 0 || cnt > MAX_BIN_LOCALS || cnt > (uint64_t)(r->end - r->cur))
        return false;
      if (emit) putchar('[');
      for (uint64_t i = 0; i < cnt; i++) {
        int64_t v = 0;
        if (binReadSLeb(r, &v) != 0)
          return false;
        if (emit) {
          if (i > 0) fputs(", ", stdout);
          printVar(v);
        }
      }
      if (emit) putchar(']');
      break;
    }
    case 'g': {
      uint64_t idx = 0;
      if (binReadULeb(r, &idx) != 0 || idx >= f->glbCount)
        return false;
      if (emit) {
        if (opts->showIndices) printf("g%" PRIu64 "=", idx);
        printRawStr(strAt(&f->tables, f->glbs[idx].nmIdx));
      }
      break;
    }
    case 'e': {
      uint64_t idx = 0;
      if (binReadULeb(r, &idx) != 0 || idx >= f->escCount)
        return false;
      if (emit) {
        if (opts->showIndices) printf("e%" PRIu64 "=", idx);
        printRawStr(strAt(&f->tables, f->escs[idx]));
      }
      break;
    }
    case 'b': {
      uint64_t lvl = 0;
      if (binReadULeb(r, &lvl) != 0 || lvl == 0 || lvl > INT32_MAX)
        return false;
      int32_t target = 0;
      if (!resolveBreakPc(brk, (int32_t)lvl, &target))
        return false;
      if (emit) printf("->%d (lvl %" PRIu64 ")", target, lvl);
      break;
    }
    default:
      return false;
    }
  }
  if (emit)
    putchar('\n');
  return true;
}

static bool dumpBlock(BinReader *r, const StcoFile *f, const DumpOpts *opts,
                      const BrkLvl *parent, int depth, int32_t *pc, bool emit) {
  if (depth > MAX_BIN_BLOCK_DEPTH)
    return false;
  uint64_t insCnt = 0;
  if (binReadULeb(r, &insCnt) != 0 || insCnt > (uint64_t)(r->end - r->cur))
    return false;
  for (uint64_t i = 0; i < insCnt; i++) {
    if (!dumpIns(r, f, opts, parent, depth, pc, emit))
      return false;
  }
  return true;
}

static void printImports(const StcoFile *f) {
  printf("\nImports (%u):\n", f->impCount);
  for (uint32_t i = 0; i < f->impCount; i++) {
    fputs("  ", stdout);
    printRawStr(strAt(&f->tables, f->imps[i].nmIdx));
    putchar(':');
    printRawStr(strAt(&f->tables, f->imps[i].verIdx));
    putchar('\n');
  }
}

static bool dumpStco(const uint8_t *buf, size_t len, const char *path, const DumpOpts *opts) {
  StcoFile f = {0};
  bool ok = parseStco(buf, len, &f, path);
  if (ok && opts->showHeader) {
    printf("File:       %s (%zu bytes)\n", path, len);
    printf("Format:     STCO v%u (flags=0x%04x, opSig=0x%016" PRIx64 ")\n",
           BIN_FORMAT_VERSION, f.flags, f.opSig);
    fputs("Package:    ", stdout);
    printRawStr(f.pkgName);
    putchar(':');
    printRawStr(f.pkgVer);
    putchar('\n');
    printSectionsSummary(f.magic, f.secs, f.secCount, len);
  }
  if (ok && opts->showTables) {
    printStringsTable(&f.tables);
    printImports(&f);
    printLabelsTable(&f.tables);
    printf("\nEscapes (%u):\n", f.escCount);
    for (uint32_t i = 0; i < f.escCount; i++) {
      printf("  [%u] ", i);
      printRawStr(strAt(&f.tables, f.escs[i]));
      putchar('\n');
    }
    printf("\nGlobals (%u):\n", f.glbCount);
    for (uint32_t i = 0; i < f.glbCount; i++) {
      printf("  [%u] ", i);
      printRawStr(strAt(&f.tables, f.glbs[i].nmIdx));
      fputs(" -> ", stdout);
      printLabel(&f.tables, f.glbs[i].initLblIdx);
      putchar('\n');
    }
    printf("\nValues (%u):\n", f.valCount);
    for (uint32_t i = 0; i < f.valCount; i++) {
      printf("  [%u] ", i);
      BinReader vr = {.cur = f.valStart[i], .end = f.valEnd[i]};
      if (!printDataVal(&vr, &f.tables, f.valStart, f.valEnd, i, 0)) {
        ok = false;
        break;
      }
      putchar('\n');
    }
  } else if (ok && opts->showHeader && opts->showCode) {
    printImports(&f);
  }

  if (ok && opts->showCode && f.hasCode) {
    BinReader cr = {.cur = f.codeData, .end = f.codeData + f.codeLen};
    uint64_t mCnt = 0;
    if (binReadULeb(&cr, &mCnt) != 0) {
      fprintf(stderr, "%s: invalid CODE method count\n", path);
      ok = false;
    } else {
      printf("\nCode (%" PRIu64 " methods):\n", mCnt);
      for (uint64_t m = 0; ok && m < mCnt; m++) {
        uint64_t lIdx = 0, lcls = 0;
        uint8_t pol = 0;
        if (binReadULeb(&cr, &lIdx) != 0 || binReadU8(&cr, &pol) != 0 || binReadULeb(&cr, &lcls) != 0 ||
            lIdx >= f.tables.lblCount) {
          fprintf(stderr, "%s: invalid method header %" PRIu64 "\n", path, m);
          ok = false;
          break;
        }
        bool match = opts->filter == NULL ||
                     sliceContains(strAt(&f.tables, f.tables.labels[lIdx].nameIdx), opts->filter);
        if (match) {
          fputs("\nfn ", stdout);
          printLabel(&f.tables, (uint32_t)lIdx);
          printf("  [policy=%s, locals=%" PRIu64 "]\n", pol == binPolicySoft ? "soft" : "hard", lcls);
        }
        int32_t pc = 0;
        if (!dumpBlock(&cr, &f, opts, NULL, 1, &pc, match)) {
          fprintf(stderr, "%s: error decoding method %" PRIu64 "\n", path, m);
          ok = false;
        }
      }
    }
  }
  freeStco(&f);
  return ok;
}

static bool dumpStmsOrStmn(const uint8_t *buf, size_t len, const char *path, const DumpOpts *opts, bool isManifest) {
  static const uint8_t stmsMagic[4] = {STMS_MAGIC_0, STMS_MAGIC_1, STMS_MAGIC_2, STMS_MAGIC_3};
  static const uint8_t stmnMagic[4] = {STMN_MAGIC_0, STMN_MAGIC_1, STMN_MAGIC_2, STMN_MAGIC_3};
  const uint8_t *magic = isManifest ? stmnMagic : stmsMagic;
  const char *label = isManifest ? "STMN" : "STMS";

  BinReader r = {.cur = buf, .end = buf + len};
  uint16_t flags = 0;
  uint64_t secCount = 0;
  if (binParseHeader(&r, magic, &flags, &secCount) != 0 ||
      secCount > UINT32_MAX || secCount > (uint64_t)(r.end - r.cur)) {
    fprintf(stderr, "%s: invalid %s header\n", path, label);
    return false;
  }

  BinTables tables = {0};
  const uint8_t *dataPtr = NULL, *sigPtr = NULL;
  size_t dataLen = 0, sigLen = 0;
  SecSlice *secs = secCount > 0 ? (SecSlice *)calloc((size_t)secCount, sizeof(SecSlice)) : NULL;
  if (secCount > 0 && secs == NULL)
    return false;

  uint32_t seen = 0;
  bool ok = true;
  for (uint32_t s = 0; ok && s < (uint32_t)secCount; s++) {
    uint8_t secId = 0;
    uint64_t secLen = 0;
    BinReader sr = {0};
    if (binReadSectionHeader(&r, &secId, &secLen, &sr) != 0) {
      fprintf(stderr, "%s: truncated %s section %u\n", path, label, s);
      ok = false;
      break;
    }
    secs[s].id = secId;
    secs[s].offset = (size_t)(sr.cur - buf);
    secs[s].len = (size_t)secLen;
    secs[s].data = sr.cur;
    if (secId < 32) {
      uint32_t bit = 1u << secId;
      if ((seen & bit) != 0) {
        fprintf(stderr, "%s: duplicate %s section %s\n", path, label, binSectionName(magic, secId));
        ok = false;
        break;
      }
      seen |= bit;
    }
    if (secId == secStrings) {
      if (binLoadStringsSec(&sr, &tables) != 0) {
        fprintf(stderr, "%s: invalid %s STRINGS section\n", path, label);
        ok = false;
      }
    } else if (secId == secLabels) {
      if (binLoadLabelsSec(&sr, &tables) != 0) {
        fprintf(stderr, "%s: invalid %s LABELS section\n", path, label);
        ok = false;
      }
    } else if (secId == secData) {
      dataPtr = sr.cur;
      dataLen = (size_t)secLen;
    } else if (isManifest && secId == secManSignatures) {
      sigPtr = sr.cur;
      sigLen = (size_t)secLen;
    }
  }

  if (ok && opts->showHeader) {
    printf("File:       %s (%zu bytes)\n", path, len);
    printf("Format:     %s v%u (flags=0x%04x)\n", label, BIN_FORMAT_VERSION, flags);
    printSectionsSummary(magic, secs, (uint32_t)secCount, len);
  }
  if (ok && opts->showTables) {
    printStringsTable(&tables);
    if (tables.lblCount > 0)
      printLabelsTable(&tables);
  }
  if (ok && dataPtr != NULL && (opts->showCode || opts->showTables)) {
    BinReader dr = {.cur = dataPtr, .end = dataPtr + dataLen};
    printf("\nData:\n  ");
    if (!printDataVal(&dr, &tables, NULL, NULL, 0, 0)) {
      fprintf(stderr, "%s: invalid %s DATA section\n", path, label);
      ok = false;
    } else {
      putchar('\n');
    }
  }
  if (ok && isManifest && sigPtr != NULL && opts->showTables) {
    BinReader sr = {.cur = sigPtr, .end = sigPtr + sigLen};
    uint64_t sigCnt = 0;
    if (binReadULeb(&sr, &sigCnt) != 0) {
      fprintf(stderr, "%s: invalid STMN SIGNATURES count\n", path);
      ok = false;
    } else {
      printf("\nSignatures (%" PRIu64 "):\n", sigCnt);
      for (uint64_t i = 0; ok && i < sigCnt; i++) {
        uint64_t pIdx = 0, vIdx = 0;
        const uint8_t *sPtr = NULL;
        uint32_t sLen = 0;
        if (binReadULeb(&sr, &pIdx) != 0 || binReadULeb(&sr, &vIdx) != 0 ||
            binReadUtf8(&sr, &sPtr, &sLen) != 0 || pIdx >= tables.strCount || vIdx >= tables.strCount) {
          fprintf(stderr, "%s: invalid STMN signature entry %" PRIu64 "\n", path, i);
          ok = false;
          break;
        }
        fputs("  ", stdout);
        printRawStr(strAt(&tables, (uint32_t)pIdx));
        putchar(':');
        printRawStr(strAt(&tables, (uint32_t)vIdx));
        printf("  (%u bytes)\n", sLen);
      }
    }
  }

  binTablesFree(&tables);
  free(secs);
  return ok;
}

static bool dumpFile(const char *path, const DumpOpts *opts) {
  FILE *fp = fopen(path, "rb");
  if (fp == NULL) {
    perror(path);
    return false;
  }
  if (fseek(fp, 0, SEEK_END) != 0) {
    perror(path);
    fclose(fp);
    return false;
  }
  long sz = ftell(fp);
  if (sz < 0 || fseek(fp, 0, SEEK_SET) != 0) {
    perror(path);
    fclose(fp);
    return false;
  }
  size_t len = (size_t)sz;
  uint8_t *buf = (uint8_t *)malloc(len > 0 ? len : 1);
  if (buf == NULL) {
    fprintf(stderr, "%s: out of memory\n", path);
    fclose(fp);
    return false;
  }
  if (len > 0 && fread(buf, 1, len, fp) != len) {
    fprintf(stderr, "%s: failed to read file\n", path);
    free(buf);
    fclose(fp);
    return false;
  }
  fclose(fp);

  bool ok = false;
  if (isStmnMagic(buf, len))
    ok = dumpStmsOrStmn(buf, len, path, opts, true);
  else if (isStmsMagic(buf, len))
    ok = dumpStmsOrStmn(buf, len, path, opts, false);
  else if (isStcoMagic(buf, len))
    ok = dumpStco(buf, len, path, opts);
  else
    fprintf(stderr, "%s: unrecognized binary container magic (expected STMS, STMN, or STCO)\n", path);

  free(buf);
  return ok;
}

static void usage(const char *prog) {
  fprintf(stderr,
          "Usage: %s [options] <file.co|file.cafe|manifest|message> ...\n"
          "  -a        Show all sections (header, tables, and data/code)\n"
          "  -H        Show header and section summary only\n"
          "  -t        Show tables (strings, labels, imports, escapes, globals, values, signatures)\n"
          "  -c        Show disassembled code or data\n"
          "  -f <name> Filter methods whose name contains <name>\n"
          "  -n        Show raw table indices alongside resolved operands\n"
          "  -h        Show this help\n",
          prog);
}

int main(int argc, char **argv) {
  DumpOpts opts = {0};
  bool anyMode = false;
  int opt;
  while ((opt = getopt(argc, argv, "aHtcf:nh")) != -1) {
    switch (opt) {
    case 'a':
      opts.showHeader = true;
      opts.showTables = true;
      opts.showCode = true;
      anyMode = true;
      break;
    case 'H':
      opts.showHeader = true;
      anyMode = true;
      break;
    case 't':
      opts.showTables = true;
      anyMode = true;
      break;
    case 'c':
      opts.showCode = true;
      anyMode = true;
      break;
    case 'f':
      opts.filter = optarg;
      break;
    case 'n':
      opts.showIndices = true;
      break;
    case 'h':
    default:
      usage(argv[0]);
      return opt == 'h' ? 0 : 1;
    }
  }
  if (!anyMode) {
    opts.showHeader = true;
    opts.showCode = true;
  }
  if (optind >= argc) {
    usage(argv[0]);
    return 1;
  }
  bool ok = true;
  for (int i = optind; i < argc; i++) {
    if (!dumpFile(argv[i], &opts))
      ok = false;
  }
  return ok ? 0 : 1;
}
