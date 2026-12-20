#ifndef STAR_BIN_FORMAT_H
#define STAR_BIN_FORMAT_H

#include <stddef.h>
#include <stdint.h>

#define BIN_FORMAT_VERSION 1

#define STMS_MAGIC_0 'S'
#define STMS_MAGIC_1 'T'
#define STMS_MAGIC_2 'M'
#define STMS_MAGIC_3 'S'

#define STMN_MAGIC_0 'S'
#define STMN_MAGIC_1 'T'
#define STMN_MAGIC_2 'M'
#define STMN_MAGIC_3 'N'

#define STCO_MAGIC_0 'S'
#define STCO_MAGIC_1 'T'
#define STCO_MAGIC_2 'C'
#define STCO_MAGIC_3 'O'

// Shared section IDs (1..15) and domain section IDs (16+).
typedef enum {
  secStrings = 1,
  secLabels = 2,
  secData = 3,
  secValues = 4,

  secPkgInfo = 15,

  // STMN domain sections
  secManSignatures = 16,

  // STCO domain sections
  secImports = 16,
  secEscapes = 17,
  secGlobals = 18,
  secCode = 19,
  secDebug = 20,
} BinSectionId;

// Single-mode data value tags; strings, labels, and enums reference STRINGS/LABELS.
typedef enum {
  dtVoid = 0,
  dtInt = 1,
  dtFlt = 2,
  dtChr = 3,
  dtStr = 4,
  dtBig = 5,
  dtLbl = 6,
  dtEnum = 7,
  dtTuple = 8,
  dtTerm = 9,
  dtList = 10,
  dtClos = 11,
  dtRef = 12,
} BinDataTag;

typedef enum {
  binPolicyHard = 0,
  binPolicySoft = 1,
} BinPolicy;

#define MAX_BIN_BLOCK_DEPTH 1024
#define MAX_BIN_DATA_DEPTH 1024
#define MAX_BIN_ARITY 65536
#define MAX_BIN_LOCALS 65536
#define MAX_BIN_BIG_LEN 4096
#define MAX_BIN_CODE_WORDS (1u << 24)
#define MAX_BIN_COUNT (1u << 24)
#define MAX_BIN_SEC_LEN (1ULL << 28)

static inline int isBinMagic4(const uint8_t *buf, size_t len, uint8_t m0, uint8_t m1, uint8_t m2, uint8_t m3) {
  return buf != NULL && len >= 4 && buf[0] == m0 && buf[1] == m1 && buf[2] == m2 && buf[3] == m3;
}

static inline int isStmsMagic(const uint8_t *buf, size_t len) {
  return isBinMagic4(buf, len, STMS_MAGIC_0, STMS_MAGIC_1, STMS_MAGIC_2, STMS_MAGIC_3);
}

static inline int isStmnMagic(const uint8_t *buf, size_t len) {
  return isBinMagic4(buf, len, STMN_MAGIC_0, STMN_MAGIC_1, STMN_MAGIC_2, STMN_MAGIC_3);
}

static inline int isStcoMagic(const uint8_t *buf, size_t len) {
  return isBinMagic4(buf, len, STCO_MAGIC_0, STCO_MAGIC_1, STCO_MAGIC_2, STCO_MAGIC_3);
}

static inline const char *binSectionName(const uint8_t magic[4], uint8_t secId) {
  switch ((BinSectionId)secId) {
  case secStrings: return "STRINGS";
  case secLabels: return "LABELS";
  case secData: return "DATA";
  case secValues: return "VALUES";
  case secPkgInfo: return "PKGINFO";
  default: break;
  }
  if (isStmnMagic(magic, 4) && secId == secManSignatures)
    return "SIGNATURES";
  if (isStcoMagic(magic, 4)) {
    switch ((BinSectionId)secId) {
    case secImports: return "IMPORTS";
    case secEscapes: return "ESCAPES";
    case secGlobals: return "GLOBALS";
    case secCode: return "CODE";
    case secDebug: return "DEBUG";
    default: break;
    }
  }
  return "UNKNOWN";
}

static inline const char *binDataTagName(uint8_t tag) {
  switch ((BinDataTag)tag) {
  case dtVoid: return "void";
  case dtInt: return "int";
  case dtFlt: return "flt";
  case dtChr: return "chr";
  case dtStr: return "str";
  case dtBig: return "big";
  case dtLbl: return "lbl";
  case dtEnum: return "enum";
  case dtTuple: return "tuple";
  case dtTerm: return "term";
  case dtList: return "list";
  case dtClos: return "clos";
  case dtRef: return "ref";
  default: return "unknown";
  }
}

#endif // STAR_BIN_FORMAT_H
