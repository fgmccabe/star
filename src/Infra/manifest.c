/*
  Manifest & repository handling
  Copyright (c) 2017-2026. Francis G. McCabe
*/

#include <limits.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <unistd.h>
#include <pkgP.h>

#include "manifestP.h"
#include "binCodec.h"

tracingLevel traceManifest = noTracing;

static poolPo manifestPool = NULL;
static poolPo versionPool = NULL;
static poolPo rsrcPool = NULL;

static hashPo manifest;

char repoDir[MAXFILELEN];

void initManifest() {
  manifestPool = newPool(sizeof(ManifestEntryRecord), 128);
  versionPool = newPool(sizeof(ManifestVersionRecord), 128);
  rsrcPool = newPool(sizeof(ManifestRsrcRecord), 128);
  manifest = newHash(128, (hashFun)uniHash, (compFun)uniCmp, NULL);
}

manifestEntryPo newManifestEntry(char *name) {
  manifestEntryPo entry = (manifestEntryPo)allocPool(manifestPool);
  uniCpy((char *)&entry->package, NumberOf(entry->package), name);
  entry->versions = newHash(1, (hashFun)uniHash, (compFun)uniCmp, NULL);
  return entry;
}

manifestEntryPo manifestEntry(char *package) {
  return (manifestEntryPo)hashGet(manifest, package);
}

manifestEntryPo getEntry(const char *name) {
  manifestEntryPo entry = (manifestEntryPo)hashGet(manifest, (void *)name);
  if (entry == NULL) {
    entry = newManifestEntry((char *)name);
    hashPut(manifest, &entry->package, entry);
  }
  return entry;
}

static void destRsrc(char *knd, manifestRsrcPo rsrc) {
  freePool(rsrcPool, rsrc);
}

manifestVersionPo newVersion(manifestEntryPo entry, const char *version) {
  manifestVersionPo vEntry = (manifestVersionPo)allocPool(versionPool);
  uniCpy((char *)&vEntry->version, NumberOf(vEntry->version), version);
  vEntry->resources = newHash(3, (hashFun)uniHash, (compFun)uniCmp, (destFun)destRsrc);
  hashPut(entry->versions, &vEntry->version, vEntry);
  return vEntry;
}

integer countVersions(manifestEntryPo entry) {
  return hashSize(entry->versions);
}

static retCode pickAny(void *n, void *r, void *c) {
  manifestVersionPo *tgt = (manifestVersionPo *)c;
  *tgt = (manifestVersionPo)r;
  return Eof;
}

manifestVersionPo manifestVersion(manifestEntryPo entry, char *version) {
  if (uniCmp(version, "*") == same) {
    manifestVersionPo deflt = NULL;
    processHashTable(pickAny, entry->versions, &deflt);
    return deflt;
  } else
    return (manifestVersionPo)hashGet(entry->versions, version);
}

manifestRsrcPo newManifestResource(const char *kind, const char *text, integer length) {
  manifestRsrcPo f = (manifestRsrcPo)allocPool(rsrcPool);
  uniCpy((char *)&f->kind, NumberOf(f->kind), kind);
  f->fn = uniDupl((char *)text, length);
  f->fnLen = length;
  return f;
}

retCode addResource(manifestVersionPo version, const char *kind, const char *rscrc, integer length) {
  manifestRsrcPo f = newManifestResource(kind, rscrc, length);
  return hashPut(version->resources, &f->kind, f);
}

retCode manifestResource(packagePo pkg, char *kind, char *buffer, integer buffLen) {
  return manifestCompatibleResource(pkg->packageName, pkg->version, kind, buffer, buffLen);
}

retCode manifestCompatibleResource(char *pkg, char *version, char *kind, char *buffer, integer buffLen) {
  manifestEntryPo entry = manifestEntry(pkg);
  if (entry != Null) {
    manifestVersionPo v = manifestVersion(entry, version);
    if (v != Null && version != Null) {
      manifestRsrcPo f = hashGet(v->resources, kind);
      if (f != NULL)
        return uniNCpy(buffer, buffLen, f->fn, f->fnLen);
    } else
      return Fail;
  }
  return Fail;
}

retCode addToManifest(packagePo package, char *kind, char *resrc, integer length) {
  manifestEntryPo entry = getEntry(package->packageName);
  manifestVersionPo v = manifestVersion(entry, package->version);
  if (v == NULL)
    v = newVersion(entry, package->version);
  return addResource(v, kind, resrc, length);
}

static retCode pruneVersions(void *n, void *r, void *c) {
  manifestVersionPo v = (manifestVersionPo)r;
  manifestRsrcPo rsrc = (manifestRsrcPo)hashGet(v->resources, c);
  if (rsrc != Null) {
    hashRemove(v->resources, c);
    if (rsrc->fn != Null) {
      free(rsrc->fn);
      rsrc->fn = Null;
    }
    freePool(rsrcPool, rsrc);
  }
  return Ok;
}

static retCode pruneEntries(void *n, void *r, void *c) {
  manifestEntryPo entry = (manifestEntryPo)r;
  return processHashTable(pruneVersions, entry->versions, c);
}

retCode pruneResources(char *kind) {
  return processHashTable(pruneEntries, manifest, (void *)kind);
}

static int expectListHeader(BinReader *r, uint64_t *outCnt) {
  uint8_t tag = 0;
  if (binReadU8(r, &tag) != 0 || tag != dtList)
    return -1;
  if (binReadULeb(r, outCnt) != 0 || *outCnt > (uint64_t)(r->end - r->cur))
    return -1;
  return 0;
}

static int expectPairHeader(BinReader *r) {
  uint8_t tag = 0;
  uint64_t ar = 0;
  if (binReadU8(r, &tag) != 0 || tag != dtTuple || binReadULeb(r, &ar) != 0 || ar != 2)
    return -1;
  return 0;
}

static int expectStrIdx(BinReader *r, const BinTables *t, uint64_t *outIdx) {
  uint8_t tag = 0;
  if (binReadU8(r, &tag) != 0 || tag != dtStr || binReadULeb(r, outIdx) != 0 || *outIdx >= t->strCount)
    return -1;
  return 0;
}

static retCode loadPackagesData(BinReader *r, const BinTables *t) {
  uint64_t pkgCnt = 0;
  if (expectListHeader(r, &pkgCnt) != 0)
    return Error;

  char pkgNm[MAX_SYMB_LEN];
  char verNm[MAXFILELEN];
  char kindNm[MAX_SYMB_LEN];

  for (uint64_t pi = 0; pi < pkgCnt; pi++) {
    uint64_t pIdx = 0, verCnt = 0;
    if (expectPairHeader(r) != 0 || expectStrIdx(r, t, &pIdx) != 0 ||
        binCopyCStr(t, pIdx, pkgNm, sizeof(pkgNm)) != 0 || expectListHeader(r, &verCnt) != 0)
      return Error;
    manifestEntryPo entry = getEntry(pkgNm);

    for (uint64_t vi = 0; vi < verCnt; vi++) {
      uint64_t vIdx = 0, rsrcCnt = 0;
      if (expectPairHeader(r) != 0 || expectStrIdx(r, t, &vIdx) != 0 ||
          binCopyCStr(t, vIdx, verNm, sizeof(verNm)) != 0 || expectListHeader(r, &rsrcCnt) != 0)
        return Error;
      manifestVersionPo vers = manifestVersion(entry, verNm);
      if (vers == NULL)
        vers = newVersion(entry, verNm);

      for (uint64_t ri = 0; ri < rsrcCnt; ri++) {
        uint64_t kIdx = 0;
        if (expectPairHeader(r) != 0 || expectStrIdx(r, t, &kIdx) != 0 ||
            binCopyCStr(t, kIdx, kindNm, sizeof(kindNm)) != 0)
          return Error;
        if (uniIsLit(kindNm, "source") || uniIsLit(kindNm, "code")) {
          uint64_t valIdx = 0;
          if (expectStrIdx(r, t, &valIdx) != 0)
            return Error;
          retCode ret = addResource(vers, kindNm, (char *)t->strPtr[valIdx], (integer)t->strLen[valIdx]);
          if (ret != Ok)
            return ret;
        } else {
          if (binSkipData(r, t, 0, 0) != 0)
            return Error;
        }
      }
    }
  }
  return r->cur == r->end ? Ok : Error;
}

static retCode loadBinaryManifest(FILE *fp) {
  static const uint8_t magic[4] = {STMN_MAGIC_0, STMN_MAGIC_1, STMN_MAGIC_2, STMN_MAGIC_3};
  uint64_t secCount = 0;
  if (binParseHeaderFile(fp, magic, NULL, &secCount) != 0)
    return Error;

  BinTables tables = {0};
  uint8_t *strBuf = NULL;
  uint32_t seen = 0;
  retCode ret = Ok;

  for (uint64_t s = 0; ret == Ok && s < secCount; s++) {
    uint8_t secId = 0;
    uint64_t secLen = 0;
    if (binFileReadU8(fp, &secId) != 0 || binFileReadULeb(fp, &secLen) != 0) {
      ret = Error;
      break;
    }
    if (secId < 32) {
      uint32_t bit = 1u << secId;
      if ((seen & bit) != 0) {
        ret = Error;
        break;
      }
      seen |= bit;
    }
    if (secId == secStrings) {
      if (secLen > MAX_BIN_SEC_LEN) {
        ret = Error;
        break;
      }
      strBuf = secLen > 0 ? (uint8_t *)malloc((size_t)secLen) : NULL;
      if (secLen > 0 && (strBuf == NULL || fread(strBuf, 1, (size_t)secLen, fp) != (size_t)secLen)) {
        ret = Error;
        break;
      }
      BinReader sr = {.cur = strBuf, .end = strBuf + (size_t)secLen};
      if (binLoadStringsSec(&sr, &tables) != 0) {
        ret = Error;
        break;
      }
    } else if (secId == secLabels) {
      if ((seen & (1u << secStrings)) == 0 || secLen > MAX_BIN_SEC_LEN) {
        ret = Error;
        break;
      }
      uint8_t *lblBuf = secLen > 0 ? (uint8_t *)malloc((size_t)secLen) : NULL;
      if (secLen > 0 && (lblBuf == NULL || fread(lblBuf, 1, (size_t)secLen, fp) != (size_t)secLen)) {
        free(lblBuf);
        ret = Error;
        break;
      }
      BinReader lr = {.cur = lblBuf, .end = lblBuf + (size_t)secLen};
      if (binLoadLabelsSec(&lr, &tables) != 0)
        ret = Error;
      free(lblBuf);
    } else if (secId == secData) {
      if ((seen & (1u << secStrings)) == 0 || secLen > MAX_BIN_SEC_LEN) {
        ret = Error;
        break;
      }
      uint8_t *dataBuf = secLen > 0 ? (uint8_t *)malloc((size_t)secLen) : NULL;
      if (secLen > 0 && (dataBuf == NULL || fread(dataBuf, 1, (size_t)secLen, fp) != (size_t)secLen)) {
        free(dataBuf);
        ret = Error;
        break;
      }
      BinReader dr = {.cur = dataBuf, .end = dataBuf + (size_t)secLen};
      ret = loadPackagesData(&dr, &tables);
      free(dataBuf);
    } else {
      // Skip SIGNATURES and unknown sections in O(1).
      if (secLen > (uint64_t)LONG_MAX || fseek(fp, (long)secLen, SEEK_CUR) != 0) {
        ret = Error;
        break;
      }
    }
  }

  if (ret == Ok && ((seen & (1u << secStrings)) == 0 || (seen & (1u << secData)) == 0))
    ret = Error;

  binTablesFree(&tables);
  free(strBuf);
  return ret;
}

retCode loadManifest() {
  initManifest();

  char manifestName[MAXFILELEN];
  strMsg(manifestName, NumberOf(manifestName), "%s/manifest", repoDir);

  FILE *bf = fopen(manifestName, "rb");
  if (bf == NULL)
    return Fail;

  retCode ret = loadBinaryManifest(bf);
  fclose(bf);
  if (traceManifest >= generalTracing)
    dispManifest(logFile);
  return ret;
}

void defltRepoDir() {
  if (uniIsLit(repoDir, "")) {
    char *dir = getenv("STAR_DIR");
    if (dir == NULL) {
      char DF[MAXFILELEN];
      char *cwd = getcwd(DF, sizeof(DF));
      while (uniStrLen(cwd) > 0) {
        strMsg(repoDir, NumberOf(repoDir), "%s/.star-repo", cwd);
        if (isDirectory(repoDir) == Ok)
          return;
        else {
          integer slash = uniLastIndexOf(cwd, uniStrLen(cwd), '/');
          if (slash > 0)
            cwd[slash] = '\0';
          else {
            uniCpy(repoDir, NumberOf(repoDir), STARDIR);
            return;
          }
        }
      }
    }
  }
}

typedef struct {
  ioPo out;
  int indent;
  logical first;
} IndentPolicy;

static retCode dumpRsrc(char *k, manifestRsrcPo rsrc, void *cl) {
  IndentPolicy *policy = (IndentPolicy *)cl;
  char *sep = policy->first ? "" : ",\n";
  policy->first = False;
  return outMsg(policy->out, "%s%p\"%s\":\"%S\"", sep, policy->indent, rsrc->kind, rsrc->fn, rsrc->fnLen);
}

static retCode dumpVersion(char *v, manifestVersionPo vers, void *cl) {
  IndentPolicy *policy = (IndentPolicy *)cl;
  IndentPolicy inner = {.indent = policy->indent + 2, .out = policy->out, .first = True};
  char *sep = policy->first ? "" : ",\n";
  policy->first = False;
  retCode ret = outMsg(policy->out, "%s%p\"%s\":{\n", sep, policy->indent, vers->version);
  if (ret == Ok)
    ret = processHashTable((procFun)dumpRsrc, vers->resources, &inner);
  if (ret == Ok)
    ret = outMsg(policy->out, "}");
  return ret;
}

static retCode dispEntry(char *v, manifestEntryPo entry, void *cl) {
  IndentPolicy *policy = (IndentPolicy *)cl;
  IndentPolicy inner = {.indent = policy->indent + 2, .out = policy->out, .first = True};
  char *sep = policy->first ? "" : ",\n";
  policy->first = False;
  retCode ret = outMsg(policy->out, "%s%p\"%s\":{\n", sep, policy->indent, entry->package);
  if (ret == Ok)
    ret = processHashTable((procFun)dumpVersion, entry->versions, &inner);
  if (ret == Ok)
    ret = outMsg(policy->out, "}");
  return ret;
}

retCode dispManifest(ioPo out) {
  IndentPolicy policy = {.indent = 2, .out = out, .first = True};
  retCode ret = outMsg(out, "manifest{\n");
  if (ret == Ok)
    ret = processHashTable((procFun)dispEntry, manifest, &policy);
  if (ret == Ok)
    ret = outMsg(out, "}\n");
  return ret;
}

static int writeDataStr(BinWriter *w, uint32_t idx) {
  return binWriteU8(w, dtStr) == 0 && binWriteULeb(w, idx) == 0 ? 0 : -1;
}

static int writeDataListHdr(BinWriter *w, uint64_t cnt) {
  return binWriteU8(w, dtList) == 0 && binWriteULeb(w, cnt) == 0 ? 0 : -1;
}

static int writeDataPairHdr(BinWriter *w) {
  return binWriteU8(w, dtTuple) == 0 && binWriteULeb(w, 2) == 0 ? 0 : -1;
}

typedef struct {
  BinStrIntern strs;
  BinWriter pkgBody;
  uint32_t pkgCount;
  BinWriter sigBody;
  uint32_t sigCount;
} BinManEnc;

typedef struct {
  BinManEnc *enc;
  uint32_t pkgIdx;
  uint32_t verIdx;
  BinWriter rsrcBuf;
  uint32_t rsrcCount;
} BinManRsrcCtx;

static retCode binEncRsrc(char *k, manifestRsrcPo rsrc, void *cl) {
  BinManRsrcCtx *ctx = (BinManRsrcCtx *)cl;
  if (uniIsLit(rsrc->kind, "signature")) {
    ctx->enc->sigCount++;
    if (binWriteULeb(&ctx->enc->sigBody, ctx->pkgIdx) != 0 ||
        binWriteULeb(&ctx->enc->sigBody, ctx->verIdx) != 0 ||
        binWriteUtf8(&ctx->enc->sigBody, rsrc->fn, (size_t)rsrc->fnLen) != 0)
      return Error;
    return Ok;
  }
  uint32_t kIdx = 0, vIdx = 0;
  if (binStrIntern(&ctx->enc->strs, rsrc->kind, (size_t)uniStrLen(rsrc->kind), &kIdx) != 0 ||
      binStrIntern(&ctx->enc->strs, rsrc->fn, (size_t)rsrc->fnLen, &vIdx) != 0)
    return Error;
  ctx->rsrcCount++;
  if (writeDataPairHdr(&ctx->rsrcBuf) != 0 ||
      writeDataStr(&ctx->rsrcBuf, kIdx) != 0 ||
      writeDataStr(&ctx->rsrcBuf, vIdx) != 0)
    return Error;
  return Ok;
}

typedef struct {
  BinManEnc *enc;
  uint32_t pkgIdx;
  BinWriter verBuf;
  uint32_t verCount;
} BinManVerCtx;

static retCode binEncVersion(char *v, manifestVersionPo vers, void *cl) {
  BinManVerCtx *vctx = (BinManVerCtx *)cl;
  uint32_t vIdx = 0;
  if (binStrIntern(&vctx->enc->strs, vers->version, (size_t)uniStrLen(vers->version), &vIdx) != 0)
    return Error;
  BinManRsrcCtx rctx = {.enc = vctx->enc, .pkgIdx = vctx->pkgIdx, .verIdx = vIdx};
  retCode ret = processHashTable((procFun)binEncRsrc, vers->resources, &rctx);
  if (ret == Ok) {
    vctx->verCount++;
    if (writeDataPairHdr(&vctx->verBuf) != 0 ||
        writeDataStr(&vctx->verBuf, vIdx) != 0 ||
        writeDataListHdr(&vctx->verBuf, rctx.rsrcCount) != 0 ||
        binWriteBytes(&vctx->verBuf, rctx.rsrcBuf.buf, rctx.rsrcBuf.len) != 0)
      ret = Error;
  }
  binWriterFree(&rctx.rsrcBuf);
  return ret;
}

static retCode binEncEntry(char *v, manifestEntryPo entry, void *cl) {
  BinManEnc *enc = (BinManEnc *)cl;
  uint32_t pIdx = 0;
  if (binStrIntern(&enc->strs, entry->package, (size_t)uniStrLen(entry->package), &pIdx) != 0)
    return Error;
  BinManVerCtx vctx = {.enc = enc, .pkgIdx = pIdx};
  retCode ret = processHashTable((procFun)binEncVersion, entry->versions, &vctx);
  if (ret == Ok) {
    enc->pkgCount++;
    if (writeDataPairHdr(&enc->pkgBody) != 0 ||
        writeDataStr(&enc->pkgBody, pIdx) != 0 ||
        writeDataListHdr(&enc->pkgBody, vctx.verCount) != 0 ||
        binWriteBytes(&enc->pkgBody, vctx.verBuf.buf, vctx.verBuf.len) != 0)
      ret = Error;
  }
  binWriterFree(&vctx.verBuf);
  return ret;
}

retCode flushManifest() {
  static const uint8_t magic[4] = {STMN_MAGIC_0, STMN_MAGIC_1, STMN_MAGIC_2, STMN_MAGIC_3};
  char manifestName[MAXFILELEN];
  strMsg(manifestName, NumberOf(manifestName), "%s/manifest", repoDir);

  BinManEnc enc = {0};
  retCode ret = processHashTable((procFun)binEncEntry, manifest, &enc);

  BinWriter out = {0}, strSec = {0}, dataSec = {0}, sigSec = {0};
  if (ret == Ok) {
    uint32_t secCount = enc.sigCount > 0 ? 3u : 2u;
    if (binStrInternEmit(&enc.strs, &strSec) != 0 ||
        writeDataListHdr(&dataSec, enc.pkgCount) != 0 ||
        binWriteBytes(&dataSec, enc.pkgBody.buf, enc.pkgBody.len) != 0 ||
        binWriteHeader(&out, magic, 0, secCount) != 0 ||
        binWriteSection(&out, secStrings, strSec.buf, strSec.len) != 0 ||
        binWriteSection(&out, secData, dataSec.buf, dataSec.len) != 0)
      ret = Error;
    if (ret == Ok && enc.sigCount > 0) {
      if (binWriteULeb(&sigSec, enc.sigCount) != 0 ||
          binWriteBytes(&sigSec, enc.sigBody.buf, enc.sigBody.len) != 0 ||
          binWriteSection(&out, secManSignatures, sigSec.buf, sigSec.len) != 0)
        ret = Error;
    }
    if (ret == Ok) {
      FILE *fp = fopen(manifestName, "wb");
      if (fp != NULL) {
        if (fwrite(out.buf, 1, out.len, fp) != out.len)
          ret = Error;
        if (fclose(fp) != 0 && ret == Ok)
          ret = Error;
      } else
        ret = Fail;
    }
  }

  binWriterFree(&out);
  binWriterFree(&strSec);
  binWriterFree(&dataSec);
  binWriterFree(&sigSec);
  binStrInternFree(&enc.strs);
  binWriterFree(&enc.pkgBody);
  binWriterFree(&enc.sigBody);
  return ret;
}

char *manifestOutPath(packagePo pkg, char *suff, char *buffer, int bufLen) {
  integer hash = pkgHash(pkg);
  return strMsg(buffer, bufLen, "%s%d.%s", pkg->packageName, hash, suff);
}

char *repoRsrcPath(char *name, char *buffer, int bufLen) {
  return strMsg(buffer, bufLen, "%s/%s", repoDir, name);
}

retCode setManifestPath(char *path) {
  if (path[0] != '/') {
    char wd[MAXFILELEN];
    char *cwd = getcwd(wd, sizeof(wd));
    resolveFileName(cwd, path, uniStrLen(path), repoDir, NumberOf(repoDir));
  } else
    strMsg(repoDir, NumberOf(repoDir), "%s", path);
#ifdef TRACEMANIFEST
  if (traceManifest >= detailedTracing)
    logMsg(logFile, "repository manifest set to %s", repoDir);
#endif
  return Ok;
}
