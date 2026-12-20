/*
  Copyright (c) 2016, 2017, 2018. Francis G. McCabe
 */

#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include "pkgP.h"
#include "engine.h"
#include "loadBinP.h"
#include "manifest.h"

tracingLevel tracePkg = noTracing;

static retCode ldPackage(packagePo pkg, char* errorMsg, long msgSize, pickupPkg pickup, void* cl) {
  char codeName[MAXFILELEN];
  retCode ret = manifestResource(pkg, "code", codeName, NumberOf(codeName));
  if (ret != Ok) {
    strMsg(errorMsg, msgSize, "cannot determine code for %P%_", pkg);
    return Error;
  }

  char codeFlNm[MAXFILELEN];
  strMsg(codeFlNm, NumberOf(codeFlNm), "%s/%s", repoDir, codeName);

  FILE *bf = fopen(codeFlNm, "rb");
  if (bf == NULL) {
    strMsg(errorMsg, msgSize, "package %P not found", pkg);
    return Eof;
  }

#ifdef TRACEPKG
  if (tracePkg >= generalTracing)
    logMsg(logFile, "loading binary package %P from file %s", pkg, codeFlNm);
#endif

  if (fseek(bf, 0, SEEK_END) == 0) {
    long fSize = ftell(bf);
    if (fSize >= 4 && fseek(bf, 0, SEEK_SET) == 0) {
      uint8_t *buf = (uint8_t *)malloc((size_t)fSize);
      if (buf != Null) {
        size_t got = fread(buf, 1, (size_t)fSize, bf);
        fclose(bf);
        if (got == (size_t)fSize)
          ret = loadBinaryPackage(buf, (size_t)fSize, pkg, errorMsg, msgSize, pickup, cl);
        else {
          strMsg(errorMsg, msgSize, "could not read package %P", pkg);
          ret = Error;
        }
        free(buf);
        if (ret != Ok)
          logMsg(logFile, "package %P not loaded", pkg);
        return ret;
      }
    }
  }
  fclose(bf);
  strMsg(errorMsg, msgSize, "could not read binary package %P", pkg);
  return Error;
}

retCode loadPackage(packagePo p, char* errorMsg, long msgSize, void* cl) {
  char* version = loadedVersion(p->packageName);
  if (version != NULL) {
    if (!compatiblVersion(p->version, version)) {
      strMsg(errorMsg, msgSize,
             "invalid version of package already loaded: %P, version %s expected", p, version);
      return Error;
    }
    return Ok;
  }
  return ldPackage(p, errorMsg, msgSize, loadPackage, cl);
}

retCode installPackage(char* pkgText, long pkgTxtLen, char* errorMsg, long msgSize, pickupPkg pickup, void* cl) {
  if (pkgTxtLen < 4 || !isBinaryCodeMagic((const uint8_t *)pkgText, (size_t)pkgTxtLen)) {
    strMsg(errorMsg, msgSize, "invalid binary package format");
    return Error;
  }
#ifdef TRACEPKG
  if (tracePkg >= generalTracing)
    logMsg(logFile, "installing binary package (%ld bytes)", pkgTxtLen);
#endif
  return loadBinaryPackage((const uint8_t *)pkgText, (size_t)pkgTxtLen, Null, errorMsg, msgSize, pickup, cl);
}
