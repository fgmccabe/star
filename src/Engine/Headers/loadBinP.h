#ifndef STAR_LOAD_BIN_P_H
#define STAR_LOAD_BIN_P_H

#include <stddef.h>
#include <stdint.h>
#include "pkgP.h"
#include "binFormat.h"

static inline logical isBinaryCodeMagic(const uint8_t *buf, size_t len) {
  return (logical)isStcoMagic(buf, len);
}

retCode loadBinaryPackage(const uint8_t *buf, size_t len, packagePo expectedPkg,
                          char *errorMsg, long msgSize, pickupPkg pickup, void *cl);

#endif // STAR_LOAD_BIN_P_H
