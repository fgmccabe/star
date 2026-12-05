//
// Created by Francis McCabe on 1/13/24.
//

#include "array.h"
#include "heapP.h"
#include "pkg.h"
#include "stack.h"

retCode gcCollect(long amount) {
  syserr("no gc in tests");
  return Error;
}

termPo markPtr(gcSupportPo G, ptrPo p) {
  syserr("no gc in tests");
  return Null;
}

retCode scanGlobals(termHelper helper, void* cl) {
  syserr("no gc in tests");
  return Ok;
}
retCode scanProcesses(termHelper helper, void* cl) {
  syserr("no gc in tests");
  return Ok;
}

retCode jitPackage(packagePo pkg, arrayPo methods, char* errMsg, integer msgLen) {
  return Error;
}

retCode jitSpecialMethod(methodPo mtd, char* errMsg, integer msgLen) {
  return Error;
}

ssaInsPo showIns(ioPo out, methodPo mtd, stackPo stk, ssaInsPo pc) {
  return Null;
}
