#include "config.h"
#include <ooio.h>
#include <assert.h>
#include <stdlib.h>
#include <memory.h>
#include <tpl.h>
#include <cons.h>
#include <option.h>
#include "ideal.h"
#include "globalsP.h"
#include "vectP.h"
#include "eitherP.h"
#include "constantsP.h"

termPo eEOF;
termPo eINTRUPT;
termPo eINVAL;
termPo eRANGE;
termPo eNOFILE;
termPo eNOTDIR;
termPo eNOTFND;
termPo eNOPERM;
termPo eIOERROR;
termPo eCONNECT;
termPo eFAIL;
termPo eDEAD;
termPo eSPACE;
termPo divZero;
termPo noValue;
termPo hasValue;

termPo falseEnum;
termPo trueEnum;
termPo voidEnum;
termPo canceledEnum;
termPo unitEnum;

int32 voidIndex;
int32 trueIndex;
int32 falseIndex;
int32 divZeroIndex;

static hashPo globals;

static GlobalRecord* glbVars;
static int32 numGlbVars;
static int32 glbVarTblSize;

static integer globalHash(globalPo glb);
static comparison globalCmp(globalPo lb1, globalPo lb2);
static retCode globalDel(globalPo glb, globalPo l);

static long glbSize(builtinClassPo cl, termPo o);
static termPo glbCopy(builtinClassPo cl, termPo dst, termPo src);
static retCode glbScan(termHelper helper, void* c, termPo o);
static logical glbCmp(builtinClassPo cl, termPo o1, termPo o2);
static integer glbHash(builtinClassPo cl, termPo o);
static retCode glbDisp(ioPo out, termPo t, integer precision, integer depth, logical alt);
static termPo glbFinalizer(builtinClassPo class, termPo o);

BuiltinTerm GlobalClass = {
  .special = {},
  .sizeFun = glbSize,
  .copyFun = glbCopy,
  .scanFun = glbScan,
  .finalizer = glbFinalizer,
  .compFun = glbCmp,
  .hashFun = glbHash,
  .dispFun = glbDisp
};

builtinClassPo globalClass = &GlobalClass;
static int32 globalIndex;

void initGlobals() {
  GlobalClass.special.lblIndex = specialIndex;
  globalIndex = standardIndex(globalClass);

  globals = newHash(1024, (hashFun)globalHash, (compFun)globalCmp, (destFun)globalDel);

  glbVars = (globalPo)malloc(sizeof(GlobalRecord) * 1024);
  glbVarTblSize = 1024;
  numGlbVars = 0;

  divZero = declareEnum("divZero", 0);
  divZeroIndex = defineConstantLiteral(divZero);
  eCONNECT = declareEnum("eCONNECT", 1);
  eDEAD = declareEnum("eDEAD", 2);
  eFAIL = declareEnum("eFAIL", 3);
  eINTRUPT = declareEnum("eINTRUPT", 4);
  eIOERROR = declareEnum("eIOERROR", 5);
  eNOFILE = declareEnum("eNOFILE", 6);
  eNOPERM = declareEnum("eNOPERM", 7);
  eNOTDIR = declareEnum("eNOTDIR", 8);
  eNOTFND = declareEnum("eNOTFND", 9);
  eINVAL = declareEnum("eINVAL", 10);
  eRANGE = declareEnum("eRANGE", 11);
  eEOF = declareEnum("eEOF", 12);
  hasValue = declareEnum("hasValue", 13);
  noValue = declareEnum("noValue", 14);

  falseEnum = declareEnum("false", 0);
  falseIndex = defineConstantLiteral(falseEnum); // Ensure unique reference to false and true enums
  trueEnum = declareEnum("true", 1);
  trueIndex = defineConstantLiteral(trueEnum);

  voidEnum = declareEnum("void", 0);
  voidIndex = defineConstantLiteral(voidEnum);

  canceledEnum = declareEnum("canceled", -1);

  unitEnum = (termPo)allocateTpl(0);
}

globalPo C_GLOB(termPo t) {
  assert(hasIndex(t, globalIndex));

  return (globalPo)t;
}

globalPo globalVar(const char* nm) {
  GlobalRecord tst = {.name = (char*)nm, .hash = uniHash(nm)};
  globalPo glb = hashGet(globals, &tst);

  if (glb == Null) {
    if (numGlbVars >= glbVarTblSize) {
      int32 newTblSize = glbVarTblSize * 2;
      globalPo newTbl = (globalPo)malloc(sizeof(GlobalRecord) * newTblSize);
      memcpy(newTbl, glbVars, sizeof(GlobalRecord) * numGlbVars);
      free(glbVars);
      glbVars = newTbl;
      glbVarTblSize = newTblSize;
    }

    glb = (globalPo)&glbVars[numGlbVars++];

    glb->name = uniDuplicate(nm);
    glb->content = Null;
    glb->initLbl = Null;
    glb->clss.lblIndex = globalIndex;
    glb->clss.space = FIVEAS;
    glb->hash = tst.hash;
    glb->varNo = numGlbVars - 1;
    hashPut(globals, glb, glb);
  }
  return glb;
}

long glbSize(builtinClassPo cl, termPo o) {
  return GlobalCellCount;
}

integer globalHash(globalPo glb) {
  return glb->hash;
}

comparison globalCmp(globalPo lb1, globalPo lb2) {
  return uniCmp(lb1->name, lb2->name);
}

logical glbCmp(builtinClassPo cl, termPo o1, termPo o2) {
  globalPo i1 = C_GLOB(o1);
  globalPo i2 = C_GLOB(o2);

  return (logical)(globalCmp(i1, i2) == same);
}

static integer glbHash(builtinClassPo cl, termPo o) {
  globalPo glb = C_GLOB(o);
  return globalHash(glb);
}

retCode globalDel(globalPo glb, globalPo l) {
  uniDestroy(glb->name);
  glb->name = Null;
  glb->content = Null;
  return Ok;
}

termPo glbCopy(builtinClassPo cl, termPo dst, termPo src) {
  *((globalPo)dst) = *((globalPo)src);
  return dst + GlobalCellCount;
}

retCode glbScan(termHelper helper, void* c, termPo o) {
  globalPo glb = C_GLOB(o);

  if (glb->content != Null)
    return helper((ptrPo)(&glb->content), c);

  return Ok;
}

termPo glbFinalizer(builtinClassPo class, termPo o) {
  return o + GlobalCellCount;
}

static void markGlobal(globalPo glb, gcSupportPo G) {
  if (glb->content != Null)
    glb->content = markPtr(G, (ptrPo)&glb->content);
}

void markGlobals(gcSupportPo G) {
  for (int32 ix = 0; ix < numGlbVars; ix++)
    markGlobal(&glbVars[ix], G);

  markConstants(G);

  eINTRUPT = markPtr(G, &eINTRUPT);
  eEOF = markPtr(G, &eEOF);

  eNOTDIR = markPtr(G, &eNOTDIR);
  eNOFILE = markPtr(G, &eNOFILE);
  eNOTFND = markPtr(G, &eNOTFND);
  eINVAL = markPtr(G, &eINVAL);
  eRANGE = markPtr(G, &eRANGE);
  eNOPERM = markPtr(G, &eNOPERM);
  eFAIL = markPtr(G, &eFAIL);
  eIOERROR = markPtr(G, &eIOERROR);
  eCONNECT = markPtr(G, &eCONNECT);
  eDEAD = markPtr(G, &eDEAD);

  falseEnum = markPtr(G, &falseEnum);
  trueEnum = markPtr(G, &trueEnum);

  voidEnum = markPtr(G, &voidEnum);
  canceledEnum = markPtr(G, &canceledEnum);

  nilEnum = markPtr(G, &nilEnum);
  noneEnum = markPtr(G, &noneEnum);
  neitherEnum = markPtr(G, &neitherEnum);

  divZero = markPtr(G, &divZero);

  noValue = markPtr(G, &noValue);
  hasValue = markPtr(G, &hasValue);

  unitEnum = markPtr(G, (ptrPo)&unitEnum);

  hNilEnum = markPtr(G, &hNilEnum);

  markVect(G);
}

retCode scanGlobals(termHelper helper, void* cl) {
  retCode ret = Ok;
  for (int32 ix = 0; ret == Ok && ix < numGlbVars; ix++) {
    globalPo glb = &glbVars[ix];
    if (glb->content != Null)
      ret = helper(&glb->content, cl);
  }

  if (ret == Ok) ret = helper(&eINTRUPT, cl);
  if (ret == Ok) ret = helper(&eEOF, cl);

  if (ret == Ok) ret = helper(&eNOTDIR, cl);
  if (ret == Ok) ret = helper(&eNOFILE, cl);
  if (ret == Ok) ret = helper(&eNOTFND, cl);
  if (ret == Ok) ret = helper(&eINVAL, cl);
  if (ret == Ok) ret = helper(&eRANGE, cl);
  if (ret == Ok) ret = helper(&eNOPERM, cl);
  if (ret == Ok) ret = helper(&eFAIL, cl);
  if (ret == Ok) ret = helper(&eIOERROR, cl);
  if (ret == Ok) ret = helper(&eCONNECT, cl);
  if (ret == Ok) ret = helper(&eDEAD, cl);

  if (ret == Ok) ret = helper(&falseEnum, cl);
  if (ret == Ok) ret = helper(&trueEnum, cl);

  if (ret == Ok) ret = helper(&voidEnum, cl);
  if (ret == Ok) ret = helper(&canceledEnum, cl);

  if (ret == Ok) ret = helper(&nilEnum, cl);
  if (ret == Ok) ret = helper(&noneEnum, cl);
  if (ret == Ok) ret = helper(&neitherEnum, cl);

  if (ret == Ok) ret = helper(&divZero, cl);

  if (ret == Ok) ret = helper(&noValue, cl);
  if (ret == Ok) ret = helper(&hasValue, cl);

  if (ret == Ok) ret = helper((ptrPo)&unitEnum, cl);

  if (ret == Ok) ret = helper(&hNilEnum, cl);

  if (ret == Ok) ret = scanVect(helper, cl);

  return ret;
}

retCode glbDisp(ioPo out, termPo t, integer precision, integer depth, logical alt) {
  globalPo glb = C_GLOB(t);

  if (getGlobal(glb) != Null)
    return outMsg(out, "global: %s=%,*T", glb->name, depth, glb->content);
  else
    return outMsg(out, "global: %s (undef)", glb->name);
}

termPo getGlobal(globalPo v) {
  return v->content;
}

char* globalVarName(globalPo v) {
  return v->name;
}

labelPo globalInitLbl(globalPo v) {
  return v->initLbl;
}

globalPo findGlobalVar(int32 varNo) {
  return &glbVars[varNo];
}

int32 globalVarNo(const char* nm) {
  return (int32)(globalVar(nm)->varNo);
}

int32 declareGlobalVar(const char* nm, labelPo initLbl) {
  globalPo glb = globalVar(nm);
  if (initLbl != Null && glb->initLbl == Null)
    glb->initLbl = initLbl;
  return (int32)(glb->varNo);
}

logical glbIsSet(globalPo glb) {
  return (logical)(glb->content != Null);
}

termPo setGlobalVar(globalPo v, termPo e) {
  assert(e != Null);

  termPo prev = v->content;
  v->content = e;
  recordTermUpdate((termPo)v);
  return prev;
}

termPo ioErrorCode(retCode ret) {
  switch (ret) {
  case Ok:
    return voidEnum;
  case Error:
    return eIOERROR;
  case Eof:
    return eEOF;
  default:
    return eIOERROR;
  }
}
