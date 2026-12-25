//
// Created by Francis McCabe on 11/23/25.
//

#include "hash.h"
#include "ooio.h"
#include "pool.h"
#include "retcode.h"
#include "analyse.h"
#include "analyseP.h"
#include "assert.h"
#include "codeP.h"

static poolPo varPool = Null;

void initAnalysis() {
  if (varPool == Null) {
    varPool = newPool(sizeof(VarDescRecord), 1024);
  }
}

void tearDownAnalysis(const analysisPo results) {
  deleteSet(results->safes);
  deleteSet(results->preSafes);
  eraseHash(results->vars);
}

void setupAnalysis(analysisPo analysis) {
  initAnalysis();

  hashPo vars = newVarTable();
  setPo safes = newSet();
  setPo preSafes = newSet();

  analysis->vars = vars;
  analysis->safes = safes;
  analysis->preSafes = preSafes;
}

retCode showVarDesc(ioPo out, varDescPo var) {
  return outMsg(out, "%d: %s [%d, %d) %s\n", var->varNo, varKindName(var->kind), var->start,
                var->end, (var->registerCandidate ? "reg candidate" : "memory"));
}

static retCode showVr(void* n, void* r, void* c) {
  varDescPo var = (varDescPo)r;
  ioPo out = (ioPo)c;

  return showVarDesc(out, var);
}

retCode showVars(ioPo out, analysisPo analysis) {
  return processHashTable(showVr, analysis->vars, (void*)out);
}

void showAnalysis(ioPo out, analysisPo analysis) {
  outMsg(out, "Analysis:\n");
  showVars(out, analysis);
  outMsg(out, "Safe points: ");
  showSet(out, analysis->safes);
  outMsg(out, "\nPre-safe points: ");
  showSet(out, analysis->preSafes);
  outMsg(out, "\n%_");
}

static integer varHash(void* c) {
  varDescPo var = (varDescPo)c;
  return var->varNo;
}

static comparison varComp(void* l, void* r) {
  varDescPo v1 = (varDescPo)l;
  varDescPo v2 = (varDescPo)r;

  return intCompare(v1->varNo, v2->varNo);
}

static retCode freeVarRecord(void* r, void* cl) {
  freePool(varPool, (varDescPo)r);
  return Ok;
}

hashPo newVarTable() {
  return newHash(256, varHash, varComp, freeVarRecord);
}

static comparison indexComp(void* l, void* r) {
  integer left = (integer)l;
  integer right = (integer)r;
  if (left == right)
    return same;
  else if (left > right)
    return bigger;
  else
    return smaller;
}

treePo newVarIndex() {
  return newTree(indexComp, Null);
}

varDescPo recordVariableStart(analysisPo analysis, scopePo block, int32 varNo, varKind kind, int32 pc, int32 end) {
  varDescPo desc = findVar(analysis, varNo);
  assert(desc != Null && (kind == valof || desc->start == -1));
  desc->start = pc;
  desc->end = end;
  desc->kind = kind;
  desc->scope = block;
  return desc;
}

retCode recordVariableUse(analysisPo analysis, scopePo block, int32 varNo, int32 pc) {
  varDescPo var = findVar(analysis, varNo);
  if (var->end < pc)
    var->end = pc;
  // if (!inBlockScope(block, var->scope)) {
  //   return Error;
  // }
  return Ok;
}

void markPhiVariable(analysisPo analysis, scopePo block, int32 phiNo) {
  assert(block->kind == sBlock);
  assert(block->phiCnt > phiNo);
}

static varDescPo newVar(analysisPo analysis, scopePo scope, int32 varNo, varKind kind, int32 pc,
                        varAllocationState state) {
  varDescPo var = (varDescPo)allocPool(varPool);

  assert(kind == argument ? (varNo >= 0) : True);

  var->varNo = varNo;
  var->kind = kind;
  var->start = pc;
  var->end = -1;
  var->registerCandidate = False;
  var->state = state;
  var->scope = scope;

  hashPut(analysis->vars, var, var);
  return var;
}

logical isSafe(analysisPo analysis, varDescPo var) {
  if (inSetRange(analysis->preSafes, var->start, var->end))
    return False;
  if (var->start + 1 < var->end && inSetRange(analysis->safes, var->start + 1, var->end))
    return False;
  return True;
}

void setSafePoint(analysisPo analysis, int32 pc) {
  addToSet(analysis->safes, pc);
}

void setPreSafePoint(analysisPo analysis, int32 pc) {
  addToSet(analysis->preSafes, pc);
}

varAllocationState varState(varDescPo var) {
  return var->state;
}

void setState(varDescPo var, varAllocationState state) {
  var->state = state;
}

void markVarAsRegister(varDescPo var) {
  var->registerCandidate = True;
}

void markVarAsMemory(varDescPo var) {
  var->registerCandidate = False;
}

varDescPo findVar(analysisPo analysis, int32 varNo) {
  VarDescRecord nme = {.varNo = varNo};
  return hashGet(analysis->vars, &nme);
}

varDescPo newArgVar(analysisPo analysis, scopePo scope, int32 varNo) {
  return newVar(analysis, scope, varNo, argument, 0, allocated);
}

varDescPo newLocalVar(analysisPo analysis, int32 varNo) {
  return newVar(analysis, Null, varNo, local, -1, unAllocated);
}

varDescPo newPhiVar(analysisPo analysis, int32 varNo, scopePo block) {
  varDescPo var = newVar(analysis, block->parent, varNo, valof, block->start, unAllocated);
  var->end = block->end;
  return var;
}

static retCode markLoopVar(void* n, void* r, void* c) {
  varDescPo var = (varDescPo)r;
  scopePo scope = (scopePo)c;
  // Extend outer vars live in the loop body (not loop init-only operands) across back-edges.
  if (var->start <= scope->start && var->end >= scope->bodyStart) {
    if (var->end < scope->end)
      var->end = scope->end;
  }
  return Ok;
}

void markLoopVariables(analysisPo analysis, scopePo block) {
  processHashTable(markLoopVar, analysis->vars, block);
}

logical inBlockScope(scopePo block, scopePo scope) {
  while (block != Null) {
    if (block == scope)
      return True;
    block = block->parent;
  }
  return False;
}

void retireVar(analysisPo analysis, int32 varNo, int32 pc) {
  varDescPo var = findVar(analysis, varNo);
  assert(var != Null);
  var->end = pc;
}

char* varKindName(varKind kind) {
  switch (kind) {
  case argument:
    return "arg";
  case local:
    return "lcl";
  case valof:
    return "phi";
  default:
    return "???";
  }
}

typedef struct {
  arrayPo vars;
} SortVarInfo;

static retCode popVar(void* n, void* r, void* c) {
  SortVarInfo* info = (SortVarInfo*)c;
  varDescPo var = (varDescPo)r;
  appendEntry(info->vars, &var);
  return Ok;
}

static comparison compVarStart(arrayPo vars, int32 ix, int32 iy, void* cl) {
  varDescPo left = (varDescPo)(*(varDescPo*)nthEntry(vars, ix));
  varDescPo right = (varDescPo)(*(varDescPo*)nthEntry(vars, iy));

  if (left->start < right->start)
    return smaller;
  else if (left->start > right->start)
    return bigger;
  else
    return same;
}

static comparison compLastOcc(arrayPo vars, int32 ix, int32 iy, void* cl) {
  varDescPo left = (varDescPo)(*(varDescPo*)nthEntry(vars, ix));
  varDescPo right = (varDescPo)(*(varDescPo*)nthEntry(vars, iy));

  if (left->end < right->end)
    return smaller;
  else if (left->end > right->end)
    return bigger;
  else
    return same;
}

static comparison compVarRange(arrayPo vars, int32 ix, int32 iy, void* cl) {
  varDescPo left = (varDescPo)(*(varDescPo*)nthEntry(vars, ix));
  varDescPo right = (varDescPo)(*(varDescPo*)nthEntry(vars, iy));

  if (left->start < right->start)
    return smaller;
  else if (left->start > right->start)
    return bigger;
  else if (left->end < right->end)
    return smaller;
  else if (left->end > right->end)
    return bigger;
  else
    return same;
}

arrayPo varStarts(analysisPo analysis) {
  arrayPo starts = allocArray(sizeof(varDescPo), (int32)hashSize(analysis->vars), True);

  SortVarInfo info = {.vars = starts};

  processHashTable(popVar, analysis->vars, &info);

  sortArray(starts, compVarStart, Null);

  return starts;
}

arrayPo varExits(analysisPo analysis) {
  arrayPo exits = allocArray(sizeof(varDescPo), hashSize(analysis->vars), True);

  SortVarInfo info = {.vars = exits};

  processHashTable(popVar, analysis->vars, &info);

  sortArray(exits, compLastOcc, Null);

  return exits;
}

arrayPo varRanges(analysisPo analysis) {
  arrayPo starts = allocArray(sizeof(varDescPo), (int32)hashSize(analysis->vars), True);

  SortVarInfo info = {.vars = starts};

  processHashTable(popVar, analysis->vars, &info);

  sortArray(starts, compVarRange, Null);

  return starts;
}

static retCode showVarInRange(ioPo out, void* entry, int32 ix, void* cl) {
  varDescPo var = *(varDescPo*)entry;
  return showVarDesc(out, var);
}

retCode showRanges(ioPo out, arrayPo vars) {
  return showArray(out, vars, showVarInRange, Null);
}
