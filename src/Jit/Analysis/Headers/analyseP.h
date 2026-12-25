//
// Created by Francis McCabe on 11/4/25.
//

#ifndef STAR_SSA_P_H
#define STAR_SSA_P_H

#include "analyse.h"
#include "array.h"
#include "tree.h"

typedef struct analysis_
{
  hashPo vars;
  setPo safes;
  setPo preSafes;
} AnalysisRecord;

typedef struct block_scope_* scopePo;

typedef struct var_description_
{
  int32 varNo; // Variable number, first numbers are locals
  scopePo scope;
  int32 start; // PC where its value is established
  int32 end; // Last location where it is referenced
  logical registerCandidate;
  varKind kind;
  varAllocationState state;
} VarDescRecord;

typedef struct block_scope_
{
  int32 start;
  int32 bodyStart;
  int32 end;
  ssaOp kind;
  scopePo parent;
  int32 phiCnt;
  varDescPo *phiVars;
} ScopeBlock;

void initAnalysis();

hashPo newVarTable();
treePo newVarIndex();

arrayPo varStarts(analysisPo analysis);
arrayPo varExits(analysisPo analysis);
arrayPo varRanges(analysisPo analysis);
retCode showRanges(ioPo out, arrayPo vars);

logical isSafe(analysisPo analysis, varDescPo var);
void setSafePoint(analysisPo analysis, int32 pc);
void setPreSafePoint(analysisPo analysis, int32 pc);

void markVarAsRegister(varDescPo var);
void markVarAsMemory(varDescPo var);

varDescPo recordVariableStart(analysisPo analysis, scopePo block, int32 varNo, varKind kind, int32 pc, int32 end);
retCode recordVariableUse(analysisPo analysis, scopePo block, int32 varNo, int32 pc);
void markPhiVariable(analysisPo analysis, scopePo block, int32 phiNo);
void markLoopVariables(analysisPo analysis, scopePo block);

logical inBlockScope(scopePo block, scopePo scope);

varDescPo newPhiVar(analysisPo analysis, int32 varNo, scopePo block);
varDescPo newLocalVar(analysisPo analysis, int32 varNo);
varDescPo newArgVar(analysisPo analysis, scopePo scope, int32 varNo);
varDescPo findVar(analysisPo analysis, int32 varNo);

retCode showVars(ioPo out, analysisPo analysis);
retCode showVarDesc(ioPo out, varDescPo var);

void retireVar(analysisPo analysis, int32 varNo, int32 pc);

int32 slotCount(analysisPo analysis);
#endif
