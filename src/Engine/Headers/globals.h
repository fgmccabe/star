//
// Created by Francis McCabe on 3/2/18.
//

#ifndef STAR_GLOBALS_H
#define STAR_GLOBALS_H

#include "term.h"
#include "heap.h"
#include "labels.h"
#include "strings.h"

typedef struct global_rec_ *globalPo;

globalPo C_GLOB(termPo t);

globalPo globalVar(const char *nm);

int32 globalVarNo(const char *nm);
int32 declareGlobalVar(const char *nm, labelPo initLbl);

globalPo findGlobalVar(int32 varNo);

termPo getGlobal(globalPo v);
char *globalVarName(globalPo v);
labelPo globalInitLbl(globalPo v);
termPo setGlobalVar(globalPo v, termPo e);
logical glbIsSet(globalPo glb);

extern termPo voidEnum;
extern int32 voidIndex;
extern termPo canceledEnum;
extern termPo unitEnum;

void initGlobals();

#endif //STAR_GLOBALS_H
