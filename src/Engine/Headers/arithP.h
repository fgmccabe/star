//
// Created by Francis McCabe on 1/23/18.
//

#ifndef STAR_ARITHP_H
#define STAR_ARITHP_H

#include "heap.h"
#include "arith.h"
#include "code.h"
#include "termP.h"

typedef struct integer_record_ {
  TermHead clss;        // == integerClass
  integer ix;           // 64-bit signed integer
} IntegerRecord;

#define IntegerCellCount CellCount(sizeof(IntegerRecord))

typedef struct float_record_ {
  TermHead clss;        // == floatClass
  double dx;               // Double float
} FloatRecord;

#define FloatCellCount CellCount(sizeof(FloatRecord))

#define EPSILON ((double)1.0e-20)

#endif //STAR_ARITHP_H
