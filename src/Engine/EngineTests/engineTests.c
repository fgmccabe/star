//
// Created by Francis McCabe on 8/23/21.
//

#include "engineTests.h"
#include "vectorTests.h"
#include "intTests.h"
#include "flonumTests.h"

static retCode emptyTest() {
  return Ok;
}

retCode all_tests() {
  tryRet(run_test(emptyTest));
  tryRet(vector_tests());
  tryRet(int_tests());
  tryRet(flonum_tests());
  return Ok;
}

