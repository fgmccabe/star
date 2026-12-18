/*
  Input scanning functions for I/O library
  Copyright (c) 2016, 2017. Francis G. McCabe

  Licensed under the Apache License, Version 2.0 (the "License"); you may not use this file
  except in compliance with the License. You may obtain a copy of the License at

  http://www.apache.org/licenses/LICENSE-2.0

  Unless required by applicable law or agreed to in writing, software distributed under the
  License is distributed on an "AS IS" BASIS, WITHOUT WARRANTIES OR CONDITIONS OF ANY
  KIND, either express or implied. See the License for the specific language governing
  permissions and limitations under the License.
*/

#include "io.h"
#include "formioP.h"
#include "fltdtoaP.h"

/* 
 * Scan a unicode string, looking for a number of a given base
 */
integer parseInt(const char *s, integer l) {
  integer x;
  integer pos = 0;
  parseInteger(s, &pos, l, &x);
  return x;
}

retCode parseInteger(const char *s, integer *pos, integer len, integer *res) {
  logical positive = True;
  uinteger x = 0;

  if (*pos < len && s[*pos] == '-') {
    positive = False;
    (*pos)++;
  } else if (*pos < len && s[*pos] == '+') {
    positive = True;
    (*pos)++;
  }
  while (*pos < len) {
    codePoint ch = nextCodePoint(s, pos, len);
    if (isNdChar(ch)) {
      x = x * 10 + (uinteger)digitValue(ch);
    } else {
      prevPoint(s, pos, &ch);
      break;
    }
  }

  *res = positive ? (integer)x : (integer)(-x);
  return Ok;
}

double parseNumber(char *s, integer l) {
  double x = 0.0;

  parseDouble(s, l, &x);
  return x;
}

retCode parseDouble(const char *s, integer l, double *rslt) {
  return fltParseDouble(s, l, rslt);
}

