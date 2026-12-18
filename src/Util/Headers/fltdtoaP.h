#ifndef STAR_FLTDTOAP_H
#define STAR_FLTDTOAP_H

#include "retcode.h"
#include "integer.h"

retCode fltParseDouble(const char *s, integer len, double *rslt);
int fltShortestDigits(double x, char *out, long *exp10);
int fltRoundedDigits(double x, int precision, char *out, long *exp10);
int fltFixedDigits(double x, int fracDigits, char *out, long *exp10);

#endif // STAR_FLTDTOAP_H
