(define-library (srfi 276 deprecated)
  (import (scheme base)
          (only (gambit) c-declare c-lambda)
          (srfi 276))
  (export (rename fl-e^2 fl-e-2)
          (rename fl-e^pi/4 fl-e-pi/4)
          (rename fl-e^euler fl-e-euler)
          (rename fl-log10-e fl-1/log-10)
          (rename fl-1/log-2 fl-1/log-2)
          (rename flnormal? flnormalized?)
          (rename flsubnormal? fldenormalized?)
          (rename fllog1p fllog1+)
          fixnum->flonum
          (rename flonum real->flonum)
          flquotient
          fldiv flmod fldiv-and-mod
          fldiv0 flmod0 fldiv0-and-mod0)
  (include "../../../lib/srfi/276/fldiv-and-mod.scm")
  (begin
    (c-declare "#include <fenv.h>")
    (c-declare "#pragma STDC FENV_ACCESS ON")
     (define flquotient
       (c-lambda (double double) double "\
int rounding_mode = fegetround();
double result = ___arg1/___arg2;
if (!isinf(result)) {
  fesetround(FE_TOWARDZERO);
  result = ___arg1/___arg2;
  fesetround(rounding_mode);
}
  ___return(copysign(trunc(result), result));"))))
