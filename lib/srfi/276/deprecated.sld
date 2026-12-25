; SPDX-FileCopyrightText: 2026 Peter McGoron
; SPDX-License-Identifier: MIT

(define-library (srfi 276 deprecated)
  (import (scheme base) (srfi 276)
          (only (srfi 144) flquotient))
  (export fl-e-2
          fl-e-pi/4
          fl-e-euler
          fl-1/log-10
          fl-1/log-2
          flnormalized?
          fldenormalized?
          fllog1+
          fixnum->flonum
          real->flonum
          flquotient
          fldiv flmod fldiv-and-mod
          fldiv0 flmod0 fldiv0-and-mod0)
  (include "deprecated.scm")
  (include "fldiv-and-mod.scm"))
