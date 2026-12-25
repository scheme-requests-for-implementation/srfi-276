; SPDX-FileCopyrightText: 2026 Peter McGoron
; SPDX-License-Identifier: MIT
(define (test-fllog-like fllog name of-125)
  (test-group name
    (test-values (fllog +inf.0) '(+inf.0))
    (test-assert "(fllog* +0.0)"
      (true-and-raises 'divide-by-zero
        (test-values (fllog +0.0) '(-inf.0))))
    (test-assert "(fllog* -0.0)"
      (true-and-raises 'divide-by-zero
        (test-values (fllog -0.0) '(-inf.0))))
    (test-approximate "(fllog* 125.0)"
                      (fllog 125.0)
                      of-125
                      1e-10)
    (test-assert "(fllog* -0.1)"
      (true-and-raises 'invalid-operation
        (flnan? (fllog -0.1))))))

(define (test-fllog)
  (test-fllog-like fllog "fllog" 4.8283137373023015))
(define (test-fllog2)
  (test-fllog-like fllog2 "fllog2" 6.965784284662088))
(define (test-fllog10)
  (test-fllog-like fllog10 "fllog10" 2.0969100130080562))

;;; TODO: special case for fllog1+
(define (test-fllog+1-like fllog+1 name)
  (test-group name
    (test-values (fllog+1 +inf.0) '(+inf.0))
    (test-values (fllog+1 -1.0) '(-inf.0))
    (test-assert (flnan? (fllog -1.1)))))

(define (test-fllog+1)
  (test-fllog+1-like fllog+1 "fllog+1"))
(define (test-fllog2+1)
  (test-fllog+1-like fllog2+1 "fllog2+1"))
(define (test-fllog10+1)
  (test-fllog+1-like fllog10+1 "fllog10+1"))
