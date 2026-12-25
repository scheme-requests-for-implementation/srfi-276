(define (test-deprecated-constants)
  (test-group "deprecated constants"
    (test-assert (fl=? fl-e^2 fl-e-2))
    (test-assert (fl=? fl-e^pi/4 fl-e-pi/4))
    (test-assert (fl=? fl-e^euler fl-e-euler))
    (test-assert (fl=? fl-log10-e fl-1/log-10))
    (test-assert (fl=? fl-log2-e fl-1/log-2))))

(define (test-deprecated-predicates)
  (test-group "deprecated predicates"
    (test-assert (flnormalized? fl-least-normal))
    (test-assert (not (fldenormalized? fl-least-normal)))
    (test-assert (not (flnormalized? fl-least)))
    (test-assert (fldenormalized? fl-least))))

(define (test-fldiv-and-mod)
  (define (do-test x y result-q result-r)
    (let-values (((q r) (fldiv-and-mod x y)))
      (test-equal result-q q)
      (test-equal result-r r)))
  (test-group "fldiv-and-mod"
  (do-test 123.0 10.0 12.0 3.0)
  (do-test 123.0 -10.0 -12.0 3.0)
  (do-test -123.0 10.0 -13.0 7.0)
  (do-test -123.0 -10.0 13.0 7.0)))

(define (test-fldiv0-and-mod0)
  (define (do-test x y result-q result-r)
    (let-values (((q r) (fldiv0-and-mod0 x y)))
      (test-equal result-q q)
      (test-equal result-r r)))
  (test-group "fldiv0-and-mod0"
  (do-test 123.0 10.0 12.0 3.0)
  (do-test 123.0 -10.0 -12.0 3.0)
  (do-test -123.0 10.0 -12.0 -3.0)
  (do-test -123.0 -10.0 12.0 -3.0)))
