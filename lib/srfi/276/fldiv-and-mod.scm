;;; (fldiv-and-mod x y)
;;; x = qy + r,
;;; 0 <= r < |y|
;;;
;;; Two cases:
;;; y > 0. We have
;;; floor(x/y) <= x/y
;;; floor(x/y)*y <= x
;;; r = x - floor(x/y)*y >= 0
;;;
;;; y < 0. We have
;;; x/y <= ceil(x/y)
;;; x >= ceil(x/y)*y
;;; r = x - ceil(x/y)*y >= 0
(define (fldiv-and-mod x y)
  (if (flnegative? y)
      (let ((q (flceiling (fl/ x y))))
        (values q (fl- x (fl* q y))))
      (let ((q (flfloor (fl/ x y))))
        (values q (fl- x (fl* q y))))))
(define (fldiv x y)
  (call-with-values (lambda () (fldiv-and-mod x y))
    (lambda (q r) q)))
(define (flmod x y)
  (call-with-values (lambda () (fldiv-and-mod x y))
    (lambda (q r) r)))

(define (fldiv0-and-mod0 x y)
  (call-with-values (lambda () (fldiv-and-mod x y))
    (lambda (q r)
      (let ((ay (flabs y)))
        (if (fl<? r (fl/ ay 2.0))
            (values q r)
            (values (fl+ q (flcopysign 1.0 y))
                    (fl- r ay)))))))
(define (fldiv0 x y)
  (call-with-values (lambda () (fldiv0-and-mod0 x y))
    (lambda (q r) q)))
(define (flmod0 x y)
  (call-with-values (lambda () (fldiv0-and-mod0 x y))
    (lambda (q r) r)))
