;;; Multiple values.
;;;
;;; A procedure can return more than one value.  `divide' returns two,
;;; which `call-with-values', `receive' and `let-values' each take
;;; apart in their own way.  Pause in `divide' and Step Out
;;; (Shift+F11): the Terminal says what was returned, both values.

(use-modules (ice-9 receive)
             (srfi srfi-11))

(define (divide n d)
  (_break_)
  (values (quotient n d) (remainder n d)))

(define (show n d)
  (call-with-values (lambda () (divide n d))
    (lambda (q r)
      (format #t "~a / ~a = ~a remainder ~a~%" n d q r))))

(define (check n d)
  (receive (q r) (divide n d)
    (= n (+ (* q d) r))))

(define (digits n)
  (let-values (((tens ones) (divide n 10)))
    (list tens ones)))

(show 17 5)
(display (check 17 5))
(newline)
(display (digits 42))
(newline)
