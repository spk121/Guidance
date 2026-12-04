;;; letrec.
;;;
;;; Two local procedures that call each other.  Neither exists outside
;;; `parity'.  Step Into (F11) follows the calls back and forth
;;; between `even?' and `odd?'; they are tail calls, so the stack does
;;; not grow as `n' counts down.

(define (parity n)
  (letrec ((even? (lambda (n)
                    (if (zero? n)
                        'even
                        (odd? (- n 1)))))
           (odd? (lambda (n)
                   (if (zero? n)
                       'odd
                       (even? (- n 1))))))
    (_break_)
    (even? n)))

(display (parity 5))
(newline)
