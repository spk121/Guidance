;;; Variables that are assigned to.
;;;
;;; `balance' and `history' are changed with set! as the program goes.
;;; The compiler keeps such a variable in a box of its own, which is
;;; another thing that is hard for a debugger: see which of the
;;; variables of `account' are listed at each pause, and what an
;;; expression such as balance gives.
;;;
;;; `rate' is a top-level variable, also assigned to.  That one an
;;; expression can change for the program: try (set! rate 2) at the
;;; first pause.

(define rate 1)

(define (account deposits)
  (let ((balance 0)
        (history '()))
    (for-each (lambda (deposit)
                (set! balance (+ balance (* rate deposit)))
                (set! history (cons balance history))
                (_break_)
                balance)
              deposits)
    (list balance (reverse history))))

(display (account '(100 50 25)))
(newline)
