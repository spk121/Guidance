;;; Procedures given to procedures.
;;;
;;; The lambdas here are called by `map', `filter' and `fold', which
;;; belong to Guile's libraries.  Pause in one and look at the stack:
;;; between the lambda and `totals' are frames of the library, or none
;;; if the library's code was a tail call.  Step Into (F11) on the
;;; line of the `map' goes into the lambda, not into `map' itself,
;;; since stepping passes over Guile's own files.

(use-modules (srfi srfi-1))

(define (totals orders)
  (let* ((amounts (map (lambda (order)
                         (_break_)
                         (* (cadr order) (caddr order)))
                       orders))
         (large (filter (lambda (amount) (> amount 10))
                        amounts))
         (sum (fold (lambda (amount so-far)
                      (+ amount so-far))
                    0
                    large)))
    (list amounts large sum)))

(display (totals '((pens 3 2) (paper 5 4) (ink 2 9))))
(newline)
