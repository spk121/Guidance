;;; let and let*.
;;;
;;; Local variables come into being one block at a time.  Step through
;;; `summary' by line (F10) and watch the variables appear: `low' and
;;; `high' together, then `range', then `middle', which let* allows to
;;; use the ones before it.  The inner `let' gives another `low' that
;;; hides the outer one until the block ends.

(define (summary numbers)
  (_break_)
  (let ((low (apply min numbers))
        (high (apply max numbers)))
    (let* ((range (- high low))
           (middle (+ low (/ range 2))))
      (let ((low (* low 100)))
        (format #t "low, in hundredths: ~a~%" low))
      (list low high range middle))))

(display (summary '(7 2 9 4)))
(newline)
