;;; cond and case.
;;;
;;; Which branch is taken?  Step through `grade' by line (F10) for
;;; each score and watch the tests being tried in turn, until one
;;; holds and its line runs.  `comment' does the same with `case',
;;; which jumps to its clause.

(define (grade score)
  (_break_)
  (cond
   ((not (number? score))
    'invalid)
   ((>= score 90)
    'a)
   ((>= score 75)
    'b)
   ((>= score 60)
    'c)
   (else
    'fail)))

(define (comment grade)
  (case grade
    ((a b) "well done")
    ((c) "a pass")
    ((fail) "try again")
    (else "not a score")))

(for-each (lambda (score)
            (let ((g (grade score)))
              (format #t "~a: ~a, ~a~%" score g (comment g))))
          '(95 78 40 "ten"))
