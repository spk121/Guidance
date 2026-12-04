;;; Pattern matching with (ice-9 match).
;;;
;;; `match' takes a value apart and binds its pieces in one step.  The
;;; variables of a clause, such as `width' and `height', exist only in
;;; that clause.  `match' is a macro: the code that runs was written
;;; by its expansion, so see which lines the steps stop on, and which
;;; variables are listed beside the ones written here.

(use-modules (ice-9 match))

(define (area shape)
  (_break_)
  (match shape
    (('circle radius)
     (* 355/113 radius radius))
    (('rectangle width height)
     (* width height))
    (('square side)
     (* side side))
    ((name . _)
     (format #t "~a is not a shape I know~%" name)
     0)
    (_
     0)))

(for-each (lambda (shape)
            (format #t "~s -> ~a~%" shape (area shape)))
          '((rectangle 3 4) (circle 2) (square 5) (blob 1 2 3) 42))
