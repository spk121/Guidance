;;; Records.
;;;
;;; A record type with a constructor, accessors and a setter.  At the
;;; pause, `p' is shown as Guile writes a record, with its fields; an
;;; expression such as (point-x p) reads one.  Stepping over the
;;; accessors and the setter should go line by line through `move!'.
;;;
;;; A record is the program's own object, so (set-point-x! p 100)
;;; entered at the pause does change the program.

(use-modules (srfi srfi-9))

(define-record-type point
  (make-point x y)
  point?
  (x point-x set-point-x!)
  (y point-y set-point-y!))

(define (move! p dx dy)
  (_break_)
  (set-point-x! p (+ (point-x p) dx))
  (set-point-y! p (+ (point-y p) dy))
  p)

(define (distance-from-origin p)
  (sqrt (+ (* (point-x p) (point-x p))
           (* (point-y p) (point-y p)))))

(define corner (make-point 1 2))
(move! corner 2 2)
(display (distance-from-origin corner))
(newline)
