(use-modules (srfi srfi-9))
(define-record-type point
  (make-point x y)
  point?
  (x point-x)
  (y point-y set-point-y!))

(define (shift p dy)
  (_break_)
  (set-point-y! p (+ (point-y p) dy))
  p)
(display (point-y (shift (make-point 1 2) 10)))
(newline)
