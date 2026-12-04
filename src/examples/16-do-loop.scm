;;; do and while.
;;;
;;; Loops with a counter.  `do' makes its variables anew on each pass;
;;; `while' has none, and the loop below it changes `n' with set!.
;;; Step through a few passes of each by line (F10).  A breakpoint on
;;; the line of the `vector-set!', set by a click in the margin of the
;;; Source page, pauses once on each pass.

(define (squares count)
  (let ((result (make-vector count 0)))
    (_break_)
    (do ((i 0 (+ i 1)))
        ((= i count) result)
      (vector-set! result i (* i i)))))

(define (halvings n)
  (let ((steps 0))
    (while (> n 1)
      (set! n (quotient n 2))
      (set! steps (+ steps 1)))
    steps))

(display (squares 5))
(newline)
(display (halvings 100))
(newline)
