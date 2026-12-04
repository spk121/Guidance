;;; A loop written as a named let.
;;;
;;; Scheme's usual loop: `loop' is a local procedure that calls itself
;;; with new values.  The _break_ is inside it, so the program pauses
;;; on every pass; press Run (F5) to go round again and watch `rest'
;;; shrink while `count' and `total' grow.

(define (count-and-sum numbers)
  (let loop ((rest numbers)
             (count 0)
             (total 0))
    (_break_)
    (if (null? rest)
        (list count total)
        (loop (cdr rest)
              (+ count 1)
              (+ total (car rest))))))

(display (count-and-sum '(10 20 30)))
(newline)
