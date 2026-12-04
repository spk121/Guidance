;;; Tail calls.
;;;
;;; A call that is the last thing a procedure does replaces its frame
;;; instead of adding one.  So at the pause in `finish' the stack does
;;; not show `start' or `middle', though they ran: only the top level
;;; is under it.  Compare 09-recursion.scm, where every call is kept.
;;;
;;; `countdown' loops a thousand times in the same way without the
;;; stack growing.

(define (finish value)
  (_break_)
  (* value 2))

(define (middle value)
  (finish (+ value 1)))

(define (start value)
  (middle (* value 10)))

(define (countdown n)
  (if (zero? n)
      'liftoff
      (countdown (- n 1))))

(display (start 4))
(newline)
(display (countdown 1000))
(newline)
