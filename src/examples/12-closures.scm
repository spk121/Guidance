;;; Closures.
;;;
;;; `make-counter' returns a procedure that remembers `count' and
;;; `step' after `make-counter' itself has returned.  Two counters are
;;; made, each with a `count' of its own.
;;;
;;; This is hard for a debugger.  Pause inside the counter and see
;;; what is listed: the variables that a closure has kept from the
;;; procedure that made it are in the procedure object, and Guile
;;; records no names for them.

(define (make-counter step)
  (let ((count 0))
    (lambda ()
      (set! count (+ count step))
      (_break_)
      count)))

(define by-one (make-counter 1))
(define by-ten (make-counter 10))

(by-one)
(by-ten)
(by-one)
(display (list (by-one) (by-ten)))
(newline)
