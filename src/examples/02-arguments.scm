;;; Procedures with arguments.
;;;
;;; Each frame on the Backtrace page shows its call with the values of
;;; its arguments, and lists them as "argument" in the variables.
;;; Arguments of several kinds are passed here: a number, a string, a
;;; symbol, a list.  At the pause, enter an expression such as
;;; (* width height) to use them.

(define (area width height)
  (_break_)
  (* width height))

(define (describe name shape sizes)
  (let ((a (area (car sizes) (cadr sizes))))
    (format #t "~a is a ~a of area ~a~%" name shape a)
    a))

(describe "the table" 'rectangle '(3 4))
