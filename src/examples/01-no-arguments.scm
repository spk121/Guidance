;;; Procedures without arguments.
;;;
;;; The simplest thing to step through: three procedures that take
;;; nothing and call one another.  Pause at the _break_, then try Step
;;; Over (F10), Step Into (F11) and Step Out (Shift+F11), and watch
;;; the Backtrace page grow and shrink.

(define (greet)
  (display "hello")
  (newline))

(define (greet-twice)
  (greet)
  (greet))

(define (main)
  (_break_)
  (greet-twice)
  (display "done")
  (newline))

(main)
