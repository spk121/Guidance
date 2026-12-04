;;; Optional arguments.
;;;
;;; A procedure made with define* can leave arguments out.  The one
;;; here is called three times: with no optional argument, with one,
;;; and with both.  At each pause, see which of `greeting' and `mark'
;;; were given and which have their defaults.

(define* (greet name #:optional (greeting "Hello") (mark "."))
  (_break_)
  (string-append greeting ", " name mark))

(display (greet "Ada"))
(newline)
(display (greet "Ada" "Good morning"))
(newline)
(display (greet "Ada" "Welcome" "!"))
(newline)
