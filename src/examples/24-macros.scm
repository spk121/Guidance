;;; Macros.
;;;
;;; `larger-doubled' and `unless-zero' are macros of the program's
;;; own: by the time the program runs they are gone, and what is left
;;; is the code they wrote.  Step through `main' by line (F10) and see
;;; which lines the steps stop on, here and in the definitions above.
;;;
;;; The macro has a variable called `tmp', and so has `main'.  They
;;; are two variables, and Scheme keeps them apart; see what the
;;; debugger calls them.

(define-syntax-rule (larger-doubled a b)
  (let ((tmp (max a b)))
    (* 2 tmp)))

(define-syntax unless-zero
  (syntax-rules ()
    ((_ value body ...)
     (if (zero? value)
         'skipped
         (begin body ...)))))

(define (main)
  (let ((tmp 1)
        (other 5))
    (_break_)
    (let ((result (larger-doubled tmp other)))
      (display (list tmp other result))
      (newline)
      (unless-zero result
        (display "the result is not zero")
        (newline))
      (unless-zero 0
        (display "never shown")
        (newline)))))

(main)
