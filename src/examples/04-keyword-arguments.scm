;;; Keyword arguments.
;;;
;;; Arguments given by name, in any order, each with a default.  At
;;; the pause, the variables of `make-label' show what each keyword
;;; came to, whether it was given or not.

(define* (make-label text #:key (width 20) (fill #\.) (align 'left))
  (_break_)
  (let ((padding (make-string (max 0 (- width (string-length text)))
                              fill)))
    (if (eq? align 'left)
        (string-append text padding)
        (string-append padding text))))

(display (make-label "name"))
(newline)
(display (make-label "price" #:align 'right #:width 12))
(newline)
(display (make-label "total" #:fill #\- #:width 10))
(newline)
