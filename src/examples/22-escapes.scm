;;; Leaving early, and what runs on the way out.
;;;
;;; `search' leaves a loop in the middle through a continuation, and
;;; `dynamic-wind' says what must run on the way in and on the way
;;; out, however the middle is left.  Step Over (F10) from the pause
;;; and follow the order: "open", the search, "close", though the
;;; search never returned in the ordinary way.

(define (search wanted items)
  (call-with-current-continuation
   (lambda (return)
     (for-each (lambda (item)
                 (when (equal? item wanted)
                   (return item)))
               items)
     #f)))

(define (with-log thunk)
  (dynamic-wind
    (lambda () (display "open") (newline))
    thunk
    (lambda () (display "close") (newline))))

(define (main)
  (_break_)
  (let ((found (with-log
                (lambda ()
                  (search 'pear '(apple pear plum))))))
    (display found)
    (newline)))

(main)
