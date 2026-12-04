;;; Errors that the program handles itself.
;;;
;;; Not every error is a fault.  This program raises four and deals
;;; with each: with `catch', with `false-if-exception', with
;;; `with-exception-handler', and by throwing a key of its own.  A
;;; debugger must keep out of the way: Guidance should run this to the
;;; end without entering error mode, pausing only at the _break_.

(define (safe-divide n d)
  (catch 'numerical-overflow
    (lambda () (/ n d))
    (lambda (key . args)
      'infinity)))

(define (parse text)
  (or (false-if-exception (string->number text 10))
      0))

(define (first-item items)
  (with-exception-handler
      (lambda (exception) 'nothing)
    (lambda () (car items))
    #:unwind? #t))

(define (find-negative numbers)
  (catch 'found
    (lambda ()
      (for-each (lambda (n)
                  (when (negative? n)
                    (throw 'found n)))
                numbers)
      #f)
    (lambda (key n) n)))

(_break_)
(display (list (safe-divide 1 0)
               (parse "12")
               (first-item '())
               (find-negative '(3 1 -4 1 -5))))
(newline)
