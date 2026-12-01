(define (min-max lst)
  (values (apply min lst) (apply max lst)))

(define (span lst)
  (_break_)
  (call-with-values (lambda () (min-max lst))
    (lambda (lo hi)
      (- hi lo))))

(display (span '(3 9 4)))
(newline)
