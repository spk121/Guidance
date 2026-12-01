(define (safe-div a b)
  (catch 'numerical-overflow
    (lambda () (/ a b))
    (lambda (key . args) 'infinity)))

(define (go)
  (_break_)
  (display (safe-div 6 3))
  (display (safe-div 1 0))
  (newline)
  (vector-ref (vector 1 2) 5))
(go)
