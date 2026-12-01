(define (outer n)
  (define (inner k)
    (_break_)
    (* k 2))
  (define doubled (inner n))
  (+ doubled 1))

(display (outer 5))
(newline)
