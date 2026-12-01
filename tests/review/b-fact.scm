(define (fact n)
  (if (= n 0)
      (begin
        (_break_)
        1)
      (* n (fact (- n 1)))))

(display (fact 3))
(newline)
