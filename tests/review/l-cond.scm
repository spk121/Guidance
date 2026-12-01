(define (classify n)
  (_break_)
  (cond
   ((< n 0)
    'negative)
   ((= n 0)
    'zero)
   (else
    'positive)))

(display (list (classify -1) (classify 0) (classify 7)))
(newline)
