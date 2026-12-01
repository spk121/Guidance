(define (sum-to n)
  (let loop ((i 1) (acc 0))
    (if (> i n)
        acc
        (begin
          (_pk_ 'i i 'acc acc)
          (loop (+ i 1) (+ acc i))))))

(_break_)
(display (sum-to 3))
(newline)
