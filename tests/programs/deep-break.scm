;; Pauses 600 calls down, which is deeper than a backtrace shows, and
;; then 10 calls down, which is not.
(define (count-down n)
  (if (zero? n)
      (begin
        (_break_)
        0)
      (+ 1 (count-down (- n 1)))))

(count-down 600)
(count-down 10)
