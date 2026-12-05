;; A deep stack in which every other frame is `map', of Guile's
;; library, so that a library's frame is the last that a backtrace
;; has room for.
(define (count-down n)
  (if (zero? n)
      (begin
        (_break_)
        0)
      (+ 1 (car (map count-down (list (- n 1)))))))

(display (count-down 400))
(newline)
