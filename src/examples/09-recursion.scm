;;; Recursion that is not a tail call.
;;;
;;; Each call of `factorial' waits for the next before it multiplies,
;;; so every call keeps its frame.  The pause is at the bottom, when
;;; `n' has reached 0: the Backtrace page shows one frame for each
;;; value of `n'.  Choose a frame to see its `n', then Step Out
;;; (Shift+F11) repeatedly and watch the values come back up.

(define (factorial n)
  (if (zero? n)
      (begin
        (_break_)
        1)
      (* n (factorial (- n 1)))))

(display (factorial 5))
(newline)
