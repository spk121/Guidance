;;; A very deep stack.
;;;
;;; `count-down' calls itself a thousand times, and none of the calls
;;; is a tail call, since each has an addition still to do when the
;;; next returns.  The pause is at the bottom, with all thousand
;;; frames waiting.  This is a test of the debugger more than of the
;;; language: the Backtrace page has to list the frames without growing
;;; past the window, and the memory that it takes to do so should be
;;; modest, and be given back when the program has ended.  The page
;;; shows the innermost 500 frames and no more, so the list ends at
;;; the frame where `n' is 499, and a line that says how many frames
;;; are not shown.

(define depth 1000)

(define (count-down n)
  (if (zero? n)
      (begin
        (_break_)
        0)
      (+ 1 (count-down (- n 1)))))

(display (count-down depth))
(newline)
