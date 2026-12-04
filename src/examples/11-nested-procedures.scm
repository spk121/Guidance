;;; Procedures defined inside a procedure.
;;;
;;; `report' has two helpers of its own, made with inner defines.
;;; `indent' uses nothing from outside itself; `line' uses `width',
;;; an argument of the procedure around it.  Pause in `line' and look
;;; at the stack: the helper has a frame of its own under `report'.

(define (report title items width)
  (define (indent text)
    (string-append "  " text))
  (define (line text)
    (_break_)
    (let ((gap (max 1 (- width (string-length text)))))
      (string-append text (make-string gap #\space) "|")))
  (display (line title))
  (newline)
  (for-each (lambda (item)
              (display (line (indent item)))
              (newline))
            items))

(report "Fruit" '("apples" "pears") 12)
