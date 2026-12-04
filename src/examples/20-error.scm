;;; An error, several calls down.
;;;
;;; There is no _break_ here.  The last order has a quantity that is
;;; not a number, and the multiplication in `line-total' fails.
;;; Guidance enters error mode with the stack as it was at the fault:
;;; `line-total', called from the `loop' of `order-total'.  Choose a
;;; frame to see its variables, and find which order was the bad one,
;;; and what the total had come to.  Stop (Shift+F5) returns to the
;;; REPL.

(define (line-total line)
  (let ((quantity (cadr line))
        (price (caddr line)))
    (* quantity price)))

(define (order-total lines)
  (let loop ((lines lines)
             (total 0))
    (if (null? lines)
        total
        (loop (cdr lines)
              (+ total (line-total (car lines)))))))

(display (order-total '((pens 3 2) (paper 5 4) (ink "two" 9))))
(newline)
