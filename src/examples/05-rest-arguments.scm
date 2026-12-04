;;; Rest arguments.
;;;
;;; A procedure that takes any number of arguments gets the extra ones
;;; as a list.  `average' has only a rest argument; `log-line' has one
;;; ordinary argument and then the rest.  See how each call is shown
;;; on the Backtrace page, and what `numbers' and `parts' hold.

(define (average . numbers)
  (_break_)
  (if (null? numbers)
      0
      (/ (apply + numbers) (length numbers))))

(define (log-line level . parts)
  (_break_)
  (format #t "[~a]" level)
  (for-each (lambda (part) (format #t " ~a" part)) parts)
  (newline))

(log-line 'info "average of none:" (average))
(log-line 'info "average of three:" (average 3 4 8))
(log-line 'warning)
