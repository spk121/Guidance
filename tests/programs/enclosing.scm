;; Variables that a procedure takes from the procedures around it.
(define-syntax-rule (add-to! place amount)
  (set! place (+ place amount)))

(define (make-account owner balance)
  (define (deposit amount)
    (add-to! balance amount)
    (_break_)
    balance)
  (lambda (amount)
    (let ((note (string-append "for " owner)))
      (_break_)
      (deposit amount))))

(define account (make-account "Ann" 100))
(display (account 5))
(newline)
