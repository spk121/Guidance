;;; Values of many kinds.
;;;
;;; Nothing happens here but the making of values, so that they can be
;;; looked at.  At the pause, the variables of `main' hold a string
;;; with characters beyond ASCII, a character, numbers of each kind, a
;;; symbol, a keyword, a nested list, an association list, a vector, a
;;; hash table, a procedure, and a list that goes round in a circle.
;;; See how each is shown, and try expressions on them: (assq-ref
;;; prices 'pear), (hash-ref ages "Ada"), (vector-ref grid 1).

(define (main)
  (let* ((text "naïve café, 日本語")
         (letter #\λ)
         (whole 42)
         (fraction 2/3)
         (real 3.14159)
         (big (expt 2 100))
         (name 'a-symbol)
         (option #:verbose)
         (nested '(1 (2 (3 (4)))))
         (prices '((apple . 0.5) (pear . 0.75)))
         (grid (vector (vector 1 2) (vector 3 4)))
         (ages (make-hash-table))
         (double (lambda (x) (* 2 x)))
         (circle (list 1 2 3)))
    (hash-set! ages "Ada" 36)
    (hash-set! ages "Alan" 41)
    (set-cdr! (cddr circle) circle)
    (_break_)
    (list (string-length text) whole (double whole)
          (hash-count (const #t) ages))))

(display (main))
(newline)
