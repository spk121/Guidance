(define* (greet name #:optional (greeting "Hello") #:key (punct "!") #:rest more)
  (_break_)
  (string-append greeting ", " name punct))

(display (greet "Ann"))
(newline)
(display (greet "Bob" "Hi" #:punct "?"))
(newline)
