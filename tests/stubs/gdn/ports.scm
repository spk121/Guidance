;;; Copyright 2026 Michael L. Gran <spk121@yahoo.com>
;;;
;;; This program is free software: you can redistribute it and/or modify
;;; it under the terms of the GNU General Public License as published by
;;; the Free Software Foundation, either version 3 of the License, or
;;; (at your option) any later version.

;;; A stand-in for the (gdn ports) module that Guidance defines in C.
;;; The prompt port collects the prompts the REPL shows.

(define-module (gdn ports)
  #:export (%gdn-input-port
            %gdn-output-port
            %gdn-error-port
            %gdn-prompt-port
            gdn-open-error-port
            prompts
            send-input))

;; The program's standard input is a pipe, so that it has nothing to
;; read until a test sends it something.
(define %input-pipe (pipe))
(define %gdn-input-port (car %input-pipe))

(define (send-input str)
  "Sends STR to the program's standard input."
  (display str (cdr %input-pipe))
  (force-output (cdr %input-pipe)))

;; Guidance opens a second error port to the Terminal for the program.
;; The tests' error port is a string port, which has no second.
(define (gdn-open-error-port) #f)

(define %gdn-output-port (current-output-port))
(define %gdn-error-port (current-error-port))

(define *prompts* '())
(define %gdn-prompt-port
  (make-soft-port
   (vector (lambda (c) (set! *prompts* (cons (string c) *prompts*)))
           (lambda (s) (set! *prompts* (cons s *prompts*)))
           #f #f #f)
   "w"))

(define (prompts)
  "All prompts shown so far, concatenated."
  (apply string-append (reverse *prompts*)))
