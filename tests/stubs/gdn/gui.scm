;;; Copyright 2026 Michael L. Gran <spk121@yahoo.com>
;;;
;;; This program is free software: you can redistribute it and/or modify
;;; it under the terms of the GNU General Public License as published by
;;; the Free Software Foundation, either version 3 of the License, or
;;; (at your option) any later version.

;;; A stand-in for the (gdn gui) module that Guidance defines in C, so
;;; that (gdn repl) can be tested in plain Guile without GTK.
;;;
;;; Operator input comes from a script set with `set-input-script!'.
;;; Each element is either a list (ACTION DATA), or a procedure of no
;;; arguments that returns one; procedures are useful for checking
;;; state at that point.  What the REPL tells the GUI is recorded in an
;;; event log, read with `events'.

(define-module (gdn gui)
  #:use-module (gdn lib)
  #:use-module (ice-9 threads)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-43)
  #:export (gdn-get-user-input
            gdn-take-requests!
            gdn-take-interrupt-request!
            gdn-clear-interrupt-request!
            gdn-set-input-mode!
            gdn-add-peek!
            peeks
            gdn-update-backtrace!
            gdn-update-environments!
            gdn-update-traps!
            gdn-set-source-breakpoints!
            gdn-source-view-show-location
            gdn-update-threads!
            gdn-update-modules!
            gdn-set-module-procedures!
            gdn-set-module-traps!
            ;; Test controls
            set-input-script!
            push-request!
            request-stop!
            request-pause!
            module-procedures
            module-traps
            last-module-list
            events
            clear-events!
            last-backtrace))

(define *mutex* (make-mutex))
(define *script* '())
(define *requests* '())
(define *interrupt* #f)
(define *module-procedures* (make-hash-table))
(define *last-module-list* #f)

(define (last-module-list)
  "The module list most recently sent by the REPL."
  *last-module-list*)
(define *events* '())
(define *last-backtrace* #f)

(define (log! . event)
  (with-mutex *mutex* (set! *events* (cons event *events*))))

(define (events)
  "The event log, oldest first."
  (with-mutex *mutex* (reverse *events*)))

(define (clear-events!)
  (with-mutex *mutex* (set! *events* '())))

(define (last-backtrace)
  "The vector from gdn-get-backtrace for the most recent backtrace."
  *last-backtrace*)

(define (set-input-script! script)
  (set! *script* script))

(define (push-request! request)
  (with-mutex *mutex* (set! *requests* (append *requests* (list request)))))

(define (request-stop!)
  (set! *interrupt* 'stop))

(define (request-pause!)
  (set! *interrupt* 'pause))

(define (module-procedures name)
  "The procedure list most recently sent for the module NAME."
  (hash-ref *module-procedures* name))

;; Primitives used by (gdn repl)

(define (gdn-get-user-input lisp)
  (when (null? *script*)
    (error "The input script ran out while the REPL wanted input"
           (events)))
  (let* ((item (car *script*))
         (input (if (procedure? item) (item) item)))
    (set! *script* (cdr *script*))
    ;; A test may send what is not an input at all.
    (log! 'input (if (pair? input) (car input) input))
    input))

(define (gdn-take-requests! lisp)
  (with-mutex *mutex*
    (let ((requests *requests*))
      (set! *requests* '())
      requests)))

(define (gdn-take-interrupt-request! lisp)
  (let ((requested *interrupt*))
    (set! *interrupt* #f)
    requested))

(define (gdn-clear-interrupt-request! lisp)
  (set! *interrupt* #f))

(define *peeks* '())

(define (peeks)
  "The entries logged on the Peek page, oldest first."
  (reverse *peeks*))

(define (gdn-add-peek! window text)
  (unless (string? text)
    (error "Malformed peek" text))
  (set! *peeks* (cons text *peeks*)))

(define (gdn-set-input-mode! window mode)
  (log! 'mode mode))

;; The last element of a backtrace may be #(N), in place of the N
;; frames that it leaves out.
(define (omitted-notice? backtrace i)
  (let ((entry (vector-ref backtrace i)))
    (and (positive? i)
         (= i (1- (vector-length backtrace)))
         (vector? entry)
         (= 1 (vector-length entry))
         (exact-integer? (vector-ref entry 0))
         (positive? (vector-ref entry 0)))))

(define* (gdn-update-backtrace! view frames #:optional top-frame?)
  (let ((backtrace (gdn-get-backtrace frames top-frame?)))
    ;; Check the shape that the C side asserts.
    (vector-for-each
     (lambda (i entry)
       (unless (or (omitted-notice? backtrace i)
                   (and (vector? entry)
                    (= 6 (vector-length entry))
                    (string? (vector-ref entry 0))
                    (string? (vector-ref entry 1))
                    (integer? (vector-ref entry 2))
                    (integer? (vector-ref entry 3))
                    (integer? (vector-ref entry 4))
                    (vector? (vector-ref entry 5))))
         (error "Malformed backtrace entry" entry)))
     backtrace)
    (set! *last-backtrace* backtrace)
    (log! 'backtrace (vector-length backtrace))))

(define (gdn-update-environments! view entries)
  (unless (vector? entries)
    (error "Malformed environment" entries)))

(define (gdn-update-traps! view traps)
  (log! 'traps (length traps)))

(define (gdn-source-view-show-location view file line column)
  (unless (and (string? file) (integer? line) (integer? column))
    (error "Malformed source location" file line column))
  (log! 'source file line))

(define (gdn-set-source-breakpoints! view breakpoints)
  (for-each (lambda (bp)
              (unless (and (vector? bp) (= 4 (vector-length bp))
                           (integer? (vector-ref bp 0))
                           (string? (vector-ref bp 1))
                           (integer? (vector-ref bp 2))
                           (boolean? (vector-ref bp 3)))
                (error "Malformed source breakpoint" bp)))
            breakpoints)
  (log! 'source-breakpoints breakpoints))

(define (gdn-update-threads! view rows)
  (unless (and (vector? rows)
               (every (lambda (row)
                        (and (vector? row) (= 3 (vector-length row))
                             (every string? (vector->list row))))
                      (vector->list rows)))
    (error "Malformed thread rows" rows))
  (log! 'threads rows))

(define (gdn-update-modules! view modules)
  (vector-for-each
   (lambda (i entry)
     (unless (and (vector? entry) (= 2 (vector-length entry))
                  (string? (vector-ref entry 0))
                  (string? (vector-ref entry 1)))
       (error "Malformed module entry" entry)))
   modules)
  (set! *last-module-list* modules)
  (log! 'modules (vector-length modules)))

(define (gdn-set-module-procedures! view name procedures)
  (vector-for-each
   (lambda (i entry)
     (unless (and (vector? entry) (= 4 (vector-length entry))
                  (string? (vector-ref entry 0))
                  (string? (vector-ref entry 1))
                  (integer? (vector-ref entry 2))
                  (boolean? (vector-ref entry 3)))
       (error "Malformed procedure entry" entry)))
   procedures)
  (hash-set! *module-procedures* name procedures)
  (log! 'module-procedures name))

;; The procedures with a trap, as last sent: a list of (MODULE NAME).
(define *module-traps* '())

(define (module-traps)
  (with-mutex *mutex* *module-traps*))

(define (gdn-set-module-traps! view traps)
  (unless (and (vector? traps)
               (every (lambda (entry)
                        (and (vector? entry) (= 2 (vector-length entry))
                             (string? (vector-ref entry 0))
                             (string? (vector-ref entry 1))))
                      (vector->list traps)))
    (error "Malformed module traps" traps))
  (with-mutex *mutex*
    (set! *module-traps* (map vector->list (vector->list traps)))))
