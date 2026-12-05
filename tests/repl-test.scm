;;; Copyright 2026 Michael L. Gran <spk121@yahoo.com>
;;;
;;; This program is free software: you can redistribute it and/or modify
;;; it under the terms of the GNU General Public License as published by
;;; the Free Software Foundation, either version 3 of the License, or
;;; (at your option) any later version.

;;; Tests of the Guidance REPL and debugger core, (gdn repl), run in
;;; plain Guile with the GUI replaced by the stubs in tests/stubs.
;;;
;;; Run with the debug VM engine, as Guidance does, e.g.
;;;   guile --debug -L src -L tests/stubs tests/repl-test.scm

(use-modules (gdn repl)
             (gdn lib)
             (gdn gui)
             (gdn ports)
             (ice-9 threads)
             (system vm trap-state)
             (srfi srfi-1)
             (ice-9 format))

;; Guidance runs programs in a module that is not declarative, which
;; changes how they are compiled.  Do the same here.
(set-module-declarative?! (current-module) #f)

(define *test-dir* (dirname (current-filename)))
(define (program name)
  (string-append *test-dir* "/programs/" name))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Test helpers

(define *failures* 0)
(define *current-test* "")

(define (check description ok?)
  (cond
   (*in-known-failure*
    ;; See define-known-failure.
    (format #t "  ~a ~a~%" (if ok? "pass" "XFAIL") description)
    (unless ok?
      (set! *failed-checks* (1+ *failed-checks*))))
   (else
    (format #t "  ~a ~a~%" (if ok? "PASS" "FAIL") description)
    (unless ok?
      (set! *failures* (1+ *failures*))))))

(define-syntax-rule (define-test name body ...)
  (begin
    (set! *current-test* name)
    (format #t "~a~%" name)
    (catch #t
      (lambda () body ...)
      (lambda (key . args)
        (check (format #f "no unexpected exception (~a ~s)" key args) #f)))))

;; Known failures.
;;
;; A test of a fault that is known and not yet fixed, with the item of
;; PLAN.md that describes it.  It is run like any other test, but its
;; failing checks are reported as XFAIL and do not fail the run.  Once
;; the fault is fixed every check passes, which is reported as XPASS
;; and does fail the run: the test should then become a define-test.
(define *in-known-failure* #f)
(define *failed-checks* 0)
(define *known-failures* 0)

(define (run-known-failure name plan-item intermittent? thunk)
  (set! *current-test* name)
  (format #t "~a~%  (known failure~a; PLAN.md: ~a)~%" name
          (if intermittent? ", intermittent" "") plan-item)
  (set! *in-known-failure* #t)
  (set! *failed-checks* 0)
  (catch #t
    thunk
    (lambda (key . args)
      (check (format #f "no unexpected exception (~a ~s)" key args) #f)))
  (set! *in-known-failure* #f)
  (cond
   ((positive? *failed-checks*)
    (set! *known-failures* (1+ *known-failures*)))
   (intermittent?
    (format #t "  every check passed this time~%"))
   (else
    (format #t "  XPASS every check passed: make this a define-test~%")
    (set! *failures* (1+ *failures*)))))

(define-syntax-rule (define-known-failure name plan-item body ...)
  (run-known-failure name plan-item #f (lambda () body ...)))

;; A known failure that does not show every time.  That it passes is
;; then no news, and does not fail the run.  When the fault is fixed,
;; this has to be made a define-test by hand.
(define-syntax-rule (define-intermittent-failure name plan-item body ...)
  (run-known-failure name plan-item #t (lambda () body ...)))

(define *output* "")
(define *events* '())

(define (run-repl script . program-args)
  "Runs the REPL with the operator input in SCRIPT, as if Guidance had
been started with PROGRAM-ARGS.  Returns the REPL's status, and sets
*output* and *events*."
  (set-program-arguments (cons "guidance" program-args))
  ;; Traps belong to the thread, so remove those of earlier tests.
  (for-each delete-trap! (list-traps))
  (clear-events!)
  (set-input-script! script)
  (let ((status #f)
        (port (open-output-string)))
    (dynamic-wind
      (lambda () #t)
      (lambda ()
        (parameterize ((current-output-port port)
                       (current-error-port port))
          (set! status (gdn-top-repl))))
      (lambda ()
        (set! *output* (get-output-string port))
        (set! *events* (events))
        (format #t "  --- output ---~%~a  --------------~%" *output*)))
    status))

(define (output-contains? str)
  (and (string-contains *output* str) #t))

(define (output-order? . strs)
  "True if the strings appear in the output in this order."
  (let loop ((strs strs) (start 0))
    (cond
     ((null? strs) #t)
     ((string-contains *output* (car strs) start)
      => (lambda (i) (loop (cdr strs) (+ i (string-length (car strs))))))
     (else #f))))

(define (modes)
  "The sequence of modes reported to the GUI."
  (filter-map (lambda (e) (and (eq? (car e) 'mode) (cadr e))) *events*))

(define (count-occurrences str)
  "How many times STR appears in the output."
  (let loop ((start 0) (n 0))
    (let ((i (string-contains *output* str start)))
      (if i
          (loop (+ i (string-length str)) (1+ n))
          n))))

(define (count-pauses)
  "How many times the program paused in trap mode."
  (count (lambda (mode) (eq? mode 'trap)) (modes)))

(define (top-frame)
  "The innermost entry of the most recent backtrace, or #f."
  (let ((bt (last-backtrace)))
    (and bt (> (vector-length bt) 0) (vector-ref bt 0))))

(define (top-frame-call) (and=> (top-frame) (lambda (f) (vector-ref f 0))))
(define (top-frame-file) (and=> (top-frame) (lambda (f) (vector-ref f 1))))
(define (top-frame-line) (and=> (top-frame) (lambda (f) (vector-ref f 2))))
(define (top-frame-binding name)
  "The printed value of the binding NAME in the innermost frame."
  (and=> (top-frame)
         (lambda (f)
           (any (lambda (b) (and (string=? (vector-ref b 0) name)
                                 (vector-ref b 3)))
                (vector->list (vector-ref f 5))))))

(define (top-frame-binding-names)
  "The names of the bindings in the innermost frame."
  (and=> (top-frame)
         (lambda (f)
           (map (lambda (b) (vector-ref b 0))
                (vector->list (vector-ref f 5))))))

(define (checkpoint description pred input)
  "A script element that checks PRED when reached, then sends INPUT."
  (lambda ()
    (check description (pred))
    input))

(define *repl-thread* (current-thread))

(define (after-delay seconds thunk)
  "Runs THUNK in another thread after SECONDS, then runs gdn-async-poll
in the REPL thread, as the GUI does while a program runs."
  (call-with-new-thread
   (lambda ()
     (usleep (inexact->exact (round (* seconds 1000000))))
     (thunk)
     (system-async-mark gdn-async-poll *repl-thread*))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Tests

(define-test "eval: values, definitions, and errors in expressions"
  (let ((status
         (run-repl
          (list '(eval "(+ 1 2)")
                '(eval "(define x 10)")
                '(eval "(values (* x 2) 'two)")
                '(eval "(if)")
                '(eval "(+ 1")
                '(quit 7)))))
    (check "quit returns its status" (eqv? status 7))
    (check "prints the welcome" (output-contains? "Welcome to Guidance"))
    (check "the welcome names _break_ and _pk_"
           (output-order? "Welcome to Guidance" "(_break_) pauses it"
                          "(_pk_ value ...) logs values on the Peek page"))
    (check "the welcome says once what an expression can change"
           (and (output-order? "Welcome to Guidance"
                               ";; While the program is paused"
                               "copies of the local variables"
                               ";; Assigning to one with set!")
                (= 1 (count-occurrences ";; While the program is paused"))))
    (check "prints a value" (output-contains? "→ 3"))
    (check "definitions persist and multiple values print"
           (output-order? "→ 20" "→ two"))
    (check "syntax and read errors do not enter error mode"
           (not (memq 'error (modes))))
    (check "shows the repl prompt" (string-contains (prompts) "repl>"))))

(define-test "eval: an expression can be entered over several lines"
  (run-repl
   (list '(eval "(define (twice x)")
         '(eval "  (* 2 x))")
         '(eval "(twice 21)")
         '(eval "(string-length \"one")
         '(eval "two\")")
         '(eval "(+ 1")
         '(run #f)
         '(quit 0)))
  (check "an unfinished line asks for more"
         (string-contains (prompts) "..."))
  (check "a definition over two lines works" (output-contains? "→ 42"))
  (check "a string can go on to the next line" (output-contains? "→ 7"))
  (check "another action abandons the unfinished expression"
         (output-order? "The unfinished expression was abandoned."
                        "No program was given"))
  (check "no read errors" (not (output-contains? "end of input"))))

(define-test "eval: a slip in an expression is reported, without error mode"
  (run-repl
   (list '(eval "(car 5)")
         '(eval "no-such-name")
         '(eval "(error \"said so\")")
         '(eval "(define unlucky (vector-ref (vector) 3))")
         '(eval "(+ 40 2)")
         '(quit 0)))
  (check "each error is reported"
         (output-order? "Wrong type" "Unbound variable: no-such-name"
                        "said so" "out of range" "→ 42"))
  (check "an unbound name is reported once, with no warning before it"
         (and (= 1 (count-occurrences "no-such-name"))
              (not (output-contains? "possibly unbound"))))
  (check "error mode is not entered" (not (memq 'error (modes))))
  (check "nor announced" (not (output-contains? "Entering error mode"))))

(define-test "eval: define* and its kin are definitions"
  (run-repl
   (list '(eval "(define* (scaled x #:optional (by 2)) (* x by))")
         '(eval "(define-once only-once 5)")
         '(eval "(list (scaled 4) (scaled 4 10) only-once)")
         '(quit 0)))
  (check "they are made at the top level, and can be used"
         (output-contains? "→ (8 40 5)"))
  (check "with no complaint" (not (output-contains? "syntax-error"))))

(define-test "eval: a definition still warns of an unbound variable"
  (run-repl
   (list '(eval "(define (calls-nothing) (no-such-helper 1))")
         '(eval "(+ 40 2)")
         '(quit 0)))
  (check "the warning is shown"
         (output-contains? "possibly unbound variable `no-such-helper'"))
  (check "and the session goes on" (output-contains? "→ 42")))

(define-test "eval: an error in a procedure, called other than last, enters error mode"
  ;; See the next test for a call that is the whole expression.
  (run-repl
   (list '(eval "(define (first-of x) (car x))")
         '(eval "(list (first-of 5))")
         '(stop #f)
         '(eval "(define unluckier (first-of 6))")
         '(stop #f)
         '(quit 0)))
  (check "error mode is entered both times"
         (equal? (count-occurrences "Entering error mode") 2)))

(define-test "eval: an error in a procedure enters error mode until Stop"
  (run-repl
   (list '(eval "(define (first-of x) (car x))")
         '(eval "(first-of 5)")
         (checkpoint "backtrace is shown on error"
                     (lambda () (last-backtrace))
                     '(eval "(* 6 7)"))
         '(stop #f)
         '(eval "(+ 1 1)")
         '(quit 0)))
  (check "reports the error" (output-contains? "Wrong type"))
  (check "evaluates in error mode" (output-contains? "→ 42"))
  (check "stop returns to the REPL"
         (output-order? "Stopped." "→ 2"))
  (check "the notice about variables is given again on entering error mode"
         (and (= 2 (count-occurrences ";; While the program is paused"))
              (output-order? "Entering error mode"
                             ";; While the program is paused"
                             "→ 42" "Stopped." "→ 2")))
  (check "modes go run and repl for the definition, then run, error, repl"
         (equal? (take (modes) 6) '(repl run repl run error repl))))

(define-test "run: error in a program shows the program's frames"
  (run-repl
   (list '(run #f)
         (checkpoint "innermost frame is (inner 5)"
                     (lambda () (equal? (top-frame-call) "(inner\n  5)"))
                     '(stop #f))
         '(quit 0))
   (program "error.scm"))
  (check "innermost frame is at error.scm line 2"
         (and (equal? (top-frame-line) 2)
              (string-suffix? "error.scm" (top-frame-file))))
  (check "backtrace has the program's frames, not Guile's"
         (let ((bt (last-backtrace)))
           (and (>= (vector-length bt) 2)
                (string-prefix? "(outer" (vector-ref (vector-ref bt 1) 0)))))
  (check "argument value is shown" (equal? (top-frame-binding "x") "5"))
  (check "the outermost frame is shown as the top level"
         (let ((bt (last-backtrace)))
           (equal? (vector-ref (vector-ref bt (1- (vector-length bt))) 0)
                   "(top level)")))
  (check "the program stops at the error"
         (not (output-contains? "not reached"))))

(define-test "run: _break_ pauses, then step and continue"
  (run-repl
   (list '(run #f)
         (checkpoint "break pauses at the call to _break_ (line 6)"
                     (lambda () (equal? (top-frame-line) 6))
                     '(step #f))
         (checkpoint "step goes to line 7"
                     (lambda () (equal? (top-frame-line) 7))
                     '(step #f))
         (checkpoint "step goes to line 8"
                     (lambda () (equal? (top-frame-line) 8))
                     '(run #f))
         '(quit 0))
   (program "break.scm"))
  (check "output before and after the break"
         (output-order? "one" "two" "Break at break.scm:6" "three" "four"))
  (check "backtrace shows only the program's frames"
         (let ((bt (vector->list (last-backtrace))))
           (and (pair? bt)
                (every (lambda (f) (string-suffix? "break.scm" (vector-ref f 1)))
                       bt))))
  (check "enters trap mode" (memq 'trap (modes)))
  (check "shows the break prompt" (string-contains (prompts) "break>"))
  (check "returns to the repl afterwards" (eq? (last (modes)) 'repl)))

(define-test "eval: _break_ entered at the prompt does nothing"
  (run-repl
   (list '(eval "(_break_)")
         '(eval "(begin (_break_) (+ 40 2))")
         ;; In a procedure it pauses, called from the prompt or not.
         '(eval "(define (stops-here) (_break_) 'went-on)")
         '(eval "(stops-here)")
         (checkpoint "a _break_ in a procedure called at the prompt pauses"
                     (lambda () (equal? (top-frame-call) "(stops-here)"))
                     '(continue #f))
         '(quit 0)))
  (check "the expression goes on" (output-contains? "→ 42"))
  (check "one pause, in the procedure" (= 1 (count-pauses)))
  (check "nothing of Guidance's is named"
         (not (output-contains? "Break at repl.scm")))
  (check "the procedure goes on too" (output-contains? "→ went-on")))

(define-test "run: Stop in trap mode abandons the program"
  (run-repl
   (list '(run #f)
         '(stop #f)
         '(quit 0))
   (program "break.scm"))
  (check "stops at the break" (output-order? "two" "Break at" "Stopped."))
  (check "the rest of the program does not run"
         (not (output-contains? "three"))))

(define-test "traps: procedure trap set from the REPL"
  (run-repl
   (list `(eval ,(format #f "(load ~s)" (program "procs.scm")))
         '(eval "(add-trap-at-procedure-call! square)")
         '(eval "(sum-of-squares 3 4)")
         (checkpoint "first trap is (square 3)"
                     (lambda () (equal? (top-frame-call) "(square\n  3)"))
                     '(continue #f))
         (checkpoint "second trap is (square 4)"
                     (lambda () (equal? (top-frame-call) "(square\n  4)"))
                     '(step-out #f))
         (checkpoint "step-out pauses in the caller"
                     (lambda () (string-prefix? "(sum-of-squares"
                                                (top-frame-call)))
                     '(continue #f))
         '(quit 0)))
  (check "step-out reports the return value"
         (output-contains? "Returned from square with 16"))
  (check "the expression finishes" (output-contains? "→ 25"))
  (check "trap mode is entered" (memq 'trap (modes))))

;; Running a program again defines its procedures again.  A trap at one
;; of them must go on working.

(define-test "backtrace: a frame's arguments are written, not displayed"
  (run-repl
   ;; Every argument is used after the break; one that is not would
   ;; be shown as _.
   (list '(eval "(define (show-all a b c d) (_break_) (list a b c d))")
         '(eval "(show-all \"a string\" 'a-symbol #\\c '(\"in\" a list))")
         (checkpoint "strings are quoted and characters marked, as in the Value column"
                     (lambda ()
                       (equal? (top-frame-call)
                               "(show-all\n  \"a string\"\n  a-symbol\n  #\\c\n  (\"in\" a list))"))
                     '(continue #f))
         '(quit 0)))
  (check "the call returns"
         (output-contains? "→ (\"a string\" a-symbol #\\c (\"in\" a list))")))

(define (greet-trapped?)
  (equal? (top-frame-call) "(greet\n  \"world\")"))

(define-test "traps: a trap from the Modules page survives running again"
  (run-repl
   (list '(run #f)
         (lambda ()
           (push-request! '(add-proc-trap-by-name "(guile-user)" "greet"))
           '(wake #f))
         '(run #f)
         (checkpoint "the trap fires in the second run"
                     greet-trapped?
                     '(continue #f))
         '(run #f)
         (checkpoint "the trap fires in the third run"
                     greet-trapped?
                     '(continue #f))
         (lambda ()
           (push-request! `(disable-trap ,(car (list-traps))))
           '(wake #f))
         '(run #f)                      ; the trap is off: no pause
         (lambda ()
           (push-request! `(enable-trap ,(car (list-traps))))
           '(wake #f))
         '(run #f)
         (checkpoint "the trap fires again once it is enabled"
                     greet-trapped?
                     '(continue #f))
         (lambda ()
           (push-request! `(delete-trap ,(car (list-traps))))
           '(wake #f))
         '(run #f)                      ; the trap is gone: no pause
         '(quit 0))
   (program "greet.scm"))
  (check "the trap is named after the procedure"
         (output-contains? "Breakpoint at greet"))
  (check "pauses in three of the six runs" (equal? (count-pauses) 3))
  (check "every run finishes"
         (equal? (count-occurrences "Hello, world") 6)))

(define-test "traps: a trap from the REPL survives running again"
  (run-repl
   (list '(run #f)
         '(eval "(add-trap-at-procedure-call! greet)")
         '(run #f)
         (checkpoint "the trap fires in the second run"
                     greet-trapped?
                     '(continue #f))
         '(run #f)
         (checkpoint "the trap fires in the third run"
                     greet-trapped?
                     '(continue #f))
         '(quit 0))
   (program "greet.scm"))
  (check "pauses in two of the three runs" (equal? (count-pauses) 2))
  (check "every run finishes"
         (equal? (count-occurrences "Hello, world") 3)))

(define-test "traps: procedures without a binding of their own can be trapped"
  (run-repl
   (list '(eval "(define triple (let ((f (lambda (x) (* 3 x)))) f))")
         '(eval "(add-trap-at-procedure-call! triple)")
         '(eval "(triple 5)")
         (checkpoint "the trap fires" (lambda () (pair? (list-traps)))
                     '(continue #f))
         ;; A procedure of another module, named as the README does.
         '(eval "(add-trap-at-procedure-call! (@ (srfi srfi-1) last))")
         '(eval "(last '(1 2 3))")
         (checkpoint "the trap in the other module fires"
                     (lambda () (string-prefix? "(last" (top-frame-call)))
                     '(continue #f))
         '(quit 0)))
  (check "both expressions finish" (output-order? "→ 15" "→ 3"))
  (check "pauses twice" (equal? (count-pauses) 2)))

(define-test "traps: trap requested by the GUI while waiting"
  (run-repl
   (list `(eval ,(format #f "(load ~s)" (program "procs.scm")))
         (lambda ()
           (push-request! (list 'add-proc-trap
                                (module-ref (resolve-module '(guile-user))
                                            'square)))
           '(wake #f))
         '(eval "(square 9)")
         (checkpoint "trap fires on (square 9)"
                     (lambda () (equal? (top-frame-call) "(square\n  9)"))
                     '(continue #f))
         '(quit 0)))
  (check "the request is acknowledged" (output-contains? "Breakpoint at"))
  (check "the expression finishes" (output-contains? "→ 81")))

(define-test "run: Stop interrupts a running program"
  (run-repl
   (list (lambda ()
           (after-delay 0.5 request-stop!)
           '(run #f))
         '(quit 0))
   (program "loop.scm"))
  (check "the program started" (output-contains? "spinning"))
  (check "the program was stopped" (output-contains? "Stopped."))
  (check "back in the repl" (eq? (last (modes)) 'repl)))

(define-test "run: trap requested by the GUI while running"
  (run-repl
   (list (lambda ()
           (after-delay 0.5
                        (lambda ()
                          (push-request!
                           (list 'add-proc-trap
                                 (module-ref (resolve-module '(guile-user))
                                             'tick)))))
           '(run #f))
         (checkpoint "the trap fires in the running program"
                     (lambda () (string-prefix? "(tick" (top-frame-call)))
                     '(stop #f))
         '(quit 0))
   (program "loop.scm"))
  (check "the program was stopped" (output-contains? "Stopped.")))

(define-test "run: a program that exits returns to the REPL"
  (run-repl
   (list '(run #f)
         '(eval "(+ 2 2)")
         '(quit 0))
   (program "exit.scm"))
  (check "reports the exit status"
         (output-contains? "The program exited with status 3."))
  (check "the REPL keeps working" (output-contains? "→ 4")))

(define-test "run: errors and _break_ in other threads are reported"
  (let ((original (@ (ice-9 threads) call-with-new-thread)))
    (run-repl (list '(run #f) '(quit 0)) (program "threads.scm"))
    (check "an error in a thread is reported in a few lines"
           (output-order? "An error in a thread of the program ended the thread"
                          "In procedure car"
                          "Guidance can pause and inspect only"
                          "joined the failed thread"))
    (check "without Guile's backtrace"
           (not (output-contains? "Backtrace:")))
    (check "_break_ in another thread is reported, and ignored"
           (output-order? "_break_ was called in a thread other"
                          "after _break_ in a thread"))
    (check "a thread's own handler is kept"
           (output-contains? "(handled oops)"))
    (check "the main thread is not paused"
           (not (or (memq 'trap (modes)) (memq 'error (modes)))))
    (check "the program finishes" (output-contains? "end"))
    (check "call-with-new-thread is Guile's again after the run"
           (eq? original (@ (ice-9 threads) call-with-new-thread)))))

(define (fib-direct n)
  (if (< n 2) n (+ (fib-direct (- n 1)) (fib-direct (- n 2)))))

(define-test "run: programs run at about Guile's speed"
  (let ((start (get-internal-real-time)))
    (fib-direct 30)
    (let ((direct-ms (max 1 (quotient (* 1000 (- (get-internal-real-time) start))
                                      internal-time-units-per-second))))
      (run-repl (list '(run #f) '(quit 0)) (program "fib.scm"))
      (let* ((i (string-contains *output* "fib-ms: "))
             (debugged-ms (and i (call-with-input-string
                                  (substring *output* (+ i 8)) read))))
        (format #t "    fib 30: ~a ms directly, ~a ms under the debugger~%"
                direct-ms debugged-ms)
        (check "within five times the speed of running it directly"
               (and debugged-ms (< debugged-ms (* 5 (max direct-ms 20)))))))))
(define (backtrace-last)
  "The last element of the most recent backtrace."
  (let ((bt (last-backtrace)))
    (vector-ref bt (1- (vector-length bt)))))

(define-test "run: a stack too deep to show ends with how many frames are left out"
  (run-repl
   (list '(run #f)
         ;; 601 calls of count-down and the top level make 602 frames.
         (checkpoint "500 frames are shown, then the number left out"
                     (lambda ()
                       (and (= 501 (vector-length (last-backtrace)))
                            (equal? (backtrace-last) #(102))
                            (equal? (top-frame-call) "(count-down\n  0)")
                            (string-prefix?
                             "(count-down"
                             (vector-ref (vector-ref (last-backtrace) 499)
                                         0))))
                     '(run #f))
         (checkpoint "a stack that fits has no such element"
                     (lambda ()
                       ;; The last call in a file is a tail call, so
                       ;; the top level has no frame here.
                       (and (= 11 (vector-length (last-backtrace)))
                            (equal? (vector-ref (backtrace-last) 0)
                                    "(count-down\n  10)")))
                     '(run #f))
         '(quit 0))
   (program "deep-break.scm"))
  (check "returns to the repl afterwards" (eq? (last (modes)) 'repl)))

(define-test "run: a library's frame at the limit of a deep stack is kept"
  (run-repl
   (list '(run #f)
         ;; 401 calls of count-down, 400 of map and the top level make
         ;; 802 frames.  The 500th is one of map's: it has the
         ;; program's frames beyond it, so it is not trimmed as the
         ;; outermost frames of a whole stack are.
         (checkpoint "500 frames are shown, and the rest are counted"
                     (lambda ()
                       (and (= 501 (vector-length (last-backtrace)))
                            (equal? (backtrace-last) #(302))))
                     '(run #f))
         '(quit 0))
   (program "deep-library.scm"))
  (check "the program finishes" (output-contains? "400")))

(define-test "run: recursion without end enters error mode"
  (let ((start (get-internal-real-time)))
    (run-repl
     (list '(run #f)
           (checkpoint "the backtrace shows the recursion"
                       (lambda () (and (string-prefix? "(deep" (top-frame-call))
                                       (string-suffix? "deep.scm"
                                                       (top-frame-file))))
                       '(stop #f))
           '(eval "(+ 1 2)")
           '(quit 0))
     (program "deep.scm"))
    (check "the overflow is reported"
           (output-contains? "Stack overflow: the program used more than 256 MiB"))
    (check "error mode, then Stop returns to the REPL"
           (and (memq 'error (modes)) (output-order? "Stopped." "→ 3")))
    (check "within a minute"
           (< (- (get-internal-real-time) start)
              (* 60 internal-time-units-per-second)))))

(define-test "run: no program given"
  (run-repl (list '(run #f) '(quit 0)))
  (check "says so" (output-contains? "No program was given")))

(define (request input . request)
  "A script element that queues REQUEST, as the GUI does, then sends
INPUT."
  (lambda ()
    (push-request! request)
    input))

(define (load-expression name)
  `(eval ,(format #f "(load ~s)" (program name))))

(define-test "traps: breakpoints at source lines"
  (run-repl
   (list (load-expression "procs.scm")
         (request '(wake #f) 'add-source-trap (program "procs.scm") 2)
         (request '(wake #f) 'add-source-trap (program "procs.scm") 3)
         (request '(wake #f) 'add-source-trap (program "procs.scm") 5)
         '(eval "(sum-of-squares 3 4)")
         (checkpoint "pauses at line 5 first"
                     (lambda () (equal? (top-frame-line) 5))
                     '(continue #f))
         (checkpoint "then at line 2, in square"
                     (lambda () (and (equal? (top-frame-line) 2)
                                     (string-prefix? "(square" (top-frame-call))))
                     '(continue #f))
         (checkpoint "and at line 2 again, for the second call"
                     (lambda () (equal? (top-frame-line) 2))
                     '(continue #f))
         '(quit 0)))
  (check "reports the breakpoint"
         (output-contains? "Breakpoint at procs.scm:2"))
  (check "a line with no code is reported"
         (output-contains? "No code is loaded at procs.scm:3 yet"))
  (check "the expression finishes" (output-contains? "→ 25")))

(define-test "traps: a breakpoint set on the paused line"
  (run-repl
   (list '(run #f)
         (request '(continue #f) 'add-source-trap (program "break.scm") 6)
         '(run #f)
         (checkpoint "the new breakpoint fires on the next run"
                     (lambda () (equal? (top-frame-line) 6))
                     '(stop #f))
         '(quit 0))
   (program "break.scm"))
  (check "continuing does not stop again on the same line"
         (output-order? "Break at break.scm:6" "four"
                        "Breakpoint at break.scm:6, at break.scm:6")))

(define-test "traps: a breakpoint set before its code is loaded"
  (run-repl
   (list (request '(run #f) 'add-source-trap (program "pending.scm") 10)
         (checkpoint "the program breaks at line 8"
                     (lambda () (equal? (top-frame-line) 8))
                     '(continue #f))
         (checkpoint "then the breakpoint fires, once its code is loaded"
                     (lambda () (equal? (top-frame-line) 10))
                     '(stop #f))
         '(quit 0))
   (program "pending.scm"))
  (check "the breakpoint is pending at first"
         (output-contains? "No code is loaded at pending.scm:10 yet")))

;; The Modules page has a check box for each procedure, which is on
;; while the procedure has a trap.
(define-test "traps: the Modules page is told which procedures have one"
  (define square '("(guile-user)" "square"))
  (define (set-it)
    (request '(wake #f) 'add-proc-trap-by-name "(guile-user)" "square"))
  (define (take-it-off)
    (request '(wake #f) 'delete-proc-trap-by-name "(guile-user)" "square"))
  (run-repl
   (list (load-expression "procs.scm")
         (set-it)
         (checkpoint "a procedure with a trap is marked"
                     (lambda () (equal? (module-traps) (list square)))
                     '(wake #f))
         (set-it)
         (checkpoint "asking again adds no second trap"
                     (lambda () (= 1 (length (list-traps))))
                     '(eval "(add-trap-at-procedure-call! square)"))
         (checkpoint "nor does asking at the prompt"
                     (lambda () (= 1 (length (list-traps))))
                     '(wake #f))
         (lambda ()
           (push-request! (list 'delete-trap (car (list-traps))))
           '(wake #f))
         (checkpoint "deleting the trap on the Traps page takes the mark off"
                     (lambda () (and (null? (list-traps))
                                     (null? (module-traps))))
                     '(wake #f))
         (set-it)
         (checkpoint "it can be set again"
                     (lambda () (equal? (module-traps) (list square)))
                     '(wake #f))
         ;; The mark says that the trap exists, not that it is on.
         (lambda ()
           (push-request! (list 'disable-trap (car (list-traps))))
           '(wake #f))
         (checkpoint "a trap that is switched off is still marked"
                     (lambda ()
                       (and (not (trap-enabled? (car (list-traps))))
                            (equal? (module-traps) (list square))))
                     '(wake #f))
         (set-it)
         (checkpoint "asking for it again neither adds one nor switches it on"
                     (lambda ()
                       (and (= 1 (length (list-traps)))
                            (not (trap-enabled? (car (list-traps))))))
                     '(wake #f))
         (take-it-off)
         (checkpoint "and taken off from the Modules page, though switched off"
                     (lambda () (and (null? (list-traps))
                                     (null? (module-traps))))
                     '(wake #f))
         (set-it)
         (checkpoint "a new trap is switched on"
                     (lambda () (trap-enabled? (car (list-traps))))
                     '(wake #f))
         (take-it-off)
         (take-it-off)
         (checkpoint "taking off a trap that is not there does nothing"
                     (lambda () (null? (list-traps)))
                     '(eval "(add-trap-at-procedure-call! square)"))
         (checkpoint "a trap made at the prompt is marked too"
                     (lambda () (and (= 1 (length (list-traps)))
                                     (equal? (module-traps) (list square))))
                     '(quit 0))))
  (check "each trap that was made is reported, and no other"
         (= 3 (count-occurrences "Breakpoint at square")))
  (check "nothing is reported as an error"
         (not (output-contains? "exception"))))

(define-test "traps: disable, enable, and delete"
  (define (first-trap) (car (list-traps)))
  (run-repl
   (list (load-expression "procs.scm")
         (request '(wake #f) 'add-proc-trap-by-name "(guile-user)" "square")
         (lambda ()
           (push-request! (list 'disable-trap (first-trap)))
           '(eval "(square 2)"))
         (lambda ()
           (push-request! (list 'enable-trap (first-trap)))
           '(eval "(square 3)"))
         (checkpoint "an enabled trap fires"
                     (lambda () (equal? (top-frame-call) "(square\n  3)"))
                     '(continue #f))
         (lambda ()
           (push-request! (list 'delete-trap (first-trap)))
           '(eval "(square 4)"))
         (checkpoint "deleted traps are gone"
                     (lambda () (null? (list-traps)))
                     '(quit 0))))
  (check "a disabled trap does not fire" (output-contains? "→ 4"))
  (check "the trap fires once" (= 1 (count (lambda (e) (equal? e '(mode trap)))
                                           *events*)))
  (check "a deleted trap does not fire" (output-contains? "→ 16")))

(define (current-source-breakpoints)
  "The breakpoints at lines most recently sent to the Source page."
  (let loop ((events (reverse (events))))
    (cond
     ((null? events) #f)
     ((eq? (car (car events)) 'source-breakpoints) (cadr (car events)))
     (else (loop (cdr events))))))

(define-test "traps: the Source page is told of line breakpoints"
  (define file (program "procs.scm"))
  (define (marks)
    (map (lambda (bp) (list (vector-ref bp 1) (vector-ref bp 2)
                            (vector-ref bp 3)))
         (or (current-source-breakpoints) '())))
  (define (index-of line)
    (vector-ref (find (lambda (bp) (= line (vector-ref bp 2)))
                      (current-source-breakpoints))
                0))
  (run-repl
   (list (load-expression "procs.scm")
         (request '(wake #f) 'add-source-trap file 2)
         (request '(wake #f) 'add-proc-trap-by-name "(guile-user)" "square")
         (request '(wake #f) 'add-source-trap file 5)
         (checkpoint "both lines are marked, and not the procedure"
                     (lambda () (equal? (marks) `((,file 2 #t) (,file 5 #t))))
                     '(wake #f))
         (lambda ()
           (push-request! (list 'disable-trap (index-of 2)))
           '(wake #f))
         (checkpoint "a disabled breakpoint is marked as such"
                     (lambda () (equal? (marks) `((,file 2 #f) (,file 5 #t))))
                     '(wake #f))
         (lambda ()
           (push-request! (list 'delete-trap (index-of 5)))
           '(wake #f))
         (checkpoint "a deleted breakpoint is unmarked"
                     (lambda () (equal? (marks) `((,file 2 #f))))
                     '(quit 0)))))

(define (current-thread-rows)
  "The rows most recently sent to the Threads page, as lists."
  (let loop ((events (reverse (events))))
    (cond
     ((null? events) #f)
     ((eq? (car (car events)) 'threads)
      (map vector->list (vector->list (cadr (car events)))))
     (else (loop (cdr events))))))

(define-test "threads: the Threads page lists the program's threads"
  (run-repl
   (list '(run #f)
         (checkpoint "the main thread, then the program's, by procedure"
                     (lambda ()
                       (equal? (current-thread-rows)
                               '(("Main thread" "thread-list.scm" "paused")
                                 ("Thread 1" "finisher" "finished")
                                 ("Thread 2" "reader" "running"))))
                     '(continue #f))
         (checkpoint "after the program, both threads have finished"
                     (lambda ()
                       (equal? (current-thread-rows)
                               '(("Main thread" "thread-list.scm"
                                  "waiting at the REPL")
                                 ("Thread 1" "finisher" "finished")
                                 ("Thread 2" "reader" "finished"))))
                     '(run #f))
         (checkpoint "a new run forgets them, and numbers from 1 again"
                     (lambda ()
                       (equal? (map car (current-thread-rows))
                               '("Main thread" "Thread 1" "Thread 2")))
                     '(continue #f))
         '(quit 0))
   (program "thread-list.scm"))
  (check "the program finishes" (output-contains? "threads done")))

(define-test "run: the compiler's notes are hidden, its warnings kept"
  ;; A file of a new name, so that it is compiled afresh.
  (define dir (string-append (or (getenv "TMPDIR") "/tmp")
                             "/guidance-test-" (number->string (getpid))))
  (define file (string-append dir "/fresh.scm"))
  (unless (file-exists? dir) (mkdir dir))
  (call-with-output-file file
    (lambda (port)
      (display "(define (f) (no-such-procedure))\n" port)
      (display "(display \"fresh ran\")\n(newline)\n" port)))
  (run-repl (list '(run #f) '(quit 0)) file)
  (delete-file file)
  (rmdir dir)
  (check "the program runs" (output-contains? "fresh ran"))
  (check "no notes" (not (or (output-contains? ";;; compiling")
                             (output-contains? ";;; compiled")
                             (output-contains? "auto-compilation"))))
  (check "the warning is shown"
         (output-contains? "possibly unbound variable `no-such-procedure'")))

(define-test "Guidance's own modules compile without warnings"
  (for-each
   (lambda (file)
     (let* ((go (string-append (or (getenv "TMPDIR") "/tmp")
                               "/guidance-test-" (number->string (getpid))
                               ".go"))
            (warnings
             (call-with-output-string
               (lambda (port)
                 (parameterize ((current-warning-port port))
                   ((@ (system base compile) compile-file)
                    file #:output-file go))))))
       (delete-file go)
       (unless (string-null? warnings)
         (display warnings))
       (check (string-append file " has no warnings")
              (not (string-contains warnings "warning:")))))
   (list (%search-load-path "gdn/lib.scm")
         (%search-load-path "gdn/repl.scm"))))

(define-test "environment: the processor counts are found"
  ;; Each category is #(NAME "" #(#(KEY VALUE) ...)).
  (define (entry key)
    (any (lambda (category)
           (any (lambda (e) (and (string=? (vector-ref e 0) key)
                                 (vector-ref e 1)))
                (vector->list (vector-ref category 2))))
         (vector->list (gdn-get-environment))))
  (check "Processor Count is not 0"
         (positive? (string->number (entry "Processor Count"))))
  (check "Processors Used is not 0"
         (positive? (string->number (entry "Processors Used")))))

(define-test "backtrace: arguments and local variables are told apart"
  (define (kinds)
    ;; Each binding is #(NAME ARGUMENT? REPRESENTATION VALUE EXTRA).
    (map (lambda (b) (cons (vector-ref b 0) (vector-ref b 1)))
         (vector->list (vector-ref (top-frame) 5))))
  (run-repl
   (list '(run #f)
         (checkpoint "item is an argument; count and price are locals"
                     (lambda ()
                       (format #t "  kinds: ~s~%" (kinds))
                       (equal? (kinds)
                               '(("item" . #t) ("count" . #f)
                                 ("price" . #f))))
                     '(stop #f))
         '(quit 0))
   (program "inventory.scm")))

(define-test "modules: list modules and their procedures"
  (run-repl
   (list (load-expression "procs.scm")
         (request '(wake #f) 'module-procedures "(guile-user)")
         '(quit 0)))
  (check "the module list is sent"
         (and (last-module-list)
              (member "(guile-user)"
                      (map (lambda (m) (vector-ref m 0))
                           (vector->list (last-module-list))))))
  (let* ((procs (or (module-procedures "(guile-user)") #()))
         (square (find (lambda (p) (string=? (vector-ref p 0) "square"))
                       (vector->list procs))))
    (check "procedures are listed with their source"
           (and square
                (string-suffix? "procs.scm" (vector-ref square 1))
                (= 1 (vector-ref square 2))
                (vector-ref square 3)))))

(define-test "pause: pause a running program, inspect, and continue"
  (run-repl
   (list (lambda ()
           (after-delay 0.5 request-pause!)
           '(run #f))
         (checkpoint "pauses in the program"
                     (lambda () (string-suffix? "loop.scm" (top-frame-file)))
                     ;; Which locals are available depends on where
                     ;; the interrupt lands, so don't rely on them.
                     '(eval "(procedure? tick)"))
         (lambda ()
           (after-delay 0.5 request-stop!)
           '(continue #f))
         '(quit 0))
   (program "loop.scm"))
  (check "reports the pause" (output-contains? "Paused at loop.scm"))
  (check "expressions can be evaluated while paused"
         (output-contains? "→ #t"))
  (check "continues, then stops"
         (output-order? "Paused at" "Stopped.")))

(define-test "eval: local variables of the paused frame"
  (run-repl
   (list '(run #f)
         '(eval "(+ sum product)")
         '(eval "(define from-break 'yes)")
         (request '(eval "(list 'outer)") 'select-frame 1)
         '(run #f)
         '(eval "from-break")
         '(quit 0))
   (program "locals.scm"))
  (check "locals are in scope" (output-contains? "→ 19"))
  (check "frames can be selected"
         (output-contains? "Expressions are now evaluated in frame 1"))
  (check "definitions are made at the top level"
         (output-contains? "→ yes"))
  (check "the program finishes" (output-contains? "(7 12)")))

(define-test "eval: what an expression at a pause can change, as the notice says"
  (define dir (string-append (or (getenv "TMPDIR") "/tmp")
                             "/guidance-test-" (number->string (getpid))))
  (define file (string-append dir "/assign.scm"))
  (unless (file-exists? dir) (mkdir dir))
  (call-with-output-file file
    (lambda (port)
      (write '(define total 5) port)
      (write '(define box (vector 1 2)) port)
      (write '(define (show n)
                (_break_)
                (display (list 'program-has n total box))
                (newline))
             port)
      (write '(show 1) port)))
  (run-repl
   (list '(run #f)
         '(eval "(set! n 77)")
         '(eval "(list 'n-is n)")
         ;; Not assignments to a copy: a quoted form, and a name that
         ;; is not there, which is reported once.
         '(eval "(list 'quoted '(set! n 5))")
         '(eval "no-such-local")
         '(eval "(set! total 50)")
         '(eval "(vector-set! box 0 'changed)")
         '(continue #f)
         '(quit 0))
   file)
  (delete-file file)
  (rmdir dir)
  (check "a local variable is a copy: the next expression has the old value"
         (output-contains? "→ (n-is 1)"))
  (check "the operator is told so on assigning to it, and only then"
         (and (output-order?
               ";; n is a copy here: set! has not changed the program's \
variable."
               "→ (n-is 1)")
              (= 1 (count-occurrences "is a copy here"))))
  (check "an unbound name at a pause is reported once, with no warning"
         (and (= 1 (count-occurrences "no-such-local"))
              (not (output-contains? "possibly unbound"))))
  (check "the program keeps its own; top-level variables and contents change"
         (output-contains? "(program-has 1 50 #(changed 2))"))
  (check "no notice in a run without error mode, after the welcome's"
         (= 1 (count-occurrences ";; While the program is paused"))))

(define-test "eval: local variables in error mode"
  (run-repl
   (list '(run #f)
         '(eval "(* x 10)")
         '(stop #f)
         '(quit 0))
   (program "error.scm"))
  (check "the erring frame's locals are in scope"
         (output-contains? "→ 50")))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Command line and peeking

(define-test "command line: parsing"
  (define (parse . args) (gdn-parse-command-line args))
  (define (ref alist key) (assq-ref alist key))
  (let ((a (parse "-L" "d1" "-L" "d2" "-C" "c" "-l" "pre.scm" "-e" "main"
                  "prog.scm" "x" "-L" "y")))
    (check "-L and -C directories, in order"
           (and (equal? (ref a 'load-path) '("d1" "d2"))
                (equal? (ref a 'compiled-path) '("c"))))
    (check "-l files and the -e function"
           (and (equal? (ref a 'load-files) '("pre.scm"))
                (eq? (ref a 'entry) 'main)))
    (check "the first non-option is the program; the rest are its arguments"
           (and (equal? (ref a 'script) "prog.scm")
                (equal? (ref a 'arguments) '("x" "-L" "y")))))
  (check "-s names the program"
         (equal? (ref (parse "-s" "-weird.scm" "a") 'script) "-weird.scm"))
  (check "-- ends the options"
         (equal? (ref (parse "--" "-x.scm") 'script) "-x.scm"))
  (check "-c gives an expression"
         (let ((a (parse "-c" "(f)" "p")))
           (and (equal? (ref a 'expression) "(f)")
                (equal? (ref a 'arguments) '("p")))))
  (check "bad options are reported"
         (and (equal? (ref (parse "--bogus" "f.scm") 'errors)
                      '("unrecognized option --bogus"))
              (equal? (ref (parse "-L") 'errors)
                      '("option -L requires an argument"))))
  (check "Guile's harmless options are accepted"
         (let ((a (parse "--debug" "--no-debug" "--auto-compile" "-q"
                         "f.scm")))
           (and (null? (ref a 'errors)) (null? (ref a 'notes))
                (equal? (ref a 'script) "f.scm"))))
  (check "--no-auto-compile is accepted, with a note"
         (let ((a (parse "--no-auto-compile" "f.scm")))
           (and (null? (ref a 'errors))
                (equal? (ref a 'notes)
                        '("--no-auto-compile is ignored: Guidance compiles \
programs, to debug them"))
                (equal? (ref a 'script) "f.scm"))))
  (check "--fresh-auto-compile, -x, and --use-srfi"
         (let ((a (parse "--fresh-auto-compile" "-x" ".ss" "-x" ".sls"
                         "--use-srfi=1,26" "f.scm")))
           (and (ref a 'fresh-auto-compile?)
                (equal? (ref a 'extensions) '(".ss" ".sls"))
                (equal? (ref a 'srfis) '(1 26))
                (null? (ref a 'errors)))))
  (check "--use-program-dir"
         (and (ref (parse "--use-program-dir" "f.scm") 'use-program-dir?)
              (not (ref (parse "f.scm" "--use-program-dir")
                        'use-program-dir?))))
  (check "a bad SRFI list is reported"
         (equal? (ref (parse "--use-srfi=1,x") 'errors)
                 '("bad SRFI list in --use-srfi=1,x")))
  (check "-e takes a symbol or an expression"
         (and (eq? (ref (parse "-e" "main") 'entry) 'main)
              (equal? (ref (parse "-e" "(@ (my module) main)") 'entry)
                      '(@ (my module) main))
              (equal? (ref (parse "-e" "(@ (my") 'errors)
                      '("cannot read the function (@ (my given to -e")))))

(define-test "command line: running a program with options and arguments"
  (run-repl (list '(run #f) '(quit 0))
            "-L" (program "modules") "-l" (program "preload.scm")
            "-e" "main" (program "args.scm") "a" "b")
  (check "the welcome names the program"
         (output-contains? "Press Run (F5) to run args.scm."))
  (check "-l files are loaded first, and -L finds modules"
         (output-order? "preloaded" "args" "Hello, world"))
  (check "the program sees its own command line"
         (output-contains? "args.scm a b))"))
  (check "-e calls the function with the command line"
         (output-order? "Hello, world" "(main (" "args.scm a b))")))

(define-test "command line: -e with a module's procedure"
  (run-repl (list '(run #f) '(quit 0))
            "-L" (program "modules")
            "-e" "(@ (guidance-test greeting) greet-arguments)"
            (program "args.scm") "a")
  (check "-e calls the procedure from the module"
         (output-order? "Hello, world" "(greet-arguments (" "args.scm a))")))

(define-test "command line: -c and bad options"
  (run-repl (list '(run #f) '(quit 0))
            "--bogus" "--no-auto-compile" "--use-srfi=26" "-c"
            "(display (list (command-line) ((cut + 1 <>) 41)))" "p")
  (check "the expression runs with its arguments, and the SRFI"
         (output-contains? "((guidance p) 42)"))
  (check "unrecognized options are reported"
         (output-contains? "guidance: unrecognized option --bogus"))
  (check "ignored options are noted"
         (output-contains? "guidance: --no-auto-compile is ignored")))

(define-test "command line: _break_ in a program given with -c pauses"
  (run-repl (list '(run #f) '(continue #f) '(quit 0))
            "-c" "(begin (_break_) (display (list 'went-on (+ 40 2))))")
  (check "one pause" (= 1 (count-pauses)))
  (check "and the program goes on" (output-contains? "(went-on 42)")))

(define-test "peek: _pk_ logs on the Peek page"
  (run-repl (list '(run #f) '(eval "(_pk_ 'from-repl 7)") '(quit 0))
            (program "peek.scm"))
  (check "values pass through _pk_" (output-order? "42" "→ 7"))
  (check "entries show where _pk_ was called"
         (and (member "peek.scm:2: (double 21)" (peeks))
              (member "peek.scm:5: (42)" (peeks))))
  (check "entries from the REPL have no location"
         (member "(from-repl 7)" (peeks))))

;; A step that is still pending when its run ends must not fire in a
;; later run, where it would pause outside the program.

(define-test "step: a step ended by an error does not disturb the next run"
  (run-repl
   (list '(run #f)
         '(step #f)                     ; to line 8
         '(step #f)                     ; to line 9
         '(step #f)                     ; to line 10
         '(step #f)                     ; into the error
         (checkpoint "the error is shown, in bad (line 4)"
                     (lambda () (equal? (top-frame-line) 4))
                     '(stop #f))
         '(eval "(+ 40 2)")
         '(run #f)
         (checkpoint "the next run pauses at its break (line 7)"
                     (lambda () (equal? (top-frame-line) 7))
                     '(stop #f))
         '(quit 0))
   (program "step-error.scm"))
  (check "the expression after the error is evaluated"
         (output-contains? "→ 42"))
  (check "the program runs twice"
         (output-order? "Break at step-error.scm:7" "Stopped."
                        "Break at step-error.scm:7" "Stopped."))
  (check "no internal error" (not (output-contains? "make-stack"))))

(define-test "step: a step ended by Stop does not disturb the next run"
  (run-repl
   (list '(run #f)
         (lambda ()
           ;; The step runs the loop, which never returns; stop it.
           (after-delay 0.3 request-stop!)
           '(step-out #f))
         '(eval "(+ 40 2)")
         '(quit 0))
   "-c" "(define (spin) (_break_) (let loop () (loop))) (spin)")
  (check "the program is stopped" (output-order? "Break at" "Stopped."))
  (check "the expression after Stop is evaluated" (output-contains? "→ 42"))
  (check "no internal error" (not (output-contains? "make-stack"))))

;; Open Program, in the menu, changes the program that Run runs.

(define (sources-shown)
  "The files that the REPL has put on the Source page, with the line
marked in each, 0 for none, oldest first."
  (filter-map (lambda (e) (and (eq? (car e) 'source) (cdr e))) *events*))

(define-test "source: the program is on the Source page before it has run"
  (run-repl (list '(quit 0)) (program "break.scm"))
  (check "the program from the command line is shown, with no line marked"
         (equal? (sources-shown) (list (list (program "break.scm") 0))))
  (run-repl (list (lambda ()
                    (push-request! `(set-program ,(program "greet.scm")))
                    '(wake #f))
                  '(quit 0))
            (program "break.scm"))
  (check "and so is a program chosen from the menu"
         (equal? (sources-shown)
                 (list (list (program "break.scm") 0)
                       (list (program "greet.scm") 0))))
  (run-repl (list '(quit 0)))
  (check "nothing is shown when there is no program"
         (null? (sources-shown))))

(define-test "open: a program chosen from the menu replaces the one given"
  (run-repl
   (list '(run #f)
         (lambda ()
           (push-request! `(set-program ,(program "greet.scm")))
           '(wake #f))
         '(run #f)
         '(quit 0))
   (program "procs.scm") "one" "two")
  (check "first the program from the command line, then the one chosen"
         (output-order? "Press Run (F5) to run procs.scm." "procs.scm"
                        "Press Run (F5) to run greet.scm."
                        "greet.scm" "Hello, world"))
  (check "the chosen program has no arguments"
         (equal? (command-line) (list (program "greet.scm")))))

(define-test "open: another program takes the traps and the stack away"
  (run-repl
   (list (request '(wake #f) 'add-source-trap (program "break.scm") 4)
         (request '(wake #f) 'add-proc-trap-by-name "(guile)" "newline")
         '(run #f)
         (checkpoint "the program pauses, and its stack is shown"
                     (lambda () (string-prefix? "(newline" (top-frame-call)))
                     '(stop #f))
         ;; The same file, by another name.
         (request '(wake #f) 'set-program
                  (string-append *test-dir* "/programs/../programs/break.scm"))
         (checkpoint "the same program chosen again keeps its traps"
                     (lambda () (= 2 (length (list-traps))))
                     '(wake #f))
         (checkpoint "and its stack"
                     (lambda () (positive? (vector-length (last-backtrace))))
                     '(wake #f))
         (request '(wake #f) 'set-program (program "greet.scm"))
         (checkpoint "another program has no traps"
                     (lambda () (null? (list-traps)))
                     '(wake #f))
         (checkpoint "and none are shown"
                     (lambda ()
                       (equal? '(traps 0)
                               (find (lambda (e) (eq? (car e) 'traps))
                                     (reverse (events)))))
                     '(wake #f))
         (checkpoint "and the stack is gone from the Backtrace page"
                     (lambda () (equal? (last-backtrace) #()))
                     '(run #f))
         '(quit 0))
   (program "break.scm"))
  (check "says that they were deleted, once"
         (= 1 (count-occurrences
               "The 2 breakpoints of the program before were deleted.")))
  (check "the new program runs without pausing"
         (and (output-contains? "Hello, world")
              (= 1 (count-pauses)))))

;; The program's name on the command line may be relative, and the
;; working directory may change after it is given.
(define-test "open: the same program, after the directory has changed"
  (let ((dir (getcwd)))
    (dynamic-wind
      (lambda () (chdir *test-dir*))
      (lambda ()
        (run-repl
         (list (request '(wake #f) 'add-source-trap (program "break.scm") 4)
               '(eval "(chdir \"/\")")
               (request '(wake #f) 'set-program (program "break.scm"))
               (checkpoint "the trap is kept"
                           (lambda () (= 1 (length (list-traps))))
                           '(quit 0)))
         "programs/break.scm"))
      (lambda () (chdir dir))))
  (check "nothing is said to be deleted"
         (not (output-contains? "of the program before"))))

;; A program may change the working directory, and can be run again.
(define (in-test-dir thunk)
  "Calls THUNK with the tests' directory as the working directory."
  (let ((dir (getcwd)))
    (dynamic-wind
      (lambda () (chdir *test-dir*))
      thunk
      (lambda () (chdir dir)))))

(define-test "run: a program that changes the directory runs again"
  (in-test-dir
   (lambda ()
     (run-repl
      (list '(run #f)
            (checkpoint "the directory is as it was after the run"
                        (lambda () (equal? (getcwd) *test-dir*))
                        '(run #f))
            '(quit 0))
      "programs/chdir.scm")))
  (check "both runs start in the same directory"
         (= 2 (count-occurrences
               (string-append "started in " (basename *test-dir*)))))
  (check "the program is found both times"
         (not (output-contains? "Cannot find the program")))
  (check "the operator is told, each time"
         (= 2 (count-occurrences
               "The program changed the working directory."))))

(define-test "run: --use-program-dir runs the program in its own directory"
  (in-test-dir
   (lambda ()
     (run-repl
      (list (lambda ()
              (check "the directory is the program's before the run"
                     (equal? (getcwd)
                             (string-append *test-dir* "/programs")))
              '(run #f))
            (checkpoint "and after it"
                        (lambda ()
                          (equal? (getcwd)
                                  (string-append *test-dir* "/programs")))
                        '(quit 0)))
      "--use-program-dir" "programs/chdir.scm")))
  (check "the operator is told"
         (output-contains?
          (string-append "The working directory is " *test-dir* "/programs.")))
  (check "the program starts there" (output-contains? "started in programs"))
  (check "the option is not taken for the program"
         (not (output-contains? "unrecognized option"))))

(define-test "open: --use-program-dir without a program waits for one"
  (in-test-dir
   (lambda ()
     (run-repl
      (list (lambda ()
              (check "the directory is as it was at startup"
                     (equal? (getcwd) *test-dir*))
              '(eval "(+ 1 2)"))
            (request '(wake #f) 'set-program (program "chdir.scm"))
            (checkpoint "it is the program's once one is opened"
                        (lambda ()
                          (equal? (getcwd)
                                  (string-append *test-dir* "/programs")))
                        '(quit 0)))
      "--use-program-dir")))
  (check "the operator is told, once"
         (= 1 (count-occurrences "The working directory is "))))

(define-test "run: a program named relatively, after the operator's chdir"
  (in-test-dir
   (lambda ()
     (run-repl
      (list '(eval "(chdir \"/\")")
            '(run #f)
            (checkpoint "the operator's directory is kept"
                        (lambda () (equal? (getcwd) "/"))
                        '(quit 0)))
      "-L" "programs/modules" "-L" "programs/not-made-yet"
      "-l" "programs/greet.scm" "programs/chdir.scm")))
  (check "the file given with -l is found"
         (output-contains? "Hello, world"))
  (check "the program is found, and runs in the operator's directory"
         (output-contains? "started in /"))
  (check "nothing is said of a change that the program did not make"
         (not (output-contains? "changed the working directory")))
  (check "the directory given with -L is on the load path in full"
         (and (member (string-append *test-dir* "/programs/modules")
                      %load-path)
              (not (member "programs/modules" %load-path))))
  (check "and so is one that does not exist yet"
         (and (member (string-append *test-dir* "/programs/not-made-yet")
                      %load-path)
              (not (member "programs/not-made-yet" %load-path)))))

(define-test "open: a first program, with a trap set before it"
  (run-repl
   (list (load-expression "procs.scm")
         (request '(wake #f) 'add-source-trap (program "procs.scm") 2)
         (request '(wake #f) 'set-program (program "greet.scm"))
         (checkpoint "the trap is deleted"
                     (lambda () (null? (list-traps)))
                     '(quit 0))))
  (check "says so"
         (output-contains?
          "The 1 breakpoint of the program before was deleted.")))

;; Programs are compiled so that they can be debugged: variables keep
;; their names, and stepping follows the lines as written.

(define-test "names: variables keep their names, and steps follow the lines"
  (run-repl
   (list '(run #f)
         (checkpoint "breaks in work (line 8)"
                     (lambda () (equal? (top-frame-line) 8))
                     '(step #f))
         (checkpoint "steps to the let (line 9)"
                     (lambda () (equal? (top-frame-line) 9))
                     '(step-into #f))
         (checkpoint "steps into helper, which is not inlined (line 3)"
                     (lambda () (and (equal? (top-frame-line) 3)
                                     (string-prefix? "(helper" (top-frame-call))))
                     '(step-out #f))
         (checkpoint "steps out, back to the let (line 9)"
                     (lambda () (equal? (top-frame-line) 9))
                     '(step #f))
         ;; a is bound by the first instruction of line 10, which has
         ;; not run yet.
         (checkpoint "steps to line 10"
                     (lambda () (equal? (top-frame-line) 10))
                     '(step #f))
         (checkpoint "steps to line 11, where a is 7"
                     (lambda () (and (equal? (top-frame-line) 11)
                                     (equal? (top-frame-binding "a") "7")))
                     '(step #f))
         (checkpoint "steps to line 12, where a is the only variable"
                     (lambda () (and (equal? (top-frame-line) 12)
                                     (equal? (top-frame-binding "a") "7")
                                     (equal? (top-frame-binding-names) '("a"))))
                     '(eval "(list 'a-is a)"))
         '(continue #f)
         ;; A procedure defined at the prompt keeps its names too.
         '(eval "(define (at-prompt n) (let ((m (* n 3))) (_break_) (+ m 1)))")
         '(eval "(at-prompt 4)")
         (checkpoint "m is 12 in the procedure from the prompt"
                     (lambda () (equal? (top-frame-binding "m") "12"))
                     '(eval "(list 'm-is m)"))
         '(continue #f)
         '(quit 0))
   (program "names.scm"))
  (check "a can be used in an expression" (output-contains? "→ (a-is 7)"))
  (check "m can be used in an expression" (output-contains? "→ (m-is 12)"))
  (check "the program finishes" (output-order? "14" "done" "→ 13")))

;; The small programs of the Phase 7 review, in tests/review.  Programs
;; are compiled with little optimization, so that what the source has
;; is there to be seen: every variable, from the line after the one
;; that binds it to the end of its scope, under its own name.

(define (review-program name)
  (string-append *test-dir* "/review/" name))

(define (steps n action)
  "N inputs of ACTION."
  (map (lambda (i) (list action #f)) (iota n)))

(define (top-frame-bindings names)
  "The printed values of the bindings NAMES in the innermost frame."
  (map top-frame-binding names))

(define-test "variables: those of a let*, one bound to a constant among them"
  (run-repl
   (append
    (list '(run #f))
    (steps 3 'step)
    (list (checkpoint "at line 5, base is 12"
                      (lambda () (and (equal? (top-frame-line) 5)
                                      (equal? (top-frame-binding "base") "12")))
                      '(step #f)))
    (steps 1 'step)
    (list (checkpoint "at line 7 all five are shown"
                      (lambda ()
                        (and (equal? (top-frame-line) 7)
                             (equal? (top-frame-bindings
                                      '("w" "h" "base" "border" "total"))
                                     '("3" "4" "12" "2" "14"))))
                      '(eval "(list 'all base border total)"))
          '(continue #f)
          '(quit 0)))
   (review-program "a-let.scm"))
  (check "they can be used in an expression"
         (output-contains? "→ (all 12 2 14)")))

(define-test "variables: a parameter is shown after its last use"
  (run-repl
   (list '(run #f)
         (checkpoint "n is 0 at the break in the base case"
                     (lambda () (and (equal? (top-frame-line) 4)
                                     (equal? (top-frame-call) "(fact\n  0)")
                                     (equal? (top-frame-binding "n") "0")))
                     '(continue #f))
         '(quit 0))
   (review-program "b-fact.scm")))

(define-test "variables: parameters on entry, and those of a named let"
  (run-repl
   (append
    (list '(run #f))
    (steps 2 'step-into)
    (list (checkpoint "n is 3 on entering sum-to"
                      (lambda () (and (equal? (top-frame-line) 1)
                                      (equal? (top-frame-binding "n") "3")))
                      '(step-into #f)))
    (steps 3 'step-into)
    (list (checkpoint "i and acc are shown in the loop, at line 6"
                      (lambda () (and (equal? (top-frame-line) 6)
                                      (equal? (top-frame-bindings '("i" "acc"))
                                              '("1" "0"))))
                      '(step-into #f))
          (checkpoint "and at line 7"
                      (lambda () (and (equal? (top-frame-line) 7)
                                      (equal? (top-frame-bindings '("i" "acc"))
                                              '("1" "0"))))
                      '(continue #f))
          '(quit 0)))
   (review-program "c-loop.scm")))

(define-test "variables: the parameter of a lambda"
  (run-repl
   (append
    (list '(run #f))
    (steps 1 'step)
    (steps 2 'step-into)
    (list (checkpoint "lst is shown in squares"
                      (lambda () (equal? (top-frame-binding "lst") "(1 2 3)"))
                      '(step-into #f)))
    (steps 1 'step-into)
    (list (checkpoint "x is 1 in the lambda"
                      (lambda () (and (equal? (top-frame-line) 2)
                                      (equal? (top-frame-binding "x") "1")))
                      '(continue #f))
          '(quit 0)))
   (review-program "d-map.scm")))

(define-test "variables: a parameter named closure is the program's"
  (run-repl
   (list '(eval "(define (probe closure) (_break_) (procedure? closure))")
         '(eval "(probe probe)")
         (checkpoint "the parameter is listed, though it holds the procedure"
                     (lambda ()
                       (equal? (top-frame-binding-names) '("closure")))
                     '(eval "(list 'is (eq? closure probe))"))
         '(continue #f)
         '(eval "(probe 7)")
         (checkpoint "and when it holds something else"
                     (lambda () (equal? (top-frame-binding "closure") "7"))
                     '(continue #f))
         '(quit 0)))
  (check "it can be used in an expression"
         (output-contains? "→ (is #t)")))

(define-test "variables: optional and keyword parameters"
  (run-repl
   (list '(run #f)
         (checkpoint "defaults are shown where nothing was given"
                     (lambda ()
                       (and (equal? (top-frame-bindings
                                     '("name" "greeting" "punct" "more"))
                                    '("\"Ann\"" "\"Hello\"" "\"!\"" "()"))
                            (equal? (top-frame-call)
                                    "(greet\n  \"Ann\"\n  \"Hello\"\n  \
#:punct\n  \"!\")")))
                     '(eval "(list 'all name greeting punct more)"))
         '(continue #f)
         (checkpoint "and what was given, where it was"
                     (lambda ()
                       (and (equal? (top-frame-bindings
                                     '("name" "greeting" "punct"))
                                    '("\"Bob\"" "\"Hi\"" "\"?\""))
                            (equal? (top-frame-call)
                                    "(greet\n  \"Bob\"\n  \"Hi\"\n  \
#:punct\n  \"?\")")))
                     '(continue #f))
         '(quit 0))
   (review-program "m-args.scm"))
  (check "they can be used in an expression"
         (output-contains? "→ (all \"Ann\" \"Hello\" \"!\" ())")))

(define-test "variables: keywords that a procedure allows but does not name"
  (define dir (string-append (or (getenv "TMPDIR") "/tmp")
                             "/guidance-test-" (number->string (getpid))))
  (define file (string-append dir "/other-keys.scm"))
  (unless (file-exists? dir) (mkdir dir))
  (call-with-output-file file
    (lambda (port)
      (write '(define* (tagged name #:key (size 1) #:allow-other-keys
                               #:rest all)
                (_break_)
                (list name size all))
             port)
      (write '(begin (display (tagged 'box #:size 3 #:extra 2)) (newline))
             port)))
  (run-repl
   (list '(run #f)
         (checkpoint "the label keeps them, and has the named one once"
                     (lambda ()
                       (equal? (top-frame-call)
                               "(tagged\n  box\n  #:size\n  3\n  \
#:extra\n  2)"))
                     '(continue #f))
         '(quit 0))
   file)
  (delete-file file)
  (rmdir dir)
  (check "the program runs to its end"
         (output-contains? "(box 3 (#:size 3 #:extra 2))")))

(define-test "variables: a module compiled elsewhere is shown as Guile has it"
  ;; Optional and keyword parameters are read from their places only
  ;; in code that Guidance compiled.  A module found already compiled,
  ;; here with full optimization, may keep other things there.
  (define dir (string-append (or (getenv "TMPDIR") "/tmp")
                             "/guidance-test-" (number->string (getpid))))
  (define source (string-append dir "/elsewhere/scaled.scm"))
  (define compiled (string-append dir "/go/elsewhere/scaled.go"))
  (define main (string-append dir "/use-scaled.scm"))
  (define saved-load-path %load-path)
  (define saved-compiled-path %load-compiled-path)
  (for-each (lambda (d) (unless (file-exists? d) (mkdir d)))
            (list dir (string-append dir "/elsewhere")
                  (string-append dir "/go")
                  (string-append dir "/go/elsewhere")))
  (call-with-output-file source
    (lambda (port)
      (write '(define-module (elsewhere scaled) #:export (scale)) port)
      (write '(define* (scale x #:optional (factor 2.5) #:key (shift 1))
                (let ((r (+ (* x factor) shift)))
                  ((@ (gdn repl) _break_))
                  (sqrt r)))
             port)))
  (call-with-output-file main
    (lambda (port)
      (write '(use-modules (elsewhere scaled)) port)
      (write '(begin (display (scale 4.0)) (newline)) port)))
  (set! %load-path (cons dir %load-path))
  ((@ (system base compile) compile-file)
   source #:output-file compiled #:optimization-level 2)
  ;; Compiling the file made its module, empty, in this process;
  ;; forget it, so that the program loads the compiled file.
  (hashq-remove! (module-submodules (resolve-module '(elsewhere) #f))
                 'scaled)
  (set! %load-compiled-path
    (cons (string-append dir "/go") %load-compiled-path))
  (run-repl
   (list '(run #f)
         (checkpoint "the parameters are not read from their places"
                     (lambda ()
                       (and (string-prefix? "(scale" (top-frame-call))
                            (not (top-frame-binding "factor"))
                            (not (top-frame-binding "shift"))))
                     '(continue #f))
         '(quit 0))
   main)
  (set! %load-path saved-load-path)
  (set! %load-compiled-path saved-compiled-path)
  (for-each (lambda (f) (false-if-exception (delete-file f)))
            (list source compiled main))
  (for-each (lambda (d) (false-if-exception (rmdir d)))
            (list (string-append dir "/go/elsewhere")
                  (string-append dir "/go")
                  (string-append dir "/elsewhere")
                  dir))
  (check "the program runs to its end" (output-contains? "3.3166")))

(define-test "step: an inner define has a frame of its own"
  (run-repl
   (list '(run #f)
         (checkpoint "the break is in inner, with k"
                     (lambda () (and (equal? (top-frame-call) "(inner\n  5)")
                                     (equal? (top-frame-binding "k") "5")))
                     '(step-out #f))
         '(continue #f)
         '(quit 0))
   (review-program "p-inner.scm"))
  (check "step-out returns from inner"
         (output-contains? "Returned from inner with 10")))

(define-test "step: the lines of a file's top level, each once"
  (run-repl
   (append (list '(run #f)) (steps 13 'step) (list '(quit 0)))
   (review-program "k-toplevel.scm"))
  (check "steps go from line to line, and breaks pause too"
         (output-order? "Break at k-toplevel.scm:3"
                        "Step to k-toplevel.scm:4"
                        "Step to k-toplevel.scm:5"
                        "Step to k-toplevel.scm:6"
                        "Break at k-toplevel.scm:6"
                        "Step to k-toplevel.scm:7"
                        "Break at k-toplevel.scm:7"
                        "Step to k-toplevel.scm:8"
                        "Step to k-toplevel.scm:9"
                        "Step to k-toplevel.scm:10"
                        "Break at k-toplevel.scm:10"
                        "Step to k-toplevel.scm:11"
                        "Step to k-toplevel.scm:12"))
  (check "a step that a break interrupts does not pause again later"
         (and (= 1 (count-occurrences "Step to k-toplevel.scm:7"))
              (= 1 (count-occurrences "Step to k-toplevel.scm:8"))
              (= 1 (count-occurrences "Step to k-toplevel.scm:9")))))

(define-test "step: a cond is stepped clause by clause"
  (run-repl
   (append (list '(run #f)) (steps 3 'step)
           (list '(continue #f) '(continue #f) '(continue #f) '(quit 0)))
   (review-program "l-cond.scm"))
  (check "from the test to the clause's value"
         (output-order? "Break at l-cond.scm:2" "Step to l-cond.scm:4"
                        "Step to l-cond.scm:5"))
  (check "without going back up to the line of the cond"
         (not (output-contains? "Step to l-cond.scm:3"))))

;; The operator must always be able to stop: an expression of their own
;; that does not finish, and a program that waits for input.

(define-test "stop: Stop ends an endless expression, not the paused program"
  (run-repl
   (list '(run #f)
         (lambda ()
           (after-delay 0.3 request-stop!)
           '(eval "(let loop () (loop))"))
         (checkpoint "the program is still paused at its break (line 6)"
                     (lambda () (equal? (top-frame-line) 6))
                     '(eval "(+ 40 2)"))
         '(continue #f)
         '(quit 0))
   (program "break.scm"))
  (check "the expression is stopped, later ones work, the program goes on"
         (output-order? "Break at break.scm:6" "The expression was stopped."
                        "→ 42" "three" "four"))
  (check "the program is not stopped" (not (output-contains? "Stopped."))))

(define-test "stop: Stop ends an endless expression in error mode"
  (run-repl
   (list '(run #f)
         (lambda ()
           (after-delay 0.3 request-stop!)
           '(eval "(let loop () (loop))"))
         '(eval "(+ 40 2)")
         '(stop #f)
         '(quit 0))
   (program "error.scm"))
  (check "the expression is stopped, then the program"
         (output-order? "Entering error mode" "The expression was stopped."
                        "→ 42" "Stopped.")))

(define-test "stop: Stop while the program waits for input"
  (run-repl
   (list (lambda ()
           (after-delay 0.5 request-stop!)
           '(run #f))
         '(eval "(+ 40 2)")
         '(quit 0))
   (program "input.scm"))
  (check "the program is stopped while it waits"
         (output-order? "What is your name?" "Stopped." "→ 42"))
  (check "it read nothing" (not (output-contains? "Hello"))))

(define-test "stop: Pause while the program waits for input, then input"
  (run-repl
   (list (lambda ()
           (after-delay 0.5 request-pause!)
           '(run #f))
         (lambda ()
           ;; Paused.  Once it continues, give it its input.
           (after-delay 0.3 (lambda () (send-input "Ünïcode\n")))
           '(continue #f))
         '(quit 0))
   (program "input.scm"))
  (check "pauses where it waits, then reads the input"
         (output-order? "What is your name?" "Paused at input.scm:6"
                        "Hello, Ünïcode!"))
  (check "pauses once" (equal? (count-pauses) 1)))

;; Stepping pauses only in the program.  When a step would take it into
;; the code that runs the program, the program runs on instead.

(define (stays-in-program?)
  (not (or (output-contains? "boot-9.scm")
           (output-contains? "gdn/")
           (output-contains? "anonymous procedure")
           (output-contains? "make-stack"))))

(define-test "step: step-out of the last call in a file ends the program"
  ;; (numbers) is in tail position, so its caller is `load'.
  (run-repl
   (list '(run #f)
         '(step-out #f)
         '(eval "(+ 40 2)")
         '(quit 0))
   (program "break.scm"))
  (check "the return is reported, the program ends, the REPL goes on"
         (output-order? "Break at break.scm:6" "four"
                        "Returned from numbers" "→ 42"))
  (check "no pause after the break" (equal? (count-pauses) 1))
  (check "never pauses outside the program" (stays-in-program?)))

(define-test "step: step-out says what was returned from, named or not"
  (run-repl
   (list '(run #f) '(step-out #f) '(continue #f) '(continue #f) '(quit 0))
   (review-program "h-closure.scm"))
  (check "a procedure without a name is told by where it begins"
         (output-contains?
          "Returned from the procedure at h-closure.scm:3 with 1"))
  (run-repl
   (list '(run #f) '(step-out #f) '(step-out #f) '(step-out #f) '(quit 0))
   (review-program "p-inner.scm"))
  (check "a named procedure by its name, and the top level as such"
         (output-order? "Returned from inner with 10"
                        "Returned from outer with 11"
                        "Returned from the top level of p-inner.scm"))
  (check "with no value shown where there is none to speak of"
         (not (output-contains? "#<unspecified>")))
  ;; A file that ends with a call: the procedure called takes the
  ;; place of the top level's frame, and is the outermost frame.
  (let* ((dir (string-append (or (getenv "TMPDIR") "/tmp")
                             "/guidance-test-" (number->string (getpid))))
         (file (string-append dir "/ends-with-call.scm")))
    (unless (file-exists? dir) (mkdir dir))
    (call-with-output-file file
      (lambda (port)
        (display "(define (maker)\n  (lambda ()\n    (_break_)\n    7))\n\
(define made (maker))\n(made)\n" port)))
    (run-repl (list '(run #f) '(step-out #f) '(quit 0)) file)
    (delete-file file)
    (rmdir dir)
    (check "a procedure that is the outermost frame is not the top level"
           (and (output-contains?
                 "Returned from the procedure at ends-with-call.scm:2 with 7")
                (not (output-contains? "Returned from the top level"))))))

(define-test "step: stepping past the last line ends the program"
  (run-repl
   (list '(run #f)
         '(step #f)                     ; to line 7
         '(step #f)                     ; to line 8
         '(step #f)                     ; to line 9
         '(step #f)                     ; to line 10
         (checkpoint "at the last line of numbers (line 10)"
                     (lambda () (equal? (top-frame-line) 10))
                     '(step #f))
         '(eval "(+ 40 2)")
         '(quit 0))
   (program "break.scm"))
  (check "the program ends, the REPL goes on" (output-order? "four" "→ 42"))
  (check "pauses at the break and four steps" (equal? (count-pauses) 5))
  (check "never pauses outside the program" (stays-in-program?)))

(define-test "step: step-into past the last line ends the program"
  (run-repl
   (list '(run #f)
         '(step-into #f) '(step-into #f) '(step-into #f) '(step-into #f)
         (checkpoint "at the last line of numbers (line 10)"
                     (lambda () (equal? (top-frame-line) 10))
                     '(step-into #f))
         '(eval "(+ 40 2)")
         '(quit 0))
   (program "break.scm"))
  (check "the program ends, the REPL goes on" (output-order? "four" "→ 42"))
  (check "pauses at the break and four steps" (equal? (count-pauses) 5))
  (check "never pauses outside the program" (stays-in-program?)))

(define-test "step: instruction steps past the end end the program"
  (run-repl
   (append (list '(run #f))
           ;; Far more than the program has left.  Those that remain
           ;; when it ends are ignored by the REPL.
           (make-list 300 '(step-instruction #f))
           (list '(eval "(+ 40 2)")
                 '(quit 0)))
   (program "break.scm"))
  (check "steps through the rest of numbers"
         (output-order? "Break at break.scm:6" "Step to break.scm:7"
                        "Step to break.scm:10"))
  (check "the program ends, the REPL goes on" (output-order? "four" "→ 42"))
  (check "never pauses outside the program" (stays-in-program?)))

(define-test "step: step-out to a library caller pauses at the next program line"
  ;; visit is called by map.
  (run-repl
   (list '(run #f)
         (checkpoint "breaks in the first call of visit (line 8)"
                     (lambda () (equal? (top-frame-line) 8))
                     '(step-out #f))
         (checkpoint "pauses on entering the second call of visit (line 5)"
                     (lambda () (and (equal? (top-frame-line) 5)
                                     (string-prefix? "(visit" (top-frame-call))))
                     '(step-out #f))
         (checkpoint "pauses back in visit-all, after map (line 12)"
                     (lambda () (and (equal? (top-frame-line) 12)
                                     (string-prefix? "(visit-all"
                                                     (top-frame-call))))
                     '(step-out #f))
         (checkpoint "pauses at the top level, where it was called (line 16)"
                     (lambda () (equal? (top-frame-line) 16))
                     '(continue #f))
         '(quit 0))
   (program "map.scm"))
  (check "both returns from visit are reported"
         (output-order? "Returned from visit with 2"
                        "Returned from visit with 4"
                        "(2 4)" "Returned from visit-all" "end"))
  (check "never pauses outside the program" (stays-in-program?)))

(define (last-mode)
  (let loop ((events (reverse (events))))
    (cond
     ((null? events) #f)
     ((eq? (car (car events)) 'mode) (cadr (car events)))
     (else (loop (cdr events))))))

(define (step-until-done action)
  "Script elements that send ACTION while the program is paused, Stop
in error mode, and quit once the REPL is back at its prompt."
  (map (lambda (i)
         (lambda ()
           (case (last-mode)
             ((repl) '(quit 0))
             ((error) '(stop #f))
             (else (list action #f)))))
       (iota 400)))

(define (step-through-catch-and-load action)
  ;; The bug this guards against did not happen every time.
  (do ((i 0 (1+ i))) ((= i 3))
    (run-repl (cons '(run #f) (step-until-done action))
              (program "step-into.scm"))
    (check (format #f "run ~a: the caught exception's value is right" i)
           (output-contains? "(k 1)"))
    (check (format #f "run ~a: the loaded file ran" i)
           (output-order? "(other 42)" "done"))
    (check (format #f "run ~a: no error appears" i)
           (not (memq 'error (modes))))
    ;; `load' is a macro of Guile's: its expansion, inside `go', has
    ;; positions in boot-9.scm, where a step must not pause.
    (check (format #f "run ~a: every pause is in the program" i)
           (stays-in-program?))))

(define-test "step: Step Into through catch and load keeps the program right"
  (step-through-catch-and-load 'step-into)
  (check "pauses in the procedures that catch calls"
         (>= (count-occurrences "Step to step-into.scm:5") 2)))

(define-test "step: expression steps through catch and load"
  ;; These used to stop at each instruction, which could show an
  ;; object half built, and crash.
  (step-through-catch-and-load 'step-into-instruction))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Stepping must not change what the program computes.

(define (program-lines)
  "The lines that the program printed for comparison: those that begin
with \"= \".  Guidance's own messages do not."
  (filter (lambda (line) (string-prefix? "= " line))
          (string-split *output* #\newline)))

(define (lines-when-stepped file action)
  "Runs the program FILE, which breaks at its start, sending ACTION at
every pause until it ends.  Returns its program-lines."
  (run-repl (cons '(run #f)
                  ;; As step-until-done, for the many pauses of steps
                  ;; by expression.
                  (map (lambda (i)
                         (lambda ()
                           (case (last-mode)
                             ((repl) '(quit 0))
                             ((error) '(stop #f))
                             (else (list action #f)))))
                       (iota 5000)))
            (program file))
  (program-lines))

(define (value-lines)
  "The lines of the output that are a number, or an unspecified value
where one should be: what reenter.scm and escape.scm print.  A message
from Guidance can come between such a value and its newline, but that
still leaves the value on a line of its own."
  (filter (lambda (line)
            (or (string->number line)
                (string-prefix? "#<" line)))
          (string-split *output* #\newline)))

(define (values-when-stepped file action)
  (lines-when-stepped file action)
  (value-lines))

(define (first-difference a b)
  "Describes where the lists of lines A and B first differ."
  (cond
   ((and (null? a) (null? b)) "no difference")
   ((null? a) (format #f "extra ~s" (car b)))
   ((null? b) (format #f "missing ~s" (car a)))
   ((equal? (car a) (car b)) (first-difference (cdr a) (cdr b)))
   (else (format #f "~s, not ~s" (car b) (car a)))))

(define-test "compare: stepping does not change what a program prints"
  (let ((straight (lines-when-stepped "step-compare.scm" 'continue)))
    (check "run straight through, it prints all 22 lines"
           (and (= (length straight) 22)
                (member "= end reached" straight)
                (member "= prompt-resume 42" straight)
                (member "= catch (boom 1 2)" straight)))
    (for-each
     (lambda (action)
       (let ((stepped (lines-when-stepped "step-compare.scm" action)))
         (check (format #f "the same lines with ~a at every pause (~a)"
                        action (first-difference straight stepped))
                (equal? stepped straight))))
     '(step step-into step-instruction step-into-instruction))))

;; These went wrong when a step paused in the middle of the expression
;; that receives the continuation's value.  In this test, with
;; everything in one process, that showed only now and then; the GUI
;; test has the first of them too, and had it every time.
(define-test "compare: a continuation called again, under steps"
  (let ((expected '("1" "10" "20")))
    (check "run straight through, it prints 1, 10, 20"
           (equal? (values-when-stepped "reenter.scm" 'continue) expected))
    (for-each
     (lambda (action)
       ;; The fault does not show every time.
       (do ((i 0 (1+ i))) ((= i 3))
         (let ((stepped (values-when-stepped "reenter.scm" action)))
           (check (format #f "run ~a: the same with ~a (~a)" i action
                          (first-difference expected stepped))
                  (equal? stepped expected)))))
     '(step step-into))))

(define-test "compare: leaving a loop by a continuation, under steps"
  (let ((expected '("3")))
    (check "run straight through, it prints 3"
           (equal? (values-when-stepped "escape.scm" 'continue) expected))
    (for-each
     (lambda (action)
       (do ((i 0 (1+ i))) ((= i 3))
         (let ((stepped (values-when-stepped "escape.scm" action)))
           (check (format #f "run ~a: the same with ~a (~a)" i action
                          (first-difference expected stepped))
                  (equal? stepped expected)))))
     '(step step-into))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Guidance's messages belong in the Terminal, whatever the program
;; has done with its ports.

(define-test "ports: a pause while output goes to a string"
  (run-repl
   (list '(run #f)
         '(eval "(+ 40 2)")
         '(continue #f)
         '(quit 0))
   (program "redirect.scm"))
  (check "the string holds only what the program wrote"
         (equal? (program-lines) '("= \"AB\"")))
  (check "the break and the expression's value are shown, in order"
         (output-order? "Break at redirect.scm:5" "→ 42" "= ")))

(define-test "ports: a program that changes the output port"
  (run-repl
   (list '(run #f)
         '(eval "(+ 40 2)")
         '(quit 0))
   (program "steal-port.scm"))
  (check "the program's output before the change is shown"
         (output-contains? "= before"))
  (check "what it wrote afterwards went where it sent it"
         (not (output-contains? "hidden")))
  (check "an expression entered afterwards shows its value"
         (output-contains? "→ 42"))
  (check "the REPL says that it has ended"
         (output-contains? "The REPL has ended")))

(define-test "ports: an expression at a pause prints to the Terminal"
  ;; The program is paused with its output going to a string.
  (run-repl
   (list '(run #f)
         '(eval "(begin (display \"from the operator\") (newline))")
         '(continue #f)
         '(quit 0))
   (program "redirect.scm"))
  (check "what the expression displays is shown"
         (output-order? "Break at redirect.scm:5" "from the operator"))
  (check "and is not in the program's string"
         (equal? (program-lines) '("= \"AB\""))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Stop ends the whole program.

(define-test "stop: Stop ends the threads the program started"
  (run-repl
   (list (lambda ()
           (after-delay 0.4 request-stop!)
           '(run #f))
         ;; The thread counts every 20 ms, for three seconds.
         '(eval "(let ((before counter)) (usleep 300000) \
(list 'counted (- counter before)))")
         '(quit 0))
   (program "thread-after-stop.scm"))
  (check "the program is stopped, and its thread ended"
         (output-order? "= spinning" "Stopped."
                        "Ended 1 thread that the program had started."))
  (check "ending the thread is not reported as an error in it"
         (not (output-contains? "An error in a thread")))
  (check "its thread no longer counts" (output-contains? "→ (counted 0)")))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; A step takes about as long as running the line does.

(define (time-one-step entry action limit)
  "Runs ENTRY, a procedure of step-slow.scm that breaks at its start,
steps to its slow line, and sends ACTION there.  If the step has not
finished LIMIT seconds later, the program is stopped.  Returns the
seconds the step took, or #f if it was stopped."
  (let ((armed? #t)
        (start #f)
        (elapsed #f))
    (run-repl
     (list `(eval ,(format #f "(load ~s)" (program "step-slow.scm")))
           `(eval ,(format #f "(~a)" entry))
           '(step #f)                   ; from the break to the slow line
           (lambda ()
             (set! start (get-internal-real-time))
             (after-delay limit (lambda () (when armed? (request-stop!))))
             (list action #f))
           (lambda ()
             (set! armed? #f)
             (when (eq? (last-mode) 'trap)
               (set! elapsed (/ (- (get-internal-real-time) start)
                                internal-time-units-per-second 1.0)))
             (if (eq? (last-mode) 'trap) '(continue #f) '(quit 0)))
           '(quit 0)))
    elapsed))

(define-test "speed: Step Over a line that calls Guile's libraries a lot"
  (let ((seconds (time-one-step 'into-library 'step 5)))
    (format #t "  took ~a s~%" seconds)
    (check "finishes within 5 seconds" seconds)
    (check "the line ran" (output-contains? "= printed"))))

(define-test "speed: Step Into a line that calls Guile's libraries a lot"
  (let ((seconds (time-one-step 'into-library 'step-into 2)))
    (format #t "  took ~a s~%" seconds)
    (check "finishes within 2 seconds, as Step Over does" seconds)
    (check "the line ran" (output-contains? "= printed"))))

(define-test "speed: Step Over a line that recurses deeply"
  (let ((seconds (time-one-step 'deep 'step 2)))
    (format #t "  took ~a s~%" seconds)
    (check "finishes within 2 seconds" seconds)
    (check "the line ran" (output-contains? "= mapped"))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Wrong usage
;;
;; What the REPL and the procedures that it exports do when they are
;; given the wrong thing: by the operator, by the program, or in a
;; request.  Whatever it is, the REPL has to go on.

(define %unprintable "#<a value that cannot be printed>")

;; Defines make-bad, which makes a record whose printer fails.
(define %define-make-bad
  (list '(eval "(use-modules (srfi srfi-9) (srfi srfi-9 gnu))")
        '(eval "(define-record-type bad (make-bad) bad?)")
        '(eval "(set-record-type-printer! bad
                  (lambda (record port) (error \"no printer\")))")))

(define-test "misuse: a value that cannot be printed, as a result"
  (run-repl (append %define-make-bad
                    (list '(eval "(make-bad)")
                          '(eval "(values 1 (make-bad) 3)")
                          '(eval "'alive")
                          '(quit 0))))
  (check "says so in its place"
         (output-order? (string-append "→ " %unprintable)
                        "→ 1" (string-append "→ " %unprintable) "→ 3"))
  (check "the REPL goes on" (output-contains? "→ alive")))

(define-test "misuse: a value that cannot be printed, in a frame"
  (run-repl
   (append %define-make-bad
           (list '(eval "(define (f x y) (_break_) (list x y))")
                 '(eval "(f 1 (make-bad))")
                 (checkpoint "the frame keeps its call"
                             (lambda ()
                               (string-prefix? "(f" (top-frame-call)))
                             '(wake #f))
                 (checkpoint "and its other variable"
                             (lambda () (equal? (top-frame-binding "x") "1"))
                             '(wake #f))
                 (checkpoint "and says what it cannot print"
                             (lambda ()
                               (equal? (top-frame-binding "y") %unprintable))
                             '(continue #f))
                 '(quit 0))))
  (check "the program goes on" (output-contains? "The REPL has ended")))

(define-test "misuse: a value that cannot be printed, in a peek"
  (run-repl (append %define-make-bad
                    (list '(eval "(bad? (_pk_ 1 (make-bad)))")
                          '(quit 0))))
  (check "the peek is logged"
         (member (string-append "(1 " %unprintable ")") (peeks)))
  (check "and the value returned" (output-contains? "→ #t")))

(define-test "misuse: a value that cannot be printed, in an error"
  (run-repl (append %define-make-bad
                    (list '(eval "(error \"bad thing:\" (make-bad))")
                          '(eval "(throw 'oops (make-bad))")
                          '(eval "'alive")
                          '(quit 0))))
  (check "the errors are reported, with what can be printed"
         (output-order?
          (string-append "Uncaught exception misc-error: (#f \"bad thing: ~S\" "
                         %unprintable " #f)")
          (string-append "Uncaught exception oops: (" %unprintable ")")))
  (check "the REPL goes on" (output-contains? "→ alive")))

(define-test "misuse: --use-srfi with a number that no SRFI has"
  (run-repl (list '(eval "(xcons 1 2)")
                  '(quit 0))
            "--use-srfi=9999,1")
  (check "says so" (output-contains? "guidance: there is no SRFI 9999"))
  (check "the others are used" (output-contains? "→ (2 . 1)")))

(define (requests input . requests)
  "A script element that queues each of REQUESTS, whatever it is, then
sends INPUT."
  (lambda ()
    (for-each push-request! requests)
    input))

(define-test "misuse: requests of the wrong shape"
  (run-repl (list (requests '(wake #f)
                            42
                            '()
                            '(set-program 42)
                            '(set-program)
                            '(add-source-trap "/nonexistent.scm" -3)
                            '(add-source-trap 42 1)
                            '(add-proc-trap car cdr)
                            '(delete-trap "x")
                            '(select-frame 1.5)
                            '(module-procedures 42))
                  (requests '(wake #f)
                            '(add-proc-trap-by-name "(guile)" "%load-path")
                            '(delete-trap 9999))
                  '(eval "'alive")
                  '(quit 0)))
  (check "each is reported" (= 10 (count-occurrences "Unknown request")))
  (check "a trap is not set on what is not a procedure"
         (output-contains? "Not a procedure"))
  (check "no trap was made" (null? (list-traps)))
  (check "the REPL goes on" (output-contains? "→ alive")))

(define-test "misuse: inputs of the wrong shape"
  (run-repl (list '(eval 42)
                  42
                  '()
                  '(run)
                  '("eval" "1")
                  '(eval "'alive")
                  '(quit 0)))
  (check "each is reported" (= 5 (count-occurrences "Unknown input")))
  (check "the REPL goes on" (output-contains? "→ alive")))

(define-test "misuse: a load path that is not a list"
  (let ((saved %load-path))
    (dynamic-wind
      (lambda () #t)
      (lambda ()
        (run-repl (list '(eval "(set! %load-path 42)")
                        '(eval "'alive")
                        '(quit 0))))
      (lambda () (set! %load-path saved))))
  (check "the REPL goes on" (output-contains? "→ alive")))

(define-test "misuse: gdn-async-poll called in another thread"
  (run-repl (list '(eval "(begin
                            (request-stop!)
                            (join-thread (call-with-new-thread gdn-async-poll))
                            (display \"joined\\n\")
                            (gdn-async-poll)
                            'not-reached)")
                  '(eval "'alive")
                  '(quit 0)))
  (check "does nothing there"
         (and (output-contains? "joined")
              (not (output-contains? "unknown prompt"))
              (not (output-contains? "ended the thread"))))
  (check "the Stop is still there to be taken"
         (and (output-order? "joined" "Stopped." "→ alive")
              (not (output-contains? "not-reached")))))

(define-test "misuse: gdn-top-repl called while it is running"
  (run-repl (list '(eval "(gdn-top-repl)")
                  '(eval "(join-thread (call-with-new-thread gdn-top-repl))")
                  '(eval "'alive")
                  '(quit 0)))
  (check "is an error, at the prompt and in a thread"
         (= 2 (count-occurrences "REPL is already running")))
  (check "no second REPL starts"
         (= 1 (count-occurrences "Welcome to Guidance")))
  (check "the REPL goes on" (output-contains? "→ alive")))

(define (raises? key thunk)
  "True if THUNK raises an exception with KEY."
  (catch #t
    (lambda () (thunk) #f)
    (lambda (k . args) (eq? k key))))

(define (check-refused key description thunk)
  (check (format #f "~a is refused" description) (raises? key thunk)))

(define (this-frame) (stack-ref (make-stack #t) 0))

(define-test "misuse: a wrong argument to a procedure of Guidance, at the prompt"
  (run-repl (list '(eval "(add-trap-at-procedure-call! 42)")
                  '(eval "(gdn-get-backtrace 43)")
                  '(eval "(gdn-trap-at-line 44 1 car)")
                  '(eval "(_break_ 45)")
                  '(eval "'alive")
                  '(quit 0)))
  (check "each is reported"
         (output-order? "add-trap-at-procedure-call!: Wrong type argument in position 1: 42"
                        "gdn-get-backtrace: Wrong type argument in position 1: 43"
                        "gdn-trap-at-line: Wrong type argument in position 1: 44"
                        "Wrong number of arguments"))
  (check "as a slip, not in error mode" (not (memq 'error (modes))))
  (check "no trap was made" (null? (list-traps)))
  (check "the REPL goes on" (output-contains? "→ alive")))

(define-test "misuse: gdn-get-backtrace"
  (check "#f is no frames" (equal? (gdn-get-backtrace #f) #()))
  (check "and so is the empty list" (equal? (gdn-get-backtrace '()) #()))
  (check "a list of frames is taken"
         (= 1 (vector-length (gdn-get-backtrace (list (this-frame)) #t))))
  (for-each (lambda (bad)
              (check-refused 'wrong-type-arg (format #f "~s" bad)
                             (lambda () (gdn-get-backtrace bad))))
            (list 42 "frames" '(1 2) (vector) #t))
  (check-refused 'wrong-type-arg "an improper list"
                 (lambda () (gdn-get-backtrace (cons (this-frame) 5)))))

(define-test "misuse: gdn-trap-at-line"
  (let ((file (program "procs.scm"))
        (handler (lambda (frame) #t)))
    (define (refused key description . args)
      (check-refused key description
                     (lambda () (apply gdn-trap-at-line args))))
    (refused 'wrong-type-arg "a file that is a number" 42 3 handler)
    (refused 'wrong-type-arg "a file that is a symbol" 'procs.scm 3 handler)
    (refused 'wrong-type-arg "a relative file" "procs.scm" 3 handler)
    (refused 'wrong-type-arg "a line that is a string" file "3" handler)
    (refused 'wrong-type-arg "a line with a fraction" file 1.5 handler)
    (refused 'out-of-range "line 0" file 0 handler)
    (refused 'out-of-range "a line below 0" file -5 handler)
    (refused 'wrong-type-arg "a handler that is not a procedure" file 3 42)
    (refused 'wrong-type-arg "frames that are not a list" file 3 handler 42)
    (refused 'wrong-type-arg "frames that are not frames" file 3 handler
             '(1 2))
    (let ((trap (gdn-trap-at-line file 3 handler (list (this-frame)))))
      (check "what is right is taken" (procedure? trap))
      ;; Disable it, which takes its hook off the VM.
      (trap))))

(define-test "misuse: the traps on bindings"
  (check-refused 'wrong-type-arg "a trap on what is not a variable"
                 (lambda () (gdn-trap-at-binding 42 car)))
  (check-refused 'wrong-type-arg "a handler that is not a procedure"
                 (lambda () (gdn-trap-at-binding (make-variable car) 42)))
  (check-refused 'wrong-type-arg "the binding of what is not a procedure"
                 (lambda () (gdn-procedure-binding 42 (current-module))))
  (check-refused 'wrong-type-arg "a module that is not one"
                 (lambda () (gdn-procedure-binding car '(guile))))
  (check-refused 'wrong-type-arg "add-trap-at-procedure-call! with a string"
                 (lambda () (add-trap-at-procedure-call! "car"))))

(define-test "misuse: gdn-parse-command-line"
  (for-each (lambda (bad)
              (check-refused 'wrong-type-arg (format #f "~s" bad)
                             (lambda () (gdn-parse-command-line bad))))
            (list 42 "x.scm" '(1) '("x.scm" foo) '("x.scm" . "y")))
  (let ((options (gdn-parse-command-line '("" "arg"))))
    (check "an empty name is no program"
           (and (not (assq-ref options 'script))
                (null? (assq-ref options 'arguments))
                (pair? (assq-ref options 'errors)))))
  (let ((options (gdn-parse-command-line '("-e" "" "x.scm"))))
    (check "an empty name is no function"
           (and (not (assq-ref options 'entry))
                (pair? (assq-ref options 'errors))
                (equal? (assq-ref options 'script) "x.scm")))))

(define-test "misuse: an exception whose arguments do not suit its message"
  (run-repl (list '(eval "(throw 'misc \"who\" \"bad ~a ~a\" '(1) #f)")
                  '(eval "(scm-error 'misc #f \"fine ~a ~s\" '(1 \"x\") #f)")
                  '(eval "(throw 'odd 1 2 3 4)")
                  '(eval "(throw 'bare)")
                  '(eval "'alive")
                  '(quit 0)))
  (check "is reported as it is"
         (output-contains?
          "Uncaught exception misc: (\"who\" \"bad ~a ~a\" (1) #f)"))
  (check "with nothing about format" (not (output-contains? "FORMAT")))
  (check "one that suits is reported as before"
         (output-contains? "fine 1 \"x\""))
  (check "and so are others"
         (output-order? "Uncaught exception odd: (1 2 3 4)"
                        "Uncaught exception bare: ()"))
  (check "the REPL goes on" (output-contains? "→ alive")))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(format #t "~%~a known failure~:p, not counted~%" *known-failures*)
(format #t "~a failure~:p~%" *failures*)
(exit (if (zero? *failures*) 0 1))
