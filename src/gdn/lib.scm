;;; Copyright 2021 Michael Gran
;;;
;;; This program is free software: you can redistribute it and/or modify
;;; it under the terms of the GNU General Public License as published by
;;; the Free Software Foundation, either version 3 of the License, or
;;; (at your option) any later version.
;;;
;;; This program is distributed in the hope that it will be useful,
;;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;;; GNU General Public License for more details.
;;;
;;; You should have received a copy of the GNU General Public License
;;; along with this program.  If not, see <http://www.gnu.org/licenses/>.
;;;

;; (gdn lib) contains the procedures that do no recall any special
;; primitives from Guidance, e.g, they should run in base Guile.

(define-module (gdn lib)
  #:use-module (ice-9 i18n)
  #:use-module (ice-9 format)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-43)
  #:use-module ((ice-9 threads)
                #:select (total-processor-count current-processor-count))
  #:use-module (system vm debug)
  #:use-module (system vm frame)
  #:use-module (system vm program)
  #:use-module (system vm traps)
  #:use-module (system vm vm)
  #:export (gdn-error-frames
            gdn-frame-frames
            guile-internal-frame?
            gdn-frame-source
            gdn-code-sources
            gdn-frame-variables
            guile-internal-file?
            gdn-program-procedure?
            guidance-frame?
            gdn-loaded-modules
            gdn-module-list
            gdn-module-procedures
            gdn-trap-at-line
            gdn-trap-at-binding
            gdn-procedure-binding
            gdn-loaded-code-at-line?
            code-extent
            code-line-ranges
            ip-in-ranges?
            gdn-binding-readable?
            gdn-parse-command-line
            gdn-get-backtrace
            gdn-get-environment))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; COMMAND LINE

;; Guidance takes a subset of Guile's command-line options, so that it
;; can be called the way Guile would be.  main.c handles --help and
;; --version itself, before starting the GUI, using the same rules
;; for where the options end, and has the usage message.

(define %ignored-options
  ;; Guile options that make no difference under Guidance.  Guidance
  ;; always uses the debugging VM and its own compiler settings, and
  ;; does not load ~/.guile.
  '("--debug" "--no-debug" "--auto-compile" "-q"))

(define (parse-entry-point value)
  "Parses the argument of -e: a symbol, or an expression such as
(@ (my module) main).  Returns it, or #f if it cannot be read."
  (if (string-prefix? "(" value)
      (catch #t
        (lambda ()
          (let ((datum (call-with-input-string value read)))
            (and (pair? datum) datum)))
        (lambda args #f))
      (string->symbol value)))

(define (gdn-parse-command-line args)
  "Parses Guidance's command-line arguments, ARGS, not including the
program name.  Returns an alist with these keys:

  load-path       directories from -L, in order
  compiled-path   directories from -C, in order
  load-files      files from -l, in order
  extensions      file name extensions from -x, in order
  srfis           SRFI numbers from --use-srfi, in order
  fresh-auto-compile?  whether --fresh-auto-compile was given
  script          the program FILE, or #f
  expression      the program EXPR from -c, or #f
  entry           the FUNCTION from -e: a symbol, an expression such
                  as (@ (my module) main), or #f
  arguments       the program's ARGs
  notes           a list of messages about options that are ignored
  errors          a list of messages about bad arguments"
  (define load-path '())
  (define compiled-path '())
  (define load-files '())
  (define extensions '())
  (define srfis '())
  (define fresh? #f)
  (define entry #f)
  (define notes '())
  (define errors '())
  (define (note! fmt . args)
    (set! notes (cons (apply format #f fmt args) notes)))
  (define (error! fmt . args)
    (set! errors (cons (apply format #f fmt args) errors)))
  (define (finish script expression arguments)
    `((load-path . ,(reverse load-path))
      (compiled-path . ,(reverse compiled-path))
      (load-files . ,(reverse load-files))
      (extensions . ,(reverse extensions))
      (srfis . ,(reverse srfis))
      (fresh-auto-compile? . ,fresh?)
      (script . ,script)
      (expression . ,expression)
      (entry . ,entry)
      (arguments . ,arguments)
      (notes . ,(reverse notes))
      (errors . ,(reverse errors))))
  (define (use-srfis! arg list)
    (let ((numbers (map string->number (string-split list #\,))))
      (if (and (pair? numbers) (every (lambda (n) (and (exact-integer? n) (>= n 0))) numbers))
          (set! srfis (append (reverse numbers) srfis))
          (error! "bad SRFI list in ~a" arg))))
  (let loop ((args args))
    (if (null? args)
        (finish #f #f '())
        (let ((arg (car args))
              (rest (cdr args)))
          (cond
           ((member arg '("-L" "-C" "-l" "-x" "-e" "-s" "-c"))
            (if (null? rest)
                (begin
                  (error! "option ~a requires an argument" arg)
                  (finish #f #f '()))
                (let ((value (car rest)))
                  (cond
                   ((string=? arg "-s") (finish value #f (cdr rest)))
                   ((string=? arg "-c") (finish #f value (cdr rest)))
                   (else
                    (cond
                     ((string=? arg "-L") (set! load-path (cons value load-path)))
                     ((string=? arg "-C")
                      (set! compiled-path (cons value compiled-path)))
                     ((string=? arg "-l") (set! load-files (cons value load-files)))
                     ((string=? arg "-x") (set! extensions (cons value extensions)))
                     (else              ; -e
                      (let ((parsed (parse-entry-point value)))
                        (if parsed
                            (set! entry parsed)
                            (error! "cannot read the function ~a given to -e"
                                    value)))))
                    (loop (cdr rest)))))))
           ((string=? arg "--")
            (if (null? rest)
                (finish #f #f '())
                (finish (car rest) #f (cdr rest))))
           ((member arg %ignored-options)
            (loop rest))
           ((string=? arg "--no-auto-compile")
            (note! "~a is ignored: Guidance compiles programs, to debug them" arg)
            (loop rest))
           ((string=? arg "--fresh-auto-compile")
            (set! fresh? #t)
            (loop rest))
           ((string-prefix? "--use-srfi=" arg)
            (use-srfis! arg (substring arg (string-length "--use-srfi=")))
            (loop rest))
           ((and (> (string-length arg) 1) (char=? (string-ref arg 0) #\-))
            (error! "unrecognized option ~a" arg)
            (loop rest))
           (else
            (finish arg #f rest)))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; STACKS

;; Guile's own source files are recorded with paths relative to the
;; load path, e.g. "ice-9/boot-9.scm".  So are Guidance's own modules:
;; Guidance gives them these names when it compiles them from its
;; resources, and they have them when loaded from files, as in the
;; tests.
(define %guidance-source-prefix "gdn/")

(define %guile-source-prefixes
  (list "ice-9/" "system/" "srfi/" "language/" "rnrs/" "oop/" "scheme/"
        "web/" "sxml/" "texinfo/" %guidance-source-prefix))

(define (guidance-frame? frame)
  "True if FRAME is running Guidance's own code."
  (let* ((source (frame-source frame))
         (file (and source (source:file source))))
    (and (string? file)
         (string-prefix? %guidance-source-prefix file))))

(define (guile-internal-file? file)
  "True if FILE, a source file name as compiled code records it, is one
of Guile's own libraries, or one of Guidance's."
  (and (string? file)
       (any (lambda (prefix) (string-prefix? prefix file))
            %guile-source-prefixes)))

(define (gdn-program-procedure? proc)
  "True if PROC is a procedure of the program being debugged: compiled
from a source file that is not one of Guile's own libraries, nor
Guidance's.  A primitive written in C is not."
  (let ((sources (if (program? proc) (program-sources proc) '())))
    (and (pair? sources)
         (let ((file (cadr (car sources))))     ; (ip file line . column)
           (and (string? file)
                (not (any (lambda (prefix) (string-prefix? prefix file))
                          %guile-source-prefixes)))))))

(define (guile-internal-frame? frame)
  "True if FRAME is running code from Guile's own libraries, or from
Guidance's."
  (let* ((source (frame-source frame))
         (file (and source (source:file source))))
    (and (string? file)
         (any (lambda (prefix) (string-prefix? prefix file))
              %guile-source-prefixes))))

;; Backtraces show at most this many frames, innermost first, so that
;; deep recursion doesn't make them enormous.
(define %max-backtrace-frames 500)

(define (stack->frame-list stack)
  (let loop ((i (1- (min (stack-length stack) %max-backtrace-frames)))
             (frames '()))
    (if (< i 0)
        frames
        (loop (1- i) (cons (stack-ref stack i) frames)))))

(define (drop-through-last pred frames)
  "Drops FRAMES up to and including the last frame satisfying PRED.
Returns FRAMES unchanged if no frame does."
  (let loop ((rest frames) (result frames))
    (cond
     ((null? rest) result)
     ((pred (car rest)) (loop (cdr rest) (cdr rest)))
     (else (loop (cdr rest) result)))))

(define (frame-has-source-file? frame)
  (let ((source (frame-source frame)))
    (and source (string? (source:file source)))))

(define (trim-outer-internal-frames frames)
  "Drops the outermost frames that belong to Guile's libraries or have
no source file, such as the machinery of `load'.  Never drops every
frame."
  (let ((trimmed (reverse (drop-while
                           (lambda (f)
                             (or (guile-internal-frame? f)
                                 (not (frame-has-source-file? f))))
                           (reverse frames)))))
    (if (null? trimmed) frames trimmed)))

(define (gdn-error-frames stack-tag)
  "Call from within a pre-unwind exception handler.  Returns the list
of frames, innermost first, between the point where the exception was
raised and the prompt STACK-TAG, without the frames of Guile's exception
machinery or of the handler itself."
  (let* ((frames (stack->frame-list (make-stack #t 0 stack-tag)))
         ;; Everything up to the raise is the handler and its callers.
         (frames (drop-through-last
                  (lambda (f) (eq? (frame-procedure-name f) 'raise-exception))
                  frames))
         ;; Then drop helpers like `error' and `throw' so the
         ;; innermost frame is the code that raised the exception.
         (user (drop-while guile-internal-frame? frames)))
    (trim-outer-internal-frames (if (null? user) frames user))))

(define (gdn-frame-frames frame stack-tag)
  "Returns the list of frames, innermost first, from FRAME out to the
prompt STACK-TAG.  FRAME is kept even if it is in Guile's libraries,
since it may be the subject of a trap."
  (let ((frames (stack->frame-list (make-stack frame 0 stack-tag))))
    (if (null? frames)
        frames
        (let ((outer (trim-outer-internal-frames (cdr frames))))
          (cons (car frames)
                ;; If every outer frame is internal, the trim keeps
                ;; them all; drop them all instead.
                (if (every (lambda (f)
                             (or (guile-internal-frame? f)
                                 (not (frame-has-source-file? f))))
                           outer)
                    '()
                    outer))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; MODULES AND PROCEDURES

(define (absolute-source-file file)
  "Guile records the source files of its own libraries relative to the
load path.  Returns FILE as an absolute path if it can be found, or
else FILE itself."
  (cond
   ((not (string? file)) #f)
   ((absolute-file-name? file) file)
   ((%search-load-path file) => identity)
   (else file)))

(define (gdn-loaded-modules)
  "Returns the loaded modules, except Guidance's own, sorted by name."
  ;; Guile has no documented way to list the loaded modules.  Walking
  ;; the module tree from the root with `module-submodules' is how
  ;; Guile's own (system xref) finds them.
  (let ((seen (make-hash-table)))
    (let loop ((pending (list (resolve-module '() #f)))
               (modules '()))
      (if (null? pending)
          (sort modules
                (lambda (a b)
                  (string<? (object->string (module-name a))
                            (object->string (module-name b)))))
          (let* ((m (car pending))
                 (subs (filter (lambda (sub)
                                 (and (not (hashq-ref seen sub))
                                      (hashq-set! seen sub #t)))
                               (hash-map->list (lambda (k v) v)
                                               (module-submodules m)))))
            (loop (append subs (cdr pending))
                  (if (and (eq? (module-kind m) 'directory)
                           (pair? (module-name m))
                           (not (eq? (car (module-name m)) 'gdn)))
                      (cons m modules)
                      modules)))))))

(define (gdn-module-list)
  "Returns a vector with an entry #(NAME FILE) for each loaded module.
NAME is the module name as a string, like \"(ice-9 format)\".  FILE is
the absolute path of its source, or \"\" if it is not known."
  (list->vector
   (map (lambda (m)
          (vector (object->string (module-name m))
                  (or (absolute-source-file (module-filename m)) "")))
        (gdn-loaded-modules))))

(define (procedure-location proc)
  "Returns two values: the absolute source file of PROC and its 1-based
line, or #f and 0 if they are unknown."
  (let ((sources (if (program? proc) (program-sources proc) '())))
    (if (pair? sources)
        (let ((source (car sources)))     ; (ip file line . column)
          (values (absolute-source-file (cadr source))
                  (1+ (caddr source))))
        (values #f 0))))

(define (gdn-module-procedures module-name-string)
  "Returns a vector with an entry #(NAME FILE LINE TRAPPABLE?) for each
procedure defined in the module named by MODULE-NAME-STRING, sorted by
name.  FILE is an absolute path, or \"\" if it is unknown, in which case
LINE is 0.  Only compiled procedures are TRAPPABLE?."
  (let* ((name (false-if-exception
                (call-with-input-string module-name-string read)))
         (module (and (list? name)
                      (resolve-module name #f #f #:ensure #f)))
         (entries '()))
    (when module
      (module-for-each
       (lambda (sym var)
         (when (variable-bound? var)
           (let ((value (variable-ref var)))
             (when (procedure? value)
               (call-with-values (lambda () (procedure-location value))
                 (lambda (file line)
                   (set! entries
                     (cons (vector (symbol->string sym)
                                   (or file "")
                                   line
                                   (program? value))
                           entries))))))))
       module))
    (list->vector
     (sort entries (lambda (a b) (string<? (vector-ref a 0)
                                           (vector-ref b 0)))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; BREAKPOINTS AT SOURCE LINES

;; Guile's add-trap-at-source-location! finds procedures through
;; (system xref), whose index is not updated for top-level definitions
;; made by `load', and it only covers code loaded when the trap is
;; made.  Guidance's line traps instead attach themselves to each
;; procedure with code at the line: to those already loaded when the
;; trap is made, and to any other when it is first called.  So a
;; breakpoint can be set before its code is loaded, and survives the
;; program being loaded again.

(define (same-source-file? recorded file)
  (and (string? recorded)
       (or (string=? recorded file)
           (equal? (absolute-source-file recorded) file))))

(define (code-extent code)
  "Returns the start and end addresses of the procedure whose code
includes the address CODE, or #f and #f."
  (let ((info (find-program-debug-info code)))
    (if info
        (values (program-debug-info-addr info)
                (+ (program-debug-info-addr info)
                   (program-debug-info-size info)))
        (values #f #f))))

;; The source positions of a procedure.
;;
;; Guile's find-program-sources gives them for a procedure's code.  For
;; the code of a file's top level, compiled at the level that Guidance
;; uses, it gives none, though find-source-for-addr still knows where
;; each instruction of that code is from.  Then the positions are
;; found by asking it about each instruction in turn.  (Where two
;; positions begin at one instruction, that finds only the first.)

(define *code-sources* (make-hash-table))

(define (gdn-code-sources start)
  "The source positions of the procedure whose code starts at START,
in order, as find-program-sources returns them.  Kept once found."
  (or (hashv-ref *code-sources* start)
      (let ((sources
             (let ((sources (find-program-sources start)))
               (if (pair? sources)
                   sources
                   (call-with-values (lambda () (code-extent start))
                     (lambda (start end)
                       (if (not start)
                           '()
                           (let loop ((addr start) (last #f) (acc '()))
                             (if (>= addr end)
                                 (reverse! acc)
                                 (let ((source (false-if-exception
                                                (find-source-for-addr addr))))
                                   (if (and source
                                            (not (eqv? (source-post-pc source)
                                                       last)))
                                       (loop (+ addr 4)
                                             (source-post-pc source)
                                             (cons source acc))
                                       (loop (+ addr 4) last acc))))))))))))
        (hashv-set! *code-sources* start sources)
        sources)))

;; Decoding a procedure's line table from its debug information is
;; slow, and finding the code at a line looks at every loaded
;; procedure.  A procedure's code never changes once loaded, so each
;; table is decoded once and kept, keyed by the code's start address.
;; Only the REPL thread, which runs the traps, uses it.
(define *line-tables* (make-hash-table))

(define (code-line-table start end)
  "Returns the line table of the procedure whose code runs from START
to END: a list of entries (FILE LINE PC . NEXT-PC), one for each
source position."
  (or (hashv-ref *line-tables* start)
      (let ((table
             (let loop ((sources (gdn-code-sources start)) (acc '()))
               (if (null? sources)
                   (reverse! acc)
                   (let* ((source (car sources))
                          (next (if (pair? (cdr sources))
                                    (source-post-pc (cadr sources))
                                    end)))
                     (loop (cdr sources)
                           (cons (cons* (source-file source)
                                        (source-line source)
                                        (source-post-pc source)
                                        next)
                                 acc)))))))
        (hashv-set! *line-tables* start table)
        table)))

;; Where a frame is.
;;
;; Guile's frame-source answers with one of the source positions
;; recorded at or before the frame's instruction.  At the optimization
;; level that Guidance compiles at, two are often recorded at the same
;; instruction: the first for what is left of an enclosing form, such
;; as the `define' or the `let', and the second for the statement
;; that begins there.  frame-source gives the first, so that a
;; program paused at the start of line 7 was said to be on line 1.
;; Here the last of them is taken, the innermost.
;;
;; A frame that is not the innermost is at the instruction that its
;; call returns to.  That is still within the call's own position:
;; at this level a call is followed by an instruction that tidies up
;; after it.

(define *source-tables* (make-hash-table))

(define (code-source-table start)
  "The source positions of the procedure whose code starts at START,
in order, each in the form that frame-source returns: (PC FILE LINE .
COLUMN).  Kept once made, like the line tables."
  (or (hashv-ref *source-tables* start)
      (let ((table (map (lambda (source)
                          (cons* (source-post-pc source)
                                 (source-file source)
                                 (source-line source)
                                 (source-column source)))
                        (gdn-code-sources start))))
        (hashv-set! *source-tables* start table)
        table)))

(define (gdn-frame-source frame)
  "Returns the source position that FRAME is at, in the form that
frame-source returns, or #f."
  (let ((ip (frame-instruction-pointer frame)))
    (call-with-values (lambda () (code-extent ip))
      (lambda (start end)
        ;; A position in one of Guile's own files, inside a procedure
        ;; of the program, is where a macro of Guile's, such as `load',
        ;; was expanded: the program is on the line that uses the
        ;; macro, the last position of its own.
        (let loop ((sources (if start (code-source-table start) '()))
                   (found #f)
                   (found-own #f))
          (if (and (pair? sources) (<= (car (car sources)) ip))
              (loop (cdr sources)
                    (car sources)
                    (if (guile-internal-file? (cadr (car sources)))
                        found-own
                        (car sources)))
              (or found-own found (frame-source frame))))))))

(define (code-line-ranges code file line)
  "Returns the instruction ranges, as a list of absolute (START . END)
pairs, of the code at LINE of FILE in the procedure whose code begins
at CODE.  LINE is 0-based.  Returns '() if the procedure has no code
at LINE.  (Lines with no code are not moved to the next line with
code: procedures nest, so the next line may belong to another.)"
  (call-with-values (lambda () (code-extent code))
    (lambda (start end)
      (if start
          (filter-map (lambda (entry)
                        (and (eqv? (cadr entry) line)
                             (same-source-file? (car entry) file)
                             (cddr entry)))
                      (code-line-table start end))
          '()))))

(define (procedures-at-line file line)
  "Returns a list of (CODE . RANGES) for the compiled procedures in the
loaded modules that have code at LINE (0-based) of FILE, where CODE is
the address of the procedure's code."
  (let ((seen (make-hash-table)))
    (append-map
     (lambda (module)
       (let ((found '()))
         (module-for-each
          (lambda (sym var)
            (when (variable-bound? var)
              (let ((value (variable-ref var)))
                (when (and (program? value)
                           (not (hashv-ref seen (program-code value))))
                  (let* ((code (program-code value))
                         (ranges (code-line-ranges code file line)))
                    (hashv-set! seen code #t)
                    (when (pair? ranges)
                      (set! found (cons (cons code ranges) found))))))))
          module)
         found))
     (gdn-loaded-modules))))

(define (gdn-loaded-code-at-line? file user-line)
  "True if a loaded procedure has code at USER-LINE (1-based) of FILE."
  (pair? (procedures-at-line file (1- user-line))))

(define (ip-in-ranges? ip ranges)
  (any (lambda (range) (and (<= (car range) ip) (< ip (cdr range))))
       ranges))

(define (code-range-trap code ranges handler current-frame)
  "An enabled low-level trap calling HANDLER when execution enters
RANGES in the procedure whose code begins at CODE."
  (call-with-values (lambda () (code-extent code))
    (lambda (start end)
      (trap-at-procedure-ip-in-range
       ;; The procedure itself is only needed to recognize its frames,
       ;; which OUR-FRAME? does from the code's addresses instead.
       identity ranges handler
       #:current-frame current-frame
       #:our-frame? (lambda (frame)
                      (let ((ip (frame-instruction-pointer frame)))
                        (and (<= start ip) (< ip end))))))))

(define* (gdn-trap-at-line file user-line handler #:optional (current-frames '()))
  "Creates an enabled low-level trap that calls HANDLER with the frame
whenever execution reaches USER-LINE (1-based) of FILE, an absolute
path.

CURRENT-FRAMES are the frames of a paused program.  Those already at
the line will return into it when the program resumes; that is not
reaching the line, so their first hit is ignored."
  (define line (1- user-line))
  (define (enable current-frames)
    (let ((subtraps '())
          (covered (make-hash-table))    ; code address -> #t
          (seen (make-hash-table))       ; entry address -> #t
          (already-there #f))
      (define (line-handler frame)
        (let ((address (frame-address frame)))
          (if (memv address already-there)
              (set! already-there (delv address already-there))
              (handler frame))))
      (define (attach! code ranges current-frame)
        (hashv-set! covered code #t)
        (set! subtraps
          (cons (code-range-trap code ranges line-handler current-frame)
                subtraps)))
      ;; Attach to procedures as they are called.
      (define (apply-hook frame)
        (let ((ip (frame-instruction-pointer frame)))
          (unless (hashv-ref seen ip)
            (hashv-set! seen ip #t)
            (call-with-values (lambda () (code-extent ip))
              (lambda (start end)
                (when (and start (not (hashv-ref covered start)))
                  (let ((ranges (code-line-ranges start file line)))
                    (if (pair? ranges)
                        (attach! start ranges frame)
                        (hashv-set! covered start #t)))))))))
      ;; Attach to the procedures already loaded.
      (let ((loaded (procedures-at-line file line)))
        (set! already-there
          (filter-map (lambda (frame)
                        (and (ip-in-ranges? (frame-instruction-pointer frame)
                                            (append-map cdr loaded))
                             (frame-address frame)))
                      current-frames))
        (for-each (lambda (match) (attach! (car match) (cdr match) #f))
                  loaded))
      (vm-add-apply-hook! apply-hook)
      ;; The trap interface: calling it disables the trap and returns
      ;; a procedure that enables it again.
      (lambda* (#:optional frame)
        ;; Guile's procedure traps need a frame when disabled inside
        ;; their procedure, which is the case if the program was
        ;; stopped there; trap-state doesn't pass one.
        (let ((frame (or frame (stack-ref (make-stack #t) 0))))
          (vm-remove-apply-hook! apply-hook)
          (for-each (lambda (trap) (trap frame)) subtraps))
        (lambda* (#:optional frame)
          (enable '())))))
  (enable current-frames))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; BREAKPOINTS AT PROCEDURES

;; Guile's trap-at-procedure-call traps one procedure object.  Running
;; a program again defines its procedures again, as new objects, so
;; such a trap would silently stop firing.  Guidance's procedure traps
;; instead belong to a binding, a variable of a module, and trap calls
;; to whichever procedure it holds at the time.

(define (gdn-procedure-binding proc module)
  "Returns the variable that holds the procedure PROC and its name, a
symbol, as two values, or #f and #f if PROC is not the value of a
binding with its own name.  MODULE is looked in first, then the other
loaded modules."
  (let ((name (procedure-name proc)))
    (define (binding-in module)
      (let ((variable (module-variable module name)))
        (and variable
             (variable-bound? variable)
             (eq? (variable-ref variable) proc)
             variable)))
    (let ((variable (and (symbol? name)
                         (or (binding-in module)
                             (any binding-in (gdn-loaded-modules))))))
      (if variable
          (values variable name)
          (values #f #f)))))

(define (gdn-trap-at-binding variable handler)
  "Creates an enabled low-level trap that calls HANDLER with the frame
whenever the procedure that VARIABLE holds at the time is called.  As
with Guile's own procedure traps, procedures that share their code,
such as the closures made by one `lambda', are not told apart."
  (define (apply-hook frame)
    (when (variable-bound? variable)
      (let ((proc (variable-ref variable)))
        (when (and (program? proc)
                   (= (frame-instruction-pointer frame) (program-code proc)))
          (handler frame)))))
  ;; The trap interface: calling an enabled trap disables it and
  ;; returns a procedure that enables it again, and so on.
  (define (enable)
    (vm-add-apply-hook! apply-hook)
    (lambda* (#:optional frame)
      (vm-remove-apply-hook! apply-hook)
      (lambda* (#:optional frame)
        (enable))))
  (enable))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; BACKTRACE

;; This is trying to push the frame and variable info into a compact form.
;; Each vector entry should be
;; - call (string): a function-call-like string, e.g. "(func 10)"
;; - filename (string)
;; - line (integer): the line number in file
;; - column (integer): the column number
;; - nargs (integer): the number of arguments in this function call
;; - bindings (vector): a vector bindings, both arguments and locals
;;
;; The bindings themselves are each a vector
;; - name (string)
;; - argument (boolean)
;; - representation (string)
;; - value (string)
;; - extra (string)
(define (call-argument-count args)
  "The number of arguments in ARGS, the arguments of a call
representation.  When a rest argument is not available, Guile gives
them as an improper list, ending in _ rather than ()."
  (let loop ((args args) (n 0))
    (if (pair? args) (loop (cdr args) (1+ n)) n)))

(define (argument-binding-count frame nargs)
  "The number of FRAME's bindings that are its procedure's arguments.
They come first, in the order of the procedure's arity: the closure, if
it has one, then the required, optional, rest, and keyword arguments.
NARGS, the number of arguments in the call, is the guess when the arity
cannot be found."
  (let ((arity (false-if-exception
                (find-program-arity (frame-instruction-pointer frame)))))
    (if arity
        (+ (if (arity-has-closure? arity) 1 0)
           (arity-nreq arity)
           (arity-nopt arity)
           (if (arity-has-rest? arity) 1 0)
           (length (arity-keyword-args arity)))
        nargs)))

(define (frame->backtrace-entry frame top-frame?)
  "A backtrace entry for FRAME.  This must not fail: it is called while
the program is paused in a VM hook, and an exception that unwinds
through a hook can corrupt the program.  So if anything goes wrong,
the entry just says less."
  (catch #t
    (lambda () (frame->backtrace-entry* frame top-frame?))
    (lambda args
      (vector (format #f "(~a)" (or (false-if-exception
                                     (frame-procedure-name frame))
                                    "λ"))
              "" 0 0 0 (vector)))))

(define (frame-arity frame)
  (false-if-exception
   (find-program-arity (frame-instruction-pointer frame))))

(define (frame-parameter-names frame)
  "The names of the required, optional and rest parameters of the
procedure that FRAME runs, in order, as far as its debugging
information says."
  (let* ((arity (frame-arity frame))
         (alist (if arity (arity-arguments-alist arity) '()))
         (rest (assq-ref alist 'rest)))
    (append (or (assq-ref alist 'required) '())
            (or (assq-ref alist 'optional) '())
            (if (symbol? rest) (list rest) '()))))

(define (own-closure? frame name value)
  "True for the variable named `closure' that the compiler gives a
procedure for itself, which is no variable of the program."
  (and (eq? name 'closure)
       (program? value)
       (call-with-values
           (lambda () (code-extent (frame-instruction-pointer frame)))
         (lambda (start end)
           (eqv? start (program-code value))))))

;; The variables of a frame.
;;
;; Guile's frame-bindings says which variables are defined where a
;; frame is.  For code compiled at the level that Guidance uses, it is
;; one instruction behind for a procedure's parameters: they are
;; recorded as defined from the first instruction of its body, and
;; frame-bindings counts a variable from the instruction after the one
;; it is recorded at.  So a procedure paused at the first instruction
;; of its body, or failing there, had no parameters.  Guidance adds
;; the required parameters when the frame is at exactly that
;; instruction.  They are in place by then: the instructions before
;; it check and arrange the arguments.
;;
;; Only those.  For other variables the address recorded can be that
;; of the instruction that stores the value, and until it has run the
;; variable's place holds nothing that can be read: printing what is
;; there has crashed Guile.
;;
;; On entering a procedure, before the first instruction of its body,
;; no variable is defined at all.  The values that the procedure was
;; called with are known, though, as frame-call-representation shows,
;; so the required parameters are given those.

(define (parameters-from-here frame)
  "The required parameters that are defined from exactly the
instruction that FRAME is at, as a list of #(NAME INDEX SLOT
REPRESENTATION)."
  (let ((arity (frame-arity frame)))
    (if (not arity)
        '()
        (let ((offset (- (frame-instruction-pointer frame)
                         (arity-low-pc arity)))
              (required (or (assq-ref (arity-arguments-alist arity)
                                      'required)
                            '())))
          (let loop ((defs (arity-definitions arity)) (index 0))
            (cond
             ((null? defs) '())
             ((and (vector? (car defs))
                   (= (vector-length (car defs)) 4)
                   (eqv? (vector-ref (car defs) 1) offset)
                   (eq? (vector-ref (car defs) 3) 'scm)
                   (memq (vector-ref (car defs) 0) required))
              (cons (vector (vector-ref (car defs) 0) index
                            (vector-ref (car defs) 2)
                            (vector-ref (car defs) 3))
                    (loop (cdr defs) (1+ index))))
             (else (loop (cdr defs) (1+ index)))))))))

(define (closure-from-here? frame)
  "True if the procedure's own `closure' variable is defined from
exactly the instruction that FRAME is at, as the parameters are at the
first instruction of the body."
  (let ((arity (frame-arity frame)))
    (and arity
         (let ((offset (- (frame-instruction-pointer frame)
                          (arity-low-pc arity))))
           (any (lambda (def)
                  (and (vector? def)
                       (= (vector-length def) 4)
                       (eq? (vector-ref def 0) 'closure)
                       (eqv? (vector-ref def 1) offset)
                       (eqv? (vector-ref def 2) 0)
                       (eq? (vector-ref def 3) 'scm)))
                (arity-definitions arity))))))

(define (entering-procedure? frame)
  "True if FRAME is at the very start of its procedure."
  (let ((arity (frame-arity frame)))
    (and arity
         (eqv? (frame-instruction-pointer frame) (arity-low-pc arity)))))

;; The variables that a procedure takes from the procedures around it.
;;
;; A procedure made inside another, such as the body of a named let or
;; a lambda that a procedure returns, can use the variables of the one
;; it was made in.  Guile keeps their values in the procedure object,
;; in the order in which its compiler met them, and keeps no record of
;; their names.  The debugging information has nothing on them.
;;
;; So Guidance works the names out again.  It reads the source file,
;; expands each form and prepares it as the compiler did, and asks the
;; compiler's own analysis, split-closures, which variables each
;; procedure in it takes from outside, and in what order.  A frame's
;; procedure is found in the result by the line and column that it
;; starts at.
;;
;; This is only as good as the match between the file and the code
;; that is running.  So nothing is shown unless:
;;
;; - the code is in Guidance's cache of compiled files, compiled since
;;   the source last changed, and no file compiled by someone else, in
;;   another way, is in Guile's path for it.  Only the compiler that
;;   Guidance uses is known to lay a procedure's variables out so;
;; - one procedure only starts at that line and column; and
;; - it takes as many variables as the procedure object holds.
;;
;; A variable that is assigned to somewhere is kept in a box, a Guile
;; variable object, and its value is taken out of that.
;;
;; Expanding a file runs its macros again, and whatever it does in
;; eval-when; that is what compiling it did.  It is done once for a
;; file, the first time the program pauses in a procedure of it that
;; holds something.

(define (resolve-source-file file)
  "The full name of the source file that debugging information calls
FILE, or #f."
  (false-if-exception
   (cond
    ((not (string? file)) #f)
    ((and (absolute-file-name? file) (file-exists? file))
     (canonicalize-path file))
    ((search-path %load-path file) => canonicalize-path)
    ((file-exists? file) (canonicalize-path file))
    (else #f))))

(define (compiled-elsewhere? path)
  "True if Guile's path for compiled files has one for the source file
PATH, which Guile would load rather than one from the cache."
  (any (lambda (dir)
         (let ((dir (false-if-exception (canonicalize-path dir))))
           (and dir
                (string-prefix? (string-append dir "/") path)
                (let* ((relative (substring path (1+ (string-length dir))))
                       (dot (string-rindex relative #\.))
                       (base (if dot (substring relative 0 dot) relative)))
                  (and (search-path %load-compiled-path
                                    (string-append base ".go"))
                       #t)))))
       %load-path))

(define (compiled-by-guidance? path)
  "True if the code of the source file PATH that is running was
compiled by Guidance: it is in the cache, no older than the source,
and nothing takes its place."
  (false-if-exception
   (let ((cached (string-append %compile-fallback-path path ".go")))
     (and (file-exists? cached)
          (>= (stat:mtime (stat cached)) (stat:mtime (stat path)))
          (not (compiled-elsewhere? path))))))

(define (lexical-names exp)
  "A table from each lexical variable of the Tree-IL EXP to its name."
  (let ((names (make-hash-table))
        (fold (@ (language tree-il) tree-il-fold))
        (ref? (@ (language tree-il) lexical-ref?))
        (ref-name (@ (language tree-il) lexical-ref-name))
        (ref-gensym (@ (language tree-il) lexical-ref-gensym))
        (set? (@ (language tree-il) lexical-set?))
        (set-name (@ (language tree-il) lexical-set-name))
        (set-gensym (@ (language tree-il) lexical-set-gensym)))
    (fold (lambda (x seed)
            (cond
             ((ref? x) (hashq-set! names (ref-gensym x) (ref-name x)))
             ((set? x) (hashq-set! names (set-gensym x) (set-name x))))
            seed)
          (lambda (x seed) seed)
          #f
          exp)
    names))

(define (file-closure-variables path)
  "A table for the source file PATH: from the (LINE . COLUMN) that a
procedure in it starts at, both counted from 0, to the list of
variables that the procedure takes from outside, each (NAME . BOXED?),
in the order in which the procedure object holds them; or to
`ambiguous' if two procedures start there and differ."
  (let ((table (make-hash-table))
        (split-closures
         (@@ (language tree-il compile-bytecode) split-closures))
        (canonicalize
         (@@ (language tree-il compile-bytecode) canonicalize))
        (closure-code
         (@@ (language tree-il compile-bytecode) closure-code))
        (closure-free-vars
         (@@ (language tree-il compile-bytecode) closure-free-vars))
        (make-lowerer (@ (language tree-il optimize) make-lowerer))
        (tree-il-src (@ (language tree-il) tree-il-src))
        (compile (@ (system base compile) compile)))
    (define (note! closure names assigned)
      (let ((src (tree-il-src (closure-code closure)))
            (free (map (lambda (sym)
                         (cons (hashq-ref names sym)
                               (and (hashq-ref assigned sym) #t)))
                       (closure-free-vars closure))))
        (when (and src (pair? free))
          (let* ((key (cons (assq-ref src 'line) (assq-ref src 'column)))
                 (had (hash-ref table key)))
            (hash-set! table key
                       (if (or (not had) (equal? had free))
                           free
                           'ambiguous))))))
    (false-if-exception
     (save-module-excursion
      (lambda ()
        (set-current-module (make-fresh-user-module))
        (call-with-input-file path
          (lambda (port)
            (set-port-encoding! port (or (file-encoding port) "UTF-8"))
            (let loop ()
              (let ((form (read-syntax port)))
                (unless (eof-object? form)
                  (let* ((env (current-module))
                         (exp (compile form #:from 'scheme #:to 'tree-il
                                       #:env env #:warning-level 0))
                         (lower (make-lowerer ((@ (system base compile)
                                                 default-optimization-level))
                                              %auto-compilation-options))
                         (exp (canonicalize (lower exp env)))
                         (names (lexical-names exp)))
                    (call-with-values (lambda () (split-closures exp))
                      (lambda (closures assigned)
                        (for-each (lambda (closure)
                                    (note! closure names assigned))
                                  closures))))
                  (loop)))))))))
    table))

;; The tables of file-closure-variables, by file name, each with the
;; time the file was last changed.
(define *closure-variables* (make-hash-table))

(define (closure-variable-names path line column)
  "The variables that the procedure starting at LINE and COLUMN of the
source file PATH takes from outside, as file-closure-variables has
them, or #f if they are not known."
  (let* ((mtime (false-if-exception (stat:mtime (stat path))))
         (cached (hash-ref *closure-variables* path))
         (table (if (and cached (eqv? (car cached) mtime))
                    (cdr cached)
                    (let ((table (and mtime
                                      (compiled-by-guidance? path)
                                      (file-closure-variables path))))
                      (hash-set! *closure-variables* path (cons mtime table))
                      table)))
         (found (and table (hash-ref table (cons line column)))))
    (and (pair? found) found)))

(define (frame-closure-variables frame closure)
  "The variables that the procedure CLOSURE, which FRAME runs, takes
from the procedures around it, as a list of (NAME . VALUE); none if
they cannot be told for certain."
  (or (false-if-exception
       (let* ((start (program-code closure))
              (count (program-num-free-variables closure))
              (sources (if (zero? count) '() (gdn-code-sources start)))
              (source (and (pair? sources) (car sources)))
              (path (and source (resolve-source-file (source-file source))))
              (names (and path
                          (not (guile-internal-file? path))
                          (closure-variable-names
                           path (source-line source)
                           (source-column source)))))
         (if (and names (= (length names) count))
             (let loop ((names names) (index 0) (acc '()))
               (if (null? names)
                   (reverse! acc)
                   (let* ((name (caar names))
                          (boxed? (cdar names))
                          (held (program-free-variable-ref closure index))
                          (acc (cond
                                ((not (symbol? name)) acc)
                                ((not boxed?) (acons name held acc))
                                ((and (variable? held) (variable-bound? held))
                                 (acons name (variable-ref held) acc))
                                (else acc))))
                     (loop (cdr names) (1+ index) acc))))
             '())))
      '()))

(define (gdn-frame-variables frame top-frame? call)
  "Returns the variables of the program in FRAME, as a list of #(NAME
ARGUMENT? REPRESENTATION VALUE), a name at most once.  TOP-FRAME? is
true if FRAME is the frame that is executing.  CALL is its
frame-call-representation, or #f."
  (let* ((argument-count (argument-binding-count frame 0))
         (parameters (frame-parameter-names frame))
         (variables '())
         ;; The procedure that FRAME runs, once Guile has named it.
         (closure #f))
    (define (add! name argument? representation value)
      (cond
       ((not name) #f)
       ((own-closure? frame name value)
        (set! closure value))
       ((find (lambda (v) (eq? (vector-ref v 0) name)) variables) #f)
       (else
        (set! variables
          (cons (vector name argument? representation value) variables)))))
    ;; What Guile says.
    (for-each
     (lambda (binding)
       (when (gdn-binding-readable? frame binding)
         (catch #t
           (lambda ()
             (add! (binding-name binding)
                   (< (binding-index binding) argument-count)
                   (binding-representation binding)
                   (binding-ref binding)))
           (lambda args #f))))
     (or (false-if-exception (frame-bindings frame top-frame?)) '()))
    ;; The required parameters, at the first instruction of the body.
    ;; If a parameter is there already, this is not that instruction.
    (let ((here (parameters-from-here frame))
          (have (map (lambda (v) (vector-ref v 0)) variables)))
      (unless (any (lambda (name) (memq name parameters)) have)
        (for-each
         (lambda (def)
           (when (< (vector-ref def 2) (frame-num-locals frame))
             (catch #t
               (lambda ()
                 (add! (vector-ref def 0)
                       (< (vector-ref def 1) argument-count)
                       (vector-ref def 3)
                       (frame-local-ref frame (vector-ref def 2)
                                        (vector-ref def 3))))
               (lambda args #f))))
         here)))
    ;; On entry: the required parameters, from the call.
    (when (and top-frame? (entering-procedure? frame) (pair? call))
      (let loop ((names (or (assq-ref (arity-arguments-alist
                                       (frame-arity frame))
                                      'required)
                            '()))
                 (values (cdr call)))
        (when (and (pair? names) (pair? values))
          (unless (eq? (car values) '_)
            (add! (car names) #t 'scm (car values)))
          (loop (cdr names) (cdr values)))))
    ;; Last, what the procedure takes from the procedures around it,
    ;; where a variable of its own does not have the name.  It can
    ;; hold itself, as the body of a named let does to call itself
    ;; again; that is left out.
    ;; Guile does not name the procedure on entry, nor at the first
    ;; instruction of the body.  It is in the frame's first place at
    ;; both: that is where a call puts it.
    (unless closure
      (when (and (or (and top-frame? (entering-procedure? frame))
                     (closure-from-here? frame))
                 (positive? (frame-num-locals frame)))
        (let ((value (false-if-exception (frame-local-ref frame 0 'scm))))
          (when (own-closure? frame 'closure value)
            (set! closure value)))))
    (when closure
      (for-each (lambda (variable)
                  (unless (eq? (cdr variable) closure)
                    (add! (car variable) #f 'scm (cdr variable))))
                (frame-closure-variables frame closure)))
    (reverse variables)))

(define (call-with-known-arguments call frame variables)
  "CALL, a frame-call-representation, with each required argument that
Guile could not read, shown as _, replaced by the value of that
parameter among VARIABLES, if it is there."
  (if (not (pair? call))
      call
      (cons (car call)
            (let loop ((arguments (cdr call))
                       (names (frame-parameter-names frame)))
              (cond
               ((not (pair? arguments)) arguments)
               ((null? names) arguments)
               (else
                (cons (let ((known (find (lambda (v)
                                           (eq? (vector-ref v 0) (car names)))
                                         variables)))
                        (if (and (eq? (car arguments) '_) known)
                            (vector-ref known 3)
                            (car arguments)))
                      (loop (cdr arguments) (cdr names)))))))))

(define (frame->backtrace-entry* frame top-frame?)
  ;; A frame may be inspected at any instruction, where some of its
  ;; information may not be available, so each part falls back to a
  ;; default rather than failing.  TOP-FRAME? tells Guile that FRAME
  ;; is the innermost frame, so arguments not yet copied into local
  ;; variables can still be read, e.g. at a procedure-call trap.
  (let* ((source (false-if-exception (gdn-frame-source frame)))
         (file (if source (or (source:file source) "") ""))
         (line (if source (source:line-for-user source) 0))
         (col (if source (source:column source) 0))
         (raw-call (false-if-exception
                    (frame-call-representation frame
                                               #:top-frame? top-frame?)))
         (variables (gdn-frame-variables frame top-frame? raw-call))
         (call (call-with-known-arguments raw-call frame variables))
         (nargs (if (pair? call) (call-argument-count (cdr call)) 0)))
    (vector
     (or (and (pair? call) (format-call call))
         (format #f "(~a)" (or (false-if-exception
                                (frame-procedure-name frame))
                               "λ")))
     file
     line
     col
     nargs
     (list->vector
      (filter-map (lambda (variable)
                    (false-if-exception (unpack-variable variable)))
                  variables)))))

(define* (gdn-get-backtrace frames #:optional top-frame?)
  "FRAMES is a list of frames, innermost first, as returned by
gdn-error-frames or gdn-frame-frames, or #f for an empty backtrace.
TOP-FRAME? should be true if the first frame is the one executing, as
when the program is paused by a trap.  Returns a vector of backtrace
entries, as described above."
  (if (and frames (pair? frames))
      (let ((entries
             (list->vector
              (cons (frame->backtrace-entry (car frames) top-frame?)
                    (map (lambda (f) (frame->backtrace-entry f #f))
                         (cdr frames))))))
        (name-top-level! entries)
        entries)
      (vector)))

(define (name-top-level! entries)
  "The outermost frame of a program, if it is a procedure with no name
and no arguments, is the top level of a file, or an expression from the
REPL: show it as such, rather than as (λ)."
  (let* ((last (1- (vector-length entries)))
         (entry (vector-ref entries last)))
    (when (and (string=? (vector-ref entry 0) "(λ)")
               (zero? (vector-ref entry 4)))
      (vector-set! entry 0 "(top level)"))))

(define (object->extra-info x)
  (cond
   ;; ((procedure? x)
   ;;  (or (procedure-name x) "λ"))
   ;; ((and (variable? x) (variable-bound? x))
   ;;  (value->string (variable-ref x)))
   ;; ((and (variable? x) (not (variable-bound? x)))
   ;;  "undefined")
   ((fluid? x)
    (object->string (or (false-if-exception (fluid-ref x)) "unbound")))
   (else
    "")))

(define (format-call call)
  "Formats a call representation (PROCEDURE-NAME ARG ...), with each
argument on its own line.  The arguments may be an improper list,
ending in _ for a rest argument that is not available.

The arguments are written as `write' does, as in the Value column, so
that the string \"Bob\" is not taken for the symbol Bob.  Guile's _,
for an argument that is not available, is a symbol, and stays _."
  (with-output-to-string
    (lambda ()
      (display "(")
      ;; Guile gives _ for a procedure with no name.
      (display (if (memq (car call) '(#f _)) 'λ (car call)))
      (let loop ((args (cdr call)))
        (cond
         ((pair? args)
          (newline)
          (display "  ")
          (write (car args))
          (loop (cdr args)))
         ((null? args) #t)
         (else
          (newline)
          (display "  . ")
          (write args))))
      (display ")"))))

;; The number of local slots in a frame.  Guile does not export this,
;; but its own frame-call-representation uses it for the same check as
;; gdn-binding-readable?, and there is no other way to make it.
(define frame-num-locals (@@ (system vm frame) frame-num-locals))

;; Reads a local slot of a frame.  Not exported either; binding-ref is
;; made of it, and gdn-frame-variables needs it for the variables that
;; Guile's frame-bindings does not yet count as defined.
(define frame-local-ref (@@ (system vm frame) frame-local-ref))

(define (gdn-binding-readable? frame binding)
  "True if BINDING's slot is within FRAME, so that its value can be
read.  A frame can have bindings beyond its locals, as Guile notes in
frame-call-representation, especially at an instruction in the middle
of a procedure; reading one of those reads past the frame, and can
crash Guile when the value is printed."
  (< (binding-slot binding) (frame-num-locals frame)))

(define (unpack-variable variable)
  "A binding of the backtrace, as described above, from one of the
variables that gdn-frame-variables returns."
  (let ((val (vector-ref variable 3)))
    (vector
     (symbol->string (vector-ref variable 0))
     (vector-ref variable 1)
     (object->string (vector-ref variable 2))
     (object->string val)
     (object->extra-info val))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; ENVIRONMENT INFO
(define (memory-string x)
  (cond
   ((< x 1000)
    (format #f "~d B" x))
   ((< x 1000000)
    (format #f "~5f kB" (/ x 1000)))
   ((< x 1000000000)
    (format #f "~5f MB" (/ x 1000000)))
   ((< x 1000000000000)
    (format #f "~5f GB" (/ x 1000000000)))
   (else
    (format #f "~5f TB" (/ x 1000000000000)))))

(define (time-string x)
  (cond
   ((< x 0.001)
    (format #f "~5f µs" (* x 1000000)))
   ((< x 1)
    (format #f "~5f ms" (* x 1000)))
   ((< x 60)
    (format #f "~4f s" x))
   ((< x 3600)
    (format #f "~4f m" (/ x 60)))
   ((< x (* 24 3600))
    (format #f "~4f hr" (/ x 3600)))
   (else
    (format #f "~4f days" (/ x (* 24 3600))))))

(define (get-locale-information)
  (vector
   (vector "LC_ALL" (setlocale LC_ALL))
   (vector "LC_COLLATE" (setlocale LC_COLLATE))
   (vector "LC_CTYPE" (setlocale LC_CTYPE))
   (vector "LC_MESSAGES" (setlocale LC_MESSAGES))
   (vector "LC_MONETARY" (setlocale LC_MONETARY))
   (vector "LC_NUMERIC" (setlocale LC_NUMERIC))
   (vector "LC_TIME" (setlocale LC_TIME))))

(define (get-system-information)
  (let ((un (uname)))
    (vector
     (vector "OS Name" (utsname:sysname un))
     (vector "Node Name" (utsname:nodename un))
     (vector "Release" (utsname:release un))
     (vector "Version" (utsname:version un))
     (vector "Machine" (utsname:machine un))
     (vector "Host Name" (gethostname))
     )))

;; Lookups that can fail, e.g. in a container with no login session
;; or when the UID has no passwd entry.  They return #f on failure.
(define (safe-passwd id) (false-if-exception (getpw id)))
(define (safe-group id) (false-if-exception (getgr id)))
(define (passwd-field accessor pw) (if pw (accessor pw) #f))
(define (group-field accessor gr) (if gr (accessor gr) #f))

(define (get-process-information)
  (vector
   (vector "CWD" (getcwd))
   (vector "file creation umask" (format #f "~5,'0o" (umask)))
   (vector "PID" (number->string (getpid)))
   (vector "Groups" (format #f "~S" (getgroups)))
   (vector "PPID" (number->string (getppid)))
   (vector "UID" (number->string (getuid)))
   (vector "UID Name" (passwd-field passwd:name (safe-passwd (getuid))))
   (vector "GID" (number->string (getgid)))
   (vector "GID Name" (group-field group:name (safe-group (getgid))))
   (vector "EUID" (number->string (geteuid)))
   (vector "EUID Name" (passwd-field passwd:name (safe-passwd (geteuid))))
   (vector "EGID" (number->string (getegid)))
   (vector "EGID Name" (group-field group:name (safe-group (getegid))))
   (vector "PGRP" (number->string (getpgrp)))
   (vector "Processor Count" (number->string (or (false-if-exception (total-processor-count)) 0)))
   (vector "Processors Used" (number->string (or (false-if-exception (current-processor-count)) 0)))
   ))

(define (get-environment-variables)
  (let ((EV (sort (environ) string-ci<?)))
    (list->vector
     (map (lambda (entry)
            (let ((split-location (string-index entry #\=)))
              (vector (string-take entry split-location)
                      (string-drop entry (1+ split-location)))))
          EV))))

(define (get-time-entries)
  (let* ((timeofday (gettimeofday))
         (timeofday-sec (car timeofday))
         (timeofday-usec (cdr timeofday))
         (curtime (current-time))
         (now-local (localtime curtime))
         (now-gmt (gmtime curtime))
         (now-cpu (times)))
    (vector
     (vector "Seconds in Epoch" (number->locale-string (+ timeofday-sec (/ timeofday-usec 1000000))))
     (vector "GMT" (strftime "%c" now-gmt))
     (vector "GMT Day of Year" (number->locale-string (tm:yday now-gmt)))
     (vector "Local Time Zone" (tm:zone now-local))
     (vector "Time Zone Seconds from GMT" (number->locale-string (tm:gmtoff now-local)))
     (vector "Local Time" (strftime "%c" now-local))
     (vector "Local Day of Year" (number->locale-string (tm:yday now-local)))
     (vector "Daylight Savings" (cond ((= 0 (tm:isdst now-local)) "no")
                                      ((< 0 (tm:isdst now-local)) "yes")
                                      ((> 0 (tm:isdst now-local)) "unknown")))
     (vector "CPU Clock Time" (time-string (/ (tms:clock now-cpu)
                                                  (exact->inexact internal-time-units-per-second))))
     (vector "CPU Process Time" (time-string (/ (tms:utime now-cpu)
                                                    (exact->inexact internal-time-units-per-second))))
     (vector "CPU System Time" (time-string (/ (tms:stime now-cpu)
                                                   (exact->inexact internal-time-units-per-second))))
     (vector "CPU CU Time" (time-string (tms:cutime now-cpu)))
     (vector "CPU CS Time" (time-string (tms:cstime now-cpu)))
     (vector "Guile Time Units Per Sec" (number->locale-string internal-time-units-per-second))
     (vector "Guile Real Time" (time-string (/ (get-internal-real-time) (exact->inexact internal-time-units-per-second))))
     (vector "Guile Run Time" (time-string (/ (get-internal-run-time)
                                                  (exact->inexact internal-time-units-per-second)))))))

(define (get-user-information-entries)
  (let ((uid-pw (safe-passwd (getuid)))
        (euid-pw (safe-passwd (geteuid)))
        (gid-gr (safe-group (getgid)))
        (egid-gr (safe-group (getegid))))
    (define (pw-num accessor pw)
      (and pw (number->string (accessor pw))))
    (define (gr-num accessor gr)
      (and gr (number->string (accessor gr))))
    (vector
     (vector "Login Name" (false-if-exception (getlogin)))
     (vector "User Name" (passwd-field passwd:name uid-pw))
     (vector "User ID" (number->string (getuid)))
     (vector "User Group ID" (pw-num passwd:gid uid-pw))
     (vector "User Full Name" (passwd-field passwd:gecos uid-pw))
     (vector "User Shell" (passwd-field passwd:shell uid-pw))
     (vector "User Home" (passwd-field passwd:dir uid-pw))
     (vector "Group Name" (group-field group:name gid-gr))
     (vector "Group ID" (number->string (getgid)))
     (vector "Effective User Name" (passwd-field passwd:name euid-pw))
     (vector "Effective User ID" (number->string (geteuid)))
     (vector "Effective User Group ID" (pw-num passwd:gid euid-pw))
     (vector "Effective User Full Name" (passwd-field passwd:gecos euid-pw))
     (vector "Effective User Shell" (passwd-field passwd:shell euid-pw))
     (vector "Effective User Home" (passwd-field passwd:dir euid-pw))
     (vector "Effective Group Name" (group-field group:name egid-gr))
     (vector "Effective Group ID" (number->string (getegid))))))

(define (get-gc-stats)
  (let ((x (gc-stats)))
    (vector 
     (vector "GC Time Taken" (time-string (/ (assoc-ref x 'gc-time-taken) (exact->inexact internal-time-units-per-second))))
     (vector "Heap Size" (memory-string (assoc-ref x 'heap-size)))
     (vector "Heap Free Size" (memory-string (assoc-ref x 'heap-free-size)))
     (vector "Heap Total Allocated" (memory-string (assoc-ref x 'heap-total-allocated)))
     (vector "Heap Allocated Since GC" (memory-string (assoc-ref x 'heap-allocated-since-gc)))
     (vector "Protected Objects" (number->locale-string (assoc-ref x 'protected-objects)))
     (vector "GC Events" (number->locale-string (assoc-ref x 'gc-times)))
     ;; (vector "GC Live Object Stats" (gc-live-object-stats))
     )))

;; The return value is a vector
;; Each entry is a 2-element vector that is #(category entries)
;; - category is a string
;; - entries is a vector. Each entry is a 2-element vector that is #(key val)
;;   - key is a string
;;   - val is a string
;;
;; Every key and value is guaranteed to be a string, since the C side
;; converts them with scm_to_utf8_string.  Unknown values become "".
(define (->display-string x)
  (cond
   ((string? x) x)
   ((not x) "")
   (else (object->string x))))

(define (sanitize-entries entries)
  (vector-map (lambda (i entry)
                (vector (->display-string (vector-ref entry 0))
                        (->display-string (vector-ref entry 1))))
              entries))

(define (category name thunk)
  "Builds one environment category. If THUNK throws, the category is
shown with a single row describing the error."
  (vector name
          ""
          (sanitize-entries
           (catch #t
             thunk
             (lambda (key . args)
               (vector (vector "error" (format #f "~a ~s" key args))))))))

(define (gdn-get-environment)
  "Lots of info about the current running environment."
  (vector
   (category "system" get-system-information)
   (category "memory" get-gc-stats)
   (category "environment" get-environment-variables)
   (category "locale" get-locale-information)
   (category "process" get-process-information)
   (category "time" get-time-entries)
   (category "user" get-user-information-entries)))
