Guidance: Plan
==============

Status at version 0.2.1, 2026-12-03.  Guidance works as a debugger
for Guile programs: breakpoints at lines and procedures, stepping,
Pause, error mode, and the stack and variables of a paused program.
It is built and tested on Ubuntu 26.04, with GTK 4.22, GLib 2.88 and
Guile 3.0.11; a clean build has no warnings, and `meson test` passes
5 of 5, plain and under ASan and UBSan.

This document has two parts.  First, what is open: the decisions
that stand, the faults that are known and not fixed, the limits, and
what might be done next.  Then, under "Completed, Old, and
Historical Planning Information", everything that was planned and
done to get here, kept as it was written.

## Decisions

Assumed; revisit if needed.

1. Keep the current architecture: Guile runs on a worker thread in the
   same process, talking to GTK over PTYs.
2. Minimum versions: GTK >= 4.22, GLib >= 2.88, Guile >= 3.0.11:
   what Ubuntu 26.04 has.  Everything is baselined to that.  (They
   were GTK 4.10 and Guile 3.0.9 until Phase 8; see there.)
3. Procedure breakpoints are supported for compiled code; loaded files
   are auto-compiled.

## Known faults, not fixed

Each was seen on one of the small programs of `tests/review/`, named
in the item.  The story of how they were found, and of their
neighbours that were fixed, is in Phase 7 below.

### What is shown while paused

- [ ] **Variables of an enclosing procedure cannot be seen.**  At the
      `_break_` inside the counter of `h-closure.scm`, `count` is not
      listed and is unbound in expressions.  The list shows only
      `closure`, the procedure itself, as an "argument".

      Unchanged at the low optimization level, except that `closure`
      is no longer listed.

      Not to be fixed in Guidance.  The values are in the procedure
      object, but Guile records no names for them.  A fix was
      written that worked the names out again, by reading the source
      file, expanding it as the compiler did, and asking the
      compiler's own analysis; it worked, and was taken out.  A
      debugger should present the stack as it is.  Rebuilding what
      the compiler did not record is heroics, and it leaned on
      procedures of the compiler that are not documented.  If Guile
      is to offer more here, that is for Guile itself to do, with an
      equivalent of gcc's `-g3`.  Until then Guidance shows what the
      frames hold, even where that is hard to interpret.  The README
      lists this among the limits.
- [ ] **A variable that the program assigns to is not listed.**
      Found while writing the README, not in the first review.  In
      `(define (count-up n) (let ((seen 0)) (set! seen (+ seen n))
      (set! n 9) (_break_) ...))` the frame is `(count-up _)` with
      no variables: neither `seen` nor `n`.  The compiler keeps an
      assigned variable in a box, which it puts in the variable's
      own place, and Guile takes that store to end the variable, as
      it does the store of a default for an optional parameter.
      Not fixed: reading every named variable's place, as is done
      for optional and keyword parameters, would need more care
      than those did, since a place can be used again by another
      variable once a `let` is left.  The README says that such
      variables are not listed.

### Where it pauses, and what it says

- [ ] **`_break_` as the last thing in a procedure reports the
      caller's line.**  `i-tail.scm` has `(_break_)` on line 7, at
      the end of `last-thing`; Guidance says "Break at
      i-tail.scm:9", the line of `(last-thing)`.  The call is a tail
      call, so the procedure's frame is gone when `_break_` looks
      for its caller.
- [ ] **`_pk_` as the last thing in a procedure reports the wrong
      line, or none.**  In `e-peek.scm`, `(define (f x) (_pk_ x))` on
      line 2 is logged as "e-peek.scm:3", where `f` is called.  A
      `_pk_` that ends a lambda called by `map` or `for-each` is
      logged with no location (`d-map.scm`, `e-peek.scm`).
- [ ] **A line breakpoint in a loop pauses twice in one pass.**  A
      breakpoint on line 7 of `c-loop.scm`, whose loop runs three
      times, paused four times: twice between the second and third
      `_pk_`.
- [ ] **Stepping onto a `_break_` line, then stepping, pauses there
      again.**  "Step to o-nonl.scm:7", then "Break at
      o-nonl.scm:7".  The same in `k-toplevel.scm`.
- [ ] **Step Over a line that recurses very deeply is slow.**  While
      the procedure that the stepped frame called is running, the
      return hook remains, so the cost grows with the square of the
      depth.  Step Over a `map` of 30,000 elements takes 2.3 s; of
      300,000, it had not finished after 150 s.  See Phase 6 below.

## Limits, documented rather than fixed

- Procedure traps on interpreted procedures, such as one made with
  `eval`, work but report their location as `eval.scm:333`.
- A file with a read error is run by the interpreter up to the error,
  so its earlier forms take effect and its breakpoints do not.
- `(primitive-exit)` ends Guidance itself.  `(exit)` and `(quit)` end
  only the program, as intended.
- Input typed before the program asks for it is kept, as on a
  terminal.  So is input left over from a program that was stopped,
  which the next program then reads.
- Guidance cannot be built on Ubuntu 24.04, since version 0.2.1: it
  needs GTK 4.22, GLib 2.88 and Guile 3.0.11.

## Concerns that stand

Noticed along the way.  None is a fault; each is something that
could become one, or that deserves a decision.

- **The GUI test depends on timing.**  It waits for text in the
  transcript.  Two failures while writing it were the test's fault,
  not Guidance's: text from another stream landing in the middle of
  a line it counted, and a key sent the instant a message appeared.
  Both are dealt with, but the pattern invites more.  It also drives
  a window with no window manager, where only the window under the
  pointer gets keys, and it cannot work a file dialog.
- **Libraries keep their optimized names.**  Only what Guidance
  compiles itself is compiled for debugging.  Modules that are
  installed already compiled, or found through `-C`, are used as
  they are, so their variables can still show as `tmp`.
- **Debugged code is not the code that ships.**  With four
  optimizations off, a program runs a little differently under
  Guidance than under Guile: slower, and without the inlining that
  could hide or cause a fault.
- **Guidance's cache is never cleaned.**  `~/.cache/guidance` grows
  as Guile's own cache does.
- **Standard input is non-blocking, and port procedures are
  replaced.**  `install-suspendable-ports!` changes `read-char`,
  `read-line`, `put-string` and the like for the whole process, to
  Guile's versions written in Scheme.  A program that reads file
  descriptor 0 itself, or passes it to a library, gets Guidance's
  own standard input, not the Terminal's; one that reads the port's
  descriptor without Guile's port procedures can see "would block".
- **The "documented API only" rule has exceptions now.**  The
  optimization keywords (`#:partial-eval?` and the rest) are listed
  by `guild compile -O help` but not in the manual.  The tests call
  `set-module-declarative?!`.  Guidance already used
  `vm-add-apply-hook!` and `module-submodules`, and now also the
  return and abort hooks, and `frame-num-locals`, which `(system vm
  frame)` does not export.
- **Programs run in a module that is not declarative.**  `main` sets
  `user-modules-declarative?` to false, with a comment that doubts
  it.  It is why procedures are not inlined across definitions and
  why procedure breakpoints by name work.  It deserves a decision
  and a line in the README.
- **Pause in library code.**  Pause looks at most 100 frames out
  for a frame of the program, and otherwise says "The program could
  not be paused here."  Not tried against deep library recursion.
- **The window starts the REPL.**  The window makes the Lisp object
  and starts the REPL, which is the application's work, and a second
  window would start a second REPL.  Only one window is ever made.
- **Some exports of `(gdn lib)` do not check their arguments.**
  `code-extent`, `ip-in-ranges?` and the like fail with the error of
  whichever primitive first meets a wrong argument.  Only `(gdn
  repl)` calls them, with what Guile has just given it.

## Ideas, not started

- A menu or dialog that sets the optimization options, level and
  the separate passes, for an operator who wants to debug the
  program as Guile would compile it.  The cache's name would then
  have to follow the options chosen.
- A way in the window to set the REPL's verbosity.
  `*repl-verbosity*` is 1, and nothing changes it yet.
- Sorting on the Traps and Modules pages.  It is a few lines of
  markup now, if it is wanted.

## What should drive the next changes

With the fixes above, this is taken as the baseline for what using
Guidance is like.  It will feel rough to someone used to GDB: a
variable appears a line late, one that the program assigns to is not
listed, a tail call takes away the frame that was wanted.  Most of
that is how Guile's VM and compiler are, and Guidance shows it
honestly rather than covering it; the README says what to expect.

The faults listed above are not to be worked through as a list.
Each came from asking whether the debugger shows some feature of the
language properly, on a program that was correct.  That is a
question for the author of a debugger.  Nobody opens one on code
that works.

Changes from here should come from understanding the use: what can
Guidance do to help someone understand code that is not doing what
they expect?  One way to find out:

- Write small programs with a real fault in each, of the kinds
  people make in Scheme: an off-by-one in a named `let`; the wrong
  clause of a `cond` taken; a variable shadowed or misspelled; a
  mutation that happens at the wrong time; an error raised deep
  inside `map` or a library; a wrong value returned from several
  calls up.
- For each, start from "the output is wrong" and find the cause with
  Guidance.  Note how many steps it takes, and where the tool leaves
  the operator guessing.
- Let that decide what is done next.  It will show which of the open
  items matter in use and which never come up, and may show needs
  that are on no list: seeing what changed between two pauses, say,
  or getting from an error to the line that caused it rather than
  the line that raised it.

The first two ideas listed above wait on the same test, of whether
they would help: a dialog to set the optimization options, and a
setting in the window for the REPL's verbosity.

## Completed, Old, and Historical Planning Information

What follows is the plan as it was written and carried out, from the
first assessment of 2026-11-22 to version 0.2.1.  It is a record:
the versions, line numbers and counts in it are those of the day.
Every item in it is done, or was decided against; what was left open
has been moved to the top of this document.

Assessment date: 2026-11-22.  Tested on Ubuntu 24.04 with GTK 4.14.5
and Guile 3.0.9, driven headless under Xvfb with screenshots.

### The first assessment

#### Build

- `guidance.gresource.xml` references `gdn/module-text.scm`, which
  does not exist, so the build fails immediately.
- With that removed it compiles and links, with 21 warnings.  Several
  are `-Wincompatible-pointer-types`, which GCC 14 makes an error by
  default.

#### Runtime

| Area                                            | Status |
|-------------------------------------------------|--------|
| Window, sidebar, toolbar, terminal, `repl>`     | Works |
| Evaluate expressions; errors enter Error mode   | Works |
| Run button loads the command-line file          | Works |
| Threads page, Environment page                  | Works |
| Startup with no login session                   | Crash: `getlogin` returns `#f`, passed to `scm_to_utf8_string` |
| Backtrace page                                  | Crash on GTK >= 4.12 (cells are `GtkColumnViewCell`, a `GtkListItem` subclass); shows Guile-internal frames rather than user frames |
| `_break_`, traps, stepping                      | Trap registered but never fires |
| Modules page                                    | Empty: `gdn_module_view_guile_init` never called |
| Stop button in Trap mode                        | No `'stop` case in `trap-handler` |
| Error-mode input                                | 1 s latency from `(sleep 1)` in loop |
| Peek log, Pause button (from README)            | Not implemented |

#### Why traps never fire

Verified in plain Guile 3.0.9.  Traps fire only when all of these hold:

1. The debug VM engine is active.  `main.c` already sets this as the
   default for subsequently spawned threads.
2. The VM trace level is > 0.  `with-default-trap-handler` sets it
   from the count of enabled traps *at entry*; traps added afterwards
   (as `_break_` and GUI-added traps are) leave it at 0.
3. The code is compiled.  In interpreted code all closures share the
   evaluator's code range, so a procedure trap fires on every call.

#### Threading

The Guile thread touches GTK directly in `gdn-update-backtrace!`
(mutates a `GListStore`) and `gdn-set-input-mode!` (sets button
sensitivity).  The other views correctly defer to the GTK thread with
`g_idle_add`.

#### Housekeeping

- `src/guidance-emoji.o` is committed.
- Orphaned files: `src/gtk/terminal-page.ui`,
  `src/guidance-threads-view.h`, `src/guidance-window.[ch]`.
- `po/POTFILES` lists non-existent files.
- `guidance-module-info.c` is listed twice in `src/meson.build`.
- ASan/UBSan and `-fanalyzer` are forced on for every GCC build.
- The CI workflow was out of date: it installed GTK 3, used an
  end-of-life GNOME runtime, and ran only on `master`.

### Plan

#### Phase 0: Builds and runs cleanly

- [x] Remove the `module-text.scm` resource reference.
- [x] Tolerate `#f` from `getlogin` and other environment queries.
- [x] Fix the list-item type assertion for GTK >= 4.12.
- [x] Fix all compiler warnings.
- [x] Remove the stray object file and orphaned sources; fix POTFILES
      and the duplicate source entry.
- [x] Make sanitizers and `-fanalyzer` meson options, off by default.
- [x] Complete the AppStream metadata so `meson test` passes.

Phase 0 notes: sanitizers now use meson's built-in option
(`-Db_sanitize=address,undefined`); the analyzer is `-Danalyzer=true`.
Minimum versions raised to GTK 4.10 and Guile 3.0.9.  Incompatible
pointer types and implicit declarations are now errors.

#### Phase 1: Working trap/step loop

- [x] Keep the VM trace level correct whenever traps are added,
      enabled, or disabled, so that breakpoints fire.
- [x] Make `_break_` stop at its call site.
- [x] Add `'stop` to the trap handler, aborting to a prompt that
      returns to Eval mode.  Remove `sleep` from the error loop.
- [x] Marshal every GTK update from the Guile thread to the GTK
      thread.
- [x] Start backtraces at the user's frame.
- [x] Replace the 8-slot `trap-thunk-N` ring with a single queue.
- [x] Example `.scm` programs plus an automated headless smoke test.
- [x] Stop interrupts a running program (pulled forward from Phase 2).
- [x] Keyboard shortcuts: F5 run/continue, Shift+F5 stop, F10 step
      over, F11 step into, Shift+F11 step out.

Phase 1 notes:

- How it works: `run-under-debugger` in `(gdn repl)` wraps every run
  in a stop prompt, the trap handler, a pre-unwind error handler, and
  a stack prompt used to cut backtraces.  It keeps the VM trace level
  at 1 while the program runs.  `_break_` is a low-level procedure
  trap installed for each run, so it pauses through a VM hook like
  every other trap.  Step and Step Into go line by line, built on
  `trap-matching-instructions`, and skip Guile's own library code.
  Step Out pauses in the caller and reports the return values.
- The GTK thread sends the REPL operator actions through a queue, and
  other requests (such as adding a trap) through a second queue.
  While a program runs, it interrupts the REPL thread with a single
  async, `gdn-async-poll`.  A stop flag keeps a late async from
  stopping a later program.
- The Scheme modules are compiled when they are loaded, because
  Guile's procedure traps cannot tell interpreted procedures apart.
  The compiled code is now kept in Guidance's cache (see the alpha
  bugs below), so only the first start pays for it.
- Tests: `meson test` runs `tests/repl-test.scm`, which tests the
  debugger core in plain Guile with the GUI stubbed out
  (`tests/stubs`), and `tests/gui-smoke.sh`, which drives the real app
  on Xvfb using a terminal transcript (`GUIDANCE_TRANSCRIPT`).  The
  smoke test is skipped if Xvfb or xdotool is missing.
- Output and error text once arrived through separate
  pseudoterminals, so their relative order in the terminal could vary.
  They now share one (see the alpha bugs below).

#### Phase 2: Finish the panels

- [x] Modules page: lists loaded modules; expanding one lists its
      procedures; each can be opened in the Source page or trapped.
- [x] Backtrace frame click selects the frame (variables, and the
      frame for evaluation); its location opens the Source page.
- [x] Set breakpoints from a source line: "Set Breakpoint Here" in the
      Source page's context menu, or F9.  The Source page follows the
      paused program.
- [x] Enable/disable/delete traps from the Traps page.
- [x] Pause (F6 or the toolbar): interrupt a running program and enter
      trap mode.
- [x] Evaluate expressions in error and trap mode with the selected
      frame's local variables in scope.

Phase 2 notes:

- The GTK thread never reads Guile data.  The REPL sends plain data
  (strings and numbers) for every page, and the GUI sends requests
  that name things by value (a module and procedure name, a file and
  line, a trap index, a frame index).  See `process-request` in
  `(gdn repl)` and the `gdn_lisp_request_*` functions.
- Line breakpoints are Guidance's own, in `(gdn lib)`.  Guile's
  `add-trap-at-source-location!` relies on an index that goes stale
  after `load`, and only covers code loaded when the trap is made.
  Guidance's attach to loaded procedures, and to any other procedure
  with code at the line when it is first called.  So breakpoints can
  be set before Run, and survive running the program again.  They
  match exact lines: a line with no code gets a note instead.
- A breakpoint set on the paused line does not stop again when the
  program continues back into that line.
- Expressions see copies of the frame's locals: assigning to them
  does not change the program.  Which locals exist at a given point is
  up to Guile's liveness information; for example, a variable's last
  use may already have consumed it.
- Backtraces show at most 500 frames, and then say how many more
  there are.
- Requests are handled with asyncs blocked, so that a burst of them
  (as from the Modules page) cannot nest and starve the program.
- Breakpoint lines are marked in the Source page's margin (see the
  alpha bugs below).  Nested procedures can have line breakpoints, but
  the Modules page lists only procedures bound at a module's top
  level.

#### Phase 3: README features

- [x] Peek log tab (`_pk_`).
- [x] Pass command-line arguments through the Run button.
- [x] Rewrite the README to match reality.

Phase 3 notes:

- Guidance takes a subset of Guile's options: `-L`, `-C`, `-l`, `-s`,
  `-c`, `-e`, `--`, `-h`/`--help`, `-v`/`--version`.  They are parsed
  in `(gdn lib)` (`gdn-parse-command-line`); `main.c` handles `--help`
  and `--version` before the GUI starts, scanning by the same rules,
  and gives GApplication no arguments.  Run sets the program's
  `(command-line)` as Guile would: `("FILE" "ARG" ...)`.
- `_pk_` logs to the Peek page with the caller's location and returns
  its last argument, like `pk`.
- The README keeps the Philosophy section; the rest describes what
  Guidance does now.
- Guidance's own modules count as library code: their frames are
  hidden from backtraces and skipped by stepping, also when they are
  loaded from files, as in the tests.

#### Phase 4: Packaging

Distribution packaging is dropped: Guidance is built from source with
Meson.  The old CI workflow and its packaging manifests were removed.
A container image has since come back, for trying Guidance without
building it.

- [x] A GitHub Actions workflow, `.github/workflows/build.yml`, that
      builds Guidance on Ubuntu 26.04 and runs `meson test`, in one job
      as is and in another with ASan and UBSan.  On failure, it keeps
      the test log as an artifact.
- [x] A container image, from the `Dockerfile`: Guidance installed,
      with the GTK 4 and Guile development packages.
      `.github/workflows/package.yml` builds it, checks that Guidance
      is installed in it, and publishes it to `ghcr.io/spk121/guidance`
      when a tag is pushed or when run by hand.  The workflow has not
      run yet: the first tag will be its first test.  It does not
      check that the window draws, which was found by hand to need
      `GSK_RENDERER=cairo`.

#### Phase 5: Alpha release

Status: all the blockers are fixed, each with tests.

Assessment date: 2026-11-22, on Ubuntu 24.04 with GTK 4.14.5 and
Guile 3.0.9.  The build has no warnings and `meson test` passes (5 of
5).  Beyond the test suite, Guidance was driven under Xvfb with
keyboard, mouse, and screenshots through some forty scenarios that the
smoke test does not cover.  The findings are below, most serious
first.  Each was reproduced in the running application unless marked
"(from the code)".

Each fix should come with a test, in `tests/repl-test.scm` where the
debugger core is enough, otherwise in `tests/gui-smoke.sh`.

##### Blockers: fix before an alpha

The open one is last in this list.

- [x] **A pending step survives the end of its run and breaks the
      next one.**  Step (or Step Out), then let the run end before the
      step completes: by an error on the stepped line, by Stop, or by
      stepping past the end of the program.  The next Run, or the next
      expression at `repl>`, failed with "In procedure make-stack:
      Prompt tag not found while narrowing stack" and did not run.
      Fixed: `(gdn repl)` keeps the one-shot traps that have not fired
      in `*pending-steps*`, and `run-under-debugger` disables them on
      every way out (`cancel-pending-steps!`).  Three tests in
      `tests/repl-test.scm` cover the error, Stop, and end-of-program
      cases. - [x] **An expression that does not finish, evaluated while
      paused, hangs Guidance for good.**  At `break>` or `error>`, enter
      `(let loop () (loop))`.  Stop and Pause did nothing, nor did any
      later input; the window had to be closed.  In those modes Stop was
      queued for the REPL thread, which was busy.  Fixed: Stop now
      always interrupts the REPL thread, and in those modes wakes it
      too, in case it is waiting for the operator.  An expression
      entered while paused runs inside its own prompt, and Stop aborts
      to that: "The expression was stopped." is printed, and the program
      stays paused where it was.  A second Stop stops the program.
      Tests: two in `tests/repl-test.scm`, one in `tests/gui-smoke.sh`.
      - [x] **Stop and Pause do nothing while the program waits for
      input.**  With a program blocked in `read-line`, neither took
      effect until a line was entered: a thread blocked in a read does
      not run asyncs.  Fixed with Guile's suspendable ports: `(gdn
      repl)` calls `install-suspendable-ports!`, makes the program's
      standard input non-blocking, and sets a `current-read-waiter` that
      waits for it a tenth of a second at a time, in Scheme, where
      asyncs run.  Other ports keep the waiter they had.  `read-line`,
      `read`, `read-char`, `get-line` and the other port procedures that
      suspendable ports cover can all be interrupted.  Output speed is
      unchanged.  Tests: two in `tests/repl-test.scm`, whose stub for
      standard input is now a pipe, and one in `tests/gui-smoke.sh`.

      Still open:
      - An expression entered while paused cannot be given input: the
        entry is the program's standard input only in Run mode.
        `(read-line)` at `break>` waits until Stop.
      - Stop does not end the program's other threads.  One left
        waiting for input takes some of what is typed for the next
        run.  This belongs with "Other threads are outside the
        debugger" below.
- [x] **Actions pressed in the wrong mode are queued and replayed.**
      The shortcuts and toolbar actions were not tied to the mode:
      only the buttons' sensitivity was.  Pressing F5 twice ran the
      program a second time as soon as the first run ended, including
      straight after Stop.  F5 or F10 pressed while the program ran
      was used up by its next pause, which then continued by itself.
      Fixed, in three parts:
      - The actions are enabled by mode (`set_actions_for_mode`), and
        the buttons and shortcuts both follow them.
      - Each handler also checks the mode the REPL thread last
        reported, since the actions only catch up when the GTK thread
        is next idle.
      - When a run ends, actions still queued for the REPL thread are
        dropped (`gdn_lisp_discard_actions`).  This covers Run pressed
        twice before the REPL thread takes up the first.  Expressions
        the operator entered are kept.

      So that a key pressed the moment a pause is announced is not
      lost, the REPL now reports the new mode before it prints the
      message, and the GTK thread applies it ahead of terminal output
      and key presses.  Tests: two cases in `tests/gui-smoke.sh`,
      with `tests/programs/late-break.scm`.
- [x] **The Terminal loses output.**  `xread` in
      `guidance-terminal-view.c` kept at most 10 KiB per read, dropped
      the rest, inserted "■", and logged a CRITICAL.  A program
      printing in a loop lost text 15 times in 5 seconds.  The text
      buffer also grew without limit: the same program took Guidance
      to 314 MB in those 5 seconds.  Fixed:
      - Everything is read.  Each time a stream is ready, up to 64 KiB
        is read from it; what is left keeps it ready.  The streams are
        read when the GTK thread is otherwise idle, so a program that
        prints without pause is held up by its full pseudoterminal
        rather than freezing the window.  Stop still acts at once.
      - The terminal keeps the latest 10,000 lines, or 2,000,000
        characters.  Past that, the oldest text is dropped, in whole
        lines, down to 9,000 lines or 1,800,000 characters
        (`xgtk_text_buffer_drop_old_text`).  The Peek log has the same
        limit.
      - A character of several bytes that is split between two reads
        is put back together.  Bytes that are not UTF-8, and NULs,
        are shown as "�" instead of cutting the output short.
      - A line of more than 1,000 characters is shown broken into
        lines of that length.  One 4,000,000-character line otherwise
        took Guidance to 2.2 GB and hung it.
      - Output is added at the end of the text, and the view is no
        longer editable: typing in it used to change the text, and
        output went in wherever the cursor was.

      Measured: 30,000 lines arrive complete in about a second; an
      endless printing loop ran 6 seconds at a steady 277 MB (260 MB
      is the size with nothing printed) and stopped at once, with
      116,255 lines received and none missing; the 4,000,000-character
      line arrives complete in 12 seconds.  Test: one case in
      `tests/gui-smoke.sh`, with `tests/programs/flood.scm`.

      A prompt is now shown after the output that the REPL printed
      before it: the prompt comes by a stream of its own, and could
      overtake the last of a large output.  The terminal's reads no
      longer block.

      Still open: the terminal always shows the end when something
      is printed, even if the operator has scrolled back to read.

      Fixed later: the prompt stream could run two prompts together,
      as "step>repl>", when a run ended just after a pause.  Each
      prompt now ends with a newline, and the terminal shows the last
      complete one.
- [x] **Local variables lose their names.**  Programs were compiled
      at Guile's default optimization level, so a `let` variable `a`
      in a ten-line procedure was listed on the Backtrace page as
      `tmp`, next to compiler temporaries named `box` and `arg`, and
      entering `a` at the prompt gave "Unbound variable: a".  Fixed:
      - Guidance compiles with four optimizations off
        (`%debug-compile-options` in `(gdn repl)`): partial
        evaluation, simplification, common subexpression elimination,
        and dead-code elimination.  This applies to the programs it
        loads and the modules they use, through
        `%auto-compilation-options`, and to the operator's
        expressions.  The list was found by experiment on Guile
        3.0.9, and may need revisiting for other versions.
      - Optimization level 1, the first idea, keeps the names too, but
        its line table returns to the first line of a body after each
        statement, which spoils stepping.  With the four off, steps
        follow the lines, and procedures are no longer inlined into
        their callers.
      - Guile reuses the compiled files in its cache, which were
        compiled its own way.  So Guidance has its own cache,
        `$XDG_CACHE_HOME/guidance`.  `main.c` points `XDG_CACHE_HOME`
        there while Guile starts and then restores it, so the program
        and GTK see the value it had.

      `(fib 30)` takes 750 ms, against 710 ms before.  Test: one in
      `tests/repl-test.scm`, with `tests/programs/names.scm`.  The
      test script's module is now not declarative, as the module
      that Guidance runs programs in is, because that changes how
      they are compiled.

      Still open: a variable bound to the result of a call is not
      listed until one step after the line that binds it.  Guile
      counts the instruction that stores it as part of the next
      line.
- [x] **Procedure breakpoints stop working when the program is run
      again.**  A trap made from the Modules page or with
      `add-trap-at-procedure-call!` belonged to the procedure object.
      Running the program again redefines its procedures, and the
      trap, still listed as active on the Traps page, never fired
      again.  Fixed: these traps now belong to the binding, the
      module's variable, and trap calls to whichever procedure it
      holds at the time (`gdn-trap-at-binding` in `(gdn lib)`).  The
      Modules page makes them directly.  `(gdn repl)` replaces
      `add-trap-at-procedure-call!` for the operator: it makes one
      when the procedure is a binding of its own name, in the current
      module or any loaded one, and otherwise falls back to Guile's
      trap.  They are named "Breakpoint at NAME" rather than
      "Breakpoint at #<procedure NAME (x)>".  Tests: three in
      `tests/repl-test.scm`, with `tests/programs/greet.scm`.

      Still open: a procedure that is not bound under its own name,
      such as an anonymous one or one reached only through an alias
      from the REPL, gets Guile's trap, which does not survive being
      defined again.
- [x] **Stepping leaves the program.**  Step Out of a top-level form
      paused in `boot-9.scm:4388`, inside `load`, and further steps
      stayed in Guile's internals.  Step at the last line of the
      program gave "Step to an anonymous procedure", twice: Guidance's
      own frames, which had no file name because its modules are
      compiled from strings.  Instruction steps went on out of the
      program until they failed with the `make-stack` error of the
      first item.  Fixed:
      - Guidance's modules are compiled with the file names
        `gdn/lib.scm` and `gdn/repl.scm`, so `guidance-frame?`
        recognizes them, and no step pauses in them.
      - Step Out only pauses in the caller if it is the program's.
        If the caller is in Guile's libraries, as for a procedure
        called by `map`, or called last in its file and so by `load`,
        the return is reported and the program pauses at the next
        line of its own that it reaches.
      - Instruction steps go no further out than the outermost frame
        of the program.
      - A step that leaves the program lets it finish.

      Tests: five in `tests/repl-test.scm`, with
      `tests/programs/map.scm`, and one in `tests/gui-smoke.sh`.

      Still open: after instruction steps leave a file given with
      `-l`, they may not pause in the next file.  Line steps do.
- [x] **The menu button does nothing.**  It was a plain `GtkButton`.
      `menus.ui` was not used, and named actions that do not exist.
      There was no About dialog and no Quit, and the program could
      only be named on the command line, so Guidance started from its
      desktop entry was a REPL with nothing to run.  Fixed: the
      button is a `GtkMenuButton` with this menu:
      - Open Program (Ctrl+O): a file dialog, starting in the
        directory Guidance was started in.  The chosen file replaces
        the program from the command line, without arguments; the
        other options stay.  It is loaded on the Source page, so that
        breakpoints can be set before it runs.  Available at the
        `repl>` prompt only.
      - Keyboard Shortcuts (Ctrl+?): the existing overlay, which now
        lists the new shortcuts.
      - About Guidance: name, version, licence, website, author, and
        the Guile and GTK versions.  The icon is now also in the
        resources, so that it shows when Guidance is not installed.
      - Quit (Ctrl+Q): as closing the window.

      `menus.ui` is removed.  Tests: Open Program's effect in
      `tests/repl-test.scm`, Quit in `tests/gui-smoke.sh`.  The file
      dialog and the About dialog were checked by hand, with the
      mouse, and are not in the tests.

      Still open: arguments for a program chosen from the menu; a
      list of recent programs; the window title does not name the
      program.

- [x] **Step Into can corrupt the program, or crash Guidance.**
      Step Into (F11), pressed repeatedly through a line that throws
      and catches an exception, or that calls `load`, made the program
      go wrong: a `catch` returned `#<unspecified>`, errors appeared
      that the program does not have, or Guidance crashed.  The
      instruction-step buttons crashed Guidance every time on the same
      code.  There were four causes, all fixed:
      - **Debugging lookups in the instruction hook.**  Calling
        `frame-source` or `frame-procedure-name` from an instruction
        hook while Guile raises or catches an exception corrupts the
        VM; this was reproduced in plain Guile, without Guidance.  The
        apply, return and abort hooks are safe.  Steps now look up the
        stepped frame's code and current line while the program is
        paused, and their instruction hook only compares addresses
        (`add-step-trap!` in `(gdn repl)`).  Entering a procedure of
        the program (Step Into, a tail call), returning to the
        program, and an exception caught by the program are found with
        the other hooks.  Step Out's fallback, "pause at the next line
        of the program", uses only those hooks too.
      - **Callers shown as the executing frame.**  Pausing in a caller
        whose callee's frame is still on the stack (after a return,
        for Step Out, and for `_break_`) told Guile it was the
        innermost frame.  Guile then listed the values the pending
        call would define, whose slots hold garbage, and printing one
        could crash.  These pauses now say it is not the top frame.
      - **Bindings beyond the frame.**  At some instructions a frame
        has bindings past its last slot; reading one reads past the
        frame.  Guidance now skips them, as Guile's own
        `frame-call-representation` does (`gdn-binding-readable?`).
      - **Objects half built.**  Between the instruction that
        allocates a pair and those that fill it in, showing the frame
        printed an invalid object.  So the toolbar's instruction steps
        now step by expression: to the next source position, line and
        column, where the objects of earlier expressions are complete.

      Also, building a backtrace entry can no longer raise an error,
      and `pause` reports a failure to update the pages rather than
      let it unwind through the VM hook; a rest argument that is not
      available no longer breaks the backtrace.  Tests: two in
      `tests/repl-test.scm`, each walking through
      `tests/programs/step-into.scm` three times; on the old code they
      crash the test run.

##### Should fix

- [x] **Other threads are outside the debugger.**  `_break_` in a
      thread made with `call-with-new-thread` was ignored without a
      word, and an error there printed Guile's own backtrace.  Fixed
      as far as an alpha needs: while a program runs, Guidance
      replaces `call-with-new-thread` in `(ice-9 threads)`, which the
      program's code and `begin-thread` refer to, and restores it
      afterwards.  An error that a thread does not handle is then
      reported in three lines, saying that the thread ended and that
      Guidance can pause only the main thread; a thread given a
      handler of its own keeps it.  `_break_` in another thread says
      that it was ignored.  The README lists the limit.  Test: one in
      `tests/repl-test.scm`, with `tests/programs/threads.scm`.

      Still open: debugging other threads; threads started through
      `make-thread`, futures, or `par-map`, which Guile's own code
      starts, keep Guile's messages.
- [x] **Runaway recursion never ends.**  `(define (deep n) (+ 1 (deep
      (+ n 1))))` reaches "stack overflow" in 13 s in plain Guile, and
      was still running after 150 s under Guidance: the apply hook of
      the `_break_` trap made deep recursion quadratic (see the next
      item).  Fixed: with that hook gone, and a limit of 256 MiB set
      with `call-with-stack-overflow-handler`, the program enters
      Error mode within a second or two.  Error mode cannot run inside
      the overflow handler, because Stop would unwind out of it while
      the stack is still deep, and Guile then puts the program's limit
      back and it overflows again.  So the handler shows the backtrace
      while the frames exist, then unwinds, and Error mode runs on a
      shallow stack, with expressions at the top level.  Tests: one in
      `tests/repl-test.scm` and one in `tests/gui-smoke.sh`, with
      `tests/programs/deep.scm`.  With a breakpoint set, the apply
      hook is back, and deep recursion is slow to reach the limit.
- [x] **Programs run about 25 times slower.**  `(fib 30)` took 31 ms
      in plain Guile and 750 ms under Guidance.  The cause was not the
      trace level, which costs little by itself, but the trap that
      Guidance set on `_break_` for every run: it uses the VM's apply
      hook, so Guile called a Scheme procedure on every call the
      program made.  Those calls allocate, and each collection scans
      the whole stack, so deep recursion became quadratic.  Fixed:
      `_break_` now pauses by itself, as Pause does, with tracing off
      while paused.  `(fib 30)` takes 20 ms under Guidance.

      Breakpoints at lines and procedures still use the apply hook:
      that is how they attach to code loaded later and survive
      reloading.  While one is set, `(fib 30)` takes 925 ms.  The
      README says so.  Test: one in `tests/repl-test.scm`, with
      `tests/programs/fib.scm`.
- [x] **Subprocess output misses the Terminal.**  Only Guile's ports
      were redirected, not file descriptors 0 to 2, so the output of
      `(system "echo hi")` went to the terminal Guidance was started
      from.  (`system*` and pipes already followed Guile's ports.)
      Fixed: file descriptors 0 to 2 are now the Terminal's
      pseudoterminals, each opened anew so that standard input stays
      blocking for subprocesses.  Guidance's own messages keep their
      destination: the C library's `stdout` and `stderr` use copies of
      the original descriptors.  Sanitizer reports, written to
      descriptor 2, now appear in the Terminal; the GUI test looks for
      them in its transcript too.  Test: one in `tests/gui-smoke.sh`,
      with `tests/programs/subprocess.scm`. - [x] **No end-of-file for
      standard input.**  Ctrl+D in the entry did nothing, so a program
      that read until EOF could only be stopped. Fixed: while a program
      runs, Ctrl+D sends the text in the entry, if any, as a line, then
      end-of-file, using the pseudoterminal's EOF character in canonical
      mode.  The input pseudoterminal's echo is now off: the Terminal
      shows typed text itself, and the echo piled up unread.  The
      shortcuts overlay and README list Ctrl+D.  Test: one in
      `tests/gui-smoke.sh`, with `tests/programs/eof.scm`. - [x] **The
      entry takes one line, and has no history.**  An unfinished
      expression was a read error, so nothing longer than a line could
      be entered; the history was filled but never read, its duplicate
      check compared only a prefix, and the button beside the entry was
      empty.  Fixed: - While what has been entered ends part-way through
      an expression, the REPL shows the prompt `...` and appends the
      next line (`get-user-input` in `(gdn repl)`), in every mode.  Any
      other action abandons the unfinished expression, and says so. - Up
      and Down go through the entries, as in a shell, and Down past the
      newest gives back what was being typed.  Empty entries and repeats
      of the newest are not kept; at most 500 are. - The button beside
      the entry lists the 15 most recent entries; choosing one puts it
      back in the entry.

      Tests: one in `tests/repl-test.scm`, one in `tests/gui-smoke.sh`.
- [x] **Backtrace page layout.**  At the default window size the Value
      column, the one that matters, is off the right edge, and the
      Location column is cut to "fact.sc".  The Type column is blank
      except for "A" on arguments.  A top-level frame is shown as
      `(_)`.  Fixed:
      - The variables columns are now Name, Value and Kind.  Value
        expands to take the free width and ellipsizes at the end, with
        the full text as a tooltip; any extra information Guile gives
        about the value is appended after "⇒".  The separate
        Representation and Info columns are gone.
      - Kind reads "argument" or "local", plus how the value is stored
        when it is not an ordinary Scheme object (for example
        "local, f64").
      - The Location label is wide enough for "program.scm:120" and,
        when it is not, drops the start of the name rather than the
        line number.  The stack pane starts wider (400 pixels) and the
        default window is 1000×650, so both panes fit without
        scrolling.
      - A procedure with no name (Guile names it `_`) is shown as `λ`,
        and the outermost frame, which is the top level of the program
        being loaded, as "(top level)".  The REPL test checks the
        latter.
      - Later, while taking the release screenshot: Kind called an
        argument "local" when its procedure had a closure, as every
        procedure does in Guidance's non-declarative `(guile-user)`.
        A binding was taken to be an argument if its index was below
        the number of arguments in the call, but the closure is
        binding 0.  Now the count comes from the procedure's arity
        (`argument-binding-count` in `(gdn lib)`): the closure, if
        any, then the required, optional, rest and keyword
        arguments.  The REPL test checks an argument and two locals
        (`tests/programs/inventory.scm`).
- [x] **Source page.**  No line numbers, and no mark on lines that
      have breakpoints (already noted under Phase 2).  Fixed:
      - The text view has a left margin (a `GtkDrawingArea` given to
        `gtk_text_view_set_gutter`) with the line numbers, dimmed, in
        the text's font, and a red disc on lines with a breakpoint, or
        a red ring when it is disabled.  It is redrawn as the text
        scrolls or is laid out.
      - The REPL keeps the trap index, file and line of each
        breakpoint at a line, and sends them with every update of the
        Traps page (`gdn-set-source-breakpoints!`), so the marks follow
        breakpoints set, disabled, or deleted from any page.  The
        REPL test checks what is sent.
      - Clicking a line in the margin sets a breakpoint there, or
        deletes the one there.  F9 and the context menu, now "Toggle
        Breakpoint", do the same for the cursor's line; the GUI test
        checks that F9 deletes.
      - Setting a breakpoint while paused took several seconds, which
        the marks made obvious: finding the code at a line decoded the
        line table of every loaded procedure, twice.  Each table is
        now decoded once and kept (`code-line-table` in `(gdn lib)`),
        so after the first breakpoint it takes a fraction of a second;
        line steps use the same tables.
- [x] **Threads page.**  Rows read `#<thread 139940890986176
      (7f46c934c6c0)>` with an emoji as ID.  Nothing says which is the
      program's thread, and Guidance's own threads are listed.  Fixed:
      - The REPL now makes the rows (`thread-rows` in `(gdn repl)`)
        rather than the C side listing `all-threads`.  The first is
        "Main thread", the program's, with the program's name and
        whether it is running, paused, or waiting at the REPL.
      - The replacement `call-with-new-thread` that Guidance installs
        during runs records each thread the program starts.  They are
        listed as "Thread 1", "Thread 2", ..., in the order they were
        started, with the name of the procedure each was started with
        (λ for an anonymous one), and "running" or "finished".  A new
        run forgets the finished ones, and numbers from 1 again when
        none is left.
      - Guidance's own threads and Guile's internal ones (the GTK
        thread, the finalizer, signal delivery) are no longer listed.
      - The emoji column, and `guidance-emoji.c` with it, are gone.
      - The REPL test checks the rows for a program with a finished
        thread and a running one.
- [x] **Compiler chatter and ordering in the Terminal.**  The first
      run of each file prints ";;; note: auto-compilation is enabled
      ...", ";;; compiling ..." and ";;; compiled ..." with long cache
      paths.  Because output and errors use separate pseudoterminals
      (noted under Phase 1), ";;; compiled" can arrive after "Break
      at", an error message after the `error>` prompt, and in one
      run a thread's backtrace landed in the middle of a line.  Hide
      the compiler notes, and merge the two streams in order.  Fixed:
      - The REPL's warning port is now a filter on the error port
        (`compiler-note-filter` in `(gdn repl)`) that drops the lines
        Guile prints when it compiles a file automatically: the
        auto-compilation note, ";;; compiling", ";;; compiled", and
        "source file ... newer than compiled".  It holds back a line
        only while it may still be one of those, that is, until its
        newline if it starts with ";;; ".  The compiler's warnings
        are kept.  The REPL test compiles a new file with an unbound
        variable, and checks.
      - Output and error output, from Guile's ports and from file
        descriptors 1 and 2, now go to one pseudoterminal, so the
        Terminal shows them in the order they were written.
      - To still show errors as such, Guile's error port is a port
        type of its own (`gdn-error-port`, in `guidance-lisp.c`) that
        writes each piece of text, in one write, between the ECMA-48
        codes for red and for the default color.  The Terminal takes
        red to mean error text, and drops the escape sequences, its
        own and any the program prints, keeping one that a read cuts
        short until the rest arrives.  So text that a program colors
        red is shown as error text too.
      - The GUI test runs a program that alternates output and error
        output, and checks the order, and that an escape sequence of
        the program's is not shown.
- [x] **Program output is not monospaced.**  Only echoed input and
      error text get the monospace tag.  Fixed: the whole Terminal is
      monospaced (the text view's `monospace` property, and GTK's
      `monospace` style class on the prompt and the entry), so
      columns line up in output, errors, and what is typed alike.
      Echoed entries, no longer set apart by their font, are bold.
      The text has a small margin from the frame.  There is no
      automatic test of fonts; checked by screenshot.
- [x] **Startup warnings.**  On Guile 3.0.9 Guidance prints
      "possibly unbound variable `total-processor-count'" and
      "`current-processor-count'" to its own stderr at every start,
      and the Environment page shows 0 for both; `(gdn lib)` needs
      `(ice-9 threads)`.  Startup takes 1.7 s, most of it compiling
      the Scheme modules (noted under Phase 1).  Fixed:
      - `(gdn lib)` imports the two procedures from `(ice-9 threads)`,
        so the warnings are gone and the Environment page shows the
        counts.  The REPL test compiles `(gdn lib)` and `(gdn repl)`
        and checks for warnings, and checks the counts.  (The GUI
        test cannot see these warnings: `(gdn lib)` is loaded before
        the standard ports are redirected, while Guile's error port
        still buffers for a file.)
      - Guidance's two modules are compiled once into
        `$XDG_CACHE_HOME/guidance/modules/VERSION/SHA256/gdn/`, keyed
        by the Guile version and a hash of the source, and loaded
        from there with `load-compiled` on later starts.  They are
        compiled with `compile-file` with that directory on the load
        path, so their procedures still record `gdn/lib.scm` and
        `gdn/repl.scm` as their files, by which the debugger knows
        Guidance's own frames.  If the cache cannot be written, they
        are compiled in memory as before.  Startup to the first
        prompt went from about 2.7 s to 0.6 s here.  The GUI test
        starts with an empty cache and checks that both are cached.
- [x] **Options.**  Guile options that Guidance does not know, such as
      `--no-auto-compile` and `--debug`, are reported as unrecognized
      after the first prompt.  Accept the harmless ones.  `-e` only
      takes a plain symbol, not Guile's `(@ (module) name)` form (from
      the code).  Fixed (`gdn-parse-command-line` in `(gdn lib)`):
      - `--debug`, `--no-debug`, `--auto-compile` and `-q` are
        accepted silently: Guidance always uses the debugging VM and
        its own compiler settings, and does not load `~/.guile`.
        `--no-auto-compile` is accepted with a note that it is
        ignored, since Guidance must compile the program to debug it.
      - Three more of Guile's options are supported, being simple:
        `-x EXTENSION` (added to `%load-extensions`),
        `--use-srfi=LIST` (the SRFIs are imported into
        `(guile-user)`), and `--fresh-auto-compile` (sets
        `%fresh-auto-compile`).  Others, such as `--listen`, are
        still reported as unrecognized.
      - `-e` reads an argument that starts with "(" as an expression,
        such as `(@ (my module) main)`, and evaluates it to find the
        procedure; one that cannot be read is reported.
      - `--help` lists the new options.  The REPL test checks the
        parsing and runs programs with `-e (@ ...)` and
        `--use-srfi`; the GUI test starts Guidance with `--debug
        --no-auto-compile` and `-e (@ ...)`.
- [x] **Leftovers.**  The last 340 lines of `src/gdn/lib.scm` are a
      commented-out copy of an old REPL.  `menus.ui` and the history
      fields are unused.  Tooltips are lower case and do not give the
      shortcuts ("run process" rather than "Run (F5)").  Fixed:
      - The commented-out REPL is gone from `(gdn lib)`, which now
        ends with the Environment page's procedures.
      - `menus.ui` and the old history fields had already gone; the
        Terminal's history is the one added for multi-line entry.
        The emoji helper went with the Threads page fix.  Also
        removed: the CSS rules for classes nothing uses (all but
        `fat_border`), the Terminal's two style classes that had no
        rules, and a commented-out debugging `printf` in
        `guidance-frame-info.c`.
      - The toolbar's tooltips are in title case and give their keys:
        "Run or Continue (F5)", "Stop (Shift+F5)", "Step Over (F10)",
        "Step Into (F11)", "Step Out (Shift+F11)"; the two expression
        steps have no keys.  Checked by screenshot; the existing tests
        cover the rest (the REPL test compiles `(gdn lib)` without
        warnings).
- [x] **Release housekeeping.**  The AppStream metadata lists release
      0.1.0 dated 2021-12-09 and has no screenshot.  There is no NEWS
      file.  Update the README's status paragraph and its list of
      limits to match what is decided above.  Done:
      - The version is 0.2.0, an alpha.  The AppStream metadata has a
        0.2.0 release dated 2026-11-22 (type "development") with a
        description, a longer description of Guidance, and a
        screenshot of the Backtrace page,
        `data/screenshots/backtrace.png`, referred to by its address
        on the master branch, which exists once this is merged.  It
        passes `appstream-util validate`, not only the relaxed check
        that `meson test` runs.
      - `NEWS` describes 0.2.0.
      - The README calls it an alpha, shows the screenshot, and points
        to NEWS.  Its known limitations add those noted below under
        "Other concerns" that a user would meet: libraries keep their
        optimized names, code runs a little differently with
        optimizations off, standard input is non-blocking, the
        Terminal is not a terminal emulator, and the cache is never
        cleaned.
      - The screenshot's program is `tests/programs/inventory.scm`.
        Taking it showed that Kind called arguments "local"; fixed in
        its own commit (see the Backtrace page item).

##### Other concerns

Things noticed along the way that the items above do not cover.

- **Sanitizers.**  None of this phase's changes were run locally
  under ASan and UBSan; the GitHub workflow does that.  (The fixes of
  the alpha bugs above were each run under both, locally, before they
  were committed.)  The GUI test
  now has fifteen scenarios and takes 35 to 45 seconds, so its
  time limit, and that of the REPL test, was raised from 120 to 300
  seconds for the sanitizer job.
- **The compile options are tuned to Guile 3.0.9.**  (They were
  since found to hold on 3.0.11, which is now the minimum: the
  variable and stepping tests pass there.)  Which four
  optimizations to turn off was found by experiment.  Another
  version of Guile may rename variables in another pass.  The test
  in `tests/repl-test.scm` would catch that.
- **Stop does not stop everything.**  It ends the main thread's run.
  Threads the program started keep running, and keep printing, into
  the next run.
- **`_break_` in a library frame.**  Fixed with Step Into: the
  caller of `_break_` is no longer shown as the innermost frame.

##### Checked and working

Break, Step, Step Into, Step Out with return values, Continue, Stop,
and Pause (also during `sleep`); Error mode for errors and `throw`,
and not for exceptions the program handles itself (`catch`,
`false-if-exception`, `with-exception-handler`, `guard`); evaluation
in the selected frame; line breakpoints with F9, kept across runs;
the Traps page; the Modules page, expanding a module and trapping a
procedure; stepping into a module in another file, found through a
load path the program adds; a script with a `#!` header, a relative
path, and non-ASCII strings; `-c`, `-l`, `-L`, `-e`, and program
arguments; reloading a source file that changed between runs; the
Peek page; circular lists and a 200,000-element list as arguments;
the shortcuts overlay; closing the window while the program runs or is
paused (exit status 0); `meson install`.

#### Phase 6: Second review for the alpha

Review date: 2026-11-22, of `master` at 95655db (version 0.2.0), on
Ubuntu 24.04 with GTK 4.14.5 and Guile 3.0.9.  A clean build has no
warnings, and `meson test` passes 5 of 5, also in a build with ASan
and UBSan.  Guidance was then driven under Xvfb as in Phase 5, with
the earlier scenarios repeated and new ones for what has been added
since.  Everything below was reproduced in the running application.

Three problems are blockers.  The first is new since Phase 5, and
alone is reason not to release 0.2.0 as it is.

Status: all three blockers and all four P1 items have since been
fixed, one commit each; what is left of each is under "Still open" in
its item.  The P2 items have since been dealt with too, one commit
each: see the notes on them.

To be sure that none of this came from stale compiled files,
`~/.cache/guidance` and `~/.cache/guile` were then both deleted,
Guidance was built again from nothing, and every blocker and P1 item
was tried again.  All of them were still there.  The timings below
are from that second pass.

Each item has a test: see "Tests for these" at the end of this phase.

##### Blockers

- [x] **The program and the prompt run in Guidance's own module.**
      `(current-module)` at `repl>` is `(gdn repl)`, not
      `(guile-user)`, on every start.  So a program's definitions land
      among Guidance's, and replace them when the names match.  A
      program that defines procedures called `option`, `pause` and
      `program-name` runs once; the next Run ends the REPL thread with
      "Guile has exited.  Key: wrong-type-arg ...", and the window is
      then dead apart from closing it.  `(gdn repl)` has about 120
      such names, among them `pause`, `option`, `show-prompt`,
      `frame-line`, `eval-form`, and `refresh-views!`.

      It also empties the Modules page for the program: `(guile-user)`
      expands to nothing, because the program's procedures are in
      `(gdn repl)`, which the page hides.  Procedure breakpoints from
      that page are therefore not available for the program.

      Cause: since "cache Guidance's compiled modules", the modules
      are loaded with `load-compiled`, which leaves the current module
      set to the last module it defined, and the REPL thread inherits
      that.  The `set-current-module` in `spawn_top_repl` has never
      had an effect, because `scm_c_eval_string` restores the module
      when it returns; before the change nothing had moved it.  Fix:
      load the modules inside `save-module-excursion`, and set the
      module in `gdn-top-repl` itself.  Add a test that the prompt's
      module is `(guile-user)`, and one that runs a program whose
      names clash with Guidance's.

      Fixed: the compiled modules are loaded inside
      `save-module-excursion`, and `spawn_top_repl` sets the REPL
      thread's module to `(guile-user)` from C, where it stays set.  The
      two GUI tests, the prompt's module and a program with clashing
      names, are now ordinary tests.

- [x] **Stepping changes what the program computes, when a
      continuation is called.**  The fix for Step Into dealt with
      exceptions; full continuations still go wrong, and with Step
      Over as well.

          (define k #f)
          (define n 0)
          (define (go)
            (_break_)
            (display (call/cc (lambda (c) (set! k c) 1)))
            (newline)
            (set! n (1+ n))
            (when (< n 3) (k (* n 10)))
            (display "generator done"))
          (go)

      prints 1, 10, 20 in Guile, and in Guidance when continued from
      the break.  Stepped with F10 it printed 1, `#<unspecified>`, 20
      in three runs of three, and 1, `#<unspecified>`,
      `#<unspecified>` after the caches were cleared; with F11 it
      printed 1, 10, `#<unspecified>` once and the right values once.
      An escape is affected too: with F11,
      `(call/cc (lambda (k) (for-each (lambda (x) (when (> x 2) (k
      x))) '(1 2 3 4)) 'none))`, passed straight to a procedure, gives
      `#<unspecified>` instead of 3.  Nothing is reported; the program
      just carries on with the wrong value.

      Two things narrow it down.  It needs the continuation's value to
      go straight to a call, as in `(display (call/cc ...))`: with the
      value bound first, `(let ((v (call/cc ...))) (display v))`, the
      same program was right every time.  And it depends on the state
      of the process: in the GUI, where each try is a new process, F10
      went wrong every time, while in the REPL test, which runs many
      programs in one process, it went wrong once in six tries, on the
      first.

      Likely cause, not confirmed: `add-step-trap!` pauses from the
      abort hook (`(handler f #f)`), which Guile runs while the values
      being passed to the continuation are in transit; pausing runs a
      great deal of Scheme there.  The return hook may deserve the
      same suspicion.  A fix to try: in those hooks only note that
      the step has landed in that frame, and let the instruction hook
      pause at the next source position, where values are settled.

      A comparison of this kind should become a test: a program that
      exercises optional and keyword arguments, multiple values,
      records, parameters, fluids, `catch`, `dynamic-wind`, prompts,
      `call/cc`, `sort` and `fold` with the program's own procedures,
      and string ports, run once straight through and once under each
      kind of step, with the outputs compared.  One was written for
      this review; apart from the cases above, and the next item,
      Step Over and Step Into gave the same output as Guile for all of
      it.

      Fixed: the guess about the abort hook was half right.  With Step
      Over, the step paused from the instruction hook, at the first
      instruction run after the continuation returned into the stepped
      frame: in the middle of the expression that receives its value,
      before it was received.  A step now pauses only at an instruction
      where a source position begins.  With Step Into, the step paused
      from the abort hook, in the frame the continuation escaped to.
      That hook no longer pauses or looks anything up: the frames
      outside the stepped one are looked up beforehand, while the
      program is paused, and the hook only aims the step at the one that
      was landed in, where it pauses at the next source position.  In
      the GUI, `reenter.scm` is right six times of six with F10 and F11,
      and the comparison program now matches Guile under Step Into as
      well.  The GUI test and the two REPL tests are ordinary tests now.

- [x] **Guidance writes its own messages to the program's ports.**
      "Break at ...", "Step to ...", the values of the operator's
      expressions, "Stopped." and the rest go to whatever
      `(current-output-port)` is at the time, which the program
      controls.
      - Pause inside `with-output-to-string` or `with-output-to-file`,
        at a breakpoint or by stepping in, and the messages become
        part of the program's data.  A procedure that displays "A",
        calls `_break_`, and displays "B", with `(+ 1 2)` entered at
        the break, returned `"A\nBreak at wots.scm:3\n→ 3\nB"`, and
        wrote the same into its file.  Nothing shows in the Terminal
        meanwhile, so the pause looks like a hang.
      - A program that calls `set-current-output-port` leaves the
        Terminal silent for good: error mode's text, the results of
        expressions, and "Stopped." all vanish, also after the run.
      - A program that closes `(current-output-port)` ends the REPL
        thread, with a backtrace from `simple-format`, and the window
        is dead.

      Guidance should write to `%gdn-output-port` and
      `%gdn-error-port` explicitly, and give each run fresh bindings
      of the current ports, restored when it ends.  The operator's
      expressions while paused should print to the Terminal too.

      Fixed: Guidance has its own ports to the Terminal, which it writes
      all its messages to (`say` and `say-error` in `(gdn repl)`) and
      never hands out.  The program gets others: a duplicate of the
      output port, and a second error port from the new
      `gdn-open-error-port`.  They are made the current ports afresh for
      each run, so what a program does to the current ports ends with
      the run, and they are replaced if the program closed them.  An
      expression entered at a pause prints to the Terminal too.  The two
      REPL tests are now ordinary tests, with a third for expressions at
      a pause, and the GUI test has a program that closes its output
      port.  Still open: the program's standard input is shared, so a
      program that closes that is not protected.

##### P1: fix before the alpha if at all possible

- [x] **Stepping can take minutes, and looks like a hang.**  Stop
      does still work.  Two separate causes:
      - *Step Into through library code that makes many calls.*  The
        apply hook looks up debugging information for every procedure
        entered.  F11 through a `pretty-print` of 3,000 numbers took
        12.8 s, against 0.28 s with F10; F11 into a
        `(load "helper.scm")` of three lines took 62 s, and 135 s
        when the file also had to be compiled.  Remember the answer
        per code address, so that each procedure is looked up once.
      - *Step Over a line that recurses deeply.*  F10 over
        `(length (map (lambda (i) (number->string i)) (iota 30000)))`
        took 48 s, and 51 s after the caches were cleared, and with
        300,000 elements had not finished after two minutes; F10 over `(fib 25)`, a quarter of a million
        calls but never deep, took 1.1 s.  Guile's `map` is not
        tail-recursive, so the cost seems to grow with the depth of
        the stack while an instruction hook is installed.  Consider
        removing the instruction hook while the stepped frame is not
        the innermost, using the apply and return hooks to put it
        back.

      Fixed: measured in plain Guile, every call of a VM hook takes time
      in proportion to the depth of the stack, whichever hook it is, and
      the instruction hook is called most by far.  So a step now
      installs only the hooks it needs at the time: while a procedure
      that the stepped frame called is running, the instruction hook is
      removed, and so is the apply hook unless stepping into; the return
      hook puts them back.  And the apply hook remembers, per procedure,
      whether it is the program's (`entry-kind`).  In the GUI: Step Into
      through the `pretty-print` takes 0.18 s, was 12.8 s; into the
      `load`, 1.2 s, was 62 s; Step Over `(fib 25)` 0.17 s, was 1.1 s;
      over the `map` of 30,000, 2.3 s, was 48 s.  Both REPL tests are
      ordinary tests now.  Still open: the return hook remains while the
      callee runs, so the cost still grows with the square of the depth;
      Step Over the `map` of 300,000 elements still had not finished
      after 150 s.

- [x] **Error output from `system*` and pipes is thrown away.**  Since
      "show output and errors in order", `(current-error-port)` is a
      port of Guidance's own type, not a file port.  Guile's `system*`
      and `open-pipe` give a subprocess `/dev/null` for an error
      stream that is not a file port, so
      `(system* "sh" "-c" "echo oops >&2")` shows nothing, where plain
      Guile shows "oops".  `(system "...")`, which inherits file
      descriptor 2, is fine.  `(fileno (current-error-port))` now
      fails, which some programs use to test for a terminal.  The
      error port needs to be a file port again, or to have a
      descriptor.

      Fixed: the error port stays as it is, which keeps output and
      errors in order.  Instead `system*`, and `piped-process`, with
      which Guile's pipes are made, are wrapped: when the current error
      port is the program's Terminal port, they are given a file port
      for file descriptor 2, which is the Terminal's too.  If the
      program has sent its errors elsewhere, that is left alone.  The
      GUI test, now an ordinary test, covers `system*` and a pipe. Still
      open: `(fileno (current-error-port))` still fails, and a
      subprocess started some other way than these two primitives, with
      the current error port as its error stream, is not covered.

- [x] **The Source page is empty until the program first pauses.**  A
      program named on the command line, the main way to start, is
      not shown, so no line breakpoint can be set before the first
      run without `_break_` or the Modules page (see the first
      blocker).  Open Program does load its file, and from there a
      breakpoint set before Run works.  Load the command-line program
      at startup the same way.

      Fixed: the REPL shows the program on the Source page when it
      starts, and when one is chosen with Open Program, from its top and
      with no line marked, which also settles the note below about line
      1.  The cursor is on the first line, so F9 at once sets a
      breakpoint there.  The GUI test, now an ordinary test, sets a
      breakpoint with F9 before the first run and checks that Run stops
      at it; a REPL test checks what is shown.

- [x] **Stop and a second Run leave the program's threads running.**
      Noted in Phase 5 under "Other concerns".  With two worker
      threads, Stop left both printing into the Terminal, and running
      again made four.  At the least, say so when Stop is pressed and
      on the Threads page; better, end them, for example with
      `cancel-thread`, when a run ends.

      Fixed: when a run of the program ends, by itself, with Stop, or
      with an error and then Stop, the threads it started that are still
      running are ended with `cancel-thread`, as they would end with the
      process under Guile, and Guidance says how many: "Ended 2 threads
      that the program had started."  In the GUI, two workers printed
      nothing more after Stop, and a second run had two threads, not
      four.  The REPL test is an ordinary test now.  Still open: threads
      started by an expression at the prompt are left alone, on purpose;
      a thread blocked where it cannot be interrupted ends only when
      that returns; and threads made other than with
      `call-with-new-thread` are not known to Guidance.

      Guile starts threads of its own through `call-with-new-thread`
      as well: the one that delivers signals, the first time `system*`
      is used, and those of its futures.  They are told apart by the
      procedure they run, which is not the program's
      (`gdn-program-procedure?`), and are neither listed on the
      Threads page nor ended.  The GUI test checks that a signal is
      still delivered after a run that used `system*`.

##### P2: noticed, can wait

- Fixed: a step no longer pauses at a source position in one of
  Guile's own files, unless it began in one (`position-starts`).  The
  REPL test that steps through a `load` checks it.  It was: Step Into
  on a line that uses `load` first pauses at "boot-9.scm:4419": the
  macro's expansion is part of the program's procedure but carries the
  library's file and line. Steps should pass over positions in Guile's
  own files.
- Fixed: this was a consequence of the first blocker.  The search for
  loaded code leaves out Guidance's own modules, and the program's
  procedures were in one of them.  With the program back in
  `(guile-user)` the warning no longer appears; the GUI test that sets
  a breakpoint while paused now checks that.  It was: "No code is
  loaded at spin.scm:3 yet" is printed for a breakpoint set, while
  paused, on a line of a procedure that is loaded, and that then fires
  at once.
- Fixed: a line entered at the continuation prompt is added to the
  history entry of the line before, so Up recalls the whole
  expression, which can be entered again as it is.  The history menu
  shows such an entry on one line.  The GUI test recalls a two-line
  expression.  It was: Up recalls lines, not entries: after an
  expression entered over two lines, Up gives its second line alone,
  which is a read error.
- Fixed: an error raised by an expression entered at `repl>`, in that
  expression itself and not in a procedure that it called, is just
  reported: there is no stack worth showing (`slip-of-the-operator?`).
  An error in a procedure that the expression calls enters Error mode
  as before.  Three REPL tests and the GUI test cover both.  It was: A
  mistyped name at `repl>` enters Error mode, which then needs Stop.
  This follows from running expressions as programs, but is heavy for
  a typo.
- Fixed: in part.  The descriptors stay the Terminal's, which is what
  gives subprocesses the Terminal; what else writes straight to them
  still appears there.  But the GUI test now tells the sanitizers to
  write their reports to files (`log_path`), checks for them whenever
  it checks that Guidance is healthy, and prints them when it fails,
  so a report is no longer lost if Guidance dies.  This was checked
  with a stand-in for Guidance that leaves a pretend report.  It was:
  File descriptors 1 and 2 are now the Terminal's, so what the C
  library, GLib's fallbacks, or a sanitizer writes straight to them
  appears in the Terminal, not where Guidance was started. A sanitizer
  report in CI would be in the test's transcript, not its log, and
  lost if Guidance died first.
- Fixed with the Source page item: Open Program showed the file with
  line 1 marked as the current line, though nothing was paused there.
- Fixed: the note was mistaken about the mark: it was a red disc, six
  pixels across; the thin bar was the text cursor.  The disc is now
  ten pixels across, as large as its space allows.  Looking closely
  showed a real fault as well: the ring for a disabled breakpoint had
  a line running from it to the previous line's number, because the
  circle was added to the path left by drawing that number.  That is
  fixed.  Checked by screenshot; there is no test of the drawing.  It
  was: The breakpoint mark in the Source page's margin is a thin bar,
  easy to miss.

##### Tests for these

Each blocker and P1 item got a test that failed before its fix.  They
were first added as known failures, so that the suite still passed:
a failing check of such a test is reported as XFAIL and not counted,
and a test whose checks all pass is reported as XPASS and fails the
run, so that it is moved among the ordinary tests.
`define-known-failure` and `define-intermittent-failure` in
`tests/repl-test.scm`, and `known_failure` in `tests/gui-smoke.sh`,
do this, and stay for the next fault that is found before it is
fixed.  None is in use now: each test below became an ordinary test
in the commit that fixed its fault.

| Item | Test | Where |
|------|------|-------|
| Guidance's own module | the prompt's module; `clash.scm`, run twice | GUI |
| Continuations under steps | `reenter.scm` with F10 and with F11 | GUI |
| | "compare: a continuation called again", "compare: leaving a loop by a continuation" | REPL |
| Messages to the program's ports | "ports: a pause while output goes to a string", "ports: a program that changes the output port", "ports: an expression at a pause prints to the Terminal" | REPL |
| | `close-port.scm` | GUI |
| Slow steps | "speed: Step Into a line that calls Guile's libraries a lot", "speed: Step Over a line that recurses deeply" | REPL |
| Error output of subprocesses | `subprocess-error.scm`, with `system*` and a pipe | GUI |
| Source page at startup | F9 before the first run | GUI |
| | "source: the program is on the Source page before it has run" | REPL |
| Threads after Stop | "stop: Stop ends the threads the program started" | REPL |

Notes:

- The two REPL tests of continuations showed the fault only now and
  then while it existed, with everything in one process; the GUI test
  had it every time.
- The module fault cannot be tested in the REPL test, which loads
  Guidance's modules from files and so never has it.
- Two more ordinary tests were added: "compare: stepping does not
  change what a program prints", which runs
  `tests/programs/step-compare.scm`, 22 lines from as many features
  of the language, straight through and under each of the four kinds
  of step; and "speed: Step Over a line that calls Guile's libraries
  a lot".

##### Checked and working in this review

Startup in 0.4 s after the first start; `(fib 30)` in 15 ms with no
breakpoint set; runaway recursion stopped at the stack limit in 2 s,
with the stack shown; Step Into through `catch` and `throw`, four
runs of four, and under the sanitizers; errors and `_break_` in other
threads reported; the Threads page; `system` output and input for a
subprocess; Ctrl+D; expressions over several lines; Stop for an
endless expression while paused; Pause in library code, six of six;
breakpoints from the Source page's margin and F9, set while paused
and while running, and removed again; `-e (@ (module) name)`,
`--use-srfi`, `-x`, and Guile's ignored options; a directory or a
binary given as the program; a file with a byte that is not UTF-8;
a program that handles SIGINT itself; the history menu; Open
Program; `meson install`.

#### Phase 7: Small programs, stepped through

Review date: 2026-12-01, of `master` at ed5dfe8, on Ubuntu 24.04 with
GTK 4.14.5 and Guile 3.0.9.  Since Phase 6 `master` has gained only a
Dockerfile and a workflow that builds a container image; the debugger
is unchanged.  A clean build has no warnings and `meson test` passes
5 of 5.

This review asks one thing: does Guidance do what a newcomer expects
on a ten-line program?  Sixteen such programs were written, each
about one feature of the language, and stepped through in the
running application with `_break_`, `_pk_`, Step Over, Step Into,
Step Out, and expressions at the pause.  They are kept in
`tests/review/`, named below.  Nothing crashed, no program computed
a wrong result, and nothing hung.  What follows is a list of things
to investigate, not of confirmed causes.

The largest group is about what can be seen while paused.  On these
small programs the variables on show were often fewer than the
program has, or were not the program's at all.

##### Compiling at a low optimization level

Most of the first group below comes from Guile's optimizer, and a
debugger traditionally runs its programs with little optimization.
So Guidance now compiles at Guile's optimization level 1, with
partial evaluation turned off as well (`%debug-optimization-level`
and `%debug-compile-options` in `(gdn repl)`).  At that level the
baseline compiler is used, which keeps every variable in a place of
its own while its procedure runs.  This replaces the four
optimizations that Phase 5 turned off at the default level.

Phase 5 had set level 1 aside because its line table spoiled
stepping.  Three things were needed to make it step well:

- At level 1 two source positions can begin at one instruction: that
  of an enclosing form, and that of the statement.  Guile's
  `frame-source` gives the first, so a pause in a procedure's first
  statement was reported at its `define` line.  `gdn-frame-source`
  in `(gdn lib)` gives the last, and prefers a position in the
  program to one in a file of Guile's.
- `find-program-sources` returns nothing for the code of a file's
  top level compiled this way, so Step Over went from break to break
  there.  `gdn-code-sources` falls back to asking for the position
  of each instruction.
- What is left of a form after its parts carries the line that the
  form starts on: the branch of a `cond` comes after each test.  A
  step by lines went 4, 3, 5 through `l-cond.scm`.  It now leaves
  out a position that is on an earlier line than the one before it
  in the code (`position-starts`).

Variables are read by `gdn-frame-variables`, which adds to what
Guile reports the parameters at a procedure's first instruction,
where Guile counts them as not yet defined, and leaves out the
procedure's own `closure`.

Files compiled with the old options must not be used, so the cache
is now `$XDG_CACHE_HOME/guidance/programs-O1`, named for the
options (`PROGRAM_CACHE` in `main.c`).

Speed is not lost on the one measure taken: `(fib 30)` compiled this
way takes 13 ms, against 14 ms at the default level, and the speed
test passes unchanged.  Error messages from
primitives read a little differently at this level ("Wrong type
(expecting pair): 5"), and two tests that quoted them were loosened.

Tests: REPL tests run programs of `tests/review/` and check the
variables listed at named lines, the frame of an inner `define`, the
lines of a file's top level, and the lines of a `cond`.

Idea for later: a menu or dialog that sets the optimization options,
level and the separate passes, for an operator who wants to debug
the program as Guile would compile it.  The cache's name would then
have to follow the options chosen.

##### Where Guidance departs from what Guile reports

Guidance means to present the stack as Guile has it, even where
that is hard to interpret; what the compiler did not record is for
Guile to add, not for the debugger to rebuild.  Five small
departures were kept all the same.  They are listed here so that
the decision can be thought over again.  Each is a few lines, and
taking one out changes nothing else.  What an operator needs to know
of them is in the README, under "What Guidance shows of a paused
program", until there is a manual; keep the two in step.

- **The procedure's own `closure` variable is hidden.**  Guile
  reports it as a local of every frame: the procedure that the frame
  runs.  Guidance leaves it out (`own-closure?` in `(gdn lib)`).
  It is told by its place, the frame's first, as well as its name,
  so a parameter of the program's that is named `closure` is kept.
  It is the plainest case of not showing the frame as it is.
- **Parameters are read at the first instruction of a body.**
  Guile counts a variable from the instruction after the one it is
  recorded at, so at that instruction a procedure has no parameters
  yet.  Guidance reads the required ones from their places in the
  frame (`parameters-from-here`).  Without it, a pause on a
  procedure's first line, or an error there, shows no arguments.
- **On entry, parameters are taken from the call.**  Before the
  first instruction of the body no variable is defined, but Guile's
  own frame label has the arguments.  Guidance lists the required
  parameters with those values (the end of `gdn-frame-variables`),
  and fills a `_` in the label from a variable it has read
  (`call-with-known-arguments`).
- **A step by lines skips the return to an enclosing form's line.**
  Guile's line table puts the branch of a `cond` on the line of the
  `cond`, after each test, so the lines really run 4, 3, 5.
  Guidance pauses at 4 and 5 (`position-starts` in `(gdn repl)`).
  A step by source position still stops at each.

- **Optional and keyword parameters are read from their places.**
  Guile gives a parameter up once an instruction has stored into
  its place, as the code for a default does.  In code compiled by
  Guidance, whose compiler keeps each variable in one place,
  Guidance reads the place all the same (`optional-parameters`),
  and puts the values in the label.  Whether code is Guidance's is
  judged from files, not known (`compiled-by-guidance?`):
  Guidance's cache must have the compiled file, no older than the
  source, and Guile's path for compiled files must have none.  A
  wrong judgment could show a wrong value, or crash Guile when the
  value is printed.  A program that loads a compiled file by name,
  with `load-compiled`, when Guidance has compiled the same source
  too, would be one way to it.

Two more are about which position a frame is reported at, not what
it holds: where two positions begin at one instruction Guidance
takes the last, not the first as `frame-source` does, and prefers
one in the program to one in a file of Guile's (`gdn-frame-source`);
and for a file's top level, where `find-program-sources` returns
nothing, it asks for the position of each instruction
(`gdn-code-sources`).

##### What is shown while paused

- [x] **Arguments are not shown on entering a procedure.**  Step Into
      pauses first at the procedure's `define` line, where the
      Backtrace page lists nothing, and for some procedures still
      nothing at its first line: `(squares _)` in `d-map.scm`, with
      `lst` neither listed nor usable in an expression.  Plain Guile
      reports no bindings at those instructions either, so this may
      need the pause to be placed later rather than more to be read.

      Fixed by the low optimization level and `gdn-frame-variables`:
      `n` is listed at line 1 of `sum-to`, `lst` at line 1 of
      `squares`.
- [x] **A variable disappears after its last use.**  At the `_break_`
      in the base case of `b-fact.scm`, the frame is `(fact _)` and
      `n` is "Unbound variable", though the break is two lines below
      `(if (= n 0)`.  In `a-let.scm`, `base` is gone by the line
      after the one that last uses it.

      Fixed by the low optimization level: `n` is 0 at that break,
      and `base` stays to the end of the `let*`.
- [x] **A variable bound to a constant never appears.**  `(border 2)`
      in the `let*` of `a-let.scm` is never listed.  Together with
      the item above and with variables appearing one step late
      (Phase 5), `(list base border total)` cannot be evaluated at
      any line of that program.

      Fixed by the low optimization level: at line 7 all of `w`,
      `h`, `base`, `border` and `total` are listed, and the
      expression gives `(12 2 14)`.  A variable still appears one
      line after the line that binds it.
- [x] **A lambda's parameter is not listed.**  In `d-map.scm`, stepping
      into `(lambda (x) ...)` shows the frame as `(λ 1)`, so the
      value is known, but `x` is not in the list and is unbound in
      expressions, at both lines of the lambda.

      Fixed by the low optimization level: `x` is 1 at both lines.
- [x] **The variables of a named `let` come and go, under other
      names.**  In `c-loop.scm`, `acc` is listed as `arg`; `i` is
      listed at line 6 and gone at line 7, where `(loop (+ i 1) (+
      acc i))` still uses both; `(list i acc)` is unbound at both
      pauses tried.

      Fixed by the low optimization level: the loop has a frame of
      its own, `(loop 1 0)`, with `i` and `acc` at every line.  `n`,
      which belongs to `sum-to`, is not seen from inside the loop:
      that is the next item.
- [x] **Optional and keyword parameters are not shown.**  In
      `m-args.scm`, `(greet name #:optional (greeting "Hello") #:key
      (punct "!") #:rest more)` lists `name` and `more` only, and the
      frame label is `(greet "Ann" _ #:punct _ . _)`.  Plain Guile
      shows the same label.  The code that gives a parameter its
      default writes to the parameter's slot, and Guile takes any
      such write to end the variable.  In code from the baseline
      compiler the slot still holds the parameter, but nothing says
      which code that is, and reading a slot that holds something
      else can crash Guile.

      This item was "A rest parameter is not shown": before the low
      optimization level, `greeting` and `punct` were listed and
      `more` was not.  Now it is the other way about.

      Fixed.  In code that Guidance compiled, these parameters are
      read from their places in the frame (`optional-parameters` in
      `(gdn lib)`), and the frame label has their values:
      `(greet "Ann" "Hello" #:punct "!")`.  Guidance takes code to
      be its own unless the source file is one of Guile's, has no
      name, or has a compiled file in Guile's path for compiled
      files, which Guile would have loaded instead
      (`compiled-by-guidance?`).  Elsewhere the frame is shown as
      Guile has it.  A parameter that was not given, and whose
      default is not stored yet, is left out.  With keywords, the
      label leaves off the rest, which is the same arguments again.

      Tests: `m-args.scm` with and without the arguments given, and
      a module compiled beforehand with full optimization, whose
      parameters are left alone.
- [x] **The compiler's own variables are listed as the program's.**
      `arg` and `s64` in `c-loop.scm`; `ulen`, `rlen` and `slen` in
      Error mode at the `vector-ref` of `g-error.scm`, with nothing
      of the program's beside them.

      Fixed by the low optimization level: none are listed in these
      programs.
- [x] **Assigning to a variable at a pause does nothing, silently.**
      `(set! n 77)` in `n-mutate.scm` prints nothing and `n` stays
      10.  This is documented, since expressions see copies, but an
      operator who tries it is not told.  `vector-set!` and
      `string-set!` on the same pause do change the program's data.

      Dealt with by saying so, where it will be seen (`(gdn repl)`):

      - The welcome says it, when a session starts
        (`say-variables-notice`): at a pause, expressions see copies
        of the paused procedure's local variables; assigning to one
        changes neither the program nor the next expression;
        top-level variables and the contents of vectors, strings and
        other objects are the program's own and do change.
      - It is said again on entering error mode, with the stack on
        show, before any expression is entered.  Not in the error
        mode that follows an unwound stack, where expressions are
        evaluated at the top level and nothing is a copy.
      - An operator who assigns to a copy all the same is told at
        once: ";; n is a copy here: set! has not changed the
        program's variable." (`say-assigned-copies`).  This looks
        at the expression as it was read (`assigned-names`), so an
        assignment made by a macro is not seen, and one to a
        variable of the same name that the expression binds itself
        is taken for one to the copy.

      A first version gave the notice on leaving error mode for the
      `repl>` prompt, which is just after it has stopped applying.

      All three are given when `*repl-verbosity*` is 1 or more.  It
      is 1, and nothing changes it yet.  For later: a way in the
      window to set the verbosity.

      Tests check the three statements of the notice, where it is
      given, and the message on assigning to a copy.
- [x] **The frame label shows strings without quotes.**
      `(greet Bob ...)` for `(greet "Bob")`, where the Value column
      has `"Bob"`.

      Fixed: the label's arguments are written as `write` does
      (`format-call` in `(gdn lib)`), so strings have their quotes
      and characters their `#\`.  A REPL test checks a string, a
      symbol, a character, and a list.
- [x] **An unbound name in an expression is reported twice.**
      ";;; <unknown-location>: warning: possibly unbound variable
      `base'" and then "Unbound variable: base".

      Fixed: an expression that is run at once is compiled without
      the unbound-variable warning (`%expression-warnings` in `(gdn
      repl)`); the other warnings stay, and a definition keeps this
      one.  An expression entered at a pause, which is compiled
      with the frame's variables around it, is compiled the same
      way.

##### Where it pauses, and what it says

- [x] **`(_break_)` entered at the prompt pauses inside Guidance.**
      It says "Break at repl.scm:281" and shows `break>`.

      Fixed: it does nothing.  A `_break_` whose caller is the
      operator's expression, or the code of Guidance that runs it,
      is passed over (`prompt-frame?`).  In a procedure that the
      expression calls it pauses, as before.
- [x] **Step Over pauses more than once on a line.**  In
      `k-toplevel.scm`, "Step to k-toplevel.scm:7" came twice and
      "Step to k-toplevel.scm:8" three times.  With Step Into,
      `c-loop.scm` gave line 2 twice and line 7 twice, `j-values.scm`
      line 6 twice, `d-map.scm` line 2 twice.  Some of these are a
      procedure or a loop being entered on the line it starts on;
      the three pauses on a line that only displays a sum are not.

      Fixed.  A step over a line that calls `_break_` pauses at the
      break, and was left pending; it ended later, together with the
      next step, and each such leftover added a pause.  `pause` now
      gives up any step that has not ended.  The pauses that remain
      with Step Into are entries to a procedure or a loop.
- [x] **Stepping over a record's setter shows the line that defines
      the record.**  In `f-record.scm`, Step Over from line 10,
      `(set-point-y! p ...)`, pauses at line 2, `(define-record-type
      point`.  The setter is expanded in place and carries that
      line.  This is the same kind of thing as the `load` item of
      Phase 6, but in the program's own file.

      Fixed by the low optimization level: the steps go 9, 10, 11,
      12.  The setter is called, not expanded in place.
- [x] **An inner `define` has no frame of its own.**  In
      `p-inner.scm`, at the `_break_` in `inner`, the stack has
      `outer` only, `n` of `outer` is in scope, and Step Out says
      "Returned from outer".  Guile has merged the one-use inner
      procedure into the outer one.

      Fixed by the low optimization level: the frame is `(inner 5)`
      with `k`, and Step Out says "Returned from inner with 10".
- [x] **"Returned from the procedure".**  Step Out of an anonymous
      procedure, or of the file's top level, names nothing.

      Fixed: "Returned from the procedure at h-closure.scm:3 with
      1", the line where it begins, and "Returned from the top level
      of p-inner.scm" (`frame-description`).  A lone unspecified
      value is no longer shown.

##### Checked and working on these programs

`_break_` at the top level, in procedures, in a conditional, twice in
succession, and in a procedure defined at the prompt; `_pk_` with
none, one and several values, returning its last, with non-ASCII
text, nested in an expression, and from the prompt; Step Out through
three levels of recursion with each return value shown; stepping
through `cond`, taking the lines of the branch taken; Step Into
through `catch`, and through `call-with-values` into both the
producer and the consumer; records shown as `#<point x: 1 y: 2>`;
changing a vector and a string at a pause; a pause in the middle of
a line of output, which starts its message on a new line; the Source
page marking the current line; Error mode at an error on the last
line, with expressions evaluated there.

#### Phase 8: A review of the C code

Review date: 2026-12-03, of `master` at 4a9516f, on Ubuntu 24.04 with
GTK 4.14.5 and Guile 3.0.9.  The eight thousand lines of C in `src/`
were read through for memory errors, off-by-one errors, ordinary C
mistakes, and misuse of GTK.  They were also built with GCC's static
analyzer, and run with the address and undefined-behavior
sanitizers.  Items marked "seen" were reproduced in the running
application; the rest are from the code.

Nothing here corrupts memory in ordinary use, so far as was found.
The three items seen are wrong behavior that an operator will meet.
The rest are leaks, most of them small, latent faults at shutdown,
and mistakes that happen to be harmless on this platform.

The newer files (`guidance-thread-view.c`, `guidance-thread-info.c`,
`guidance-module-info.c`, `guidance-xgtk.c`, and most of
`guidance-terminal-view.c`) are clean.  Most of what follows is in
the older ones.

##### Wrong behavior, seen

- [x] **The Source page shows a file as it was first read.**  Seen:
      edit the program, run it again, and the page still shows the
      old text, with the pause marked on what is now the wrong line.
      `gdn_source_view_show_location` keeps each file's text in a
      table for good and never reads the file again.  For a debugger
      this is the common case: edit, run again.

      Fixed: the page keeps only the file it shows, with the time
      it was last changed and its size, and reads it again when
      either differs.  A GUI test edits a program between two runs.
- [x] **The Source page cannot find modules under `-L`.**  Seen: with
      `guidance -L dir main.scm`, a pause in `dir/shapes/area.scm`
      shows `area.scm:4` on the Backtrace page, but the Source page
      stays on `main.scm`.  The page reads `%load-path` once, when
      the window is made, before the REPL has applied `-L`.  A line
      breakpoint in such a file cannot be matched to it either.

      Fixed: Guile's load path is read when a file is looked for,
      not once at the start.  A GUI test pauses in a module under
      `-L`.
- [x] **The history menu drops underscores.**  Seen: `(_pk_ 'a_b 1)`
      is listed as `(pk 'ab 1)`.  A menu label takes `_` to mark a
      mnemonic.  `_break_` and `_pk_` are the two names most likely
      to be in the history.  `rebuild_history_menu` in
      `guidance-terminal-view.c` should double them.

      Fixed: the labels double their underscores.  Seen: the menu
      shows `(_pk_ 'a_b 1)`, and choosing it enters that.

##### Memory and other resources

- [x] **`find_file` leaks a name for each directory it tries.**
      `guidance-source-view.c`: in the loop over the load path, the
      name built for a directory that does not have the file is not
      freed.  It runs for every breakpoint at every pause, as well
      as when a file is shown, for files named relative to the load
      path.

      Fixed, with the Source page's other faults.
- [x] **Backtrace cells hold references in a circle.**
      `create_pair` in `guidance-backtrace-view.c` gives each
      button's handler a reference to the view and to its own list
      item.  The view owns the buttons, and the list item owns its
      button, so neither can ever be freed.  Cells that GTK lets go
      of, when a deep stack is followed by a shallow one, are
      leaked, widgets and all.  The handler needs no references:
      both outlive the button.

      Fixed: the buttons are told of the view and the list item
      without a reference to either.
- [x] **The Environment page leaks a reference at every prompt, and
      shows old values.**  `update_store` in
      `guidance-environment-view.c` runs at every prompt.  For each
      category already listed it takes a reference with
      `g_list_model_get_object` and never drops it.  It changes the
      values of entries in place, without telling the list model, so
      a category that has been opened goes on showing what it showed
      then; entries added later do not appear in it at all.

      Fixed, in the rework of the environment classes: an update
      replaces the rows that differ, and a category keeps its row,
      so that it stays open.
- [x] **A program's error port leaves its descriptor open.**  The
      port type made in `marked_port_from_unix_input_fd`
      (`guidance-lisp.c`) has no close procedure.  A new one is
      opened when a program has closed its error port, so each such
      run leaks one descriptor.

      Fixed: the port type has a close procedure, used also when
      the collector finds a port that was never closed.  Seen: eleven
      runs of a program that closes its error port leave as many
      descriptors open as one.
- [x] **Small things allocated once and never released.**  The
      twelve window actions (`add_simple_action`), the CSS provider,
      the selection models given to the list and column views, the
      column factories in the backtrace, trap and environment views,
      and the terminal's history menu.  Each is a reference that the
      code holds after handing the object over.  Harmless singly;
      listed so that they are not mistaken for something worse in a
      leak report.

      Fixed: each is released once it has been handed over.  The
      history menu is released when the terminal is finalized.
- [x] **Almost nothing is torn down.**  Only two of the widgets have
      a `dispose`, and `GdnLisp` has neither that nor `finalize`.
      The terminal's two descriptor sources, the two-second timers of
      the GC indicators, and the idle callbacks queued by the REPL
      thread all hold pointers to widgets, some without a reference.
      `gdn_source_view_dispose` frees the breakpoint array, and
      `breakpoint_at_line` and `set_breakpoints` then use it without
      a check.  If any of these runs after the window is destroyed,
      it reads freed memory.  `g_application_run` does run pending
      sources after the window is gone, and the REPL thread is still
      running then.  Not seen: quitting three times while a program
      printed without pause was clean under the sanitizers.

      Fixed.  Every widget built from a template has a `dispose`
      and a `finalize`.  The terminal removes its descriptor watchers
      and its scrolling callback; the window removes the timers of
      its GC indicators and its handlers on the interpreter.  The
      handles that Scheme holds each carry a reference that is never
      dropped, so that the object is there whenever the REPL thread
      calls with one, and the lists it reads are kept until
      `finalize`.  What is handed to `xgtk_invoke_on_main` is not
      run once the window has closed, only freed, and the callbacks
      that were queued without it now go through it.  Seen: quitting
      while a program printed without pause, while one was paused,
      and while idle is clean under the sanitizers, with nothing
      logged.

##### Plain C mistakes

- [x] **Memory freed with the wrong function.**  `free` on memory
      from `g_new0` (`free_pair`, backtrace view) and from
      `g_strdup_printf` (`index_bind`, trap view); `g_free` on
      strings from `scm_to_utf8_string`, which come from `malloc`
      (`guidance-binding-info.c`, `guidance-environment-info.c`);
      and in `update_store` a string that may be from either.  GLib
      has used `malloc` since 2.46, so these work, but they are
      wrong, and `guidance-frame-info.c` shows the right way beside
      them.

      Fixed in all four files.
- [x] **An object's `finalize` is called as a plain function.**
      `finalize` in `guidance-environment-info.c` frees its list of
      children with `g_slist_free_full (..., finalize)`, where it
      should drop a reference.  A child that the list model of an
      opened category also holds would be freed under it, and then
      freed again.  Not reached today, only because a category is
      never removed.

      Fixed: a category holds its entries in a list store, and
      unrefs it.
- [x] **`time_string` never gives milliseconds, and neither it nor
      `memory_string` is used.**  The test is `x < 0.0` where
      `x < 1.0` was meant, so a time under a second is printed as
      "0.005 s".  `memory_string` prints a `size_t` with `%ld`.
      Both are global names in `guidance-environment-info.c` with no
      callers; `(gdn lib)` does this work now.  Remove them.

      Fixed: both are removed.
- [x] **Properties are declared and never installed.**  The binding,
      frame and trap info classes build `GParamSpec`s and do not
      call `g_object_class_install_properties`, so the properties do
      not exist, and their `get_property` code cannot run.  In
      `guidance-binding-info.c` the fifth is named "value", like the
      fourth.  Nothing uses them: remove them.

      Fixed: removed from the three classes.
- [x] **A Scheme error can leave C by a long jump.**  Several
      procedures allocate with GLib and then convert Scheme values
      with calls that can throw: `scm_to_int` in the source and
      module views, the conversions in `info_new_from_scm`.  What
      was allocated is then leaked.  `update_store` converts Scheme
      values in an idle callback on the GTK thread, where a throw
      would unwind through GLib's main loop.  The data comes from
      `(gdn lib)`, which keeps to the agreed shapes, so this needs a
      bug there first.

      Fixed: the backtrace, the module list, a module's
      procedures, the environment and a source location are checked
      in full before anything is allocated, so that the conversions
      cannot fail.  The trap list frees its rows through a dynwind
      handler.  The environment is converted in the Guile thread, and
      the GTK thread is given C data.
- [x] **A slip in the Scheme side aborts the application.**
      `scm_update_backtrace_x` checks the shape of the backtrace
      with `g_assert`, and `gdn_environment_info_new_from_scm`
      asserts that a category is not empty.  A report in the
      Terminal would do.

      Fixed: a backtrace of the wrong shape is a Scheme error,
      which the REPL reports in the Terminal.  The assertion on an
      empty category is gone.
- [x] **Entering text can hang the window.**  `write_to_program`
      (`guidance-terminal-view.c`) writes to the program's standard
      input with a blocking `write` on the GTK thread.  If the
      program is not reading and some four thousand bytes are
      already waiting, the write does not return and the window
      stops.  A line longer than a terminal line, 4095 bytes, cannot
      be delivered whole in any case.

      Fixed, and the figure corrected: the terminal takes about
      twenty-one thousand bytes of unread input before a write
      waits, not four thousand.  Seen then: sixty lines of five
      hundred characters, entered while a program slept, stopped the
      window, and the program never got its line.  The write no
      longer waits.  What the terminal will not take is kept, up to
      a megabyte, and sent when it will; past that, input is dropped
      and the Terminal says so.  With the fix the same sixty lines
      leave the window answering, and the program reads them when
      it wakes.  The limit on one line's length is the terminal's,
      and stays.
- [x] **A source file that is not UTF-8 is not shown.**  The Source
      page gives the file's bytes to the text buffer as they are.
      GTK refuses text that is not UTF-8 with a critical warning,
      and a NUL byte cuts the file short.  A program with a
      `coding:` line for Latin-1 would show an empty page.

      Fixed: such a file is converted from the coding it declares
      in its first two lines, and otherwise has its bad bytes
      replaced.  Seen: a Latin-1 file with a `coding:` line shows
      its accented letters.
- [x] **Scheme values are kept where the collector cannot see
      them.**  `GdnLisp` stores ports and a thread as `SCM` in
      memory from GLib, which Guile's collector does not scan.  All
      but three are also held by a module, so they stay alive.  The
      three `original_*_port` fields are held by nothing else and
      used by nothing: remove them.

      Fixed: the three fields are removed, and a comment says that
      any added must be held elsewhere too.
- [x] **Not portable beyond glibc.**  `redirect_standard_fds` assigns
      to `stdout` and `stderr`, which only glibc allows.  `ptsname`
      is used from two threads; `ptsname_r` is the safe one.

      Fixed: the assignment is made only with the GNU C library;
      elsewhere Guidance's own messages go to the Terminal.  The
      four places that opened a pseudoterminal share one procedure,
      which uses `ptsname_r` where the system has it.
- [x] **Small faults in reading the program's output.**  When
      `read_text` meets end of file its source is removed but its
      id is kept, so removing it again later warns.  A byte that is
      not UTF-8, followed at the end of a read by the start of a
      character, has that character replaced rather than kept for
      the next read.

      Fixed.  Seen: the bytes for "hi", a bad byte, and "é" split
      across two writes come out as "hi", a replacement mark, and
      "é".
- [x] **Dead code.**  Five unused fields and the mode enum in
      `GdnApplication`; `_default`, a global without `static` or a
      prefix, and `gdn_application_get_default`, which nothing
      calls; `gdn_terminal_view_disconnect_lisp_ports`, likewise;
      the `#if 0` half of `guidance-environment-info.c`;
      `trap_info_new_from_trap_id`, global and without the `gdn_`
      prefix.

      Fixed: all of it is removed, and
      `gdn_trap_info_new_from_trap_id` has its prefix.

##### The use of GTK

- [x] **A Location button, once disabled, stays so.**
      `location_bind` (backtrace view) disables the button of a
      frame without a source file and nothing enables it again.
      GTK uses the row again for another frame, which may have a
      file.  The tooltip is left over in the same way.  Not seen: in
      the case tried, GTK made new rows.

      Fixed: the button's state and tooltip are set each time the
      row is bound, whichever way the frame is.
- [x] **Opened modules close whenever the module list changes.**
      `scm_update_modules_x` replaces every row with a new object,
      so the procedures listed under a module are thrown away each
      time a module is loaded.

      Fixed: a module that is listed already keeps its row.  Seen:
      a module opened before three more are loaded is still open
      after.
- [x] **The GC indicators can go out early.**  Each collection
      starts a new two-second timer to hide the image; an earlier
      timer hides it while a later collection is still within its
      two seconds.  The timers also hold the window without a
      reference; see "Almost nothing is torn down".

      Fixed: each indicator keeps one timer, started afresh at
      each collection and removed when the window is disposed of.
- [x] **Templates are not disposed.**  None of the widgets built
      from a template calls `gtk_widget_dispose_template`, which GTK
      asks for since 4.8.  It would also clear the pointers to child
      widgets that the items above read after the window is gone.

      Fixed: all eight call `gtk_widget_dispose_template`.
- [x] **`GtkShortcutsWindow` is deprecated from GTK 4.18.**  It was
      loaded by `GtkApplication` from `help-overlay.ui`.  GTK has
      nothing to put in its place, and `GtkShortcutLabel`, which
      draws a key, is deprecated with it.  The list of keys is now a
      plain window of Guidance's own, `shortcuts-window.ui`, shown by
      the action `win.show-shortcuts`, with the same key, Ctrl+?.
      Seen: the key opens it, and Escape closes it.
- [x] **Rows set in `bind` what belongs in `setup`.**  `frame_bind`
      and `name_bind` set the label's ellipsizing every time a row
      is bound, and test the label for NULL after using it.

      Fixed: the ellipsizing is set in `setup`.

##### Tools

GCC's analyzer (`-Danalyzer=true`) reports two leaked descriptors in
`guidance-lisp.c`, both on paths that end in `g_error`, which does
not return.  Neither is real.

The sanitizer build ran a stepping session and three quits during
output without a report.  LeakSanitizer could not be used: with
Guile's threads it did not finish at exit, here.  The leaks above
are from reading the code.

##### Checked and found sound

The trimming of old text from the Terminal and the Peek log; the
breaking of long lines; the parsing of escape sequences, including a
sequence cut short at the end of a read; the keeping of a UTF-8
character split across two reads; the replacement of NUL bytes; the
prompt reader's length limits; the queues between the two threads,
and the freeing of what passes through them; the protection of
requests from the collector while they wait; the gutter's drawing
loop and its buffer for line numbers.

##### Seen in passing, not C

An error in a procedure defined at the prompt shows a frame of
Guidance's own on the Backtrace page: `(call-with-program-ports _)`,
at `repl.scm:282`.

##### The move to Ubuntu 26.04

GTK deprecates often, and a minimum that trails the version in use
means writing things one way now and another later.  So the build,
the tests and the container image all moved from Ubuntu 24.04 to
26.04, and Guidance asks for the GTK and GLib that 26.04 has: GTK
4.22 and GLib 2.88.  Guile there is 3.0.11; Guidance had been
developed on 3.0.9.

Building and testing on 26.04 turned up two things:

- **The compiler's warnings were lost on Guile 3.0.10 and later.**
  Guidance passes Guile's warnings through a port of its own, which
  takes out the compiler's notes about what it is compiling.  Guile
  3.0.9 made such a port without a buffer; later versions give it
  one, and since nothing ever closed or filled it, a warning such as
  "possibly unbound variable" stayed in it and was never shown.  The
  port is now set to pass on what it is given at once.  Two REPL
  tests caught this.
- **The GUI test's function keys did nothing.**  Asked to press
  "F5", `xdotool` looks for a key that gives that symbol; with the
  keyboard descriptions in 26.04 it finds one that needs Alt, and
  presses Alt+F5.  This is the test's tool, not Guidance: a keyboard
  sends a key's code, and by its code F5 works.  The test now sends
  function keys by code.

With those, the build has no warnings on GTK 4.22, and `meson test`
passes 5 of 5 on 26.04, plain and with the sanitizers.  The
container image builds from `ubuntu:26.04`, passes the workflow's
checks, and draws its window.

Guile's minimum went with the rest, to 3.0.11.  The tests passed on
3.0.9 the day of the move, but nothing would test it afterwards, and
a minimum that is not tested is a guess.  Everything is baselined to
what the Ubuntu 26.04 image has.

Left as they were:

- **`GtkShortcutsWindow`**, deprecated from GTK 4.18 and so now a
  deprecated widget on the version Guidance requires.  It is named
  only in a `.ui` file, so the compiler says nothing, and it works.
  Its replacement can now be used.
- Guidance can no longer be built on Ubuntu 24.04.

##### After this: a rework in GTK 4's own idiom

With the items above dealt with, the C code is in clean shape, but it
is not written as a GTK 4 program would be today.  It was begun on
GTK 3, and its lists show it: each column of each view has three
hand-written procedures, `setup`, `bind` and `unbind`, that copy
values from a row's object into widgets by calling getters.

The plan is to redo it in GTK 4's preferred idiom, as a piece of work
of its own:

- Name each page in `guidance-window.ui` as a widget of its own
  type.  The file layout is already the usual one: one `.ui` file for
  each widget built from a template, and one for the window.  What
  is dated is how they are joined.  The window's markup has empty
  boxes where the pages go, and `gdn_application_window_init` makes
  each page with `g_object_new` and puts it in its box.  The usual
  way is `<object class="GdnTerminalView" id="terminal_view"/>` in
  the window's markup, with `g_type_ensure` for the type in the
  window's `class_init` so that it is known when the markup is read.
- Give the row objects (frame, binding, trap, thread, module,
  environment entry) properties that notify, and bind widgets to them
  in the `.ui` files with `GtkBuilderListItemFactory`.  Most of the
  `setup`, `bind` and `unbind` procedures go.  A row then shows a
  changed value by itself; the Environment page, which now replaces
  rows to do that, would no longer need to.  The properties that
  Phase 8 removed were the first half of this, declared and never
  installed or bound.
- Where a cell is not just text (the buttons of the backtrace, trap
  and module rows; text made from two fields, such as
  "inventory.scm:10"), keep a callback in C, or give the object a
  read-only property that is already the text.
- Consider sorting on the columns of the Traps and Modules pages,
  which property expressions make a few lines of markup.
- Replace `GtkShortcutsWindow`, deprecated from GTK 4.18, when the
  minimum version allows what replaces it.

This changes nothing that an operator sees, sorting apart.

It is done a page at a time, each a commit that leaves the page
looking and working as before:

- [x] **Threads.**  The first, as the pattern for the rest.
      `GdnThreadInfo` has three properties, set when a row is made;
      `thread-view.ui` has the list, its columns, and a
      `GtkBuilderListItemFactory` for each column, whose label is
      bound to a property; and `guidance-window.ui` names the page.
      `guidance-thread-view.c` has no `setup`, `bind` or `unbind`
      left, and no fields for its columns: only the registering of
      the types that the markup names, and the taking of new rows
      from the REPL.
- [x] **Traps.**  The first page with cells that are not text.
      `GdnTrapInfo` has properties, and `trap-view.ui` the page.  The
      Delete button has no C of its own: it names an action of the
      page, `trap.delete`, installed with
      `gtk_widget_class_install_action`, and its target is bound to
      a property of the row.  The Active switch shows the row's
      `enabled` by a binding, and reports a change by a signal, whose
      handler is the one procedure left for a cell.
      `guidance-trap-view.c` fell from 451 lines to 202.
- [x] **Environment.**  The first tree.  The tree's model is still
      made in C, since what a row opens into is given by a
      procedure; the columns and cells are in `environment-view.ui`.
      A row of a tree is a `GtkTreeListRow` that holds the item, so a
      cell's binding goes one step further, and the first column's
      cell is a `GtkTreeExpander` bound to that row.
- [x] **Modules.**  A tree in a `GtkListView`, each row a name and
      two buttons.  The buttons name actions of the page,
      `module.show-source` and `module.trap`, with targets bound to
      properties of the row, and are shown only where another
      property says they apply.  `guidance-module-view.c` has one
      procedure for a row left: the one that hears a row being
      opened, to ask for the module's procedures.
- [x] **Backtrace.**  Two lists.  Seven sets of `setup`, `bind` and
      `unbind` are gone, and two columns that were never shown.
      `guidance-backtrace-view.c` fell from 771 lines to 287.
- [x] **Source and Terminal**, which have no lists.  Their text
      tags, menus, the entry's handlers and its key controller moved
      into their markup, and each page's action became an action of
      its class.  Peek is a text view in the window's own markup,
      and had nothing to move.
- [x] **The window.**  `guidance-window.ui` names every page by its
      type and names the handlers of their signals;
      `gdn_application_window_init` no longer makes or places a
      page, or connects one.
- [x] **The shortcuts window**, as told above under the use of GTK.

Two things in the plan above were not done, on purpose:

- The rows' properties do not notify.  Every row is made complete on
  the REPL thread and never changed after; a value that changes
  arrives as a new row.  A property that could be set later would
  have to be set from the GTK thread only, which is a rule to keep
  for no gain that an operator would see.  So the Environment page
  still replaces the entries that changed.
- Nothing sorts.  It is a few lines of markup now, for the Traps and
  Modules pages, if it is wanted.

What the first page taught:

- It is not less to read.  The C of the view fell from 212 lines to
  143, but a row object's properties take some fifty lines to
  declare, and each column's cell is twenty lines of markup, three
  times over for three columns that differ in one word.  The gain is
  in kind, not in size: what a cell shows is stated in one place,
  and cannot be half set, as a `bind` that forgets a case can.
- A list made in the markup must be kept by the view with a
  reference of its own, taken in `init`.  A child that the template
  stores in the object is let go of when the template is disposed
  of, and the REPL thread still reads the list after that; see
  `guidance-xgtk.h`.  To ask for it by name, the class must name it
  with `gtk_widget_class_bind_template_child_full`, with no place in
  the object to store it; without that, asking returns nothing.
- A cell's markup uses `GtkColumnViewCell` as its template class,
  which GTK has from 4.12.  The page was first written with
  `GtkListItem`, which was all that 4.10 had and still worked on
  4.14; rather than carry that through every page and change it
  later, the minimum was raised first: to 4.12, and then, with the
  move below, to 4.22.
- The page brought its own scrolled window, and the window had put
  it inside another; naming the page in the window's markup removed
  the outer one.

What the second, Traps, added:

- A button in a row wants an action, not a handler.  The page
  installs the action; the button's markup names it and binds its
  target to the row.  The target is a `GVariant`, so the row object
  has a property that is the index as one.  Nothing is connected,
  and nothing holds a reference to anything.
- A cell written inside the page's file can use the page's
  callbacks.  Its markup names the handler in a `<signal>`, and the
  class names the procedure with
  `gtk_widget_class_bind_template_callback`, exactly as for a widget
  of the page itself.  The page was first written on the belief that
  it could not: the cell was a file of its own, and the page made
  its factory with a `GtkBuilderCScope`.  That was reasoned, not
  tried.  Tried, the plain way works, and the file and the scope are
  gone.  Seen: moving the switch turns the trap off and on, as
  `trap-enabled?` says.
- Two beliefs about what markup cannot do were written down here as
  learned before they were tried, and both were wrong.  Try the
  plain way first, and write down what was seen.
- A label can be bound to a number: GTK turns the value into text.
  The page was first written with a second property, the index as
  text, on the belief that it could not, which was not tried until
  later.  That property is gone.  A derived, read-only property is
  still the place for what a cell would otherwise have to compute,
  as the action's target is; but try the plain binding first.
- A switch bound to the row is set whenever the row is bound, which
  looks to its handler like the operator moving it.  The handler
  tells the two apart as before, by whether the switch now differs
  from the row.
- The taking of the list from the template is now two procedures in
  `guidance-xgtk.c`, used by both pages.

What the rest added:

- A button's handler is given its cell.  A frame's button must know
  the frame's place in the stack, which no property of the frame
  holds; only the cell knows it.  A handler named in a cell's markup
  is called with the cell as its last argument, so the handler asks
  the cell for the item and the position, and finds the page by
  walking up from the button.  Seen: the second frame's button shows
  its variables and the Terminal says "frame 1"; a location's button
  opens the Source page at its line.
- Text that is worked out from a row is a read-only property of the
  row: a frame's `location`, "inventory.scm:10" or "N/A"; a
  binding's `kind`, "local, f64"; its `display-value`.  The frame's
  `filename` is nothing, not "", when it is unknown, so that the
  tooltip bound to it is no tooltip, without relying on what GTK
  does with an empty one.
- An action's target must always be a value of the action's type.
  The Modules page first left a row's `location-target` unset when
  the row had no file, and GTK warned for every such row, though the
  button was hidden.  The property now always gives a file and a
  line, the file "" when there is none.
- Nothing tells a page that a row of a tree was opened but the row
  itself.  The expander's markup names a handler for when it is
  given a row, and the page listens to the row from there, with the
  expander as the connection's owner, so that it ends with the
  widget.  GTK uses an expander again for another row, so the
  handler first asks whether the expander still shows the row that
  called.
- Signals between a page and the window can be named in the
  window's markup as well.  The handler is called with the window
  last, as it was when connected in C, so the handlers did not
  change.
- An event controller can be a child of a widget in markup, with its
  phase as a property; and a menu that C fills can be an empty
  `<menu>` there, bound like a child.
- With all the pages done, the seven views are 3,248 lines of C
  where they were 4,269.  The row objects grew from 804 lines to
  1,136, for their properties, and the `.ui` files from 806 to
  1,594.  So there is a little more to read than before, not less.
  As the first page found, the gain is in kind.

##### A last look at the top level

After the rework, `main`, the application and the window were read
once more for how they are made and taken down, and the signals were
tried.

Checked and found sound: closing the window marks it closed, removes
its timers, lets go of the Lisp object's signals and disposes of the
template; Quit destroys the window first and so goes the same way;
Open Program holds the window while its dialog is open and looks at
the mode again after; the shortcuts window goes with its parent; and
`main` puts `XDG_CACHE_HOME` back before anything else runs.  Seen:
Quit while a program loops ends Guidance in about 140 ms, status 0.

- [x] **An interrupt from the terminal does nothing.**  Seen:
      `kill -INT`, at the prompt and while a program loops, leaves
      Guidance running and the program too, with nothing said.
      `kill -TERM` ends it at once, status 143, with nothing taken
      down.  Nothing in Guidance handles signals.  Both should quit
      as the Quit action does.

      Fixed: both are taken in the main loop, with
      `g_unix_signal_add`, and quit as the Quit action does.  Seen:
      either signal, at the prompt or while a program loops, ends
      Guidance in about 110 ms with status 0.  A program that
      installs a handler of its own for either takes it over, which
      is its right.
- [x] **The application is an empty class, set up from outside.**
      `activate` and `command-line` are connected as signals where
      the class's own `startup` and `activate` would do; the keys
      are given to the actions at every activation; the Quit action
      is made in `gdn_application_new`; and
      `G_APPLICATION_HANDLES_COMMAND_LINE` is set although
      GApplication is given no arguments.  The window's size is in
      its markup and again, different, where it is made.

      Fixed: the class has its own `startup`, `activate` and
      `shutdown`.  The Quit action, in a table of `GActionEntry`,
      the keys, and the watches for the two signals are set up once
      in `startup`; the flag is gone, and `gdn_application_new` is
      one call.  The window's size is in its markup only.
- [x] **The window does the application's work.**  Its `init` loads
      the style sheet for the whole display.  A fault in the style
      sheet stops Guidance with `g_error`.

      Fixed: `startup` loads the style sheet.  It has no handler for
      faults: GTK reports them itself, as warnings.
- [x] **The window's actions are made one at a time**, thirteen of
      them, by a helper; a table of `GActionEntry` is the usual
      form.

      Fixed: they are a table, added with one call.  The action
      `process-continue`, which nothing named, is gone; Run
      continues a paused program.
- [x] **Dead weight in the window.**  Nine template children are
      bound and never used; the markup has ids that nothing refers
      to, and a title label that repeats the window's title;
      `<glib-unix.h>` is included in two files that use nothing
      from it; and handlers check their arguments by comparing the
      names of types as strings.


      Fixed: all removed.  The toolbar's buttons never needed the
      fields: each names its action in the markup, and now has its
      icon and tooltip as properties of its own, where some had the
      tooltip on the image inside.  The window has a title, and the
      header bar shows it.  Seen: each of the eight buttons, clicked,
      does what it says; the menu opens, with Open Program, Keyboard
      Shortcuts, About and Quit.

Left as it is: the window makes the Lisp object and starts the REPL.
That is the application's work too, and a second window would start
a second REPL; but only one window is ever made, and moving it is a
larger change with nothing to show for it.

### The Scheme code, used wrongly

A review of `src/gdn/repl.scm` and `src/gdn/lib.scm` for what they do
when they are given the wrong thing.  `(gdn repl)` exports
`gdn-top-repl`, `gdn-async-poll`, `_break_` and `_pk_`, and replaces
`add-trap-at-procedure-call!`.  C calls `gdn-top-repl`,
`gdn-async-poll` and `gdn-get-backtrace`, and queues the requests and
the operator's input that the REPL passes to the rest.  But both
modules are used in `(guile-user)`, so the operator, and the program,
can call every export of both with anything.  Each item below was
seen, in the tests' harness or in Guidance itself.

What ends the REPL, after which the window echoes what is typed and
nothing answers:

- [x] **A value that cannot be printed.**  A record whose printer
      raises an error, returned by an expression at the prompt, ends
      the REPL: `print-return-values` is outside every handler.  As a
      local variable at a pause, it costs the frame its whole entry
      on the Backtrace page: the call, the location and every other
      variable.  Given to `_pk_`, the peek is lost and the printer's
      error is raised in the program.

      Fixed: `gdn-object->string` writes a value and cannot fail; where
      the printer fails it gives `#<a value that cannot be printed>`.
      Results, the arguments and variables of a frame, peeks and the
      values that Step Out reports are written with it.  An error
      whose arguments cannot be printed is reported as that.  Seen:
      the result is shown as such and the REPL goes on; the frame
      keeps its call and its other variables; the peek is logged and
      `_pk_` returns the value.
- [x] **`--use-srfi=9999`.**  "Guile has exited.  Key: misc-error
      Args: (#f "no code for module ~S" ((srfi srfi-9999)) #f)".
      `gdn-top-repl` applies the command line outside every handler.

      Fixed: each SRFI is used on its own, and one that cannot be is
      reported: "guidance: there is no SRFI 9999 to use". The REPL
      starts, with the others in use.
- [x] **A request or an input of the wrong shape.**  The request
      `(set-program 42)` is stored and ends the REPL at the next
      prompt, in `basename`; the input `(eval 42)` ends it in
      `open-input-string`.  A request that is `42` or `()`, or
      `(add-source-trap "/nonexistent.scm" -3)`, is survived, with
      a raw error from `car` or a breakpoint at line -3.  C sends
      none of these today.  And `(set! %load-path 42)` at the prompt
      ends the REPL where the pages are refreshed.

      Fixed: a request is checked against the requests there are, with
      the types of their arguments, before anything is done with it, and
      an input likewise; what does not fit is reported, "Unknown request
      (set-program 42)", and ignored.  A line below 1 is such a request.
      A trap by name on what is not a procedure is refused.  Each page
      is refreshed on its own, and one that fails is reported while the
      others are done; so with a load path of 42 the REPL says so at
      each prompt, and goes on.

What goes wrong and is survived:

- [x] **`gdn-async-poll` in another thread.**  Called there, as
      `(call-with-new-thread gdn-async-poll)` does, it takes the
      operator's Stop and fails with "Abort to unknown prompt", and
      the program is not stopped; a Pause becomes "The program could
      not be paused here."  It should do nothing outside the REPL
      thread.

      Fixed: it does nothing unless it is in the thread that
      `gdn-top-repl` runs in.  Seen: called in another thread with a
      Stop waiting, nothing is said and the Stop is still there; the
      next poll in the REPL thread stops the program.
- [x] **`(gdn-top-repl)` at the prompt** starts a second REPL inside
      the first: the welcome again, the command line applied again.

      Fixed: it is an error, "Guidance's REPL is already running", at
      the prompt and in a thread of the program.
- [x] **A wrong argument to one of Guidance's procedures is not a
      slip.**  `(add-trap-at-procedure-call! 42)` at the prompt
      enters error mode, with nothing on the stack to look at.  The
      frame that defeats `slip-of-the-operator?` is that of the
      primitive that failed, which has no source.

      Fixed: a frame with no source, which is a primitive's, is not
      counted when deciding whether an error is a slip; and
      `add-trap-at-procedure-call!` checks its argument itself.  Seen:
      wrong arguments to it, to `gdn-get-backtrace`, to
      `gdn-trap-at-line` and to `_break_` are each reported in one line,
      and the prompt returns.
- [x] **`gdn-get-backtrace` takes anything.**  `'(1 2)` gives two
      entries of nothing, `"(λ)"` and `"(top level)"`; an improper
      list fails in `map`; a vector or 42 gives `#()`.

      Fixed: it takes `#f` or a proper list of frames, and anything else
      is a `wrong-type-arg` error that names it, raised before anything
      is done.
- [x] **`gdn-trap-at-line` takes anything.**  A file that is 42, a
      line that is 0, -5 or 1.5, a handler that is not a procedure:
      all make a trap, which never fires or fails when it does.
      `"3"` for the line fails in `-`.

      Fixed: the file must be a string and an absolute path, the line an
      exact integer of 1 or more, the handler a procedure and the frames
      a list of frames.  Anything else is a `wrong-type-arg` or
      `out-of-range` error, and no trap is made.  `gdn-trap-at-binding`
      and `gdn-procedure-binding` check theirs likewise.
- [x] **`gdn-parse-command-line`**: an argument that is not a string,
      or arguments that are not a list, fail in `string=?` or `car`;
      `""` becomes the program; `-e ""` gives the symbol with no
      name.

      Fixed: the arguments must be a list of strings.  An empty string
      where the program should be is reported, "the name of the program
      is empty", and there is then no program; `-e ""` is reported as a
      function that cannot be read.
- [x] **An exception with arguments like an error's but wrong.**
      `(throw 'misc "who" "bad ~a ~a" '(1) #f)` prints "FORMAT:
      INTERNAL ERROR IN FORMAT-ERROR!" and "Error while printing
      exception."

      Fixed: where `display-error` cannot print an exception, the
      exception is shown as it is, each argument written on its own:
      `Uncaught exception misc: ("who" "bad ~a ~a" (1) #f)`. An argument
      that cannot be printed is shown as that, and the rest are kept.
- [x] **Two rows of the Environment page are in the wrong unit.**
      "CPU CU Time" and "CPU CS Time" are not divided by
      `internal-time-units-per-second`, as the rows beside them are.

      Fixed: both are divided as the others are.  There is no test: with
      no child processes to wait for, both are 0 either way.

Seen to be right: circular lists as locals, peeks and results;
`_pk_` with no arguments and from another thread; `_break_` with
arguments, and from another thread; `gdn-module-procedures` with
anything; `(throw 'y)`, `(raise-exception 'sym)`, `(exit "foo")`,
`(exit 3.5)`, `(exit 1 2)`; a request for a frame that is not there;
`call-with-new-thread` with 42; an `environ` with odd entries.

Left as they are: the other exports of `(gdn lib)`, such as
`code-extent` and `ip-in-ranges?`, fail with the error of whichever
primitive first meets the wrong argument.  Only `(gdn repl)` calls
them, with what it has just been given by Guile.
