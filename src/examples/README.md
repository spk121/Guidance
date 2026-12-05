Example programs
================

Short Scheme programs to try Guidance on.  Each is about one feature
of the language, and one thing that a debugger has to get right for
it.  The comment at the top of each says what to look at.

Run one with

    guidance src/examples/09-recursion.scm

and press Run (F5).  All but one call `_break_`, which pauses the
program at that line; `_break_` is Guidance's own, so the programs do
not run under plain `guile`.

| Program | What it is about |
|---------|------------------|
| `01-no-arguments.scm` | Procedures without arguments, calling one another: Step Over, Into and Out. |
| `02-arguments.scm` | Arguments of several kinds, shown in each frame. |
| `03-optional-arguments.scm` | Optional arguments, given and left to their defaults. |
| `04-keyword-arguments.scm` | Keyword arguments. |
| `05-rest-arguments.scm` | Rest arguments. |
| `06-let.scm` | `let` and `let*`: local variables as they come into being, and one that hides another. |
| `07-letrec.scm` | `letrec`: two local procedures that call each other. |
| `08-named-let.scm` | A loop written as a named `let`, pausing on every pass. |
| `09-recursion.scm` | Recursion that keeps a frame for every call. |
| `10-tail-call.scm` | Tail calls, which keep none. |
| `11-nested-procedures.scm` | Procedures defined inside a procedure. |
| `12-closures.scm` | Closures, and the variables they keep. |
| `13-cond.scm` | `cond` and `case`: which branch is taken. |
| `14-match.scm` | Pattern matching with `(ice-9 match)`. |
| `15-higher-order.scm` | Lambdas called by `map`, `filter` and `fold`, with the library's frames between. |
| `16-do-loop.scm` | `do` and `while`. |
| `17-assignment.scm` | Variables changed with `set!`. |
| `18-multiple-values.scm` | Multiple values, and what Step Out reports. |
| `19-records.scm` | Records: how they are shown, their accessors and setters. |
| `20-error.scm` | An error several calls down: error mode.  It has no `_break_`. |
| `21-handled-errors.scm` | Errors that the program handles itself, which must not enter error mode. |
| `22-escapes.scm` | Leaving early through a continuation, and `dynamic-wind`. |
| `23-data.scm` | Values of many kinds, to look at: strings, numbers, lists, vectors, a hash table, a circular list. |
| `24-macros.scm` | Macros of the program's own, and the lines and names of the code they write. |
| `25-deep-stack.scm` | A stack a thousand frames deep: what the Backtrace page does with it, and what memory it takes. |

`display.scm` is the oldest of them: four lines of output with a
`_break_` in the middle.

Three of these show Guidance's known limits, which PLAN.md lists: in
`12-closures.scm` the variables that a closure has kept are not
listed; in `17-assignment.scm` the variables that are assigned to are
not listed; and a `_break_` that is the last thing in a procedure
reports the caller's line, which is why none of these programs ends a
procedure with one.
