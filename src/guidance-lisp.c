/* guidance-lisp.c
 *
 * Copyright 2021, 2026 Michael L. Gran <spk121@yahoo.com>
 *
 * This program is free software: you can redistribute it and/or modify
 * it under the terms of the GNU General Public License as published by
 * the Free Software Foundation, either version 3 of the License, or
 * (at your option) any later version.
 *
 * This program is distributed in the hope that it will be useful,
 * but WITHOUT ANY WARRANTY; without even the implied warranty of
 * MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
 * GNU General Public License for more details.
 *
 * You should have received a copy of the GNU General Public License
 * along with this program.  If not, see <http://www.gnu.org/licenses/>.
 */

#define _GNU_SOURCE
#include "guidance-config.h"
#include "guidance-lisp.h"
#include "guidance-backtrace-view.h"
#include "guidance-environment-view.h"
#include "guidance-module-view.h"
#include "guidance-resources.h"
#include "guidance-source-view.h"
#include "guidance-thread-view.h"
#include "guidance-trap-info.h"
#include "guidance-trap-view.h"
#include "guidance-xgtk.h"
#include <errno.h>
#include <fcntl.h>
#include <string.h>
#include <termios.h>
#include <stdio.h>
#include <unistd.h>
#include <gio/gio.h>
#include <glib.h>
#include <libguile.h>
#include <stdlib.h>

/* Avoiding header recursion */
extern void gdn_application_window_guile_init (void);

/* This GObject structure holds the interface between Guile and Gtk.
 *
 * The REPL runs in its own Guile thread, DEFAULT_THREAD.  Its standard
 * ports are replaced by pseudoterminals that the terminal view reads
 * and writes.  The GTK thread sends it operator actions through
 * USER_INPUT_QUEUE, and other requests, such as adding a trap,
 * through REQUEST_QUEUE.
 */
struct _GdnLisp
{
  GObject parent;
  /* The SCM values below are in memory that Guile's collector does
   * not scan.  Each is also held where it does look: the ports by
   * variables of the module (gdn ports), and the thread by Guile for
   * as long as it runs.  Do not add one here that nothing else
   * holds. */
  int input_fd;
  SCM output_port;     /* A substitute `current-output-port` */
  SCM output_port_var; /* A Guile variable that holds output_port */
  SCM error_port;      /* A substitute `current-error-port`, which
                        * writes marked text to INPUT_FD's terminal */
  SCM error_port_var;  /* A Guile variable that hold the error port */
  int input_prompt_fd; /* Receives data from the Guile prompt port */
  SCM prompt_port;     /* A new port for use with REPL prompts */
  SCM prompt_port_var; /* aka `%gdn-prompt-port`.  A Guile variable that
                          holds the REPL prompt port. */
  int output_fd;       /* Sends data to Guile input port */
  SCM input_port;      /* A substitute `current-input-port` */
  SCM input_port_var;  /* A Guile variable that hold the input port */

  GAsyncQueue *user_input_queue; /* of GdnLispUserInput */
  GAsyncQueue *request_queue;    /* of GC-protected SCM requests */
  gint         interrupt;        /* Atomic GdnLispInterrupt */
  gint         running;          /* Atomic: a program is running */

  SCM default_thread; /* The Guile thread running the REPL */
};

G_DEFINE_TYPE (GdnLisp, gdn_lisp, G_TYPE_OBJECT)

/* What the operator asked a running program to do. */
typedef enum
{
  GDN_LISP_INTERRUPT_NONE = 0,
  GDN_LISP_INTERRUPT_STOP,
  GDN_LISP_INTERRUPT_PAUSE
} GdnLispInterrupt;

enum
{
  SIGNAL_AFTER_GC = 0,
  SIGNAL_AFTER_SWEEP,
  N_SIGNALS
};

////////////////////////////////////////////////////////////////
// DECLARATIONS
////////////////////////////////////////////////////////////////

static unsigned signals[N_SIGNALS];
static SCM      scm_lisp_type;
static SCM      async_poll_proc = SCM_BOOL_F;
static SCM      stop_sym;
static SCM      pause_sym;

static SCM command_syms[GDN_LISP_N_COMMANDS];

static void *after_gc_handler (void *hook_data, void *fn_data, void *data);
static void *after_sweep_handler (void *hook_data, void *fn_data, void *data);

static int  unix_pty_fd_new (void);
static void redirect_standard_fds (GdnLisp *self);
static SCM  port_from_unix_input_fd (int fd);
static SCM  marked_port_from_unix_input_fd (int fd);
static SCM  port_from_unix_output_fd (int fd);
static void eval_resource (const char *path, const char *file_name);
static void mark_async_poll (GdnLisp *self);

static SCM  response_data_to_scm (GdnLispUserInput *input);
static SCM  spawn_top_repl (void *data);
static SCM  spawn_handler (void *data, SCM key, SCM args);
static void gdn_lisp_guile_init (void);

////////////////////////////////////////////////////////////////
// INITIALIZATION
////////////////////////////////////////////////////////////////

static void
gdn_gui_guile_init (G_GNUC_UNUSED void *user_data)
{
  gdn_lisp_guile_init ();
  gdn_application_window_guile_init ();
  gdn_backtrace_view_guile_init ();
  gdn_environment_view_guile_init ();
  gdn_source_view_guile_init ();
  gdn_thread_view_guile_init ();
  gdn_trap_info_guile_init ();
  gdn_trap_view_guile_init ();
  gdn_module_view_guile_init ();
}

static void
gdn_lisp_class_init (GdnLispClass *klass)
{
  signals[SIGNAL_AFTER_GC] =
      g_signal_newv ("after-gc", G_TYPE_FROM_CLASS (klass),
                     G_SIGNAL_RUN_LAST | G_SIGNAL_NO_RECURSE, NULL, NULL, NULL,
                     NULL, G_TYPE_NONE, 0, NULL);

  signals[SIGNAL_AFTER_SWEEP] =
      g_signal_newv ("after-sweep", G_TYPE_FROM_CLASS (klass),
                     G_SIGNAL_RUN_LAST | G_SIGNAL_NO_RECURSE, NULL, NULL, NULL,
                     NULL, G_TYPE_NONE, 0, NULL);

  /* Not positive that turning off declarative modules is the
   * right thing, but let's try it. */
  scm_c_eval_string ("(user-modules-declarative? #f)");

  /* Everything in (gdn lib) should not require special gdn
   * primitives */
  eval_resource ("/com/lonelycactus/Guidance/gdn/lib.scm", "gdn/lib.scm");

  /* Provide GUI-related primitives */
  scm_c_define_module ("gdn gui", gdn_gui_guile_init, NULL);
}

/* The interpreter whose ports (gdn ports) describes. */
static GdnLisp *ports_lisp = NULL;

static SCM marked_port_from_unix_input_fd (int master_fd);

/* (gdn-open-error-port): a new port that writes error text to the
 * Terminal, like %gdn-error-port.  The REPL gives the program one of
 * its own, so that a program that closes its error port does not
 * close Guidance's. */
static SCM
scm_open_error_port (void)
{
  return marked_port_from_unix_input_fd (ports_lisp->input_fd);
}

static void
gdn_ports_guile_init (void *user_data)
{
  GdnLisp *self = user_data;
  ports_lisp = self;
  scm_c_define_gsubr ("gdn-open-error-port", 0, 0, 0, scm_open_error_port);
  scm_c_export ("gdn-open-error-port", NULL);
  self->input_port_var = scm_c_define ("%gdn-input-port", self->input_port);
  self->output_port_var = scm_c_define ("%gdn-output-port", self->output_port);
  self->error_port_var = scm_c_define ("%gdn-error-port", self->error_port);
  self->prompt_port_var = scm_c_define ("%gdn-prompt-port", self->prompt_port);
  scm_c_export ("%gdn-input-port", "%gdn-output-port", "%gdn-error-port",
                "%gdn-prompt-port", NULL);
}

/* This initializes an instance of the lisp interpreter */
static void
gdn_lisp_init (GdnLisp *self)
{
  /* Create all the ports that bridge the worlds of GTK and Guile */
  self->output_fd = unix_pty_fd_new ();
  self->input_port = port_from_unix_output_fd (self->output_fd);
  scm_set_current_input_port (self->input_port);

  self->input_fd = unix_pty_fd_new ();
  self->output_port = port_from_unix_input_fd (self->input_fd);
  scm_set_current_output_port (self->output_port);

  /* Errors go to the same pseudoterminal as the output, so that the
   * Terminal shows the two in the order they were written.  What
   * Guile's error port writes is marked, to be shown as errors. */
  self->error_port = marked_port_from_unix_input_fd (self->input_fd);
  scm_set_current_error_port (self->error_port);

  /* Note that we are combining Guile's error and warning ports. */
  scm_set_current_warning_port (self->error_port);

  /* This is special port just to receive strings such as
   * `repl>` from the REPL. */
  self->input_prompt_fd = unix_pty_fd_new ();
  self->prompt_port = port_from_unix_input_fd (self->input_prompt_fd);

  redirect_standard_fds (self);

  self->user_input_queue = g_async_queue_new ();
  self->request_queue = g_async_queue_new ();
  self->interrupt = GDN_LISP_INTERRUPT_NONE;
  self->running = FALSE;

  /* A couple of the garbage collection hooks use the c_hook interface. */
  scm_c_hook_add (&scm_after_gc_c_hook, after_gc_handler, self, 0);
  scm_c_hook_add (&scm_after_sweep_c_hook, after_sweep_handler, self, 0);

  self->default_thread = SCM_BOOL_F;

  scm_c_define_module ("gdn ports", gdn_ports_guile_init, self);
}

////////////////////////////////////////////////////////////////
// METHODS
////////////////////////////////////////////////////////////////

/**
 * Creates a new Lisp interpreter.
 *
 * The stdin, stdout, and stderr ports for that lisp interpreter are
 * mapped to pseudoterminals, so that we can communicate with the
 * interpreter via file descriptors.
 *
 * Call gdn_lisp_run to start the interpreter's thread.
 */
GdnLisp *
gdn_lisp_new (void)
{
  return (GdnLisp *) g_object_new (GDN_LISP_TYPE, NULL);
}

void
gdn_lisp_run (GdnLisp *self)
{
  g_assert (GDN_IS_LISP (self));

  eval_resource ("/com/lonelycactus/Guidance/gdn/repl.scm", "gdn/repl.scm");
  self->default_thread =
      scm_spawn_thread (spawn_top_repl, NULL, spawn_handler, NULL);
}

SCM
gdn_lisp_get_default_thread (GdnLisp *self)
{
  g_assert (GDN_IS_LISP (self));
  g_assert (scm_is_true (scm_thread_p (self->default_thread)));

  return self->default_thread;
}

/* Guile's load path as it is now, as a NULL-terminated array to be
 * freed with g_strfreev.  It can be called from any thread that is in
 * Guile mode, as the GTK thread is.  A program can set %load-path to
 * anything; whatever is not a list of strings is passed over, so that
 * no Scheme error arises here. */
char **
gdn_lisp_get_paths (void)
{
  static SCM    load_path_var = SCM_BOOL_F;
  GStrvBuilder *builder = g_strv_builder_new ();

  if (scm_is_false (load_path_var))
    load_path_var = scm_c_public_lookup ("guile", "%load-path");
  for (SCM path = scm_variable_ref (load_path_var); scm_is_pair (path);
       path = scm_cdr (path))
    {
      char *str;
      if (!scm_is_string (scm_car (path)))
        continue;
      str = scm_to_utf8_string (scm_car (path));
      g_strv_builder_add (builder, str);
      free (str);
    }
  char **strv;
  strv = g_strv_builder_end (builder);
  g_strv_builder_unref (builder);
  return strv;
}

int
gdn_lisp_get_input_fd (GdnLisp *self)
{
  g_assert (GDN_IS_LISP (self));
  return self->input_fd;
}

int
gdn_lisp_get_input_prompt_fd (GdnLisp *self)
{
  g_assert (GDN_IS_LISP (self));
  return self->input_prompt_fd;
}

int
gdn_lisp_get_output_fd (GdnLisp *self)
{
  g_assert (GDN_IS_LISP (self));
  return self->output_fd;
}

/* GTK THREAD: This function informs the Lisp interpreter that the user
 * has activated a debugging action.
 */
void
gdn_lisp_set_user_response (GdnLisp *self, GdnLispCommand cmd, const void *data)
{
  g_assert (GDN_IS_LISP (self));
  g_assert (cmd > GDN_LISP_COMMAND_UNKNOWN && cmd < GDN_LISP_N_COMMANDS);

  GdnLispUserInput *input = g_new0 (GdnLispUserInput, 1);
  input->cmd = cmd;
  if (cmd == GDN_LISP_COMMAND_EVAL)
    input->data = g_strdup (data);
  g_async_queue_push (self->user_input_queue, input);
}

/* Removes the operator's actions (run, continue, stop, and the steps)
 * that are waiting for the REPL thread.  Expressions that the operator
 * entered are kept, and so are wake-ups, which stand for requests. */
void
gdn_lisp_discard_actions (GdnLisp *self)
{
  g_assert (GDN_IS_LISP (self));

  GQueue            kept = G_QUEUE_INIT;
  GdnLispUserInput *input;

  g_async_queue_lock (self->user_input_queue);
  while ((input = g_async_queue_try_pop_unlocked (self->user_input_queue))
         != NULL)
    {
      if (input->cmd == GDN_LISP_COMMAND_EVAL
          || input->cmd == GDN_LISP_COMMAND_WAKE)
        g_queue_push_tail (&kept, input);
      else
        g_free (input);
    }
  while ((input = g_queue_pop_head (&kept)) != NULL)
    g_async_queue_push_unlocked (self->user_input_queue, input);
  g_async_queue_unlock (self->user_input_queue);
}

void
gdn_lisp_set_running (GdnLisp *self, gboolean running)
{
  g_atomic_int_set (&self->running, running);
}

gboolean
gdn_lisp_is_running (GdnLisp *self)
{
  return g_atomic_int_get (&self->running);
}

/* GTK THREAD: Queues a request for the REPL thread, which is a Scheme
 * list such as (delete-trap 3). */
static void
push_request (GdnLisp *self, SCM request)
{
  g_assert (GDN_IS_LISP (self));

  g_async_queue_push (self->request_queue,
                      SCM_TO_GPOINTER (scm_gc_protect_object (request)));
  if (gdn_lisp_is_running (self))
    /* The program is running, so the REPL isn't waiting for input.
     * Interrupt it. */
    mark_async_poll (self);
  else
    /* The REPL is waiting for input, or soon will be. */
    gdn_lisp_set_user_response (self, GDN_LISP_COMMAND_WAKE, NULL);
}

static SCM
sym (const char *name)
{
  return scm_from_utf8_symbol (name);
}

static SCM
str (const char *s)
{
  return scm_from_utf8_string (s);
}

void
gdn_lisp_request_proc_trap (GdnLisp *   self,
                            const char *module_name,
                            const char *symbol,
                            gboolean    set)
{
  push_request (self, scm_list_3 (sym (set ? "add-proc-trap-by-name"
                                           : "delete-proc-trap-by-name"),
                                  str (module_name), str (symbol)));
}

void
gdn_lisp_request_source_trap (GdnLisp *self, const char *file, int line)
{
  push_request (self, scm_list_3 (sym ("add-source-trap"), str (file),
                                  scm_from_int (line)));
}

void
gdn_lisp_request_trap_enabled (GdnLisp *self, int index, gboolean enable)
{
  push_request (self, scm_list_2 (sym (enable ? "enable-trap" : "disable-trap"),
                                  scm_from_int (index)));
}

void
gdn_lisp_request_trap_delete (GdnLisp *self, int index)
{
  push_request (self, scm_list_2 (sym ("delete-trap"), scm_from_int (index)));
}

void
gdn_lisp_request_module_procedures (GdnLisp *self, const char *module_name)
{
  push_request (self,
                scm_list_2 (sym ("module-procedures"), str (module_name)));
}

void
gdn_lisp_request_set_program (GdnLisp *self, const char *file)
{
  push_request (self, scm_list_2 (sym ("set-program"), str (file)));
}

void
gdn_lisp_request_select_frame (GdnLisp *self, int index)
{
  push_request (self, scm_list_2 (sym ("select-frame"), scm_from_int (index)));
}

void
gdn_lisp_stop_async (GdnLisp *self)
{
  g_assert (GDN_IS_LISP (self));

  /* The flag guards against a late async interrupting a later program:
   * the REPL clears it whenever it starts running something.  Stop
   * overrides a pending pause. */
  g_atomic_int_set (&self->interrupt, GDN_LISP_INTERRUPT_STOP);
  mark_async_poll (self);
}

void
gdn_lisp_pause_async (GdnLisp *self)
{
  g_assert (GDN_IS_LISP (self));

  /* A pending stop is not downgraded to a pause. */
  g_atomic_int_compare_and_exchange (&self->interrupt,
                                     GDN_LISP_INTERRUPT_NONE,
                                     GDN_LISP_INTERRUPT_PAUSE);
  mark_async_poll (self);
}

////////////////////////////////////////////////////////////////
// SIGNAL HANDLERS
////////////////////////////////////////////////////////////////

static gboolean
emit_after_gc (gpointer user_data)
{
  g_signal_emit (user_data, signals[SIGNAL_AFTER_GC], 0);
  return G_SOURCE_REMOVE;
}

static gboolean
emit_after_sweep (gpointer user_data)
{
  g_signal_emit (user_data, signals[SIGNAL_AFTER_SWEEP], 0);
  return G_SOURCE_REMOVE;
}

/*
 * A scm_t_c_hook function that emits an "after-gc" signal.  Guile runs
 * it in whichever thread collected garbage, so the signal is emitted
 * from the GTK thread instead.
 */
static void *
after_gc_handler (G_GNUC_UNUSED void *hook_data,
                  void *              fn_data,
                  G_GNUC_UNUSED void *data)
{
  xgtk_invoke_on_main (emit_after_gc, g_object_ref (fn_data),
                       g_object_unref);
  return NULL;
}

/*
 * A scm_t_c_hook function that emits an "after-sweep" signal from the
 * GTK thread.
 */
static void *
after_sweep_handler (G_GNUC_UNUSED void *hook_data,
                     void *              fn_data,
                     G_GNUC_UNUSED void *data)
{
  xgtk_invoke_on_main (emit_after_sweep, g_object_ref (fn_data),
                       g_object_unref);
  return NULL;
}

////////////////////////////////////////////////////////////////
// HELPER FUNCTIONS
////////////////////////////////////////////////////////////////

/* Compiles the source file SRC to GO, unless GO exists, with ROOT at
 * the front of the load path, so that the file names recorded in the
 * compiled code are relative to ROOT; then loads GO.  Returns #f if
 * any of that fails.
 *
 * Loading a compiled module leaves that module as the current one.
 * It is put back: threads started later inherit the current module,
 * and the REPL thread must not start out inside Guidance's own. */
static const char compile_and_load_code[] =
    "(lambda (root src go)\n"
    "  (catch #t\n"
    "    (lambda ()\n"
    "      (unless (file-exists? go)\n"
    "        (let ((old-path %load-path))\n"
    "          (dynamic-wind\n"
    "            (lambda () (set! %load-path (cons root old-path)))\n"
    "            (lambda ()\n"
    "              ((@ (system base compile) compile-file) src\n"
    "               #:output-file go))\n"
    "            (lambda () (set! %load-path old-path)))))\n"
    "      (save-module-excursion (lambda () (load-compiled go)))\n"
    "      #t)\n"
    "    (lambda args #f)))";

/* Loads the Scheme file in CONTENTS, whose name on the load path would
 * be FILE_NAME, compiled, from Guidance's cache.  It is compiled into
 * the cache the first time.  The cache is keyed by the Guile version
 * and the file's contents, so a new version of either is compiled
 * afresh.  Returns FALSE if it could not be done. */
static gboolean
load_cached_resource (GBytes *contents, const char *file_name)
{
  static SCM compile_and_load = SCM_BOOL_F;
  gboolean   ok = FALSE;
  char *     hash = g_compute_checksum_for_bytes (G_CHECKSUM_SHA256, contents);
  char *     version = scm_to_utf8_string (scm_version ());
  char *     root = g_build_filename (g_get_user_cache_dir (), "guidance",
                                      "modules", version, hash, NULL);
  char *     src = g_build_filename (root, file_name, NULL);
  char *     base = g_strndup (src, strlen (src)
                                          - (g_str_has_suffix (src, ".scm")
                                                 ? strlen (".scm")
                                                 : 0));
  char *     go = g_strconcat (base, ".go", NULL);
  char *     dir = g_path_get_dirname (src);

  if (!g_file_test (go, G_FILE_TEST_EXISTS))
    {
      gsize       len;
      const char *data = g_bytes_get_data (contents, &len);
      if (g_mkdir_with_parents (dir, 0700) != 0
          || !g_file_set_contents (src, data, len, NULL))
        goto out;
    }

  if (scm_is_false (compile_and_load))
    compile_and_load =
        scm_permanent_object (scm_c_eval_string (compile_and_load_code));
  ok = scm_is_true (scm_call_3 (compile_and_load, scm_from_utf8_string (root),
                                scm_from_utf8_string (src),
                                scm_from_utf8_string (go)));
out:
  g_free (dir);
  g_free (go);
  g_free (base);
  g_free (src);
  g_free (root);
  free (version);
  g_free (hash);
  return ok;
}

/* Evaluates a Scheme file stored in the GResource bundle.  It is
 * compiled rather than interpreted: compiled procedures are faster,
 * and Guile's procedure traps can only tell compiled procedures
 * apart.  The compiled code is kept in Guidance's cache, so that later
 * starts need not compile it again.
 *
 * FILE_NAME is recorded as the source file of its procedures, as if it
 * had been loaded from the load path.  The debugger recognizes
 * Guidance's own frames by it, to keep them out of backtraces and
 * stepping; see guile-internal-frame? in (gdn lib). */
static void
eval_resource (const char *path, const char *file_name)
{
  GBytes *     contents;
  gsize        len;
  const char * data;
  SCM          eval_string;

  contents = g_resource_lookup_data (guidance_get_resource (), path,
                                     G_RESOURCE_LOOKUP_FLAGS_NONE, NULL);
  g_assert_nonnull (contents);
  if (!load_cached_resource (contents, file_name))
    {
      /* Without the cache, compile it in memory. */
      data = g_bytes_get_data (contents, &len);
      eval_string = scm_c_public_ref ("ice-9 eval-string", "eval-string");
      scm_call_5 (eval_string, scm_from_utf8_stringn (data, len),
                  scm_from_utf8_keyword ("compile?"), SCM_BOOL_T,
                  scm_from_utf8_keyword ("file"),
                  scm_from_utf8_string (file_name));
    }
  g_bytes_unref (contents);
}

/* Runs gdn-async-poll in the REPL thread at its next safe point. */
static void
mark_async_poll (GdnLisp *self)
{
  if (scm_is_false (async_poll_proc))
    async_poll_proc = scm_c_public_ref ("gdn repl", "gdn-async-poll");
  scm_system_async_mark_for_thread (async_poll_proc, self->default_thread);
}

static SCM
spawn_top_repl (G_GNUC_UNUSED void *data)
{
  /* Programs and expressions are evaluated in (guile-user), as in
   * Guile's own REPL, never in a module of Guidance's: a program's
   * definitions would replace Guidance's own of the same names.
   *
   * The module is set here in C.  Set from a string given to
   * scm_c_eval_string, it would be put back as soon as that returned. */
  scm_set_current_module (scm_c_resolve_module ("guile-user"));
  scm_c_eval_string ("(use-modules (gdn lib) (gdn repl))");
  return scm_call_0 (scm_c_public_ref ("gdn repl", "gdn-top-repl"));
}

static SCM
spawn_handler (G_GNUC_UNUSED void *data, SCM key, SCM args)
{
  scm_simple_format (scm_current_output_port (),
                     scm_from_utf8_string ("Guile has exited.~%Key: ~S Args: ~S~%"),
                     scm_list_2 (key, args));
  return SCM_UNSPECIFIED;
}

/* Opens the slave side of the pseudoterminal whose master is
 * MASTER_FD, with FLAGS, and returns its descriptor.  It does not
 * return if that cannot be done: Guidance cannot go on without its
 * terminals.
 *
 * The REPL thread opens one too, for a program's error port, while the
 * GTK thread may be at anything; so the name is found with ptsname_r,
 * where there is one, which keeps it in the caller's memory.  ptsname
 * keeps it in memory of its own, shared by all threads. */
static int
open_pty_slave (int master_fd, int flags)
{
  int fd;
#ifdef HAVE_PTSNAME_R
  char name[128];

  if (ptsname_r (master_fd, name, sizeof name) != 0)
    g_error ("Could not find the pseudoterminal for FD #%d", master_fd);
#else
  const char *name = ptsname (master_fd);

  if (name == NULL)
    g_error ("Could not find the pseudoterminal for FD #%d", master_fd);
#endif
  fd = open (name, flags | O_NOCTTY);
  if (fd < 0)
    g_error ("Could not open pseudoterminal %s", name);
  return fd;
}

/* Makes the slave side of the pseudoterminal whose master is
 * MASTER_FD, opened with FLAGS, file descriptor TARGET_FD. */
static void
redirect_fd_to_pty (int master_fd, int flags, int target_fd)
{
  int fd = open_pty_slave (master_fd, flags);

  if (dup2 (fd, target_fd) < 0)
    g_error ("Could not redirect FD #%d", target_fd);
  close (fd);
}

/* Guile's ports for the program are the Terminal's pseudoterminals, but
 * a subprocess, such as one started by `system', inherits file
 * descriptors 0 to 2 instead.  So those are made the pseudoterminals
 * too.  Guidance's own messages, from GLib and the C library, keep
 * going where they went: `stdout' and `stderr' are given copies of
 * the original descriptors.
 *
 * Each descriptor is a new opening of its pseudoterminal, not a copy
 * of the one Guile's port uses, so that it does not share that one's
 * settings: the program's standard input is non-blocking, which would
 * make a subprocess's reads fail. */
static void
redirect_standard_fds (GdnLisp *self)
{
  int original_out = dup (STDOUT_FILENO);
  int original_err = dup (STDERR_FILENO);
  FILE *out, *err;

  fflush (stdout);
  fflush (stderr);
  out = original_out >= 0 ? fdopen (original_out, "w") : NULL;
  err = original_err >= 0 ? fdopen (original_err, "w") : NULL;
  /* Only the GNU C library lets `stdout' and `stderr' be assigned to.
   * Elsewhere they stay as they are, and Guidance's own messages go to
   * the Terminal with the program's. */
#ifdef __GLIBC__
  if (out != NULL)
    stdout = out;
  if (err != NULL)
    {
      setvbuf (err, NULL, _IONBF, 0);
      stderr = err;
    }
#else
  if (out != NULL)
    fclose (out);
  if (err != NULL)
    fclose (err);
#endif

  redirect_fd_to_pty (self->output_fd, O_RDONLY, STDIN_FILENO);
  redirect_fd_to_pty (self->input_fd, O_WRONLY, STDOUT_FILENO);
  /* The same terminal as the output, as in a terminal emulator. */
  redirect_fd_to_pty (self->input_fd, O_WRONLY, STDERR_FILENO);
}

/*
 * This procedure creates a new unlocked pseudoterminal and returns its
 * master file descriptor.
 */
static int
unix_pty_fd_new (void)
{
  int fd = posix_openpt (O_RDWR | O_NOCTTY);
  if (fd == -1)
    g_error ("Could not create pseudoterminal device");
  if (grantpt (fd) < 0 || unlockpt (fd) < 0)
    g_error ("Could not unlock pseudoterminal FD #%d", fd);
  return fd;
}

/* Guidance's text widgets expect UTF-8, whatever the locale. */
static SCM
set_port_utf8 (SCM port)
{
  scm_set_port_encoding_x (port, scm_from_utf8_string ("UTF-8"));
  return port;
}

/*
 * This procedure creates a write-only Guile port paired with an input fd.
 */
static SCM
port_from_unix_input_fd (int master_fd)
{
  int   slave_fd;

  slave_fd = open_pty_slave (master_fd, O_WRONLY);
  return set_port_utf8 (
      scm_fdopen (scm_from_int (slave_fd), scm_from_utf8_string ("w0")));
}

/* What Guile's error port writes is put between these: the ECMA-48
 * codes for red text and for the default color, which the Terminal
 * takes to mean error text. */
#define ERROR_START "\033[31m"
#define ERROR_END "\033[39m"

static scm_t_port_type *marked_port_type;

/* Writes all of DATA to FD, unless it can't be written. */
static void
write_all (int fd, const char *data, size_t len)
{
  while (len > 0)
    {
      ssize_t n = write (fd, data, len);
      if (n < 0 && errno == EINTR)
        continue;
      if (n <= 0)
        return;
      data += n;
      len -= n;
    }
}

static size_t
marked_port_write (SCM port, SCM src, size_t start, size_t count)
{
  int    fd = (int) SCM_STREAM (port);
  size_t len = strlen (ERROR_START) + count + strlen (ERROR_END);
  char * buf = g_malloc (len);

  /* One write, so that it is not split by output from another
   * thread. */
  memcpy (buf, ERROR_START, strlen (ERROR_START));
  memcpy (buf + strlen (ERROR_START),
          (const char *) SCM_BYTEVECTOR_CONTENTS (src) + start, count);
  memcpy (buf + strlen (ERROR_START) + count, ERROR_END, strlen (ERROR_END));
  write_all (fd, buf, len);
  g_free (buf);
  return count;
}

/* Closing an error port closes its descriptor.  A program that closes
 * its error port is given a new one for its next run; without this,
 * each such run left a descriptor open. */
static void
marked_port_close (SCM port)
{
  close ((int) SCM_STREAM (port));
}

/*
 * This procedure creates a write-only, unbuffered Guile port that
 * writes to the terminal of MASTER_FD, marking all it writes as error
 * text.
 */
static SCM
marked_port_from_unix_input_fd (int master_fd)
{
  int   slave_fd;
  SCM   port;

  if (marked_port_type == NULL)
    {
      marked_port_type =
          scm_make_port_type ("gdn-error-port", NULL, marked_port_write);
      scm_set_port_close (marked_port_type, marked_port_close);
      /* Also when the collector finds one that was never closed. */
      scm_set_port_needs_close_on_gc (marked_port_type, 1);
    }

  slave_fd = open_pty_slave (master_fd, O_WRONLY);
  port = scm_c_make_port (marked_port_type, SCM_WRTNG, (scm_t_bits) slave_fd);
  scm_setvbuf (port, scm_from_utf8_symbol ("none"), SCM_UNDEFINED);
  return set_port_utf8 (port);
}

/*
 * This procedure creates a read-only Guile port paired with an output fd.
 */
static SCM
port_from_unix_output_fd (int master_fd)
{
  int   slave_fd;

  slave_fd = open_pty_slave (master_fd, O_RDONLY);

  /* The pseudoterminal stays in canonical mode, which gives the program
   * a line at a time, and end-of-file for Ctrl+D (see the terminal
   * view).  Echo is off: the Terminal shows typed text itself, and the
   * echo would pile up unread on the other side. */
  struct termios modes;
  if (tcgetattr (slave_fd, &modes) == 0)
    {
      modes.c_lflag &= ~(ECHO | ECHOE | ECHOK | ECHONL);
      tcsetattr (slave_fd, TCSANOW, &modes);
    }
  return set_port_utf8 (
      scm_fdopen (scm_from_int (slave_fd), scm_from_utf8_string ("r0")));
}

static SCM
response_data_to_scm (GdnLispUserInput *input)
{
  SCM response = SCM_BOOL_F;
  SCM response_data = SCM_BOOL_F;

  if (input->cmd > GDN_LISP_COMMAND_UNKNOWN
      && input->cmd < GDN_LISP_N_COMMANDS)
    response = command_syms[input->cmd];
  if (input->cmd == GDN_LISP_COMMAND_EVAL)
    response_data = scm_from_utf8_string (input->data);

  return scm_list_2 (response, response_data);
}

////////////////////////////////////////////////////////////////
// GUILE API
////////////////////////////////////////////////////////////////

SCM
gdn_lisp_to_scm (GdnLisp *self)
{
  /* A reference that is never given up; see guidance-xgtk.h. */
  return scm_make_foreign_object_1 (scm_lisp_type, g_object_ref (self));
}

static void *
pop_user_input (void *queue)
{
  return g_async_queue_pop (queue);
}

/* GUILE THREAD: This function, which is running the Guile thread, is
 * a blocking wait for the Gtk thread to give the user's response.  It
 * leaves Guile mode while waiting, so that it doesn't hold up garbage
 * collection. */
static SCM
scm_get_user_input (SCM s_self)
{
  scm_assert_foreign_object_type (scm_lisp_type, s_self);

  GdnLisp *         self = scm_foreign_object_ref (s_self, 0);
  GdnLispUserInput *input;
  SCM               s_input;

  input = scm_without_guile (pop_user_input, self->user_input_queue);
  s_input = response_data_to_scm (input);
  g_free (input->data);
  g_free (input);

  return s_input;
}

/* GUILE THREAD: Returns the queued requests, oldest first. */
static SCM
scm_take_requests_x (SCM s_self)
{
  scm_assert_foreign_object_type (scm_lisp_type, s_self);

  GdnLisp *self = scm_foreign_object_ref (s_self, 0);
  SCM      requests = SCM_EOL;
  gpointer item;

  while ((item = g_async_queue_try_pop (self->request_queue)) != NULL)
    {
      SCM request = GPOINTER_TO_SCM (item);
      requests = scm_cons (request, requests);
      /* REQUESTS keeps it alive from here. */
      scm_gc_unprotect_object (request);
    }
  return scm_reverse_x (requests, SCM_EOL);
}

/* GUILE THREAD: Returns, once, the symbol stop or pause if the operator
 * asked to stop or pause the program, or #f. */
static SCM
scm_take_interrupt_request_x (SCM s_self)
{
  scm_assert_foreign_object_type (scm_lisp_type, s_self);

  GdnLisp *self = scm_foreign_object_ref (s_self, 0);
  switch (g_atomic_int_exchange (&self->interrupt, GDN_LISP_INTERRUPT_NONE))
    {
    case GDN_LISP_INTERRUPT_STOP:
      return stop_sym;
    case GDN_LISP_INTERRUPT_PAUSE:
      return pause_sym;
    default:
      return SCM_BOOL_F;
    }
}

static SCM
scm_clear_interrupt_request_x (SCM s_self)
{
  scm_assert_foreign_object_type (scm_lisp_type, s_self);

  GdnLisp *self = scm_foreign_object_ref (s_self, 0);
  g_atomic_int_set (&self->interrupt, GDN_LISP_INTERRUPT_NONE);
  return SCM_UNSPECIFIED;
}

void
gdn_lisp_guile_init (void)
{
  SCM name, slots;

  name = scm_from_utf8_symbol ("gdn-lisp");
  slots = scm_list_1 (scm_from_utf8_symbol ("data"));
  scm_lisp_type = scm_make_foreign_object_type (name, slots, NULL);

  command_syms[GDN_LISP_COMMAND_UNKNOWN] = SCM_BOOL_F;
  command_syms[GDN_LISP_COMMAND_STEP_INTO] = scm_from_utf8_symbol ("step-into");
  command_syms[GDN_LISP_COMMAND_STEP_INTO_INSTRUCTION] =
      scm_from_utf8_symbol ("step-into-instruction");
  command_syms[GDN_LISP_COMMAND_STEP] = scm_from_utf8_symbol ("step");
  command_syms[GDN_LISP_COMMAND_STEP_INSTRUCTION] =
      scm_from_utf8_symbol ("step-instruction");
  command_syms[GDN_LISP_COMMAND_STEP_OUT] = scm_from_utf8_symbol ("step-out");
  command_syms[GDN_LISP_COMMAND_RUN] = scm_from_utf8_symbol ("run");
  command_syms[GDN_LISP_COMMAND_CONTINUE] = scm_from_utf8_symbol ("continue");
  command_syms[GDN_LISP_COMMAND_STOP] = scm_from_utf8_symbol ("stop");
  command_syms[GDN_LISP_COMMAND_EVAL] = scm_from_utf8_symbol ("eval");
  command_syms[GDN_LISP_COMMAND_WAKE] = scm_from_utf8_symbol ("wake");
  stop_sym = scm_from_utf8_symbol ("stop");
  pause_sym = scm_from_utf8_symbol ("pause");

  scm_c_define_gsubr ("gdn-get-user-input", 1, 0, 0,
                      (scm_t_subr) scm_get_user_input);
  scm_c_define_gsubr ("gdn-take-requests!", 1, 0, 0,
                      (scm_t_subr) scm_take_requests_x);
  scm_c_define_gsubr ("gdn-take-interrupt-request!", 1, 0, 0,
                      (scm_t_subr) scm_take_interrupt_request_x);
  scm_c_define_gsubr ("gdn-clear-interrupt-request!", 1, 0, 0,
                      (scm_t_subr) scm_clear_interrupt_request_x);
  scm_c_export ("gdn-get-user-input", "gdn-take-requests!",
                "gdn-take-interrupt-request!", "gdn-clear-interrupt-request!",
                NULL);
}
