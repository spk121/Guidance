/* guidance-terminal-view.c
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

#include "guidance-terminal-view.h"
#include <errno.h>
#include "guidance-xgtk.h"
#include <glib-unix.h>

struct _GdnTerminalView
{
  GtkBox parent_instance;

  GList *        history;      /* of char *, most recent first */
  GList *        history_cur;  /* The entry shown, or NULL for the draft */
  char *         history_draft; /* What was typed before Up was pressed */
  guint          history_length;
  GtkMenuButton *history_button;
  GMenu *        history_menu;
  GtkTextView *  text_view;
  GtkTextBuffer *text_buffer;
  GtkLabel *     prompt_label;
  GtkEntry *     input_entry;
  guint          input_source;
  guint          prompt_source;
  int            output_fd;
  /* Input for the program that it has not yet taken, and the source
   * that sends it when it can be; see write_to_program. */
  GByteArray *   output_pending;
  guint          output_source;
  gboolean       output_dropped;
  int            input_fd; /* The program's output and error output */
  /* Bytes read from each stream that end part-way through a UTF-8
   * character, kept until the rest arrives. */
  GByteArray *   input_pending;
  GByteArray *   prompt_pending;
  /* An escape sequence in the output, until it is complete, and
   * whether the output is error text. */
  GString *      escape_partial;
  gboolean       in_error;
  /* A prompt read so far, until the newline that ends it. */
  GString *      prompt_partial;
  GtkTextMark *  end_mark; /* Stays at the end of the text */
  guint          scroll_source;
  /* For the transcript: whether old text has been dropped, whether
   * the transcript says so yet, and whether it is at a line start. */
  gboolean       trimmed;
  gboolean       trim_noted;
  gboolean       at_line_start;
  int            line_chars; /* Characters in the last line of the text */
  gboolean       port_mode;
  gboolean       echo_mode;
};

G_DEFINE_TYPE (GdnTerminalView, gdn_terminal_view, GTK_TYPE_BOX)

////////////////////////////////////////////////////////////////
// DECLARATIONS
////////////////////////////////////////////////////////////////
static void activate_terminal_entry (GtkEntry *entry, gpointer user_data);
static gboolean history_step (GdnTerminalView *self, gboolean older);
static void     recall_action (GtkWidget * widget,
                               const char *action_name,
                               GVariant *  parameter);
static void     clear_action (GtkWidget * widget,
                              const char *action_name,
                              GVariant *  parameter);
static void     add_to_history (GdnTerminalView *self, const char *text,
                                gboolean continues);
static void     write_to_program (GdnTerminalView *self,
                                  const char *     text,
                                  size_t           len);
static gboolean entry_key_pressed (GtkEventControllerKey *controller,
                                   guint                  keyval,
                                   guint                  keycode,
                                   GdkModifierType        state,
                                   gpointer               user_data);

static gboolean
poll_terminal_text (gint fd, GIOCondition condition, gpointer user_data);
static gboolean
poll_terminal_prompt (gint fd, GIOCondition condition, gpointer user_data);

static char *read_text (int fd, GByteArray *pending);
static void  append_text (GdnTerminalView *self,
                          const char *     text,
                          const char *     tag_name);
static void  append_program_text (GdnTerminalView *self, const char *text);
static void  drain_stream (GdnTerminalView *self, int fd, GByteArray *pending);

////////////////////////////////////////////////////////////////
// INITIALIZATION
////////////////////////////////////////////////////////////////

enum
{
  ENTRY = 0,
  N_SIGNALS
};

static unsigned signals[N_SIGNALS];

/* The sources that would call back with this widget are removed, so
 * that none runs once its text view and entry are gone. */
static void
gdn_terminal_view_dispose (GObject *object)
{
  GdnTerminalView *self = GDN_TERMINAL_VIEW (object);

  g_clear_handle_id (&self->input_source, g_source_remove);
  g_clear_handle_id (&self->prompt_source, g_source_remove);
  g_clear_handle_id (&self->output_source, g_source_remove);
  g_clear_handle_id (&self->scroll_source, g_source_remove);
  gtk_widget_dispose_template (GTK_WIDGET (self), GDN_TYPE_TERMINAL_VIEW);
  G_OBJECT_CLASS (gdn_terminal_view_parent_class)->dispose (object);
}

static void
gdn_terminal_view_finalize (GObject *object)
{
  GdnTerminalView *self = GDN_TERMINAL_VIEW (object);

  g_list_free_full (self->history, g_free);
  g_free (self->history_draft);
  g_byte_array_unref (self->output_pending);
  g_byte_array_unref (self->input_pending);
  g_byte_array_unref (self->prompt_pending);
  g_string_free (self->escape_partial, TRUE);
  g_string_free (self->prompt_partial, TRUE);
  G_OBJECT_CLASS (gdn_terminal_view_parent_class)->finalize (object);
}

static void
gdn_terminal_view_class_init (GdnTerminalViewClass *klass)
{
  GtkWidgetClass *widget_class = GTK_WIDGET_CLASS (klass);

  G_OBJECT_CLASS (klass)->dispose = gdn_terminal_view_dispose;
  G_OBJECT_CLASS (klass)->finalize = gdn_terminal_view_finalize;

  gtk_widget_class_set_template_from_resource (
      widget_class, "/com/lonelycactus/Guidance/gtk/terminal-view.ui");

#define BIND(x)                                                                \
  gtk_widget_class_bind_template_child (widget_class, GdnTerminalView, x)

  BIND (text_view);
  BIND (text_buffer);
  BIND (prompt_label);
  BIND (input_entry);
  BIND (history_button);
  BIND (history_menu);
#undef BIND

  /* Named in terminal-view.ui: the entry's handlers, and the action of
   * the items of the menu of recent entries. */
  gtk_widget_class_bind_template_callback (widget_class,
                                           activate_terminal_entry);
  gtk_widget_class_bind_template_callback (widget_class, entry_key_pressed);
  gtk_widget_class_install_action (widget_class, "terminal.recall", "s",
                                   recall_action);
  gtk_widget_class_install_action (widget_class, "terminal.clear", NULL,
                                   clear_action);
  /* With Shift, so that it is not pressed by accident, or by those
   * to whom Ctrl+L means redraw. */
  gtk_widget_class_add_binding_action (widget_class, GDK_KEY_L,
                                       GDK_CONTROL_MASK | GDK_SHIFT_MASK,
                                       "terminal.clear", NULL);

  signals[ENTRY] =
      g_signal_new ("entry", G_TYPE_FROM_CLASS (klass),
                    G_SIGNAL_RUN_LAST | G_SIGNAL_NO_RECURSE, 0, NULL, NULL,
                    NULL, G_TYPE_NONE, 1, G_TYPE_STRING);
}

static void
gdn_terminal_view_init (GdnTerminalView *self)
{
  gtk_widget_init_template (GTK_WIDGET (self));

  self->history = NULL;
  self->history_cur = NULL;
  self->history_draft = NULL;
  self->history_length = 0;
  self->output_fd = STDOUT_FILENO;
  self->output_pending = g_byte_array_new ();
  self->output_source = 0;
  self->output_dropped = FALSE;
  self->input_pending = g_byte_array_new ();
  self->prompt_pending = g_byte_array_new ();
  self->prompt_partial = g_string_new (NULL);
  self->escape_partial = g_string_new (NULL);
  self->in_error = FALSE;
  {
    GtkTextBuffer *buffer = gtk_text_view_get_buffer (self->text_view);
    GtkTextIter    end;
    gtk_text_buffer_get_end_iter (buffer, &end);
    self->end_mark = gtk_text_buffer_create_mark (buffer, NULL, &end, FALSE);
  }
  self->scroll_source = 0;
  self->trimmed = FALSE;
  self->trim_noted = FALSE;
  self->at_line_start = TRUE;
  self->line_chars = 0;
  self->port_mode = TRUE;
  self->echo_mode = TRUE;
}

////////////////////////////////////////////////////////////////
// METHODS
////////////////////////////////////////////////////////////////

void
gdn_terminal_view_connect_ports (GdnTerminalView *self,
                                 int              input_fd,
                                 int              prompt_fd,
                                 int              output_fd)
{
  /* The program's output is read when the GTK thread has nothing else
   * to do.  A program that prints without pause then cannot keep the
   * window from being drawn or from responding: it is held up, by its
   * full pseudoterminal, until its output has been read. */
  self->input_source =
      g_unix_fd_add_full (G_PRIORITY_DEFAULT_IDLE, input_fd, G_IO_IN,
                          poll_terminal_text, self, NULL);
  self->prompt_source =
      g_unix_fd_add_full (G_PRIORITY_DEFAULT_IDLE, prompt_fd, G_IO_IN,
                          poll_terminal_prompt, self, NULL);
  self->output_fd = output_fd;
  self->input_fd = input_fd;

  /* A stream that is ready when the GTK thread looks may have been
   * read by drain_stream by the time its handler runs.  The read must
   * then come back empty-handed rather than wait, which would stop the
   * GTK thread. */
  g_unix_set_fd_nonblocking (input_fd, TRUE, NULL);
  g_unix_set_fd_nonblocking (prompt_fd, TRUE, NULL);

  /* Nor may a write wait: a program that is not reading its input
   * would stop the GTK thread once its terminal was full.  See
   * write_to_program. */
  g_unix_set_fd_nonblocking (output_fd, TRUE, NULL);
}

void
gdn_terminal_view_focus_entry (GdnTerminalView *self)
{
  gtk_widget_grab_focus (GTK_WIDGET (self->input_entry));
}

void
gdn_terminal_view_set_port_mode (GdnTerminalView *self, gboolean flag)
{
  self->port_mode = flag;
}

////////////////////////////////////////////////////////////////
// SIGNAL HANDLERS
////////////////////////////////////////////////////////////////

/* The operater has hit enter on the GtkEntry in the Terminal widget.
 * Send that text to the Lisp interpreter. */
static void
activate_terminal_entry (GtkEntry *entry, gpointer user_data)
{
  g_assert_cmpuint (G_OBJECT_TYPE (entry), ==, GTK_TYPE_ENTRY);
  g_assert_nonnull (user_data);
  g_assert_cmpuint (G_OBJECT_TYPE (user_data), ==, GDN_TYPE_TERMINAL_VIEW);

  const char *text;
  GdnTerminalView *self = user_data;
  /* At the continuation prompt, this line goes on with the expression
   * that the line before it began. */
  gboolean continues =
      !self->port_mode
      && strcmp (gtk_label_get_text (self->prompt_label), "...") == 0;

  text = gtk_entry_buffer_get_text (gtk_entry_get_buffer (entry));

  /* When debugging a program, input is handled by sending it to the
   * lisp interpreter.  But when running, we pretend that we are
   * stdin. */
  if (self->port_mode == FALSE)
    {
      g_signal_emit (self, signals[ENTRY], 0, text);
    }
  else
    {
      /* The line and its newline as one: if the input has to be
       * dropped, neither is sent, and not the newline alone. */
      char *line = g_strconcat (text, "\n", NULL);
      write_to_program (self, line, strlen (line));
      g_free (line);
    }

  if (self->echo_mode)
    {
      /* Show the text from the input GtkEntry box in the main output
       * widget. */
      char *line = g_strconcat (text, "\n", NULL);
      append_text (self, line, "input");
      g_free (line);
    }

  add_to_history (self, text, continues);

  /* Then clear the entry box. */
  gtk_entry_buffer_set_text (gtk_entry_get_buffer (self->input_entry), "", 0);
}

/* The most input kept for a program that is not reading. */
#define MAX_PENDING_INPUT (1024 * 1024)

/* Writes as much of the pending input as the program's terminal will
 * take now.  Returns FALSE if the terminal cannot be written to at
 * all, in which case the pending input is dropped. */
static gboolean
send_pending_input (GdnTerminalView *self)
{
  while (self->output_pending->len > 0)
    {
      ssize_t n = write (self->output_fd, self->output_pending->data,
                         self->output_pending->len);
      if (n < 0)
        {
          if (errno == EINTR)
            continue;
          if (errno == EAGAIN || errno == EWOULDBLOCK)
            return TRUE;
          g_critical ("Could not send input to the program: %s",
                      g_strerror (errno));
          g_byte_array_set_size (self->output_pending, 0);
          return FALSE;
        }
      g_byte_array_remove_range (self->output_pending, 0, n);
    }
  return TRUE;
}

/* The program's terminal can take input again. */
static gboolean
output_ready (G_GNUC_UNUSED gint         fd,
              G_GNUC_UNUSED GIOCondition condition,
              gpointer                   user_data)
{
  GdnTerminalView *self = user_data;

  if (send_pending_input (self) && self->output_pending->len > 0)
    return G_SOURCE_CONTINUE;
  self->output_source = 0;
  return G_SOURCE_REMOVE;
}

/* Sends TEXT to the program's standard input.
 *
 * It never waits.  A terminal holds only so much input that has not
 * been read, about twenty thousand bytes on Linux; a program that is
 * busy, or that never reads, leaves it full, and a write that waited
 * for room would stop the GTK thread, and the window with it.  What the
 * terminal will not take is kept, in order, and sent when it will.
 * If even that grows past MAX_PENDING_INPUT, further input is dropped,
 * and the operator is told, once, until some has been taken. */
static void
write_to_program (GdnTerminalView *self, const char *text, size_t len)
{
  if (self->output_pending->len + len > MAX_PENDING_INPUT)
    {
      if (!self->output_dropped)
        {
          self->output_dropped = TRUE;
          append_text (self,
                       "[Input was dropped: the program is not reading "
                       "its input.]\n",
                       "error");
        }
      return;
    }
  self->output_dropped = FALSE;

  g_byte_array_append (self->output_pending, (const guint8 *) text, len);
  if (send_pending_input (self) && self->output_pending->len > 0
      && self->output_source == 0)
    self->output_source = g_unix_fd_add (self->output_fd, G_IO_OUT,
                                         output_ready, self);
}

/* Ctrl+D, while a program runs: the text in the entry, if any, as a
 * line, then end-of-file.  The program's standard input is a
 * pseudoterminal in canonical mode, where the EOF character at the
 * start of a line makes a read return nothing: end-of-file.  (Without
 * the newline, the EOF character would only end the line, as on a
 * terminal, and another would be needed.) */
static void
send_end_of_file (GdnTerminalView *self)
{
  const char *text =
      gtk_entry_buffer_get_text (gtk_entry_get_buffer (self->input_entry));
  size_t len = strlen (text);

  /* All of it as one, so that it is sent whole or not at all: an
   * end-of-file without the text before it would be a different
   * input. */
  char *all = g_strconcat (text, len > 0 ? "\n" : "", "\004", NULL);
  write_to_program (self, all, strlen (all));
  g_free (all);

  if (self->echo_mode)
    {
      char *shown = g_strconcat (text, len > 0 ? "\n" : "", "^D\n", NULL);
      append_text (self, shown, "input");
      g_free (shown);
    }
  gtk_entry_buffer_set_text (gtk_entry_get_buffer (self->input_entry), "", 0);
}

static gboolean
entry_key_pressed (G_GNUC_UNUSED GtkEventControllerKey *controller,
                   guint                                keyval,
                   G_GNUC_UNUSED guint                  keycode,
                   GdkModifierType                      state,
                   gpointer                             user_data)
{
  GdnTerminalView *self = user_data;

  if (self->port_mode && (keyval == GDK_KEY_d || keyval == GDK_KEY_D)
      && (state & GDK_CONTROL_MASK))
    {
      send_end_of_file (self);
      return TRUE;
    }
  if (keyval == GDK_KEY_Up || keyval == GDK_KEY_KP_Up)
    return history_step (self, TRUE);
  if (keyval == GDK_KEY_Down || keyval == GDK_KEY_KP_Down)
    return history_step (self, FALSE);
  return FALSE;
}

/* The most entries the history keeps, and the most the menu shows. */
#define MAX_HISTORY 500
#define MAX_HISTORY_MENU 15

static void
set_entry_text (GdnTerminalView *self, const char *text)
{
  gtk_editable_set_text (GTK_EDITABLE (self->input_entry), text);
  gtk_editable_set_position (GTK_EDITABLE (self->input_entry), -1);
}

/* Up (OLDER) and Down go through the history, as in a shell.  Down past
 * the newest entry gives back what was being typed. */
static gboolean
history_step (GdnTerminalView *self, gboolean older)
{
  if (older)
    {
      GList *next = self->history_cur ? self->history_cur->next
                                      : self->history;
      if (next == NULL)
        return self->history != NULL;
      if (self->history_cur == NULL)
        {
          g_free (self->history_draft);
          self->history_draft = g_strdup (
              gtk_editable_get_text (GTK_EDITABLE (self->input_entry)));
        }
      self->history_cur = next;
      set_entry_text (self, next->data);
    }
  else
    {
      if (self->history_cur == NULL)
        return FALSE;
      self->history_cur = self->history_cur->prev;
      set_entry_text (self, self->history_cur ? self->history_cur->data
                                              : (self->history_draft
                                                     ? self->history_draft
                                                     : ""));
    }
  return TRUE;
}

static void
rebuild_history_menu (GdnTerminalView *self)
{
  GList *item = self->history;

  g_menu_remove_all (self->history_menu);
  for (int i = 0; item != NULL && i < MAX_HISTORY_MENU; item = item->next, i++)
    {
      /* An entry of several lines is shown on one.  A menu takes an
       * underscore in a label to mark the key that chooses the item,
       * and shows the label without it: (_pk_ x) became (pk x).  Two
       * underscores stand for one. */
      char **    lines = g_strsplit (item->data, "\n", -1);
      char *     joined = g_strjoinv (" ↵ ", lines);
      char **    pieces = g_strsplit (joined, "_", -1);
      char *     label = g_strjoinv ("__", pieces);
      GMenuItem *menu_item = g_menu_item_new (label, NULL);
      g_free (label);
      g_strfreev (pieces);
      g_free (joined);
      g_strfreev (lines);
      g_menu_item_set_action_and_target (menu_item, "terminal.recall", "s",
                                         (const char *) item->data);
      g_menu_append_item (self->history_menu, menu_item);
      g_object_unref (menu_item);
    }
  gtk_widget_set_sensitive (GTK_WIDGET (self->history_button),
                            self->history != NULL);
}

/* Adds TEXT, just entered, to the history, unless it is empty or the
 * same as the newest entry. */
/* Adds TEXT, which the operator has entered, to the history.  If it
 * CONTINUES an expression begun on the line before, it is added to
 * that entry, on a new line, so that Up recalls the whole expression
 * and not its last line alone, which could not be entered again. */
static void
add_to_history (GdnTerminalView *self, const char *text, gboolean continues)
{
  self->history_cur = NULL;
  g_clear_pointer (&self->history_draft, g_free);
  if (*text == '\0')
    return;

  if (continues && self->history != NULL)
    {
      char *whole = g_strconcat (self->history->data, "\n", text, NULL);
      g_free (self->history->data);
      self->history->data = whole;
      rebuild_history_menu (self);
      return;
    }

  if (self->history != NULL && strcmp (text, self->history->data) == 0)
    return;

  self->history = g_list_prepend (self->history, g_strdup (text));
  if (++self->history_length > MAX_HISTORY)
    {
      GList *oldest = g_list_last (self->history);
      g_free (oldest->data);
      self->history = g_list_delete_link (self->history, oldest);
      self->history_length--;
    }
  rebuild_history_menu (self);
}

/* The history menu's items put an entry back in the entry. */
static void
recall_action (GtkWidget *                widget,
               G_GNUC_UNUSED const char *action_name,
               GVariant *                 parameter)
{
  GdnTerminalView *self = GDN_TERMINAL_VIEW (widget);
  set_entry_text (self, g_variant_get_string (parameter, NULL));
  gtk_widget_grab_focus (GTK_WIDGET (self->input_entry));
}

gboolean
poll_terminal_text (gint                       fd,
                    G_GNUC_UNUSED GIOCondition condition,
                    gpointer                   user_data)
{
  GdnTerminalView *self = user_data;
  char *           text = read_text (fd, self->input_pending);

  if (text == NULL)
    {
      /* The source removes itself; its id is no longer one. */
      self->input_source = 0;
      return G_SOURCE_REMOVE;
    }
  append_program_text (self, text);
  g_free (text);
  return G_SOURCE_CONTINUE;
}

gboolean
poll_terminal_prompt (gint                       fd,
                      G_GNUC_UNUSED GIOCondition condition,
                      gpointer                   user_data)
{
#define MAX_PROMPT_CODEPOINTS 80
#define MAX_PROMPT_BYTES (MAX_PROMPT_CODEPOINTS * 3)

  GdnTerminalView *self = GDN_TERMINAL_VIEW (user_data);
  char *buf;

  /* The REPL prints its prompt after the output that goes before it,
   * but by another stream.  Show that output first. */
  drain_stream (self, self->input_fd, self->input_pending);

  /* Read from the port */
  buf = read_text (fd, self->prompt_pending);
  if (buf == NULL)
    {
      self->prompt_source = 0;
      return G_SOURCE_REMOVE;
    }

  /* The REPL ends each prompt with a newline.  One read can hold more
   * than one prompt, or part of one: show the last complete one, and
   * keep what follows until its newline arrives. */
  g_string_append (self->prompt_partial, buf);
  g_free (buf);

  char *newline;
  while ((newline = strchr (self->prompt_partial->str, '\n')) != NULL)
    {
      char *prompt = g_strndup (self->prompt_partial->str,
                                newline - self->prompt_partial->str);
      /* The pseudoterminal turns the newline into a carriage return
       * and a newline. */
      g_strdelimit (prompt, "\r", '\0');
      g_string_erase (self->prompt_partial, 0,
                      newline - self->prompt_partial->str + 1);

      /* How big a prompt should we handle? */
      if (g_utf8_strlen (prompt, MAX_PROMPT_BYTES) > MAX_PROMPT_CODEPOINTS)
        {
          gchar *substr = g_utf8_substring (prompt, 0, MAX_PROMPT_CODEPOINTS);
          g_free (prompt);
          prompt = substr;
        }
      gtk_label_set_text (self->prompt_label, prompt);

      /* Prompts are shown in a label, not the text view, so mark them
       * in the transcript. */
      char *line = g_strdup_printf ("[prompt %s]\n", prompt);
      xgtk_transcribe (line);
      g_free (line);
      g_free (prompt);
    }

  return G_SOURCE_CONTINUE;
}

////////////////////////////////////////////////////////////////
// HELPER FUNCTIONS
////////////////////////////////////////////////////////////////

/* The terminal keeps this much text.  When it has more, the oldest is
 * dropped, in whole lines, down to the lower figure, so that it need
 * not be trimmed every time something is printed.  The limit in
 * characters is for output with few line breaks. */
#define MAX_LINES 10000
#define TRIMMED_LINES 9000
#define MAX_CHARS 2000000
#define TRIMMED_CHARS 1800000

/* A text view becomes very slow, and uses a great deal of memory, when
 * a single line is enormous.  Lines longer than this are shown broken
 * into lines of this length. */
#define MAX_LINE_CHARS 1000

/* Returns TEXT with a line break added wherever a line would become
 * longer than MAX_LINE_CHARS, or NULL if it needs none.  LINE_CHARS is
 * the length of the line that TEXT continues, and is updated. */
static char *
break_long_lines (const char *text, int *line_chars)
{
  GString *   broken = NULL;
  const char *piece = text;

  for (const char *p = text; *p != '\0'; p = g_utf8_next_char (p))
    {
      if (*p == '\n')
        *line_chars = 0;
      else if (*line_chars == MAX_LINE_CHARS)
        {
          if (broken == NULL)
            broken = g_string_new (NULL);
          g_string_append_len (broken, piece, p - piece);
          g_string_append_c (broken, '\n');
          piece = p;
          *line_chars = 1;
        }
      else
        (*line_chars)++;
    }
  if (broken == NULL)
    return NULL;
  g_string_append (broken, piece);
  return g_string_free (broken, FALSE);
}

/* Reads what is waiting on FD, which must be ready to read, and
 * returns it as valid, NUL-terminated UTF-8, to be freed with g_free.
 * Nothing is left out: whatever is still waiting keeps FD ready, and
 * is read by the next call.
 *
 * A read can end part-way through a UTF-8 character.  Those bytes are
 * kept in PENDING and returned with the rest of the character by a
 * later call.  Bytes that are not UTF-8 at all are replaced.
 *
 * Returns NULL if FD can no longer be read. */
static char *
read_text (int fd, GByteArray *pending)
{
#define READ_LEN 65536
  guint       old_len = pending->len;
  ssize_t     len;
  const char *data, *end;
  gsize       rest_len;
  GString *   out;

  g_byte_array_set_size (pending, old_len + READ_LEN);
  len = read (fd, pending->data + old_len, READ_LEN);
  if (len <= 0)
    {
      g_byte_array_set_size (pending, old_len);
      if (len == -1 && (errno == EINTR || errno == EAGAIN))
        return g_strdup ("");
      if (len == -1)
        g_critical ("reading from Lisp file descriptor failed: %s",
                    strerror (errno));
      else
        g_critical ("EOF detected when reading from Lisp file descriptor");
      return NULL;
    }
  g_byte_array_set_size (pending, old_len + len);

  /* The text is handled as C strings, which a NUL would cut short.
   * Make it a byte that is not UTF-8, to be replaced like any other. */
  for (guint i = old_len; i < pending->len; i++)
    if (pending->data[i] == '\0')
      pending->data[i] = 0xff;

  /* Take what is valid.  A byte that is not UTF-8 is replaced, and the
   * text after it looked at afresh, unless it could be the start of a
   * character that the read has cut short: that can only be at the
   * end, and is kept for the next read. */
  out = g_string_sized_new (pending->len);
  data = (const char *) pending->data;
  rest_len = pending->len;
  while (rest_len > 0)
    {
      gboolean valid = g_utf8_validate (data, rest_len, &end);

      g_string_append_len (out, data, end - data);
      rest_len -= end - data;
      data = end;
      if (valid
          || g_utf8_get_char_validated (data, rest_len) == (gunichar) -2)
        break;
      g_string_append (out, "\357\277\275"); /* U+FFFD */
      data++;
      rest_len--;
    }
  g_byte_array_remove_range (pending, 0, pending->len - rest_len);
  return g_string_free (out, FALSE);
}

/* Reads and shows what is waiting on FD now, without waiting for more.
 * It stops after a few megabytes, in case another thread of the
 * program is printing without end. */
static void
drain_stream (GdnTerminalView *self, int fd, GByteArray *pending)
{
  for (int i = 0; i < 64; i++)
    {
      GPollFD poll_fd = { fd, G_IO_IN, 0 };
      char *  text;

      if (g_poll (&poll_fd, 1, 0) <= 0 || !(poll_fd.revents & G_IO_IN))
        break;
      text = read_text (fd, pending);
      if (text == NULL)
        break;
      append_program_text (self, text);
      g_free (text);
    }
}

/* Applies the escape sequence SEQ, which is complete: an ECMA-48
 * control sequence, ESC [ PARAMETERS FINAL.  Guidance's error port
 * puts error text between ESC [ 31 m (red) and ESC [ 39 m (the default
 * color), so red is taken to mean error text, and the default color or
 * a reset to mean the end of it.  Other sequences are dropped. */
static void
apply_escape (GdnTerminalView *self, const char *seq, size_t len)
{
  if (len < 3 || seq[1] != '[' || seq[len - 1] != 'm')
    return;

  char * params = g_strndup (seq + 2, len - 3);
  char **codes = g_strsplit (params, ";", -1);
  for (char **code = codes; *code != NULL; code++)
    {
      int n = (**code == '\0') ? 0 : atoi (*code);
      if (n == 31)
        self->in_error = TRUE;
      else if (n == 0 || n == 39)
        self->in_error = FALSE;
    }
  g_strfreev (codes);
  g_free (params);
}

/* The length of the escape sequence at the start of TEXT, which begins
 * with ESC, or 0 if TEXT ends before the sequence does.  A sequence
 * is ESC [, parameter and intermediate bytes, and a final byte; any
 * other escape is taken to be ESC and one character. */
static size_t
escape_length (const char *text)
{
  if (text[1] == '\0')
    return 0;
  if (text[1] != '[')
    return 2;
  for (size_t i = 2; text[i] != '\0'; i++)
    if ((unsigned char) text[i] >= 0x40 && (unsigned char) text[i] <= 0x7e)
      return i + 1;
    else if ((unsigned char) text[i] < 0x20 || (unsigned char) text[i] > 0x7e)
      /* Not a control sequence after all: drop just the ESC [. */
      return 2;
  return 0;
}

/* The longest escape sequence kept while waiting for its end. */
#define MAX_ESCAPE_LEN 64

/* Shows TEXT, which came from the program's output, with error text
 * as such, and without escape sequences. */
static void
append_program_text (GdnTerminalView *self, const char *text)
{
  char *      joined = NULL;
  const char *p;

  /* An escape sequence that the last read cut short. */
  if (self->escape_partial->len > 0)
    {
      joined = g_strconcat (self->escape_partial->str, text, NULL);
      g_string_truncate (self->escape_partial, 0);
      text = joined;
    }

  p = text;
  while (*p != '\0')
    {
      const char *esc = strchr (p, '\033');
      if (esc == NULL)
        {
          append_text (self, p, self->in_error ? "error" : NULL);
          break;
        }
      if (esc > p)
        {
          char *piece = g_strndup (p, esc - p);
          append_text (self, piece, self->in_error ? "error" : NULL);
          g_free (piece);
        }

      size_t len = escape_length (esc);
      if (len == 0)
        {
          /* Keep the start of the sequence for the next read, unless it
           * is too long to be one. */
          if (strlen (esc) < MAX_ESCAPE_LEN)
            g_string_assign (self->escape_partial, esc);
          break;
        }
      apply_escape (self, esc, len);
      p = esc + len;
    }
  g_free (joined);
}

static gboolean
scroll_to_end (gpointer user_data)
{
  GdnTerminalView *self = user_data;

  self->scroll_source = 0;
  gtk_text_view_scroll_mark_onscreen (self->text_view, self->end_mark);
  return G_SOURCE_REMOVE;
}

/* Appends TEXT to the terminal, in the style of the tag TAG_NAME if it
 * is not NULL, drops the oldest text if there is now too much, and
 * shows the end. */
static void
append_text (GdnTerminalView *self, const char *text, const char *tag_name)
{
  GtkTextBuffer *buffer = gtk_text_view_get_buffer (self->text_view);
  GtkTextIter    end;
  char *         broken;
  const char *   shown;

  if (*text == '\0')
    return;

  /* The transcript has the text as it came.  For the tests, it also
   * notes, once and between lines, that old text has been dropped. */
  if (self->trimmed && !self->trim_noted && self->at_line_start)
    {
      self->trim_noted = TRUE;
      xgtk_transcribe ("[old text dropped]\n");
    }
  xgtk_transcribe (text);
  self->at_line_start = g_str_has_suffix (text, "\n");
  broken = break_long_lines (text, &self->line_chars);
  shown = broken != NULL ? broken : text;

  /* At the end, wherever the operator's cursor or selection is. */
  gtk_text_buffer_get_end_iter (buffer, &end);
  if (tag_name != NULL)
    gtk_text_buffer_insert_with_tags_by_name (buffer, &end, shown, -1,
                                              tag_name, NULL);
  else
    gtk_text_buffer_insert (buffer, &end, shown, -1);
  g_free (broken);

  if (xgtk_text_buffer_drop_old_text (buffer, MAX_LINES, TRIMMED_LINES,
                                      MAX_CHARS, TRIMMED_CHARS))
    self->trimmed = TRUE;

  /* Show the end.  The view scrolls once it has laid out the new
   * text, which it does when idle, not for each piece of output. */
  gtk_text_view_scroll_to_mark (self->text_view, self->end_mark, 0.0, TRUE,
                                0.0, 1.0);

  /* After a lot of output at once, that can stop short of the end,
   * because the view only estimates the height of text that it has
   * not laid out yet.  Go to the end again once things are quiet. */
  if (self->scroll_source == 0)
    self->scroll_source =
        g_idle_add_full (G_PRIORITY_LOW, scroll_to_end, g_object_ref (self),
                         g_object_unref);
}

/* The action terminal.clear: takes all the text off the Terminal, as
 * after output without end from a program.  The prompt and the entry
 * are not part of the text, and stay; so does the history. */
static void
clear_action (GtkWidget *                widget,
              G_GNUC_UNUSED const char * action_name,
              G_GNUC_UNUSED GVariant *   parameter)
{
  GdnTerminalView *self = GDN_TERMINAL_VIEW (widget);
  GtkTextBuffer *  buffer = gtk_text_view_get_buffer (self->text_view);
  int              before = gtk_text_buffer_get_char_count (buffer);

  xgtk_text_buffer_clear (buffer);
  self->line_chars = 0;
  self->trimmed = FALSE;
  self->trim_noted = FALSE;

  /* The transcript keeps everything.  For the tests, it notes this,
   * with how much text there was and how much there is now. */
  char *note = g_strdup_printf ("%s[terminal cleared: %d characters, "
                                "%d left]\n",
                                self->at_line_start ? "" : "\n", before,
                                gtk_text_buffer_get_char_count (buffer));
  xgtk_transcribe (note);
  g_free (note);
  self->at_line_start = TRUE;
}

////////////////////////////////////////////////////////////////
// GUILE API
////////////////////////////////////////////////////////////////
