/* guidance-application.c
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

#include "guidance-application.h"
#include "guidance-application-window.h"
#include "guidance-config.h"
#include <glib-unix.h>
#include <signal.h>

struct _GdnApplication
{
  GtkApplication parent_instance;

  /* The watches for SIGINT and SIGTERM. */
  guint interrupt_source;
  guint terminate_source;
};

G_DEFINE_TYPE (GdnApplication, gdn_application, GTK_TYPE_APPLICATION)

////////////////////////////////////////////////////////////////
// DECLARATIONS
////////////////////////////////////////////////////////////////

static void     handle_quit (GSimpleAction *action,
                             GVariant *     parameter,
                             gpointer       user_data);
static gboolean handle_unix_signal (gpointer user_data);
static void     quit (GtkApplication *app);

/* The application's actions.  The window has its own, in
 * guidance-application-window.c. */
static const GActionEntry app_actions[] = {
  { .name = "quit", .activate = handle_quit },
};

/* The keys of the actions, the window's as well.  The window that
 * lists them, shortcuts-window.ui, must be kept like this. */
static const struct
{
  const char *action;
  const char *accels[2];
} accels[] = {
  { "win.process-run", { "F5", NULL } },
  { "win.process-stop", { "<Shift>F5", NULL } },
  { "win.step-over", { "F10", NULL } },
  { "win.step-into", { "F11", NULL } },
  { "win.step-out", { "<Shift>F11", NULL } },
  { "win.process-pause", { "F6", NULL } },
  { "win.set-breakpoint", { "F9", NULL } },
  { "win.open-program", { "<Control>o", NULL } },
  { "win.show-shortcuts", { "<Control>question", NULL } },
  { "app.quit", { "<Control>q", NULL } },
};

////////////////////////////////////////////////////////////////
// INITIALIZATION
////////////////////////////////////////////////////////////////

/* Once, when the application starts: what belongs to the application
 * and not to a window. */
static void
gdn_application_startup (GApplication *application)
{
  GdnApplication *self = GDN_APPLICATION (application);
  GtkCssProvider *provider;

  G_APPLICATION_CLASS (gdn_application_parent_class)->startup (application);

  g_action_map_add_action_entries (G_ACTION_MAP (self), app_actions,
                                   G_N_ELEMENTS (app_actions), self);
  for (gsize i = 0; i < G_N_ELEMENTS (accels); i++)
    gtk_application_set_accels_for_action (GTK_APPLICATION (self),
                                           accels[i].action,
                                           accels[i].accels);

  /* The style sheet, for the whole display.  GTK reports a fault in
   * it as a warning. */
  provider = gtk_css_provider_new ();
  gtk_css_provider_load_from_resource (
      provider, "/com/lonelycactus/Guidance/gtk/guidance-window.css");
  gtk_style_context_add_provider_for_display (
      gdk_display_get_default (), GTK_STYLE_PROVIDER (provider),
      GTK_STYLE_PROVIDER_PRIORITY_APPLICATION);
  /* The display holds it now. */
  g_object_unref (provider);

  /* An interrupt (Ctrl+C in the terminal that Guidance was started
   * from) or a request to terminate quits as the Quit action does. */
  self->interrupt_source = g_unix_signal_add (SIGINT, handle_unix_signal, self);
  self->terminate_source =
      g_unix_signal_add (SIGTERM, handle_unix_signal, self);
}

/* Shows the window, making it the first time.  There is only ever
 * one: it starts the REPL. */
static void
gdn_application_activate (GApplication *application)
{
  GtkWindow *window;

  window = gtk_application_get_active_window (GTK_APPLICATION (application));
  if (window == NULL)
    window = g_object_new (GDN_TYPE_APPLICATION_WINDOW, "application",
                           application, NULL);
  gtk_window_present (window);
  gdn_application_window_focus_entry (GDN_APPLICATION_WINDOW (window));
}

static void
gdn_application_shutdown (GApplication *application)
{
  GdnApplication *self = GDN_APPLICATION (application);

  g_clear_handle_id (&self->interrupt_source, g_source_remove);
  g_clear_handle_id (&self->terminate_source, g_source_remove);
  G_APPLICATION_CLASS (gdn_application_parent_class)->shutdown (application);
}

static void
gdn_application_class_init (GdnApplicationClass *klass)
{
  GApplicationClass *application_class = G_APPLICATION_CLASS (klass);

  application_class->startup = gdn_application_startup;
  application_class->activate = gdn_application_activate;
  application_class->shutdown = gdn_application_shutdown;
}

static void
gdn_application_init (G_GNUC_UNUSED GdnApplication *self)
{
}

/* The command line is Guile's, parsed in Scheme, and GApplication is
 * given none of it: see main.c.  So the application neither handles a
 * command line nor is unique: each Guidance is its own process, with
 * its own program. */
GdnApplication *
gdn_application_new (void)
{
  g_set_application_name ("Guidance");
  return g_object_new (GDN_TYPE_APPLICATION,
                       "application-id", "com.lonelycactus.Guidance",
                       "flags", G_APPLICATION_NON_UNIQUE,
                       NULL);
}

////////////////////////////////////////////////////////////////
// SIGNAL HANDLERS
////////////////////////////////////////////////////////////////

static void
handle_quit (G_GNUC_UNUSED GSimpleAction *action,
             G_GNUC_UNUSED GVariant *     parameter,
             gpointer                     user_data)
{
  quit (GTK_APPLICATION (user_data));
}

/* GLib calls this from the main loop, not from the signal's handler,
 * so it may do anything. */
static gboolean
handle_unix_signal (gpointer user_data)
{
  quit (GTK_APPLICATION (user_data));
  return G_SOURCE_CONTINUE;
}

////////////////////////////////////////////////////////////////
// HELPER FUNCTIONS
////////////////////////////////////////////////////////////////

/* Quit ends Guidance, and the program it is running, as closing the
 * window does. */
static void
quit (GtkApplication *app)
{
  GList *windows = g_list_copy (gtk_application_get_windows (app));

  /* The window is destroyed first, as it is when it is closed, so that
   * it is disposed of either way: its timers and watchers removed, and
   * what the REPL thread asks of it from then on dropped.  Quitting
   * alone leaves the window as it is until the process ends. */
  for (GList *window = windows; window != NULL; window = window->next)
    gtk_window_destroy (GTK_WINDOW (window->data));
  g_list_free (windows);
  g_application_quit (G_APPLICATION (app));
}
