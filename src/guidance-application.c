/* guidance-application.c
 *
 * Copyright 2021 Michael Gran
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
};

G_DEFINE_TYPE (GdnApplication, gdn_application, GTK_TYPE_APPLICATION)

static void
gdn_application_init (G_GNUC_UNUSED GdnApplication *app)
{
}

static void
gdn_application_class_init (G_GNUC_UNUSED GdnApplicationClass *klass)
{
}

static void
set_accels (GdnApplication *app)
{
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

  for (gsize i = 0; i < G_N_ELEMENTS (accels); i++)
    gtk_application_set_accels_for_action (GTK_APPLICATION (app),
                                           accels[i].action,
                                           accels[i].accels);
}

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

static void
handle_quit (G_GNUC_UNUSED GSimpleAction *action,
             G_GNUC_UNUSED GVariant *     parameter,
             gpointer                     user_data)
{
  quit (GTK_APPLICATION (user_data));
}

/* An interrupt (Ctrl+C in the terminal that Guidance was started
 * from) or a request to terminate quits as the Quit action does.
 * GLib calls this from the main loop, not from the signal's handler,
 * so it may do anything. */
static gboolean
handle_unix_signal (gpointer user_data)
{
  quit (GTK_APPLICATION (user_data));
  return G_SOURCE_CONTINUE;
}

/* The app's "activate" signal handler */
static void
on_activate (GdnApplication *app)
{
  GtkWindow *window;

  /* Get the current window or create one if necessary. */
  window = gtk_application_get_active_window (GTK_APPLICATION (app));
  set_accels (app);
  if (window == NULL)
    window = g_object_new (GDN_TYPE_APPLICATION_WINDOW, "application", app,
                           "default-width", 1000, "default-height", 650, NULL);
  gtk_window_present (window);
  gdn_application_window_focus_entry (GDN_APPLICATION_WINDOW (window));
}

static int
on_command_line (GdnApplication *app,
                 G_GNUC_UNUSED GApplicationCommandLine *command_line,
                 G_GNUC_UNUSED gpointer                 user_data)
{
  /* All the command-line argument handling is for Guile, not for the
     GTK app. */
  on_activate (app);
  return 0;
}

GdnApplication *
gdn_application_new (void)
{
  GObject *       gobj;
  GdnApplication *app;
  unsigned        flags;

  g_set_application_name ("Guidance");
  flags = G_APPLICATION_NON_UNIQUE | G_APPLICATION_HANDLES_COMMAND_LINE;
  gobj = g_object_new (gdn_application_get_type (), "application-id",
                       "com.lonelycactus.Guidance", "flags", flags, NULL);
  app = GDN_APPLICATION (gobj);
  g_signal_connect_data ((gpointer) app, "activate", G_CALLBACK (on_activate),
                         NULL, NULL, 0);
  g_signal_connect_data ((gpointer) app, "command-line",
                         G_CALLBACK (on_command_line), NULL, NULL, 0);

  GSimpleAction *quit = g_simple_action_new ("quit", NULL);
  g_signal_connect (quit, "activate", G_CALLBACK (handle_quit), app);
  g_action_map_add_action (G_ACTION_MAP (app), G_ACTION (quit));
  g_object_unref (quit);

  g_unix_signal_add (SIGINT, handle_unix_signal, app);
  g_unix_signal_add (SIGTERM, handle_unix_signal, app);

  return app;
}
