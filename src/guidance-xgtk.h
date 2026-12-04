/* guidance-xgtk.h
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

#pragma once

#include <gtk/gtk.h>

G_BEGIN_DECLS

/* Schedules FUNC (DATA) to run once on the GTK main thread.  NOTIFY,
 * if not NULL, is called on DATA afterwards.  Safe to call from any
 * thread.  Calls made in order are run in order. */
void xgtk_invoke_on_main (GSourceFunc func, gpointer data,
                          GDestroyNotify notify);

/* The same, at PRIORITY, one of GLib's priorities for sources. */
void xgtk_invoke_on_main_full (int priority, GSourceFunc func, gpointer data,
                               GDestroyNotify notify);

/* The objects that Scheme is given handles to (the window, its views,
 * the interpreter) are each given with a reference that is never
 * dropped: the REPL thread may call with a handle at any time until
 * the process ends, also after the window has closed, and the object
 * must still be there.  So those objects are disposed of, when the
 * window closes, but never finalized.
 *
 * Says that the window is gone.  From then on, what was or is handed to
 * xgtk_invoke_on_main is not run, only freed: the REPL thread goes on
 * for a moment after the window has closed, and what it asks of the
 * window then would be done to widgets that no longer exist.  GTK
 * thread only. */
void xgtk_set_closed (void);

/* An object that a widget's template makes, such as the list behind a
 * page, and that the widget must keep past the disposing of the
 * template: the REPL thread reads a page's list to hand it new rows,
 * and may do so after the window has closed.  A child that the
 * template stores in the widget is let go of when the template is
 * disposed of, so such an object is not stored for us.
 *
 * In class_init, after the template is set, name the object, by its id
 * in the markup; in init, after the template is made, take a reference
 * to it, to be dropped in finalize. */
void     xgtk_widget_class_name_template_object (GtkWidgetClass *widget_class,
                                                 const char *    id);
gpointer xgtk_widget_ref_template_object (GtkWidget * widget,
                                          GType       widget_type,
                                          const char *id);

/* Replaces the entire contents of STORE with the objects in ITEMS, on
 * the GTK main thread.  Takes ownership of ITEMS, which should own
 * its elements (e.g. created with g_ptr_array_new_with_free_func
 * (g_object_unref)).  Safe to call from any thread. */
void xgtk_list_store_replace_all_on_main (GListStore *store,
                                          GPtrArray * items);

/* Deletes all the text of BUFFER, and gives the memory that it took
 * back to the system where the C library can.  The text of a buffer
 * that keeps a history for Undo stays in memory after it is deleted,
 * so BUFFER should have been made with enable-undo off.  GTK thread
 * only. */
void xgtk_text_buffer_clear (GtkTextBuffer *buffer);

/* Keeps BUFFER from growing without limit.  If it has more than
 * MAX_LINES lines or MAX_CHARS characters, deletes its oldest text, in
 * whole lines where it can, until it has at most KEEP_LINES lines and
 * KEEP_CHARS characters.  Returns TRUE if it deleted anything.  GTK
 * thread only. */
gboolean xgtk_text_buffer_drop_old_text (GtkTextBuffer *buffer,
                                         int            max_lines,
                                         int            keep_lines,
                                         int            max_chars,
                                         int            keep_chars);

/* When the environment variable GUIDANCE_TRANSCRIPT names a file,
 * appends TEXT to it.  The tests use this to see what Guidance shows.
 * GTK thread only. */
void xgtk_transcribe (const char *text);
G_END_DECLS
