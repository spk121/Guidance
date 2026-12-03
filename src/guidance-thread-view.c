/* guidance-thread-view.c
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

#include "guidance-thread-view.h"
#include "guidance-thread-info.h"
#include "guidance-xgtk.h"

/* The Threads page: the program's main thread, which runs it, and the
 * threads it started.  The REPL makes the rows.
 *
 * All of the page is in thread-view.ui: the list, its columns, and the
 * cells, which are bound there to the properties of GdnThreadInfo.
 * What is left for C is to register the types that the markup names,
 * and to take new rows from the REPL. */
struct _GdnThreadView
{
  GtkBox parent_instance;

  GListStore *store; /* of GdnThreadInfo; made in thread-view.ui */
};

G_DEFINE_TYPE (GdnThreadView, gdn_thread_view, GTK_TYPE_BOX)

static SCM scm_thread_view_type = SCM_BOOL_F;

////////////////////////////////////////////////////////////////
// INITIALIZATION
////////////////////////////////////////////////////////////////

static void
gdn_thread_view_dispose (GObject *object)
{
  gtk_widget_dispose_template (GTK_WIDGET (object), GDN_TYPE_THREAD_VIEW);
  G_OBJECT_CLASS (gdn_thread_view_parent_class)->dispose (object);
}

/* The list is kept until here, not let go of in dispose: the REPL
 * thread reads it, to hand it new rows, and may do so after the window
 * has closed. */
static void
gdn_thread_view_finalize (GObject *object)
{
  GdnThreadView *self = GDN_THREAD_VIEW (object);

  g_clear_object (&self->store);
  G_OBJECT_CLASS (gdn_thread_view_parent_class)->finalize (object);
}

static void
gdn_thread_view_class_init (GdnThreadViewClass *klass)
{
  GtkWidgetClass *widget_class = GTK_WIDGET_CLASS (klass);

  G_OBJECT_CLASS (klass)->dispose = gdn_thread_view_dispose;
  G_OBJECT_CLASS (klass)->finalize = gdn_thread_view_finalize;

  /* The markup names this type, which must be known before it is
   * read. */
  g_type_ensure (GDN_THREAD_INFO_TYPE);
  gtk_widget_class_set_template_from_resource (
      widget_class, "/com/lonelycactus/Guidance/gtk/thread-view.ui");
  /* The list is named so that init can ask for it, but not stored in
   * the object for us: see gdn_thread_view_init. */
  gtk_widget_class_bind_template_child_full (widget_class, "store", FALSE, 0);
}

static void
gdn_thread_view_init (GdnThreadView *self)
{
  gtk_widget_init_template (GTK_WIDGET (self));

  /* The view's own reference to the list that the markup made.  A
   * child that the template stores in the object is let go of when
   * the template is disposed of, and this must outlast that; see
   * finalize. */
  self->store = g_object_ref (G_LIST_STORE (gtk_widget_get_template_child (
      GTK_WIDGET (self), GDN_TYPE_THREAD_VIEW, "store")));
}

////////////////////////////////////////////////////////////////
// Guile API
////////////////////////////////////////////////////////////////

SCM
gdn_thread_view_to_scm (GdnThreadView *self)
{
  g_assert_cmpuint (G_OBJECT_TYPE (self), ==, GDN_TYPE_THREAD_VIEW);
  /* A reference that is never given up; see guidance-xgtk.h. */
  return scm_make_foreign_object_1 (scm_thread_view_type, g_object_ref (self));
}

/* ROWS is a vector of vectors #(NAME PROCEDURE STATE), made by the
 * REPL. */
static SCM
scm_update_threads_x (SCM s_self, SCM s_rows)
{
  scm_assert_foreign_object_type (scm_thread_view_type, s_self);
  SCM_ASSERT_TYPE (scm_is_vector (s_rows), s_rows, SCM_ARG2,
                   "gdn-update-threads!", "vector");
  GdnThreadView *self = scm_foreign_object_ref (s_self, 0);

  size_t     len = scm_c_vector_length (s_rows);
  GPtrArray *items = g_ptr_array_new_full (len, g_object_unref);
  for (size_t i = 0; i < len; i++)
    {
      GdnThreadInfo *info =
          gdn_thread_info_new_from_scm (scm_c_vector_ref (s_rows, i));
      if (info != NULL)
        g_ptr_array_add (items, info);
    }

  /* Probably called from the Guile thread; GListModels can only be
   * updated from the GTK thread, so the update is sent there. */
  xgtk_list_store_replace_all_on_main (self->store, items);
  return SCM_UNSPECIFIED;
}

void
gdn_thread_view_guile_init (void)
{
  SCM name, slots;

  name = scm_from_utf8_symbol ("gdn-thread-view");
  slots = scm_list_1 (scm_from_utf8_symbol ("data"));
  scm_thread_view_type = scm_make_foreign_object_type (name, slots, NULL);

  scm_c_define_gsubr ("gdn-update-threads!", 2, 0, 0, scm_update_threads_x);
  scm_c_export ("gdn-update-threads!", NULL);
}
