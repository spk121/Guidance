/* guidance-backtrace-view.c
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

#include "guidance-backtrace-view.h"
#include "guidance-xgtk.h"
#include "guidance-binding-info.h"
#include "guidance-frame-info.h"

struct _GdnBacktraceView
{
  GtkBox parent_instance;

  /* Both made in backtrace-view.ui. */
  GListStore *frames;   /* of GdnFrameInfo: the stack, innermost first */
  GListStore *bindings; /* of GdnBindingInfo: the chosen frame's */
};

G_DEFINE_TYPE (GdnBacktraceView, gdn_backtrace_view, GTK_TYPE_BOX)

enum
{
  LOCATION = 0,
  SELECT_FRAME,
  TOP_FRAME,
  N_SIGNALS
};

typedef struct
{
  GdnBacktraceView *view;
  GPtrArray *       frames; /* of GdnFrameInfo */
} BacktraceUpdate;

////////////////////////////////////////////////////////////////
// DECLARATIONS
////////////////////////////////////////////////////////////////

static unsigned signals[N_SIGNALS];
static SCM      get_backtrace_func = SCM_BOOL_F;
static SCM      scm_backtrace_view_type;

static void frame_button_clicked (GtkButton *        button,
                                  GtkColumnViewCell *cell);
static void location_button_clicked (GtkButton *        button,
                                     GtkColumnViewCell *cell);
static void show_bindings (GdnBacktraceView *self, GdnFrameInfo *info);
static gboolean apply_backtrace_update (gpointer user_data);
static void     backtrace_update_free (gpointer user_data);

////////////////////////////////////////////////////////////////
// INITIALIZATION
////////////////////////////////////////////////////////////////

/* The lists are kept until the object is finalized, not let go of
 * here: the REPL thread reads them, to hand them new rows, and may do
 * so after the window has closed. */
static void
gdn_backtrace_view_dispose (GObject *object)
{
  gtk_widget_dispose_template (GTK_WIDGET (object), GDN_TYPE_BACKTRACE_VIEW);
  G_OBJECT_CLASS (gdn_backtrace_view_parent_class)->dispose (object);
}

static void
gdn_backtrace_view_finalize (GObject *object)
{
  GdnBacktraceView *self = GDN_BACKTRACE_VIEW (object);

  g_clear_object (&self->frames);
  g_clear_object (&self->bindings);
  G_OBJECT_CLASS (gdn_backtrace_view_parent_class)->finalize (object);
}

static void
gdn_backtrace_view_class_init (GdnBacktraceViewClass *klass)
{
  GtkWidgetClass *widget_class = GTK_WIDGET_CLASS (klass);

  G_OBJECT_CLASS (klass)->dispose = gdn_backtrace_view_dispose;
  G_OBJECT_CLASS (klass)->finalize = gdn_backtrace_view_finalize;
  /* The markup names these types, which must be known before it is
   * read. */
  g_type_ensure (GDN_FRAME_INFO_TYPE);
  g_type_ensure (GDN_BINDING_INFO_TYPE);
  gtk_widget_class_set_template_from_resource (
      widget_class, "/com/lonelycactus/Guidance/gtk/backtrace-view.ui");
  xgtk_widget_class_name_template_object (widget_class, "frames");
  xgtk_widget_class_name_template_object (widget_class, "bindings");
  /* Named in the markup of a frame's cells. */
  gtk_widget_class_bind_template_callback (widget_class, frame_button_clicked);
  gtk_widget_class_bind_template_callback (widget_class,
                                           location_button_clicked);

  signals[LOCATION] = g_signal_new ("location", G_TYPE_FROM_CLASS (klass),
                                    G_SIGNAL_RUN_LAST | G_SIGNAL_NO_RECURSE, 0,
                                    NULL, NULL, NULL, G_TYPE_NONE, 3,
                                    G_TYPE_STRING, G_TYPE_INT, G_TYPE_INT);
  /* The operator chose a frame; its index, innermost first. */
  signals[SELECT_FRAME] = g_signal_new ("select-frame", G_TYPE_FROM_CLASS (klass),
                                        G_SIGNAL_RUN_LAST, 0, NULL, NULL, NULL,
                                        G_TYPE_NONE, 1, G_TYPE_INT);
  /* A new backtrace arrived; the innermost frame's location. */
  signals[TOP_FRAME] = g_signal_new ("top-frame", G_TYPE_FROM_CLASS (klass),
                                     G_SIGNAL_RUN_LAST, 0, NULL, NULL, NULL,
                                     G_TYPE_NONE, 3, G_TYPE_STRING, G_TYPE_INT,
                                     G_TYPE_INT);
}

static void
gdn_backtrace_view_init (GdnBacktraceView *self)
{
  gtk_widget_init_template (GTK_WIDGET (self));

  self->frames = xgtk_widget_ref_template_object (
      GTK_WIDGET (self), GDN_TYPE_BACKTRACE_VIEW, "frames");
  self->bindings = xgtk_widget_ref_template_object (
      GTK_WIDGET (self), GDN_TYPE_BACKTRACE_VIEW, "bindings");
}

////////////////////////////////////////////////////////////////
// SIGNAL HANDLERS
////////////////////////////////////////////////////////////////

/* The page a button of a row is on. */
static GdnBacktraceView *
view_of (GtkButton *button)
{
  return GDN_BACKTRACE_VIEW (
      gtk_widget_get_ancestor (GTK_WIDGET (button), GDN_TYPE_BACKTRACE_VIEW));
}

/* A frame's button shows its variables, and makes it the frame in
 * which expressions are evaluated.  CELL is the cell the button is in,
 * which knows the frame and its place in the stack. */
static void
frame_button_clicked (GtkButton *button, GtkColumnViewCell *cell)
{
  GdnBacktraceView *self = view_of (button);
  GdnFrameInfo *    info = gtk_column_view_cell_get_item (cell);

  if (info == NULL)
    return;
  show_bindings (self, info);
  g_signal_emit (self, signals[SELECT_FRAME], 0,
                 (int) gtk_column_view_cell_get_position (cell));
}

/* A location's button shows it on the Source page. */
static void
location_button_clicked (GtkButton *button, GtkColumnViewCell *cell)
{
  GdnBacktraceView *self = view_of (button);
  GdnFrameInfo *    info = gtk_column_view_cell_get_item (cell);

  if (info != NULL && gdn_frame_info_has_location (info))
    g_signal_emit (self, signals[LOCATION], 0,
                   gdn_frame_info_get_filename (info),
                   gdn_frame_info_get_line (info),
                   gdn_frame_info_get_column (info));
}

////////////////////////////////////////////////////////////////
// HELPER FUNCTIONS
////////////////////////////////////////////////////////////////

/* GTK THREAD: Replaces the bindings list with those of INFO, or clears
 * it if INFO is NULL. */
static void
show_bindings (GdnBacktraceView *self, GdnFrameInfo *info)
{
  guint n_old = g_list_model_get_n_items (G_LIST_MODEL (self->bindings));

  if (info == NULL || gdn_frame_info_get_bindings (info) == NULL)
    {
      g_list_store_remove_all (self->bindings);
      return;
    }
  GPtrArray *bindings = gdn_frame_info_get_bindings (info);
  g_list_store_splice (self->bindings, 0, n_old, bindings->pdata,
                       bindings->len);
}

/* GTK THREAD: Installs a new backtrace and shows the variables of the
 * innermost frame. */
static gboolean
apply_backtrace_update (gpointer user_data)
{
  BacktraceUpdate * u = user_data;
  GdnBacktraceView *self = u->view;

  g_list_store_splice (self->frames, 0,
                       g_list_model_get_n_items (G_LIST_MODEL (self->frames)),
                       u->frames->pdata, u->frames->len);
  show_bindings (self, u->frames->len > 0 ? u->frames->pdata[0] : NULL);
  if (u->frames->len > 0)
    {
      GdnFrameInfo *top = u->frames->pdata[0];
      if (gdn_frame_info_has_location (top))
        g_signal_emit (self, signals[TOP_FRAME], 0,
                       gdn_frame_info_get_filename (top),
                       gdn_frame_info_get_line (top),
                       gdn_frame_info_get_column (top));
    }
  return G_SOURCE_REMOVE;
}

static void
backtrace_update_free (gpointer user_data)
{
  BacktraceUpdate *u = user_data;
  g_object_unref (u->view);
  g_ptr_array_unref (u->frames);
  g_free (u);
}

////////////////////////////////////////////////////////////////
// GUILE API
////////////////////////////////////////////////////////////////

SCM
gdn_backtrace_view_to_scm (GdnBacktraceView *self)
{
  g_assert_cmpuint (G_OBJECT_TYPE (self), ==, GDN_TYPE_BACKTRACE_VIEW);
  /* A reference that is never given up; see guidance-xgtk.h. */
  return scm_make_foreign_object_1 (scm_backtrace_view_type, g_object_ref (self));
}

static SCM
scm_update_backtrace_x (SCM s_self, SCM s_frames, SCM s_top_frame)
{
  scm_assert_foreign_object_type (scm_backtrace_view_type, s_self);
  if (SCM_UNBNDP (s_top_frame))
    s_top_frame = SCM_BOOL_F;
  /* S_FRAMES is a list of frames, innermost first, or #f. */
  SCM frames = scm_call_2 (get_backtrace_func, s_frames, s_top_frame);

  /* A backtrace of the wrong shape is a fault in (gdn lib).  It is
   * reported as a Scheme error, which the REPL shows in the Terminal,
   * rather than by stopping Guidance; and it is found before anything
   * is allocated, so that the error leaves nothing behind. */
  if (!gdn_frame_info_array_scm_p (frames))
    scm_misc_error ("gdn-update-backtrace!",
                    "the backtrace is not of the expected shape: ~S",
                    scm_list_1 (frames));

  /* This is called from the Guile thread.  Build the GObjects here,
   * where reading the SCM data is natural, then hand them to the GTK
   * thread, which is the only one allowed to touch the list stores. */
  GdnBacktraceView *self = scm_foreign_object_ref (s_self, 0);
  BacktraceUpdate * u = g_new0 (BacktraceUpdate, 1);
  u->view = g_object_ref (self);
  u->frames = gdn_frame_info_array_new_from_scm (frames);
  xgtk_invoke_on_main (apply_backtrace_update, u, backtrace_update_free);
  return SCM_UNSPECIFIED;
}

void
gdn_backtrace_view_guile_init (void)
{
  SCM name, slots;

  name = scm_from_utf8_symbol ("gdn-backtrace-view");
  slots = scm_list_1 (scm_from_utf8_symbol ("data"));
  scm_backtrace_view_type = scm_make_foreign_object_type (name, slots, NULL);

  get_backtrace_func =
      scm_variable_ref (scm_c_public_lookup ("gdn lib", "gdn-get-backtrace"));

  scm_c_define_gsubr ("gdn-update-backtrace!", 2, 1, 0,
                      (scm_t_subr) scm_update_backtrace_x);
  scm_c_export ("gdn-update-backtrace!", NULL);
}
