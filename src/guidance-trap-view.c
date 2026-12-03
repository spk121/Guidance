/* guidance-trap-view.c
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

#include "guidance-trap-view.h"
#include "guidance-trap-info.h"
#include "guidance-xgtk.h"

/* The Traps page: the breakpoints and other traps, each with a switch
 * to turn it off and on and a button to delete it.  The REPL makes the
 * rows.
 *
 * The page is in trap-view.ui, cells and all; see there.  What is left
 * for C is to register what the markup names, to answer the Delete
 * button's action and the Active switch's signal, and to take new rows
 * from the REPL. */
struct _GdnTrapView
{
  GtkBox parent_instance;

  GtkColumnViewColumn *active_column;
  GListStore *         store; /* of GdnTrapInfo; made in trap-view.ui */
};

G_DEFINE_TYPE (GdnTrapView, gdn_trap_view, GTK_TYPE_BOX)

enum
{
  ENABLE_TRAP = 0,
  DELETE_TRAP,
  N_SIGNALS
};

static unsigned signals[N_SIGNALS];
static SCM      scm_trap_view_type = SCM_BOOL_F;

////////////////////////////////////////////////////////////////
// SIGNAL HANDLERS
////////////////////////////////////////////////////////////////

/* The action "trap.delete", which a row's Delete button activates with
 * the trap's index as its target. */
static void
trap_delete_action (GtkWidget *                widget,
                    G_GNUC_UNUSED const char *action_name,
                    GVariant *                 parameter)
{
  g_signal_emit (widget, signals[DELETE_TRAP], 0,
                 (int) g_variant_get_int32 (parameter));
}

/* A row's Active switch has changed: named as the handler of its
 * "notify::active" in trap-active-cell.ui.
 *
 * It changes when the operator moves it, which asks for the trap to be
 * enabled or disabled; and when its row is bound to a trap, which sets
 * it to the trap's state and asks for nothing.  The two are told apart
 * by whether the switch now differs from the trap. */
static void
trap_active_changed (GtkSwitch *               swtch,
                     G_GNUC_UNUSED GParamSpec *pspec,
                     GtkColumnViewCell *       cell)
{
  GdnTrapInfo *info = gtk_column_view_cell_get_item (cell);
  GtkWidget *  view = gtk_widget_get_ancestor (GTK_WIDGET (swtch),
                                               GDN_TYPE_TRAP_VIEW);
  gboolean     active = gtk_switch_get_active (swtch);

  if (info != NULL && view != NULL
      && active != gdn_trap_info_get_enabled (info))
    g_signal_emit (view, signals[ENABLE_TRAP], 0,
                   gdn_trap_info_get_index (info), active);
}

////////////////////////////////////////////////////////////////
// INITIALIZATION
////////////////////////////////////////////////////////////////

static void
gdn_trap_view_dispose (GObject *object)
{
  gtk_widget_dispose_template (GTK_WIDGET (object), GDN_TYPE_TRAP_VIEW);
  G_OBJECT_CLASS (gdn_trap_view_parent_class)->dispose (object);
}

/* The list is kept until here; see xgtk_widget_ref_template_object. */
static void
gdn_trap_view_finalize (GObject *object)
{
  GdnTrapView *self = GDN_TRAP_VIEW (object);

  g_clear_object (&self->store);
  G_OBJECT_CLASS (gdn_trap_view_parent_class)->finalize (object);
}

static void
gdn_trap_view_class_init (GdnTrapViewClass *klass)
{
  GtkWidgetClass *widget_class = GTK_WIDGET_CLASS (klass);

  G_OBJECT_CLASS (klass)->dispose = gdn_trap_view_dispose;
  G_OBJECT_CLASS (klass)->finalize = gdn_trap_view_finalize;

  /* The markup names this type, which must be known before it is
   * read. */
  g_type_ensure (GDN_TRAP_INFO_TYPE);
  gtk_widget_class_set_template_from_resource (
      widget_class, "/com/lonelycactus/Guidance/gtk/trap-view.ui");
  gtk_widget_class_bind_template_child (widget_class, GdnTrapView,
                                        active_column);
  xgtk_widget_class_name_template_object (widget_class, "store");

  gtk_widget_class_install_action (widget_class, "trap.delete", "i",
                                   trap_delete_action);

  signals[ENABLE_TRAP] =
      g_signal_new ("enable-trap", G_TYPE_FROM_CLASS (klass),
                    G_SIGNAL_RUN_LAST | G_SIGNAL_NO_RECURSE, 0, NULL, NULL,
                    NULL, G_TYPE_NONE, 2, G_TYPE_INT, G_TYPE_BOOLEAN);
  signals[DELETE_TRAP] =
      g_signal_new ("delete-trap", G_TYPE_FROM_CLASS (klass),
                    G_SIGNAL_RUN_LAST | G_SIGNAL_NO_RECURSE, 0, NULL, NULL,
                    NULL, G_TYPE_NONE, 1, G_TYPE_INT);
}

static void
gdn_trap_view_init (GdnTrapView *self)
{
  gtk_widget_init_template (GTK_WIDGET (self));
  self->store = xgtk_widget_ref_template_object (
      GTK_WIDGET (self), GDN_TYPE_TRAP_VIEW, "store");

  /* The Active column's cell has a signal handler, whose name its
   * factory must be able to look up; see trap-active-cell.ui. */
  GtkBuilderScope *scope = gtk_builder_cscope_new ();
  gtk_builder_cscope_add_callback_symbol (GTK_BUILDER_CSCOPE (scope),
                                          "trap_active_changed",
                                          G_CALLBACK (trap_active_changed));
  GtkListItemFactory *factory = gtk_builder_list_item_factory_new_from_resource (
      scope, "/com/lonelycactus/Guidance/gtk/trap-active-cell.ui");
  gtk_column_view_column_set_factory (self->active_column, factory);
  g_object_unref (factory);
  g_object_unref (scope);
}

////////////////////////////////////////////////////////////////
// GUILE API
////////////////////////////////////////////////////////////////

SCM
gdn_trap_view_to_scm (GdnTrapView *self)
{
  g_assert_cmpuint (G_OBJECT_TYPE (self), ==, GDN_TYPE_TRAP_VIEW);
  /* A reference that is never given up; see guidance-xgtk.h. */
  return scm_make_foreign_object_1 (scm_trap_view_type, g_object_ref (self));
}

/* GUILE THREAD: Since traps are stored per-thread, this procedure
 * needs to be run in the thread in which the traps have been set.
 */
static SCM
scm_update_traps_x (SCM s_self, SCM trap_list)
{
  scm_assert_foreign_object_type (scm_trap_view_type, s_self);

  SCM          trap_vec = scm_vector (trap_list);
  GdnTrapView *self = scm_foreign_object_ref (s_self, 0);
  size_t       len = scm_c_vector_length (trap_vec);
  GPtrArray *  items = g_ptr_array_new_full (len, g_object_unref);

  /* Making a row asks Guile for the trap's name and state, which fails
   * if the trap has gone.  The rows made so far are then freed. */
  scm_dynwind_begin (0);
  scm_dynwind_unwind_handler ((void (*) (void *)) g_ptr_array_unref, items,
                              0);
  for (size_t i = 0; i < len; i++)
    g_ptr_array_add (items,
                     gdn_trap_info_new_from_trap_id (
                         scm_to_int (scm_c_vector_ref (trap_vec, i))));
  scm_dynwind_end ();

  /* The GListModel can only be updated from the GTK thread. */
  xgtk_list_store_replace_all_on_main (self->store, items);

  return SCM_UNSPECIFIED;
}

void
gdn_trap_view_guile_init (void)
{
  SCM name, slots;

  name = scm_from_utf8_symbol ("gdn-trap-view");
  slots = scm_list_1 (scm_from_utf8_symbol ("data"));
  scm_trap_view_type = scm_make_foreign_object_type (name, slots, NULL);

  scm_c_define_gsubr ("gdn-update-traps!", 2, 0, 0,
                      (scm_t_subr) scm_update_traps_x);
  scm_c_export ("gdn-update-traps!", NULL);
}
