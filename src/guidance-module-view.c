/* guidance-module-view.c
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

#include "guidance-module-view.h"
#include "guidance-module-info.h"
#include "guidance-xgtk.h"

struct _GdnModuleView
{
  GtkBox parent_instance;

  GtkListView *list_view;

  GListStore *      store; /* of GdnModuleInfo for modules */
  GtkTreeListModel *model;
  /* The procedures that have a trap, as the REPL last gave them: a
   * set of keys, each as trap_key makes it. */
  GHashTable *      trapped;
};

G_DEFINE_TYPE (GdnModuleView, gdn_module_view, GTK_TYPE_BOX)

enum
{
  TRAP = 0,
  LOCATION,
  EXPAND,
  N_SIGNALS
};

static unsigned signals[N_SIGNALS];
static SCM      scm_module_view_type;

static GListModel *create_child_model (gpointer item, gpointer user_data);
static void        module_row_bound (GtkTreeExpander *expander,
                                     GParamSpec *     pspec,
                                     gpointer         user_data);
static void        show_source_action (GtkWidget * widget,
                                       const char *action_name,
                                       GVariant *  parameter);
static void        trap_toggled (GtkCheckButton *button,
                                 GParamSpec *    pspec,
                                 GtkListItem *   list_item);

////////////////////////////////////////////////////////////////
// INITIALIZATION
////////////////////////////////////////////////////////////////

/* The lists are kept until the object is finalized, not let go of
 * here: the REPL thread reads them, to hand them new rows, and may do
 * so after the window has closed. */
static void
gdn_module_view_dispose (GObject *object)
{
  gtk_widget_dispose_template (GTK_WIDGET (object), GDN_TYPE_MODULE_VIEW);
  G_OBJECT_CLASS (gdn_module_view_parent_class)->dispose (object);
}

static void
gdn_module_view_finalize (GObject *object)
{
  GdnModuleView *self = GDN_MODULE_VIEW (object);

  g_clear_object (&self->model);
  g_clear_object (&self->store);
  g_clear_pointer (&self->trapped, g_hash_table_unref);
  G_OBJECT_CLASS (gdn_module_view_parent_class)->finalize (object);
}

static void
gdn_module_view_class_init (GdnModuleViewClass *klass)
{
  GtkWidgetClass *widget_class = GTK_WIDGET_CLASS (klass);
  G_OBJECT_CLASS (klass)->dispose = gdn_module_view_dispose;
  G_OBJECT_CLASS (klass)->finalize = gdn_module_view_finalize;

  /* The markup names this type, which must be known before it is
   * read. */
  g_type_ensure (GDN_MODULE_INFO_TYPE);
  gtk_widget_class_set_template_from_resource (
      widget_class, "/com/lonelycactus/Guidance/gtk/module-view.ui");
  gtk_widget_class_bind_template_child (widget_class, GdnModuleView,
                                        list_view);
  /* Named in the markup of a row. */
  gtk_widget_class_bind_template_callback (widget_class, module_row_bound);
  gtk_widget_class_bind_template_callback (widget_class, trap_toggled);
  gtk_widget_class_install_action (widget_class, "module.show-source", "(si)",
                                   show_source_action);

  /* The module's name, the procedure's, and whether it is to have a
   * trap or to lose the one it has. */
  signals[TRAP] = g_signal_new ("trap", G_TYPE_FROM_CLASS (klass),
                                G_SIGNAL_RUN_LAST, 0, NULL, NULL, NULL,
                                G_TYPE_NONE, 3, G_TYPE_STRING, G_TYPE_STRING,
                                G_TYPE_BOOLEAN);
  signals[LOCATION] = g_signal_new ("location", G_TYPE_FROM_CLASS (klass),
                                    G_SIGNAL_RUN_LAST, 0, NULL, NULL, NULL,
                                    G_TYPE_NONE, 3, G_TYPE_STRING, G_TYPE_INT,
                                    G_TYPE_INT);
  signals[EXPAND] = g_signal_new ("expand", G_TYPE_FROM_CLASS (klass),
                                  G_SIGNAL_RUN_LAST, 0, NULL, NULL, NULL,
                                  G_TYPE_NONE, 1, G_TYPE_STRING);
}

static void
gdn_module_view_init (GdnModuleView *self)
{
  gtk_widget_init_template (GTK_WIDGET (self));

  self->store = g_list_store_new (GDN_MODULE_INFO_TYPE);
  self->trapped = g_hash_table_new_full (g_str_hash, g_str_equal, g_free,
                                         NULL);
  self->model = gtk_tree_list_model_new (
      G_LIST_MODEL (g_object_ref (self->store)), FALSE, FALSE,
      create_child_model, self, NULL);

  GtkNoSelection *selection =
      gtk_no_selection_new (G_LIST_MODEL (g_object_ref (self->model)));
  gtk_list_view_set_model (self->list_view, GTK_SELECTION_MODEL (selection));
  g_object_unref (selection);
}

////////////////////////////////////////////////////////////////
// SIGNAL HANDLERS
////////////////////////////////////////////////////////////////

/* A GtkTreeListModelCreateModelFunc.  Modules have their procedures as
 * children.  GTK calls this as soon as a row is shown, to learn whether
 * it can be expanded, so the procedures are not requested here but
 * when the row is expanded; see row_expanded. */
static GListModel *
create_child_model (gpointer item, G_GNUC_UNUSED gpointer user_data)
{
  GdnModuleInfo *info = GDN_MODULE_INFO (item);

  if (!gdn_module_info_is_module (info))
    return NULL;
  return G_LIST_MODEL (g_object_ref (gdn_module_info_get_children (info)));
}

/* A module's row has been opened or closed.  Its procedures are asked
 * for each time it is opened, so that new definitions appear.
 *
 * EXPANDER is the widget that was showing the row when this was
 * connected.  GTK uses a widget again for another row, and the row it
 * showed before may live on; so this is the row's business only while
 * the expander still shows it. */
static void
row_expanded (GtkTreeListRow *          row,
              G_GNUC_UNUSED GParamSpec *pspec,
              gpointer                  user_data)
{
  GtkTreeExpander *expander = user_data;
  GtkWidget *      view;
  GdnModuleInfo *  info;

  if (gtk_tree_expander_get_list_row (expander) != row
      || !gtk_tree_list_row_get_expanded (row))
    return;
  view = gtk_widget_get_ancestor (GTK_WIDGET (expander), GDN_TYPE_MODULE_VIEW);
  info = GDN_MODULE_INFO (gtk_tree_list_row_get_item (row));
  if (view != NULL && info != NULL && gdn_module_info_is_module (info))
    g_signal_emit (view, signals[EXPAND], 0,
                   gdn_module_info_get_module_name (info));
  g_clear_object (&info);
}

/* An expander has been given a row to show: named as the handler of
 * its "notify::list-row" in module-view.ui.  The page listens to the
 * row from here on, for as long as the expander lives. */
static void
module_row_bound (GtkTreeExpander *         expander,
                  G_GNUC_UNUSED GParamSpec *pspec,
                  G_GNUC_UNUSED gpointer    user_data)
{
  GtkTreeListRow *row = gtk_tree_expander_get_list_row (expander);

  if (row == NULL)
    return;
  /* Once only, if the expander is given the same row again. */
  g_signal_handlers_disconnect_by_func (row, row_expanded, expander);
  g_signal_connect_object (row, "notify::expanded", G_CALLBACK (row_expanded),
                           expander, 0);
}

/* The action "module.show-source", which a row's first button
 * activates with the row's file and line. */
static void
show_source_action (GtkWidget *                widget,
                    G_GNUC_UNUSED const char *action_name,
                    GVariant *                 parameter)
{
  const char *file;
  int         line;

  g_variant_get (parameter, "(&si)", &file, &line);
  g_signal_emit (widget, signals[LOCATION], 0, file, line, 0);
}

/* A procedure's check box has changed: named as the handler of its
 * "notify::active" in module-view.ui.
 *
 * It changes when the operator clicks it, which asks for a trap to be
 * set or deleted; and when its row is given a procedure, or the
 * procedure's trap comes or goes, which sets it to the procedure's
 * state and asks for nothing.  The two are told apart by whether the
 * box now differs from the procedure.
 *
 * On a click the procedure is marked at once, as the box is.  The REPL
 * answers each request with the procedures that have traps, which puts
 * the mark right, and the box with it, if the request came to
 * nothing. */
static void
trap_toggled (GtkCheckButton *          button,
              G_GNUC_UNUSED GParamSpec *pspec,
              GtkListItem *             list_item)
{
  GtkTreeListRow *row = gtk_list_item_get_item (list_item);
  GtkWidget *     view = gtk_widget_get_ancestor (GTK_WIDGET (button),
                                                  GDN_TYPE_MODULE_VIEW);
  gboolean        active = gtk_check_button_get_active (button);
  GdnModuleInfo * info;

  if (row == NULL || view == NULL)
    return;
  info = GDN_MODULE_INFO (gtk_tree_list_row_get_item (row));
  if (info != NULL && !gdn_module_info_is_module (info)
      && active != gdn_module_info_get_trapped (info))
    {
      gdn_module_info_set_trapped (info, active);
      g_signal_emit (view, signals[TRAP], 0,
                     gdn_module_info_get_module_name (info),
                     gdn_module_info_get_name (info), active);
    }
  g_clear_object (&info);
}

/* What names a procedure in the set of those with traps.  Neither a
 * module's name nor a symbol's, as text, has a newline in it that
 * could make two procedures one. */
static char *
trap_key (const char *module_name, const char *name)
{
  return g_strconcat (module_name, "\n", name, NULL);
}

/* Marks each of PROCEDURES, a module's, as the set has it. */
static void
mark_trapped (GdnModuleView *self, GListModel *procedures)
{
  guint n = g_list_model_get_n_items (procedures);

  for (guint i = 0; i < n; i++)
    {
      GdnModuleInfo *proc = g_list_model_get_item (procedures, i);
      char *key = trap_key (gdn_module_info_get_module_name (proc),
                            gdn_module_info_get_name (proc));
      gdn_module_info_set_trapped (
          proc, g_hash_table_contains (self->trapped, key));
      g_free (key);
      g_object_unref (proc);
    }
}

////////////////////////////////////////////////////////////////
// GUILE API
////////////////////////////////////////////////////////////////

SCM
gdn_module_view_to_scm (GdnModuleView *self)
{
  g_assert (GDN_IS_MODULE_VIEW (self));
  /* A reference that is never given up; see guidance-xgtk.h. */
  return scm_make_foreign_object_1 (scm_module_view_type, g_object_ref (self));
}

static char *
vector_string_ref (SCM vec, size_t i)
{
  return scm_to_utf8_string (scm_c_vector_ref (vec, i));
}

/* True if MODULES is a vector of #(NAME FILE), both strings. */
static gboolean
modules_p (SCM modules)
{
  if (!scm_is_vector (modules))
    return FALSE;
  for (size_t i = 0; i < scm_c_vector_length (modules); i++)
    {
      SCM entry = scm_c_vector_ref (modules, i);
      if (!scm_is_vector (entry) || scm_c_vector_length (entry) != 2
          || !scm_is_string (scm_c_vector_ref (entry, 0))
          || !scm_is_string (scm_c_vector_ref (entry, 1)))
        return FALSE;
    }
  return TRUE;
}

/* True if PROCS is a vector of #(NAME FILE LINE TRAPPABLE?), where
 * NAME and FILE are strings and LINE an integer that fits an int. */
static gboolean
procedures_p (SCM procs)
{
  if (!scm_is_vector (procs))
    return FALSE;
  for (size_t i = 0; i < scm_c_vector_length (procs); i++)
    {
      SCM entry = scm_c_vector_ref (procs, i);
      if (!scm_is_vector (entry) || scm_c_vector_length (entry) != 4
          || !scm_is_string (scm_c_vector_ref (entry, 0))
          || !scm_is_string (scm_c_vector_ref (entry, 1))
          || !scm_is_signed_integer (scm_c_vector_ref (entry, 2), G_MININT,
                                     G_MAXINT))
        return FALSE;
    }
  return TRUE;
}

typedef struct
{
  GdnModuleView *view;
  GPtrArray *    modules; /* of GdnModuleInfo, the whole new list */
} ModuleUpdate;

static void
module_update_free (gpointer data)
{
  ModuleUpdate *u = data;
  g_object_unref (u->view);
  g_ptr_array_unref (u->modules);
  g_free (u);
}

/* GTK THREAD: Makes the list of modules that of the update.
 *
 * A module that is listed already keeps its row.  The list used to be
 * replaced whole, with a new row for every module, each time one was
 * loaded; a module that the operator had opened then closed, and the
 * procedures under it were thrown away. */
static gboolean
apply_module_update (gpointer data)
{
  ModuleUpdate *u = data;
  GListStore *  store = u->view->store;
  GListModel *  model = G_LIST_MODEL (store);
  guint         n_old = g_list_model_get_n_items (model);
  guint         n_new = u->modules->len;
  GHashTable *  listed = g_hash_table_new_full (g_str_hash, g_str_equal, NULL,
                                                g_object_unref);

  /* In place of each new row for a module that is listed, with the
   * same file, the row that it has. */
  for (guint i = 0; i < n_old; i++)
    {
      GdnModuleInfo *info = g_list_model_get_item (model, i);
      g_hash_table_insert (listed,
                           (gpointer) gdn_module_info_get_module_name (info),
                           info);
    }
  for (guint i = 0; i < n_new; i++)
    {
      GdnModuleInfo *fresh = u->modules->pdata[i];
      GdnModuleInfo *old = g_hash_table_lookup (
          listed, gdn_module_info_get_module_name (fresh));
      if (old != NULL
          && g_strcmp0 (gdn_module_info_get_file (old),
                        gdn_module_info_get_file (fresh))
                 == 0)
        {
          u->modules->pdata[i] = g_object_ref (old);
          g_object_unref (fresh);
        }
    }

  /* Walk the two lists together, and make the one the other by single
   * insertions and removals.  A row that stays is never taken out and
   * put back, even between two that are new: that would close it as
   * surely as replacing the whole list did. */
  GHashTable *present = g_hash_table_new (NULL, NULL);
  guint       pos = 0, next = 0;

  for (guint i = 0; i < n_old; i++)
    {
      GdnModuleInfo *info = g_list_model_get_item (model, i);
      g_hash_table_add (present, info);
      g_object_unref (info);
    }
  while (pos < g_list_model_get_n_items (model) || next < n_new)
    {
      GdnModuleInfo *have = g_list_model_get_item (model, pos); /* or NULL */
      GdnModuleInfo *want = next < n_new ? u->modules->pdata[next] : NULL;

      if (have != NULL && have == want)
        {
          pos++;
          next++;
        }
      else if (want != NULL && !g_hash_table_contains (present, want))
        {
          g_list_store_insert (store, pos, want);
          g_hash_table_add (present, want);
          pos++;
          next++;
        }
      else if (have != NULL)
        {
          /* A row that is no longer wanted; or one that is, further
           * on, out of its order, which is put back when it is come
           * to. */
          g_hash_table_remove (present, have);
          g_list_store_remove (store, pos);
        }
      else
        /* A module named twice in the update: it has its row. */
        next++;
      g_clear_object (&have);
    }
  g_hash_table_unref (present);
  g_hash_table_unref (listed);
  return G_SOURCE_REMOVE;
}

/* GUILE THREAD: (gdn-update-modules! view modules), where MODULES is a
 * vector of #(NAME FILE): the whole list of modules, as it now is. */
static SCM
scm_update_modules_x (SCM s_self, SCM modules)
{
  scm_assert_foreign_object_type (scm_module_view_type, s_self);
  /* Checked before anything is allocated, so that what follows cannot
   * fail and leave it behind. */
  SCM_ASSERT_TYPE (modules_p (modules), modules, SCM_ARG2,
                   "gdn-update-modules!", "vector of #(name file)");

  GdnModuleView *self = scm_foreign_object_ref (s_self, 0);
  size_t         len = scm_c_vector_length (modules);
  GPtrArray *    items = g_ptr_array_new_full (len, g_object_unref);

  for (size_t i = 0; i < len; i++)
    {
      SCM   entry = scm_c_vector_ref (modules, i);
      char *name = vector_string_ref (entry, 0);
      char *file = vector_string_ref (entry, 1);
      g_ptr_array_add (items, gdn_module_info_new_module (name, file));
      free (name);
      free (file);
    }
  ModuleUpdate *u = g_new0 (ModuleUpdate, 1);
  u->view = g_object_ref (self);
  u->modules = items;
  xgtk_invoke_on_main (apply_module_update, u, module_update_free);
  return SCM_UNSPECIFIED;
}

typedef struct
{
  GdnModuleView *view;
  char *         module_name;
  GPtrArray *    procedures; /* of GdnModuleInfo */
} ProcedureUpdate;

static void
procedure_update_free (gpointer data)
{
  ProcedureUpdate *u = data;
  g_object_unref (u->view);
  g_free (u->module_name);
  g_ptr_array_unref (u->procedures);
  g_free (u);
}

/* GTK THREAD: Fills in a module's procedures. */
static gboolean
apply_procedure_update (gpointer data)
{
  ProcedureUpdate *u = data;
  GListModel *     modules = G_LIST_MODEL (u->view->store);
  guint            n = g_list_model_get_n_items (modules);

  for (guint i = 0; i < n; i++)
    {
      GdnModuleInfo *info = g_list_model_get_item (modules, i);
      if (g_strcmp0 (gdn_module_info_get_module_name (info), u->module_name)
          == 0)
        {
          GListStore *children = gdn_module_info_get_children (info);
          g_list_store_splice (
              children, 0, g_list_model_get_n_items (G_LIST_MODEL (children)),
              u->procedures->pdata, u->procedures->len);
          mark_trapped (u->view, G_LIST_MODEL (children));
          g_object_unref (info);
          break;
        }
      g_object_unref (info);
    }
  return G_SOURCE_REMOVE;
}

/* GUILE THREAD: (gdn-set-module-procedures! view module-name procs),
 * where PROCS is a vector of #(NAME FILE LINE TRAPPABLE?). */
static SCM
scm_set_module_procedures_x (SCM s_self, SCM s_module_name, SCM procs)
{
  scm_assert_foreign_object_type (scm_module_view_type, s_self);
  SCM_ASSERT_TYPE (scm_is_string (s_module_name), s_module_name, SCM_ARG2,
                   "gdn-set-module-procedures!", "string");
  SCM_ASSERT_TYPE (procedures_p (procs), procs, SCM_ARG3,
                   "gdn-set-module-procedures!",
                   "vector of #(name file line trappable?)");

  ProcedureUpdate *u = g_new0 (ProcedureUpdate, 1);
  char *           module_name = scm_to_utf8_string (s_module_name);
  size_t           len = scm_c_vector_length (procs);

  u->view = g_object_ref (scm_foreign_object_ref (s_self, 0));
  u->module_name = g_strdup (module_name);
  u->procedures = g_ptr_array_new_full (len, g_object_unref);
  for (size_t i = 0; i < len; i++)
    {
      SCM   entry = scm_c_vector_ref (procs, i);
      char *name = vector_string_ref (entry, 0);
      char *file = vector_string_ref (entry, 1);
      g_ptr_array_add (u->procedures,
                       gdn_module_info_new_procedure (
                           module_name, name, file,
                           scm_to_int (scm_c_vector_ref (entry, 2)),
                           scm_is_true (scm_c_vector_ref (entry, 3))));
      free (name);
      free (file);
    }
  free (module_name);
  xgtk_invoke_on_main (apply_procedure_update, u, procedure_update_free);
  return SCM_UNSPECIFIED;
}

typedef struct
{
  GdnModuleView *view;
  GHashTable *   trapped; /* the whole new set */
} TrapUpdate;

static void
trap_update_free (gpointer data)
{
  TrapUpdate *u = data;
  g_object_unref (u->view);
  g_hash_table_unref (u->trapped);
  g_free (u);
}

/* GTK THREAD: Makes the set of procedures with traps that of the
 * update, and marks the procedures that are listed to match. */
static gboolean
apply_trap_update (gpointer data)
{
  TrapUpdate *u = data;
  GListModel *modules = G_LIST_MODEL (u->view->store);
  guint       n = g_list_model_get_n_items (modules);

  g_hash_table_unref (u->view->trapped);
  u->view->trapped = g_hash_table_ref (u->trapped);
  for (guint i = 0; i < n; i++)
    {
      GdnModuleInfo *info = g_list_model_get_item (modules, i);
      mark_trapped (u->view, G_LIST_MODEL (gdn_module_info_get_children (info)));
      g_object_unref (info);
    }
  return G_SOURCE_REMOVE;
}

/* True if TRAPS is a vector of #(MODULE-NAME NAME), both strings. */
static gboolean
module_traps_p (SCM traps)
{
  /* The same shape as a list of modules. */
  return modules_p (traps);
}

/* GUILE THREAD: (gdn-set-module-traps! view traps), where TRAPS is a
 * vector of #(MODULE-NAME NAME): every procedure that has a trap at
 * its binding, as it now is. */
static SCM
scm_set_module_traps_x (SCM s_self, SCM traps)
{
  scm_assert_foreign_object_type (scm_module_view_type, s_self);
  SCM_ASSERT_TYPE (module_traps_p (traps), traps, SCM_ARG2,
                   "gdn-set-module-traps!", "vector of #(module-name name)");

  TrapUpdate *u = g_new0 (TrapUpdate, 1);
  size_t      len = scm_c_vector_length (traps);

  u->view = g_object_ref (scm_foreign_object_ref (s_self, 0));
  u->trapped = g_hash_table_new_full (g_str_hash, g_str_equal, g_free, NULL);
  for (size_t i = 0; i < len; i++)
    {
      SCM   entry = scm_c_vector_ref (traps, i);
      char *module_name = vector_string_ref (entry, 0);
      char *name = vector_string_ref (entry, 1);
      g_hash_table_add (u->trapped, trap_key (module_name, name));
      free (module_name);
      free (name);
    }
  xgtk_invoke_on_main (apply_trap_update, u, trap_update_free);
  return SCM_UNSPECIFIED;
}

void
gdn_module_view_guile_init (void)
{
  SCM name, slots;

  name = scm_from_utf8_symbol ("gdn-module-view");
  slots = scm_list_1 (scm_from_utf8_symbol ("data"));
  scm_module_view_type = scm_make_foreign_object_type (name, slots, NULL);

  scm_c_define_gsubr ("gdn-update-modules!", 2, 0, 0,
                      (scm_t_subr) scm_update_modules_x);
  scm_c_define_gsubr ("gdn-set-module-procedures!", 3, 0, 0,
                      (scm_t_subr) scm_set_module_procedures_x);
  scm_c_define_gsubr ("gdn-set-module-traps!", 2, 0, 0,
                      (scm_t_subr) scm_set_module_traps_x);
  scm_c_export ("gdn-update-modules!", "gdn-set-module-procedures!",
                "gdn-set-module-traps!", NULL);
}
