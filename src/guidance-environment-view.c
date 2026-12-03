/* guidance-environment-view.c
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

#include "guidance-environment-view.h"
#include "guidance-environment-info.h"
#include "guidance-xgtk.h"
#include <glib-unix.h>

struct _GdnEnvironmentView
{
  GtkBox parent_instance;

  GtkColumnView *      column_view;
  GtkColumnViewColumn *key_col;
  GtkColumnViewColumn *value_col;
  GtkTreeListModel *   model;

  GListStore *         store;
};

G_DEFINE_TYPE (GdnEnvironmentView, gdn_environment_view, GTK_TYPE_BOX)

////////////////////////////////////////////////////////////////
// DECLARATIONS
////////////////////////////////////////////////////////////////

static SCM scm_environment_view_type = SCM_BOOL_F;

typedef void (*factory_func_t) (GtkSignalListItemFactory *self,
                                GtkListItem *             listitem,
                                gpointer                  user_data);

static void key_setup (GtkListItemFactory *factory,
                       GtkListItem *       list_item,
                       void *              user_data);
static void
key_bind (GtkListItemFactory *factory, GtkListItem *list_item, void *user_data);
static void        key_unbind (GtkListItemFactory *factory,
                               GtkListItem *       list_item,
                               void *              user_data);
static void        value_setup (GtkListItemFactory *factory,
                                GtkListItem *       list_item,
                                void *              user_data);
static void        value_bind (GtkListItemFactory *factory,
                               GtkListItem *       list_item,
                               void *              user_data);
static void        value_unbind (GtkListItemFactory *factory,
                                 GtkListItem *       list_item,
                                 void *              user_data);
static GListModel *get_child_model (GObject *item, gpointer user_data);
////////////////////////////////////////////////////////////////
// INITIALIZATION
////////////////////////////////////////////////////////////////

/* The lists are kept until the object is finalized, not let go of
 * here: the REPL thread reads them, to hand them new rows, and may do
 * so after the window has closed. */
static void
gdn_environment_view_dispose (GObject *object)
{
  gtk_widget_dispose_template (GTK_WIDGET (object), GDN_TYPE_ENVIRONMENT_VIEW);
  G_OBJECT_CLASS (gdn_environment_view_parent_class)->dispose (object);
}

static void
gdn_environment_view_finalize (GObject *object)
{
  GdnEnvironmentView *self = GDN_ENVIRONMENT_VIEW (object);

  g_clear_object (&self->model);
  g_clear_object (&self->store);
  G_OBJECT_CLASS (gdn_environment_view_parent_class)->finalize (object);
}

static void
gdn_environment_view_class_init (GdnEnvironmentViewClass *klass)
{
  GtkWidgetClass *widget_class = GTK_WIDGET_CLASS (klass);

  G_OBJECT_CLASS (klass)->dispose = gdn_environment_view_dispose;
  G_OBJECT_CLASS (klass)->finalize = gdn_environment_view_finalize;

  gtk_widget_class_set_template_from_resource (
      widget_class, "/com/lonelycactus/Guidance/gtk/environment-view.ui");

#define BIND(x)                                                                \
  gtk_widget_class_bind_template_child (widget_class, GdnEnvironmentView, x)

  BIND (column_view);
  BIND (key_col);
  BIND (value_col);
#undef BIND
}

static void
gdn_environment_view_init (GdnEnvironmentView *self)
{
  gtk_widget_init_template (GTK_WIDGET (self));

  self->store = g_list_store_new (GDN_ENVIRONMENT_INFO_TYPE);
  /* The tree model takes the reference it is given; the view keeps
   * its own to the store. */
  self->model = gtk_tree_list_model_new (
      G_LIST_MODEL (g_object_ref (self->store)), FALSE, FALSE,
      (GtkTreeListModelCreateModelFunc) get_child_model, NULL, NULL);

  GtkSingleSelection *selection_model;
  selection_model =
      gtk_single_selection_new (G_LIST_MODEL (g_object_ref (self->model)));
  gtk_column_view_set_model (self->column_view,
                             GTK_SELECTION_MODEL (selection_model));
  g_object_unref (selection_model);

  GtkListItemFactory *key_column_factory;
  key_column_factory = gtk_signal_list_item_factory_new ();
  g_signal_connect (key_column_factory, "setup", G_CALLBACK (key_setup), self);
  g_signal_connect (key_column_factory, "bind", G_CALLBACK (key_bind), self);
  g_signal_connect (key_column_factory, "unbind", G_CALLBACK (key_unbind),
                    self);
  gtk_column_view_column_set_factory (self->key_col, key_column_factory);
  g_object_unref (key_column_factory);

  GtkSignalListItemFactory *value_column_factory;
  value_column_factory =
      GTK_SIGNAL_LIST_ITEM_FACTORY (gtk_signal_list_item_factory_new ());
  g_signal_connect (value_column_factory, "setup", G_CALLBACK (value_setup),
                    self);
  g_signal_connect (value_column_factory, "bind", G_CALLBACK (value_bind),
                    self);
  g_signal_connect (value_column_factory, "unbind", G_CALLBACK (value_unbind),
                    self);
  gtk_column_view_column_set_factory (
      self->value_col, GTK_LIST_ITEM_FACTORY (value_column_factory));
  g_object_unref (value_column_factory);
}

////////////////////////////////////////////////////////////////
// SIGNAL HANDLERS
////////////////////////////////////////////////////////////////

static void
key_setup (G_GNUC_UNUSED GtkListItemFactory *factory,
           GtkListItem *                     list_item,
           G_GNUC_UNUSED gpointer            user_data)
{
  GtkTreeExpander *expander;
  GtkLabel *   label;

  expander = GTK_TREE_EXPANDER (gtk_tree_expander_new ());
  label = GTK_LABEL (gtk_label_new (""));
  gtk_widget_set_margin_start (GTK_WIDGET (label), 5);
  gtk_widget_set_margin_end (GTK_WIDGET (label), 5);
  gtk_label_set_xalign (label, 0);
  gtk_list_item_set_child (list_item, GTK_WIDGET (expander));
  gtk_tree_expander_set_child (expander, GTK_WIDGET (label));
}

static void
key_bind (G_GNUC_UNUSED GtkListItemFactory *factory,
          GtkListItem *                     list_item,
          G_GNUC_UNUSED gpointer            user_data)
{
  GtkTreeListRow *list_row;
  GtkWidget *     expander;
  GtkWidget *     label;
  gpointer        item;

  list_row = gtk_list_item_get_item (list_item);
  item = gtk_tree_list_row_get_item (list_row);

  expander = gtk_list_item_get_child (list_item);
  gtk_tree_expander_set_list_row (GTK_TREE_EXPANDER (expander), list_row);
  label = gtk_tree_expander_get_child (GTK_TREE_EXPANDER (expander));

  gtk_label_set_label (GTK_LABEL (label), gdn_environment_info_get_key (item));
}

static void
key_unbind (G_GNUC_UNUSED GtkListItemFactory *factory,
            GtkListItem *                     list_item,
            G_GNUC_UNUSED gpointer            user_data)
{
  g_assert (factory != NULL);

  GtkWidget *expander;
  GtkWidget *label;

  expander = gtk_list_item_get_child (list_item);
  label = gtk_tree_expander_get_child (GTK_TREE_EXPANDER (expander));
  gtk_label_set_label (GTK_LABEL (label), "");
}

static void
value_setup (G_GNUC_UNUSED GtkListItemFactory *factory,
             GtkListItem *                     list_item,
             G_GNUC_UNUSED gpointer            user_data)
{
  g_assert (factory != NULL);

  GtkLabel *label;

  label = GTK_LABEL (gtk_label_new (NULL));
  gtk_widget_set_margin_start (GTK_WIDGET (label), 5);
  gtk_widget_set_margin_end (GTK_WIDGET (label), 5);
  gtk_label_set_xalign (GTK_LABEL (label), 0.0);
  gtk_list_item_set_child (list_item, GTK_WIDGET (label));
}

static void
value_bind (G_GNUC_UNUSED GtkListItemFactory *factory,
            GtkListItem *                     list_item,
            G_GNUC_UNUSED gpointer            user_data)
{
  g_assert (factory != NULL);

  GtkTreeListRow *list_row;
  GtkLabel *      label;
  gpointer        item;

  list_row = gtk_list_item_get_item (list_item);
  item = gtk_tree_list_row_get_item (list_row);

  label = GTK_LABEL (gtk_list_item_get_child (list_item));
  gtk_label_set_label (label, gdn_environment_info_get_value (item));
}

static void
value_unbind (G_GNUC_UNUSED GtkListItemFactory *factory,
              GtkListItem *                     list_item,
              G_GNUC_UNUSED gpointer            user_data)
{
  g_assert (factory != NULL);

  GtkWidget *label;

  label = gtk_list_item_get_child (list_item);
  gtk_label_set_label (GTK_LABEL (label), "");
}

////////////////////////////////////////////////////////////////
// HELPER FUNCTIONS
////////////////////////////////////////////////////////////////

/* A GtkTreeListModelCreateModelFunc: a category's entries. */
static GListModel *
get_child_model (GObject *item, G_GNUC_UNUSED gpointer user_data)
{
  GListStore *children =
      gdn_environment_info_get_children (GDN_ENVIRONMENT_INFO (item));
  return children != NULL ? G_LIST_MODEL (g_object_ref (children)) : NULL;
}

/* Makes the entries in STORE those of ENTRIES, in that order, changing
 * as few rows as it can: the rows before the first difference and
 * after the last are left alone.  An entry does not change once made;
 * one whose value has changed is replaced, which is what tells the
 * list to show it again. */
static void
sync_entries (GListStore *store, GPtrArray *entries)
{
  GListModel *model = G_LIST_MODEL (store);
  guint       n_old = g_list_model_get_n_items (model);
  guint       n_new = entries->len;
  guint       head = 0, tail = 0;

  while (head < n_old && head < n_new)
    {
      GdnEnvironmentInfo *old = g_list_model_get_item (model, head);
      gboolean same = gdn_environment_info_same (old, entries->pdata[head]);
      g_object_unref (old);
      if (!same)
        break;
      head++;
    }
  while (tail < n_old - head && tail < n_new - head)
    {
      GdnEnvironmentInfo *old =
          g_list_model_get_item (model, n_old - 1 - tail);
      gboolean same =
          gdn_environment_info_same (old, entries->pdata[n_new - 1 - tail]);
      g_object_unref (old);
      if (!same)
        break;
      tail++;
    }
  if (head + tail < n_old || head + tail < n_new)
    g_list_store_splice (store, head, n_old - head - tail,
                         entries->pdata + head, n_new - head - tail);
}

/* What the REPL sent for one category: its name, and its entries. */
typedef struct
{
  char *     name;
  GPtrArray *entries; /* of GdnEnvironmentInfo */
} CategoryUpdate;

static void
category_update_free (gpointer data)
{
  CategoryUpdate *category = data;
  g_free (category->name);
  g_ptr_array_unref (category->entries);
  g_free (category);
}

typedef struct
{
  GdnEnvironmentView *view;
  GPtrArray *         categories; /* of CategoryUpdate */
} EnvironmentUpdate;

static void
environment_update_free (gpointer user_data)
{
  EnvironmentUpdate *u = user_data;
  g_object_unref (u->view);
  g_ptr_array_unref (u->categories);
  g_free (u);
}

/* GTK THREAD: Brings the page up to date.  A category that is listed
 * already keeps its row, so that it stays open; only its entries
 * change. */
static gboolean
update_store (gpointer user_data)
{
  EnvironmentUpdate * u = user_data;
  GdnEnvironmentView *self = u->view;
  GListModel *        model = G_LIST_MODEL (self->store);

  for (guint i = 0; i < u->categories->len; i++)
    {
      CategoryUpdate *    update = u->categories->pdata[i];
      GdnEnvironmentInfo *category = NULL;
      guint               n = g_list_model_get_n_items (model);

      for (guint j = 0; j < n && category == NULL; j++)
        {
          GdnEnvironmentInfo *info = g_list_model_get_item (model, j);
          if (g_strcmp0 (gdn_environment_info_get_key (info), update->name)
              == 0)
            category = info;
          else
            g_object_unref (info);
        }
      if (category == NULL)
        {
          category = gdn_environment_info_new_category (update->name);
          g_list_store_insert_sorted (self->store, category,
                                      gdn_environment_info_compare, NULL);
        }
      sync_entries (gdn_environment_info_get_children (category),
                    update->entries);
      g_object_unref (category);
    }
  return G_SOURCE_REMOVE;
}

////////////////////////////////////////////////////////////////
// GUILE API
////////////////////////////////////////////////////////////////

SCM
gdn_environment_view_to_scm (GdnEnvironmentView *self)
{
  g_assert_cmpuint (G_OBJECT_TYPE (self), ==, GDN_TYPE_ENVIRONMENT_VIEW);
  /* A reference that is never given up; see guidance-xgtk.h. */
  return scm_make_foreign_object_1 (scm_environment_view_type, g_object_ref (self));
}

/* True if ENTRIES is as gdn-update-environments! takes it: a vector of
 * #(NAME VALUE CHILDREN), each of CHILDREN a #(KEY VALUE), all of
 * strings. */
static gboolean
environment_entries_p (SCM entries)
{
  if (!scm_is_vector (entries))
    return FALSE;
  for (size_t i = 0; i < scm_c_vector_length (entries); i++)
    {
      SCM entry = scm_c_vector_ref (entries, i);
      if (!scm_is_vector (entry) || scm_c_vector_length (entry) != 3
          || !scm_is_string (scm_c_vector_ref (entry, 0))
          || !scm_is_vector (scm_c_vector_ref (entry, 2)))
        return FALSE;

      SCM children = scm_c_vector_ref (entry, 2);
      for (size_t j = 0; j < scm_c_vector_length (children); j++)
        {
          SCM child = scm_c_vector_ref (children, j);
          if (!scm_is_vector (child) || scm_c_vector_length (child) != 2
              || !scm_is_string (scm_c_vector_ref (child, 0))
              || !scm_is_string (scm_c_vector_ref (child, 1)))
            return FALSE;
        }
    }
  return TRUE;
}

/* GUILE THREAD: (gdn-update-environments! view entries).
 *
 * The Scheme data is checked, and then turned into C data, here, in
 * the thread that made it.  Nothing is allocated until the check has
 * passed, so that an error leaves nothing behind; and the GTK thread,
 * which must update the list, is handed C data only, so that no
 * Scheme error can arise there, inside GLib's main loop. */
static SCM
scm_update_environments_x (SCM s_self, SCM entries)
{
  scm_assert_foreign_object_type (scm_environment_view_type, s_self);
  SCM_ASSERT_TYPE (environment_entries_p (entries), entries, SCM_ARG2,
                   "gdn-update-environments!",
                   "vector of #(name value #(#(key value) ...))");

  EnvironmentUpdate *u = g_new0 (EnvironmentUpdate, 1);
  u->view = g_object_ref (scm_foreign_object_ref (s_self, 0));
  u->categories = g_ptr_array_new_with_free_func (category_update_free);
  for (size_t i = 0; i < scm_c_vector_length (entries); i++)
    {
      SCM             entry = scm_c_vector_ref (entries, i);
      SCM             children = scm_c_vector_ref (entry, 2);
      CategoryUpdate *category = g_new0 (CategoryUpdate, 1);
      char *          name = scm_to_utf8_string (scm_c_vector_ref (entry, 0));

      category->name = g_strdup (name);
      free (name);
      category->entries = g_ptr_array_new_with_free_func (g_object_unref);
      for (size_t j = 0; j < scm_c_vector_length (children); j++)
        {
          SCM   child = scm_c_vector_ref (children, j);
          char *key = scm_to_utf8_string (scm_c_vector_ref (child, 0));
          char *value = scm_to_utf8_string (scm_c_vector_ref (child, 1));
          g_ptr_array_add (category->entries,
                           gdn_environment_info_new_entry (key, value));
          free (key);
          free (value);
        }
      g_ptr_array_add (u->categories, category);
    }
  xgtk_invoke_on_main (update_store, u, environment_update_free);
  return SCM_UNSPECIFIED;
}

void
gdn_environment_view_guile_init (void)
{
  SCM name, slots;

  name = scm_from_utf8_symbol ("gdn-environment-view");
  slots = scm_list_1 (scm_from_utf8_symbol ("data"));
  scm_environment_view_type = scm_make_foreign_object_type (name, slots, NULL);

  scm_c_define_gsubr ("gdn-update-environments!", 2, 0, 0,
                      (scm_t_subr) scm_update_environments_x);
  scm_c_export ("gdn-update-environments!", NULL);
}
