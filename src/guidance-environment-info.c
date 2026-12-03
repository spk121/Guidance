/* guidance-environment-info.h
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

#include "guidance-environment-info.h"

struct _GdnEnvironmentInfo
{
  GObject parent;

  char *      key;
  char *      value;    /* NULL for a category */
  GListStore *children; /* of GdnEnvironmentInfo; NULL for an entry */
};

G_DEFINE_TYPE (GdnEnvironmentInfo, gdn_environment_info, G_TYPE_OBJECT)

static void
gdn_environment_info_finalize (GObject *object)
{
  GdnEnvironmentInfo *self = GDN_ENVIRONMENT_INFO (object);

  g_clear_pointer (&self->key, g_free);
  g_clear_pointer (&self->value, g_free);
  g_clear_object (&self->children);
  G_OBJECT_CLASS (gdn_environment_info_parent_class)->finalize (object);
}

static void
gdn_environment_info_class_init (GdnEnvironmentInfoClass *klass)
{
  G_OBJECT_CLASS (klass)->finalize = gdn_environment_info_finalize;
}

static void
gdn_environment_info_init (G_GNUC_UNUSED GdnEnvironmentInfo *self)
{
}

GdnEnvironmentInfo *
gdn_environment_info_new_category (const char *key)
{
  GdnEnvironmentInfo *self = g_object_new (GDN_ENVIRONMENT_INFO_TYPE, NULL);
  self->key = g_strdup (key);
  self->children = g_list_store_new (GDN_ENVIRONMENT_INFO_TYPE);
  return self;
}

GdnEnvironmentInfo *
gdn_environment_info_new_entry (const char *key, const char *value)
{
  GdnEnvironmentInfo *self = g_object_new (GDN_ENVIRONMENT_INFO_TYPE, NULL);
  self->key = g_strdup (key);
  self->value = g_strdup (value);
  return self;
}

const char *
gdn_environment_info_get_key (GdnEnvironmentInfo *info)
{
  return info->key;
}

const char *
gdn_environment_info_get_value (GdnEnvironmentInfo *info)
{
  return info->value;
}

GListStore *
gdn_environment_info_get_children (GdnEnvironmentInfo *info)
{
  return info->children;
}

gboolean
gdn_environment_info_same (GdnEnvironmentInfo *a, GdnEnvironmentInfo *b)
{
  return g_strcmp0 (a->key, b->key) == 0
         && g_strcmp0 (a->value, b->value) == 0;
}

gint
gdn_environment_info_compare (gconstpointer          a,
                              gconstpointer          b,
                              G_GNUC_UNUSED gpointer user_data)
{
  const GdnEnvironmentInfo *x = a;
  const GdnEnvironmentInfo *y = b;
  return g_strcmp0 (x->key, y->key);
}
