/* guidance-environment-info.h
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

/* "key" and "value" are properties so that the cells of the
 * Environment page can be bound to them in environment-view.ui.  They
 * are set when a row is made and do not change: an entry whose value
 * has changed is replaced. */
enum
{
  PROP_0,
  PROP_KEY,
  PROP_VALUE,
  N_PROPS
};

static GParamSpec *properties[N_PROPS];

static void
gdn_environment_info_get_property (GObject *   object,
                                   guint       property_id,
                                   GValue *    value,
                                   GParamSpec *pspec)
{
  GdnEnvironmentInfo *self = GDN_ENVIRONMENT_INFO (object);

  switch (property_id)
    {
    case PROP_KEY:
      g_value_set_string (value, self->key);
      break;
    case PROP_VALUE:
      g_value_set_string (value, self->value);
      break;
    default:
      G_OBJECT_WARN_INVALID_PROPERTY_ID (object, property_id, pspec);
    }
}

static void
gdn_environment_info_set_property (GObject *     object,
                                   guint         property_id,
                                   const GValue *value,
                                   GParamSpec *  pspec)
{
  GdnEnvironmentInfo *self = GDN_ENVIRONMENT_INFO (object);

  switch (property_id)
    {
    case PROP_KEY:
      self->key = g_value_dup_string (value);
      break;
    case PROP_VALUE:
      self->value = g_value_dup_string (value);
      break;
    default:
      G_OBJECT_WARN_INVALID_PROPERTY_ID (object, property_id, pspec);
    }
}

static void
gdn_environment_info_class_init (GdnEnvironmentInfoClass *klass)
{
  GObjectClass *object_class = G_OBJECT_CLASS (klass);
  GParamFlags   flags = G_PARAM_READWRITE | G_PARAM_CONSTRUCT_ONLY
                      | G_PARAM_STATIC_STRINGS;

  object_class->finalize = gdn_environment_info_finalize;
  object_class->get_property = gdn_environment_info_get_property;
  object_class->set_property = gdn_environment_info_set_property;

  properties[PROP_KEY] = g_param_spec_string ("key", NULL, NULL, NULL, flags);
  properties[PROP_VALUE] =
      g_param_spec_string ("value", NULL, NULL, NULL, flags);
  g_object_class_install_properties (object_class, N_PROPS, properties);
}

static void
gdn_environment_info_init (G_GNUC_UNUSED GdnEnvironmentInfo *self)
{
}

GdnEnvironmentInfo *
gdn_environment_info_new_category (const char *key)
{
  GdnEnvironmentInfo *self =
      g_object_new (GDN_ENVIRONMENT_INFO_TYPE, "key", key, NULL);
  self->children = g_list_store_new (GDN_ENVIRONMENT_INFO_TYPE);
  return self;
}

GdnEnvironmentInfo *
gdn_environment_info_new_entry (const char *key, const char *value)
{
  return g_object_new (GDN_ENVIRONMENT_INFO_TYPE, "key", key, "value", value,
                       NULL);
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
