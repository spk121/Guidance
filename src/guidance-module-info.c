/* guidance-module-info.c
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

#include "guidance-module-info.h"

struct _GdnModuleInfo
{
  GObject parent;

  gboolean    is_module;
  char *      module_name;
  char *      name;
  char *      file; /* NULL if unknown */
  int         line; /* 0 if unknown */
  gboolean    trappable;
  gboolean    trapped;
  GListStore *children; /* of GdnModuleInfo, for a module */
};

G_DEFINE_TYPE (GdnModuleInfo, gdn_module_info, G_TYPE_OBJECT)

static void
gdn_module_info_finalize (GObject *object)
{
  GdnModuleInfo *self = GDN_MODULE_INFO (object);

  g_clear_pointer (&self->module_name, g_free);
  g_clear_pointer (&self->name, g_free);
  g_clear_pointer (&self->file, g_free);
  g_clear_object (&self->children);

  G_OBJECT_CLASS (gdn_module_info_parent_class)->finalize (object);
}

/* What the cells of the Modules page are bound to, in module-view.ui.
 * All but "trapped" are read from what the row was made with, which
 * does not change:
 *
 *   "name"             what the row shows                      string
 *   "has-file"         whether its source file is known        boolean
 *   "trappable"        whether a trap can be set on it         boolean
 *   "trapped"          whether it has one; this changes, and   boolean
 *                      says so; see gdn_module_info_set_trapped
 *   "location-target"  the target of module.show-source: the   GVariant
 *                      file, "" if there is none, and the line   (si)
 */
enum
{
  PROP_0,
  PROP_NAME,
  PROP_HAS_FILE,
  PROP_TRAPPABLE,
  PROP_TRAPPED,
  PROP_LOCATION_TARGET,
  N_PROPS
};

static GParamSpec *properties[N_PROPS];

static void
gdn_module_info_get_property (GObject *   object,
                              guint       property_id,
                              GValue *    value,
                              GParamSpec *pspec)
{
  GdnModuleInfo *self = GDN_MODULE_INFO (object);

  switch (property_id)
    {
    case PROP_NAME:
      g_value_set_string (value, self->name);
      break;
    case PROP_HAS_FILE:
      g_value_set_boolean (value, self->file != NULL);
      break;
    case PROP_TRAPPABLE:
      g_value_set_boolean (value, self->trappable);
      break;
    case PROP_TRAPPED:
      g_value_set_boolean (value, self->trapped);
      break;
    case PROP_LOCATION_TARGET:
      /* Always a target of the action's type: a button with none is
       * warned about, though the one for a row without a file is not
       * shown. */
      g_value_set_variant (value,
                           g_variant_new ("(si)",
                                          self->file != NULL ? self->file : "",
                                          MAX (self->line, 1)));
      break;
    default:
      G_OBJECT_WARN_INVALID_PROPERTY_ID (object, property_id, pspec);
    }
}

static void
gdn_module_info_class_init (GdnModuleInfoClass *klass)
{
  GObjectClass *object_class = G_OBJECT_CLASS (klass);
  GParamFlags   flags = G_PARAM_READABLE | G_PARAM_STATIC_STRINGS;

  object_class->finalize = gdn_module_info_finalize;
  object_class->get_property = gdn_module_info_get_property;

  properties[PROP_NAME] = g_param_spec_string ("name", NULL, NULL, NULL, flags);
  properties[PROP_HAS_FILE] =
      g_param_spec_boolean ("has-file", NULL, NULL, FALSE, flags);
  properties[PROP_TRAPPABLE] =
      g_param_spec_boolean ("trappable", NULL, NULL, FALSE, flags);
  properties[PROP_TRAPPED] = g_param_spec_boolean (
      "trapped", NULL, NULL, FALSE, flags | G_PARAM_EXPLICIT_NOTIFY);
  properties[PROP_LOCATION_TARGET] = g_param_spec_variant (
      "location-target", NULL, NULL, G_VARIANT_TYPE ("(si)"), NULL, flags);
  g_object_class_install_properties (object_class, N_PROPS, properties);
}

static void
gdn_module_info_init (G_GNUC_UNUSED GdnModuleInfo *self)
{
}

static char *
dup_nonempty (const char *s)
{
  return (s != NULL && *s != '\0') ? g_strdup (s) : NULL;
}

GdnModuleInfo *
gdn_module_info_new_module (const char *name, const char *file)
{
  GdnModuleInfo *self = g_object_new (GDN_MODULE_INFO_TYPE, NULL);
  self->is_module = TRUE;
  self->module_name = g_strdup (name);
  self->name = g_strdup (name);
  self->file = dup_nonempty (file);
  return self;
}

GdnModuleInfo *
gdn_module_info_new_procedure (const char *module_name,
                               const char *name,
                               const char *file,
                               int         line,
                               gboolean    trappable)
{
  GdnModuleInfo *self = g_object_new (GDN_MODULE_INFO_TYPE, NULL);
  self->is_module = FALSE;
  self->module_name = g_strdup (module_name);
  self->name = g_strdup (name);
  self->file = dup_nonempty (file);
  self->line = line;
  self->trappable = trappable;
  return self;
}

gboolean
gdn_module_info_is_module (GdnModuleInfo *info)
{
  return info->is_module;
}

const char *
gdn_module_info_get_module_name (GdnModuleInfo *info)
{
  return info->module_name;
}

const char *
gdn_module_info_get_name (GdnModuleInfo *info)
{
  return info->name;
}

gboolean
gdn_module_info_get_trapped (GdnModuleInfo *info)
{
  return info->trapped;
}

void
gdn_module_info_set_trapped (GdnModuleInfo *info, gboolean trapped)
{
  trapped = !!trapped;
  if (info->trapped == trapped)
    return;
  info->trapped = trapped;
  g_object_notify_by_pspec (G_OBJECT (info), properties[PROP_TRAPPED]);
}

const char *
gdn_module_info_get_file (GdnModuleInfo *info)
{
  return info->file;
}

GListStore *
gdn_module_info_get_children (GdnModuleInfo *info)
{
  g_assert (info->is_module);
  if (info->children == NULL)
    info->children = g_list_store_new (GDN_MODULE_INFO_TYPE);
  return info->children;
}
