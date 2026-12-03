/* guidance-trap-info.c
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

#include "guidance-trap-info.h"
#include "guidance-lisp.h"

struct _GdnTrapInfo
{
  GObject parent;

  int      index;
  char *   name;
  gboolean enabled;
};

G_DEFINE_TYPE (GdnTrapInfo, gdn_trap_info, G_TYPE_OBJECT)

enum
{
  PROP_0,
  PROP_INDEX,
  PROP_INDEX_TEXT,
  PROP_NAME,
  PROP_ENABLED,
  PROP_TARGET,
  N_PROPS
};

static GParamSpec *properties[N_PROPS];

static SCM trap_name_func, trap_enabled_func;

static void
gdn_trap_info_get_property (GObject *   object,
                            guint       property_id,
                            GValue *    value,
                            GParamSpec *pspec)
{
  GdnTrapInfo *self = GDN_TRAP_INFO (object);

  switch (property_id)
    {
    case PROP_INDEX:
      g_value_set_int (value, self->index);
      break;
    case PROP_INDEX_TEXT:
      g_value_take_string (value, g_strdup_printf ("%d", self->index));
      break;
    case PROP_NAME:
      g_value_set_string (value, self->name);
      break;
    case PROP_ENABLED:
      g_value_set_boolean (value, self->enabled);
      break;
    case PROP_TARGET:
      /* A new variant each time, which the value takes. */
      g_value_set_variant (value, g_variant_new_int32 (self->index));
      break;
    default:
      G_OBJECT_WARN_INVALID_PROPERTY_ID (object, property_id, pspec);
    }
}

static void
gdn_trap_info_set_property (GObject *     object,
                            guint         property_id,
                            const GValue *value,
                            GParamSpec *  pspec)
{
  GdnTrapInfo *self = GDN_TRAP_INFO (object);

  switch (property_id)
    {
    case PROP_INDEX:
      self->index = g_value_get_int (value);
      break;
    case PROP_NAME:
      self->name = g_value_dup_string (value);
      break;
    case PROP_ENABLED:
      self->enabled = g_value_get_boolean (value);
      break;
    default:
      G_OBJECT_WARN_INVALID_PROPERTY_ID (object, property_id, pspec);
    }
}

static void
gdn_trap_info_finalize (GObject *object)
{
  GdnTrapInfo *self = GDN_TRAP_INFO (object);

  g_free (self->name);
  G_OBJECT_CLASS (gdn_trap_info_parent_class)->finalize (object);
}

static void
gdn_trap_info_class_init (GdnTrapInfoClass *klass)
{
  GObjectClass *object_class = G_OBJECT_CLASS (klass);
  GParamFlags   set_once = G_PARAM_READWRITE | G_PARAM_CONSTRUCT_ONLY
                         | G_PARAM_STATIC_STRINGS;
  GParamFlags   derived = G_PARAM_READABLE | G_PARAM_STATIC_STRINGS;

  object_class->finalize = gdn_trap_info_finalize;
  object_class->get_property = gdn_trap_info_get_property;
  object_class->set_property = gdn_trap_info_set_property;

  properties[PROP_INDEX] =
      g_param_spec_int ("index", NULL, NULL, 0, G_MAXINT, 0, set_once);
  properties[PROP_INDEX_TEXT] =
      g_param_spec_string ("index-text", NULL, NULL, NULL, derived);
  properties[PROP_NAME] =
      g_param_spec_string ("name", NULL, NULL, NULL, set_once);
  properties[PROP_ENABLED] =
      g_param_spec_boolean ("enabled", NULL, NULL, FALSE, set_once);
  properties[PROP_TARGET] = g_param_spec_variant (
      "target", NULL, NULL, G_VARIANT_TYPE_INT32, NULL, derived);
  g_object_class_install_properties (object_class, N_PROPS, properties);
}

static void
gdn_trap_info_init (G_GNUC_UNUSED GdnTrapInfo *self)
{
}

/* A row for the trap with index TRAP.  It must be called in the thread
 * whose trap it is.  Guile is asked first, since that can fail:
 * nothing is allocated until it has answered. */
GdnTrapInfo *
gdn_trap_info_new_from_trap_id (int trap)
{
  SCM      s_id = scm_from_int (trap);
  SCM      s_name = scm_call_1 (trap_name_func, s_id);
  gboolean enabled = scm_is_true (scm_call_1 (trap_enabled_func, s_id));
  char *   name = scm_to_utf8_string (s_name);

  GdnTrapInfo *self = g_object_new (GDN_TRAP_INFO_TYPE, "index", trap, "name",
                                    name, "enabled", enabled, NULL);
  free (name);
  return self;
}

void
gdn_trap_info_guile_init (void)
{
  trap_name_func = scm_c_public_ref ("system vm trap-state", "trap-name");
  trap_enabled_func =
      scm_c_public_ref ("system vm trap-state", "trap-enabled?");
}

int
gdn_trap_info_get_index (GdnTrapInfo *info)
{
  return info->index;
}

gboolean
gdn_trap_info_get_enabled (GdnTrapInfo *info)
{
  return info->enabled;
}
