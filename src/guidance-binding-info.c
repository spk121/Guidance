/* guidance-binding-info.c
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

#include "guidance-binding-info.h"

struct _GdnBindingInfo
{
  GObject parent;

  char *   name;
  gboolean argument;
  char *   representation;
  char *   value;
  char *   extra;
};

G_DEFINE_TYPE (GdnBindingInfo, gdn_binding_info, G_TYPE_OBJECT)

////////////////////////////////////////////////////////////////
// DECLARATIONS
////////////////////////////////////////////////////////////////

static GdnBindingInfo *info_new_from_scm (SCM info);

////////////////////////////////////////////////////////////////
// INITIALIZATION
////////////////////////////////////////////////////////////////

static void
gdn_binding_info_finalize (GObject *object)
{
  GdnBindingInfo *self = GDN_BINDING_INFO (object);
  /* From scm_to_utf8_string, which uses malloc. */
  free (self->name);
  self->name = NULL;
  self->argument = FALSE;
  free (self->representation);
  self->representation = NULL;
  free (self->value);
  self->value = NULL;
  free (self->extra);
  self->extra = NULL;

  /* Don't forget to chain up. */
  G_OBJECT_CLASS (gdn_binding_info_parent_class)->finalize (object);
}

static void
gdn_binding_info_class_init (GdnBindingInfoClass *klass)
{
  GObjectClass *gobj_class = G_OBJECT_CLASS (klass);

  gobj_class->finalize = gdn_binding_info_finalize;
}

static void
gdn_binding_info_init (G_GNUC_UNUSED GdnBindingInfo *self)
{
}

////////////////////////////////////////////////////////////////
// METHODS
////////////////////////////////////////////////////////////////

gboolean
gdn_binding_info_get_argument (GdnBindingInfo *self)
{
  return self->argument;
}

const char *
gdn_binding_info_get_name (GdnBindingInfo *self)
{
  return self->name;
}

const char *
gdn_binding_info_get_representation (GdnBindingInfo *self)
{
  return self->representation;
}

const char *
gdn_binding_info_get_value (GdnBindingInfo *self)
{
  return self->value;
}

const char *
gdn_binding_info_get_extra (GdnBindingInfo *self)
{
  return self->extra;
}

/* True if ALL_BINDINGS is a vector of #(NAME ARGUMENT? REPRESENTATION
 * VALUE EXTRA), where all but ARGUMENT? are strings.  If it is,
 * gdn_binding_info_array_new_from_scm cannot fail. */
gboolean
gdn_binding_info_array_scm_p (SCM all_bindings)
{
  if (!scm_is_vector (all_bindings))
    return FALSE;
  for (size_t i = 0; i < scm_c_vector_length (all_bindings); i++)
    {
      SCM binding = scm_c_vector_ref (all_bindings, i);
      if (!scm_is_vector (binding) || scm_c_vector_length (binding) != 5
          || !scm_is_string (scm_c_vector_ref (binding, 0))
          || !scm_is_string (scm_c_vector_ref (binding, 2))
          || !scm_is_string (scm_c_vector_ref (binding, 3))
          || !scm_is_string (scm_c_vector_ref (binding, 4)))
        return FALSE;
    }
  return TRUE;
}

/* ALL_BINDINGS must satisfy gdn_binding_info_array_scm_p. */
GPtrArray *
gdn_binding_info_array_new_from_scm (SCM all_bindings)
{
  g_assert (scm_is_vector (all_bindings));

  size_t     len = scm_c_vector_length (all_bindings);
  GPtrArray *array = g_ptr_array_new_full (len, g_object_unref);

  for (size_t i = 0; i < len; i++)
    g_ptr_array_add (array,
                     info_new_from_scm (scm_c_vector_ref (all_bindings, i)));
  return array;
}

////////////////////////////////////////////////////////////////
// SIGNAL HANDLERS
////////////////////////////////////////////////////////////////

////////////////////////////////////////////////////////////////
// HELPER FUNCTIONS
////////////////////////////////////////////////////////////////

static GdnBindingInfo *
info_new_from_scm (SCM info)
{
  GdnBindingInfo *self = g_object_new (GDN_BINDING_INFO_TYPE, NULL);

  self->name = scm_to_utf8_string (scm_c_vector_ref (info, 0));
  self->argument = scm_is_true (scm_c_vector_ref (info, 1));
  self->representation = scm_to_utf8_string (scm_c_vector_ref (info, 2));
  self->value = scm_to_utf8_string (scm_c_vector_ref (info, 3));
  self->extra = scm_to_utf8_string (scm_c_vector_ref (info, 4));

  return self;
}
