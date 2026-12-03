/* guidance-thread-info.c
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

#include "guidance-thread-info.h"

/* One row of the Threads page: a thread of the program, as the REPL
 * describes it. */
struct _GdnThreadInfo
{
  GObject parent;

  char *name;      /* "Main thread", "Thread 2", ... */
  char *procedure; /* What the thread was started with */
  char *state;     /* "running", "paused", "finished", ... */
};

G_DEFINE_TYPE (GdnThreadInfo, gdn_thread_info, G_TYPE_OBJECT)

/* The three are properties so that the cells of the Threads page can
 * be bound to them in thread-view.ui.  They are set when a row is
 * made and do not change: the REPL sends a new list of rows. */
enum
{
  PROP_0,
  PROP_NAME,
  PROP_PROCEDURE,
  PROP_STATE,
  N_PROPS
};

static GParamSpec *properties[N_PROPS];

static void
gdn_thread_info_get_property (GObject *   object,
                              guint       property_id,
                              GValue *    value,
                              GParamSpec *pspec)
{
  GdnThreadInfo *self = GDN_THREAD_INFO (object);

  switch (property_id)
    {
    case PROP_NAME:
      g_value_set_string (value, self->name);
      break;
    case PROP_PROCEDURE:
      g_value_set_string (value, self->procedure);
      break;
    case PROP_STATE:
      g_value_set_string (value, self->state);
      break;
    default:
      G_OBJECT_WARN_INVALID_PROPERTY_ID (object, property_id, pspec);
    }
}

static void
gdn_thread_info_set_property (GObject *     object,
                              guint         property_id,
                              const GValue *value,
                              GParamSpec *  pspec)
{
  GdnThreadInfo *self = GDN_THREAD_INFO (object);

  switch (property_id)
    {
    case PROP_NAME:
      self->name = g_value_dup_string (value);
      break;
    case PROP_PROCEDURE:
      self->procedure = g_value_dup_string (value);
      break;
    case PROP_STATE:
      self->state = g_value_dup_string (value);
      break;
    default:
      G_OBJECT_WARN_INVALID_PROPERTY_ID (object, property_id, pspec);
    }
}

static void
gdn_thread_info_finalize (GObject *object)
{
  GdnThreadInfo *self = GDN_THREAD_INFO (object);
  g_free (self->name);
  g_free (self->procedure);
  g_free (self->state);
  G_OBJECT_CLASS (gdn_thread_info_parent_class)->finalize (object);
}

static void
gdn_thread_info_class_init (GdnThreadInfoClass *klass)
{
  GObjectClass *object_class = G_OBJECT_CLASS (klass);
  GParamFlags   flags = G_PARAM_READWRITE | G_PARAM_CONSTRUCT_ONLY
                      | G_PARAM_STATIC_STRINGS;

  object_class->finalize = gdn_thread_info_finalize;
  object_class->get_property = gdn_thread_info_get_property;
  object_class->set_property = gdn_thread_info_set_property;

  properties[PROP_NAME] =
      g_param_spec_string ("name", NULL, NULL, NULL, flags);
  properties[PROP_PROCEDURE] =
      g_param_spec_string ("procedure", NULL, NULL, NULL, flags);
  properties[PROP_STATE] =
      g_param_spec_string ("state", NULL, NULL, NULL, flags);
  g_object_class_install_properties (object_class, N_PROPS, properties);
}

static void
gdn_thread_info_init (G_GNUC_UNUSED GdnThreadInfo *self)
{
}

GdnThreadInfo *
gdn_thread_info_new (const char *name, const char *procedure,
                     const char *state)
{
  return g_object_new (GDN_THREAD_INFO_TYPE, "name", name, "procedure",
                       procedure, "state", state, NULL);
}

/* ROW is a vector #(NAME PROCEDURE STATE) of strings.  Returns NULL if
 * it is not. */
GdnThreadInfo *
gdn_thread_info_new_from_scm (SCM row)
{
  if (!scm_is_vector (row) || scm_c_vector_length (row) != 3)
    return NULL;
  for (size_t i = 0; i < 3; i++)
    if (!scm_is_string (scm_c_vector_ref (row, i)))
      return NULL;

  char *name = scm_to_utf8_string (scm_c_vector_ref (row, 0));
  char *procedure = scm_to_utf8_string (scm_c_vector_ref (row, 1));
  char *state = scm_to_utf8_string (scm_c_vector_ref (row, 2));
  GdnThreadInfo *self = gdn_thread_info_new (name, procedure, state);
  free (name);
  free (procedure);
  free (state);
  return self;
}
