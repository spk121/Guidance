/* guidance-frame-info.c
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

#define G_LOG_USE_STRUCTURED
#include "guidance-frame-info.h"
#include "guidance-binding-info.h"
#include <glib/gi18n.h>

struct _GdnFrameInfo
{
  GObject parent;

  char *  name;     /**< The name of the frame or variable. */
  char *  filename; /**< For a frame, the source location if known */
  int     line;     /**< For a frame, the source location if known */
  int     column;   /**< For a frame, the source location if known */
  int     n_args;
  GPtrArray *bindings; /**< GdnBindingInfo for arguments and locals */
  gboolean   notice;   /**< Not a frame: NAME says how many frames a
                            backtrace leaves out */
};

G_DEFINE_TYPE (GdnFrameInfo, gdn_frame_info, G_TYPE_OBJECT)

static void
gdn_frame_info_finalize (GObject *object)
{
  g_assert (G_IS_OBJECT (object));
  g_assert (G_OBJECT_TYPE (object) == GDN_FRAME_INFO_TYPE);
  GdnFrameInfo *self = GDN_FRAME_INFO (object);

  free (self->name);
  self->name = NULL;
  free (self->filename);
  self->filename = NULL;
  self->line = 0;
  self->column = 0;
  self->n_args = 0;
  g_clear_pointer (&self->bindings, g_ptr_array_unref);

  /* Don't forget to chain up. */
  G_OBJECT_CLASS (gdn_frame_info_parent_class)->finalize (object);
}

/* What the cells of the Backtrace page are bound to, in
 * backtrace-view.ui.  All are read from what the frame was made with,
 * which does not change:
 *
 *   "name"          the procedure's name                        string
 *   "filename"      the source file, or NULL if it is unknown   string
 *   "location"      the file's last part and the line, like     string
 *                   "program.scm:120", or "N/A"
 *   "has-location"  whether the source file is known            boolean
 *   "is-frame"      whether this is a frame                     boolean
 *   "is-notice"     whether this is, in place of a frame, the   boolean
 *                   notice that ends a backtrace too long to
 *                   show in full; "name" is then its text
 */
enum
{
  PROP_0,
  PROP_NAME,
  PROP_FILENAME,
  PROP_LOCATION,
  PROP_HAS_LOCATION,
  PROP_IS_FRAME,
  PROP_IS_NOTICE,
  N_PROPS
};

static GParamSpec *properties[N_PROPS];

static void
gdn_frame_info_get_property (GObject *   object,
                             guint       property_id,
                             GValue *    value,
                             GParamSpec *pspec)
{
  GdnFrameInfo *self = GDN_FRAME_INFO (object);
  gboolean      known = gdn_frame_info_has_location (self);

  switch (property_id)
    {
    case PROP_NAME:
      g_value_set_string (value, self->name);
      break;
    case PROP_FILENAME:
      g_value_set_string (value, known ? self->filename : NULL);
      break;
    case PROP_LOCATION:
      if (known)
        {
          char *base = g_path_get_basename (self->filename);
          g_value_take_string (value,
                               g_strdup_printf ("%s:%d", base, self->line));
          g_free (base);
        }
      else
        g_value_set_static_string (value, "N/A");
      break;
    case PROP_HAS_LOCATION:
      g_value_set_boolean (value, known);
      break;
    case PROP_IS_FRAME:
      g_value_set_boolean (value, !self->notice);
      break;
    case PROP_IS_NOTICE:
      g_value_set_boolean (value, self->notice);
      break;
    default:
      G_OBJECT_WARN_INVALID_PROPERTY_ID (object, property_id, pspec);
    }
}

static void
gdn_frame_info_class_init (GdnFrameInfoClass *klass)
{
  GObjectClass *gobj_class = G_OBJECT_CLASS (klass);
  GParamFlags   flags = G_PARAM_READABLE | G_PARAM_STATIC_STRINGS;

  gobj_class->finalize = gdn_frame_info_finalize;
  gobj_class->get_property = gdn_frame_info_get_property;

  properties[PROP_NAME] = g_param_spec_string ("name", NULL, NULL, NULL, flags);
  properties[PROP_FILENAME] =
      g_param_spec_string ("filename", NULL, NULL, NULL, flags);
  properties[PROP_LOCATION] =
      g_param_spec_string ("location", NULL, NULL, NULL, flags);
  properties[PROP_HAS_LOCATION] =
      g_param_spec_boolean ("has-location", NULL, NULL, FALSE, flags);
  properties[PROP_IS_FRAME] =
      g_param_spec_boolean ("is-frame", NULL, NULL, TRUE, flags);
  properties[PROP_IS_NOTICE] =
      g_param_spec_boolean ("is-notice", NULL, NULL, FALSE, flags);
  g_object_class_install_properties (gobj_class, N_PROPS, properties);
}

static void
gdn_frame_info_init (G_GNUC_UNUSED GdnFrameInfo *self)
{
}


static GdnFrameInfo *
frame_info_new_from_scm (SCM frame)
{
  GdnFrameInfo *self = g_object_new (GDN_FRAME_INFO_TYPE, NULL);
  SCM           s_name;
  SCM           s_filename;
  SCM           s_line;
  SCM           s_column;
  SCM           s_n_args;
  SCM           s_bindings;

  if (scm_c_vector_length (frame) == 1)
    {
      /* The notice of frames left out. */
      int n = scm_to_int (scm_c_vector_ref (frame, 0));

      self->notice = TRUE;
      self->name = g_strdup_printf (
          ngettext ("%d more frame not shown", "%d more frames not shown",
                    (unsigned long) n),
          n);
      self->filename = g_strdup ("");
      self->bindings = g_ptr_array_new_with_free_func (g_object_unref);
      return self;
    }

  s_name = scm_c_vector_ref (frame, 0);
  s_filename = scm_c_vector_ref (frame, 1);
  s_line = scm_c_vector_ref (frame, 2);
  s_column = scm_c_vector_ref (frame, 3);
  s_n_args = scm_c_vector_ref (frame, 4);
  s_bindings = scm_c_vector_ref (frame, 5);

  self->name = scm_to_utf8_string (s_name);
  self->filename = scm_to_utf8_string (s_filename);
  self->line = scm_to_int (s_line);
  self->column = scm_to_int (s_column);
  self->n_args = scm_to_int (s_n_args);
  self->bindings = gdn_binding_info_array_new_from_scm (s_bindings);

  g_log_structured (G_LOG_DOMAIN, G_LOG_LEVEL_DEBUG, "MESSAGE_ID",
                    "38a21f3e600d497c9194e4080769fdb0", "CODE_FILE", __FILE__,
                    "CODE_LINE", __LINE__, "CODE_FUNC", __func__, "MESSAGE",
                    "new GdnFrameInfo %p", self);
  return self;
}

static gboolean
is_int (SCM x)
{
  return scm_is_signed_integer (x, 0, G_MAXINT);
}

/* True if FRAMES is a backtrace as gdn-get-backtrace in (gdn lib)
 * makes it: a vector of #(NAME FILE LINE COLUMN N-ARGS BINDINGS), with
 * BINDINGS as gdn_binding_info_array_scm_p describes; and, as the last
 * element only, there may be #(N), N being the number of frames that
 * the backtrace leaves out.  If it is,
 * gdn_frame_info_array_new_from_scm cannot fail. */
gboolean
gdn_frame_info_array_scm_p (SCM frames)
{
  if (!scm_is_vector (frames))
    return FALSE;
  for (size_t i = 0; i < scm_c_vector_length (frames); i++)
    {
      SCM frame = scm_c_vector_ref (frames, i);
      if (scm_is_vector (frame) && scm_c_vector_length (frame) == 1
          && i > 0 && i == scm_c_vector_length (frames) - 1
          && scm_is_signed_integer (scm_c_vector_ref (frame, 0), 1, G_MAXINT))
        continue;
      if (!scm_is_vector (frame) || scm_c_vector_length (frame) != 6
          || !scm_is_string (scm_c_vector_ref (frame, 0))
          || !scm_is_string (scm_c_vector_ref (frame, 1))
          || !is_int (scm_c_vector_ref (frame, 2))
          || !is_int (scm_c_vector_ref (frame, 3))
          || !is_int (scm_c_vector_ref (frame, 4))
          || !gdn_binding_info_array_scm_p (scm_c_vector_ref (frame, 5)))
        return FALSE;
    }
  return TRUE;
}

/* FRAMES must satisfy gdn_frame_info_array_scm_p. */
GPtrArray *
gdn_frame_info_array_new_from_scm (SCM frames)
{
  g_assert (scm_is_vector (frames));

  size_t     len = scm_c_vector_length (frames);
  GPtrArray *array = g_ptr_array_new_full (len, g_object_unref);

  for (size_t i = 0; i < len; i++)
    g_ptr_array_add (array, frame_info_new_from_scm (scm_c_vector_ref (frames, i)));
  return array;
}

gboolean
gdn_frame_info_has_location (GdnFrameInfo *self)
{
  return self->filename != NULL && *self->filename != '\0';
}

const char *
gdn_frame_info_get_filename (GdnFrameInfo *self)
{
  return (const char *) self->filename;
}

int
gdn_frame_info_get_line (GdnFrameInfo *self)
{
  return self->line;
}

int
gdn_frame_info_get_column (GdnFrameInfo *self)
{
  return self->column;
}

GPtrArray *
gdn_frame_info_get_bindings (GdnFrameInfo *self)
{
  return self->bindings;
}
