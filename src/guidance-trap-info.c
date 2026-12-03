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

static SCM trap_name_func, trap_enabled_func;

static void
gdn_trap_info_finalize (GObject *object)
{
  GdnTrapInfo *self = GDN_TRAP_INFO (object);
  self->index = 0;
  free (self->name);
  self->name = NULL;
  self->enabled = FALSE;

  /* Don't forget to chain up. */
  G_OBJECT_CLASS (gdn_trap_info_parent_class)->finalize (object);
}

static void
gdn_trap_info_class_init (GdnTrapInfoClass *klass)
{
  GObjectClass *gobj_class = G_OBJECT_CLASS (klass);

  gobj_class->finalize = gdn_trap_info_finalize;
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

  GdnTrapInfo *self = g_object_new (GDN_TRAP_INFO_TYPE, NULL);
  self->index = trap;
  self->name = name;
  self->enabled = enabled;
  return self;
}

void
gdn_trap_info_guile_init (void)
{
  // list_traps_func = scm_c_public_ref ("system vm trap-state", "list-traps");
  trap_name_func = scm_c_public_ref ("system vm trap-state", "trap-name");
  trap_enabled_func =
      scm_c_public_ref ("system vm trap-state", "trap-enabled?");
}

int
gdn_trap_info_get_index (GdnTrapInfo *info)
{
  return info->index;
}

const char *
gdn_trap_info_get_name (GdnTrapInfo *info)
{
  return info->name;
}

gboolean
gdn_trap_info_get_active (GdnTrapInfo *info)
{
  return info->enabled;
}
