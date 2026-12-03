/* guidance-trap-info.h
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

#pragma once

#include <gtk/gtk.h>
#include <libguile.h>

G_BEGIN_DECLS

/*
 * One row of the Traps page: a trap, as Guile has it when the row is
 * made.  Its properties, set then and not changed, are what
 * trap-view.ui binds its cells to:
 *
 *   "index"       the trap's number                       int
 *   "index-text"  the same, as text for a label            string
 *   "name"        Guile's name for it                     string
 *   "enabled"     whether it is switched on               boolean
 *   "target"      the index, as the target of an action   GVariant
 */
#define GDN_TRAP_INFO_TYPE (gdn_trap_info_get_type ())
G_DECLARE_FINAL_TYPE (GdnTrapInfo, gdn_trap_info, GDN, TRAP_INFO, GObject)

void         gdn_trap_info_guile_init (void);
GdnTrapInfo *gdn_trap_info_new_from_trap_id (int trap);
int          gdn_trap_info_get_index (GdnTrapInfo *info);
gboolean     gdn_trap_info_get_enabled (GdnTrapInfo *info);

G_END_DECLS
