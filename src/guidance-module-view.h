/* guidance-module-view.h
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

#pragma once

#include <gtk/gtk.h>
#include <libguile.h>

G_BEGIN_DECLS
#define GDN_TYPE_MODULE_VIEW (gdn_module_view_get_type ())

G_DECLARE_FINAL_TYPE (GdnModuleView, gdn_module_view, GDN, MODULE_VIEW, GtkBox)

/* Signals:
 *   location (file, line, column): the operator wants to see source.
 *   trap (module-name, procedure-name): the operator wants a trap.
 *   expand (module-name): a module was expanded, so its procedures
 *     are needed.  Send them with gdn-set-module-procedures!.
 */

SCM  gdn_module_view_to_scm (GdnModuleView *self);
void gdn_module_view_guile_init (void);
G_END_DECLS
