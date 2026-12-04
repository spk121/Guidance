/* guidance-module-info.h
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

G_BEGIN_DECLS

/* An entry on the Modules page: either a module, or a procedure in a
 * module.  It holds only plain data, copied from the REPL thread, so
 * the GTK thread never touches Guile objects.  It is used in the GTK
 * thread only, once it has been handed over.  Its properties, which
 * module-view.ui binds the page's cells to, are listed in
 * guidance-module-info.c. */

#define GDN_MODULE_INFO_TYPE (gdn_module_info_get_type ())
G_DECLARE_FINAL_TYPE (GdnModuleInfo, gdn_module_info, GDN, MODULE_INFO, GObject)

GdnModuleInfo *gdn_module_info_new_module (const char *name, const char *file);
GdnModuleInfo *gdn_module_info_new_procedure (const char *module_name,
                                              const char *name,
                                              const char *file,
                                              int         line,
                                              gboolean    trappable);

gboolean    gdn_module_info_is_module (GdnModuleInfo *info);
/* For a procedure, the name of its module; for a module, its name. */
const char *gdn_module_info_get_module_name (GdnModuleInfo *info);
/* What the row shows: a module's name, or a procedure's. */
const char *gdn_module_info_get_name (GdnModuleInfo *info);
/* Whether a procedure has a trap at its binding.  Setting it tells the
 * row's check box, which is bound to it.  GTK thread only. */
gboolean    gdn_module_info_get_trapped (GdnModuleInfo *info);
void        gdn_module_info_set_trapped (GdnModuleInfo *info, gboolean trapped);
/* The absolute path of the source file, or NULL if unknown. */
const char *gdn_module_info_get_file (GdnModuleInfo *info);

/* A module's procedures.  The store is created empty the first time
 * this is called, and filled when the REPL sends the procedures. */
GListStore *gdn_module_info_get_children (GdnModuleInfo *info);

G_END_DECLS
