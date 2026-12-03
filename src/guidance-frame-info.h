/* guidance-frame-info.h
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

/* A frame of the paused program's stack.  It holds only plain data,
 * copied on the REPL thread.  Its properties, which backtrace-view.ui
 * binds the page's cells to, are listed in guidance-frame-info.c. */
#define GDN_FRAME_INFO_TYPE (gdn_frame_info_get_type ())
G_DECLARE_FINAL_TYPE (GdnFrameInfo, gdn_frame_info, GDN, FRAME_INFO, GObject)

/* Returns a new array of GdnFrameInfo built from the vector returned
 * by gdn-get-backtrace.  Safe to call from any Guile thread. */
gboolean   gdn_frame_info_array_scm_p (SCM frames);
GPtrArray *gdn_frame_info_array_new_from_scm (SCM frames);
/* Whether the frame's source file is known.  If it is not, the file
 * name is "". */
gboolean    gdn_frame_info_has_location (GdnFrameInfo *self);
const char *gdn_frame_info_get_filename (GdnFrameInfo *self);
int         gdn_frame_info_get_line (GdnFrameInfo *self);
int         gdn_frame_info_get_column (GdnFrameInfo *self);
/* Returns the frame's GdnBindingInfo entries. (transfer none) */
GPtrArray * gdn_frame_info_get_bindings (GdnFrameInfo *self);
G_END_DECLS
