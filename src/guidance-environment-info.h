/* guidance-environment-info.h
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

#define GDN_ENVIRONMENT_INFO_TYPE (gdn_environment_info_get_type ())
G_DECLARE_FINAL_TYPE (
    GdnEnvironmentInfo, gdn_environment_info, GDN, ENVIRONMENT_INFO, GObject)

/* One row of the Environment page: a category, such as "memory", with
 * the entries under it; or an entry, with its value. */

GdnEnvironmentInfo *gdn_environment_info_new_category (const char *key);
GdnEnvironmentInfo *gdn_environment_info_new_entry (const char *key,
                                                    const char *value);

const char *gdn_environment_info_get_key (GdnEnvironmentInfo *info);
const char *gdn_environment_info_get_value (GdnEnvironmentInfo *info);

/* The entries of a category, or NULL for an entry. */
GListStore *gdn_environment_info_get_children (GdnEnvironmentInfo *info);

/* True if A and B have the same key and the same value. */
gboolean gdn_environment_info_same (GdnEnvironmentInfo *a,
                                    GdnEnvironmentInfo *b);

/* Orders by key; a GCompareDataFunc. */
gint gdn_environment_info_compare (gconstpointer a,
                                   gconstpointer b,
                                   gpointer      user_data);

G_END_DECLS
