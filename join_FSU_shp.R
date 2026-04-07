library(sf)
library(dplyr)
library(fs)
library(stringr)

# === Load Shapefiles ===
shp_a <- st_read("K:/Fluvial/Hydrometric_Network/Static_Data/Catchment_Boundaries/FSU/FSU_2025/2025_FSU_Gauged_Catchment_Boundaries/2025 FSU Gauged Catchment Boundaries/2025 FSU Gauged Catchment Boundaries.shp")
shp_b <- st_read("K:/Fluvial/Hydrometric_Network/Static_Data/Catchment_Boundaries/FSU/pre2025/fsu_gauged_catchment_outlines/FSU_Gauged_Catchment_Outlines.shp")

individual_files <- "K:/Fluvial/Hydrometric_Network/Static_Data/Catchment_Boundaries/FSU/combined_pre2025_and_2025/individual"
combined_output <- "K:/Fluvial/Hydrometric_Network/Static_Data/Catchment_Boundaries/FSU/combined_pre2025_and_2025/combined/FSU_combined_merged.shp"
output_folder <- "K:/Fluvial/Hydrometric_Network/Static_Data/Catchment_Boundaries/FSU/combined_pre2025_and_2025"

# === Ensure Same CRS ===
if (st_crs(shp_a) != st_crs(shp_b)) {
  shp_b <- st_transform(shp_b, st_crs(shp_a))
}

# === Extract Geometries and Attributes ===
geo_a <- shp_a %>% select(STATION_ID, geometry)
geo_b <- shp_b %>% select(STATION_ID, geometry)

attr_a <- st_drop_geometry(shp_a)
attr_b <- st_drop_geometry(shp_b)

# === Merge Attributes ===
merged_attr <- full_join(attr_a, attr_b, by = "STATION_ID", suffix = c("_a", "_b"))

shared_cols <- intersect(names(attr_a), names(attr_b))
shared_cols <- setdiff(shared_cols, "STATION_ID")

for (col in shared_cols) {
  merged_attr[[col]] <- coalesce(merged_attr[[paste0(col, "_a")]], merged_attr[[paste0(col, "_b")]])
}

merged_attr <- merged_attr %>%
  select(STATION_ID, all_of(shared_cols))

# === Merge Geometries ===
geo_a_df <- as.data.frame(geo_a)
geo_b_df <- as.data.frame(geo_b)
names(geo_a_df)[names(geo_a_df) == "geometry"] <- "geometry_a"
names(geo_b_df)[names(geo_b_df) == "geometry"] <- "geometry_b"
merged_geo_df <- full_join(geo_a_df, geo_b_df, by = "STATION_ID")

merged_geo_list <- mapply(function(a, b) {
  if (!is.null(a) && !st_is_empty(a)) a else b
}, merged_geo_df$geometry_a, merged_geo_df$geometry_b, SIMPLIFY = FALSE)

merged_geo_sfc <- st_sfc(merged_geo_list, crs = st_crs(shp_a))
merged_sf <- st_sf(STATION_ID = merged_geo_df$STATION_ID, geometry = merged_geo_sfc)

# === Join Back Attributes ===
final_sf <- left_join(merged_sf, merged_attr, by = "STATION_ID")

# === Reproject to EPSG:29902 ===
final_sf <- st_transform(final_sf, 29902)

# === Write Merged Shapefile ===
st_write(final_sf, combined_output, delete_layer = TRUE)

# === Write Individual Shapefiles ===
dir_create(individual_files)

for (i in 1:nrow(final_sf)) {
  station_id <- final_sf$STATION_ID[i]
  station_id_padded <- str_pad(as.character(station_id), width = 5, pad = "0")
  single_sf <- final_sf[i, c("STATION_ID", "geometry")]
  out_path <- file.path(individual_files, paste0(station_id_padded, ".shp"))
  st_write(single_sf, out_path, delete_layer = TRUE, quiet = TRUE)
}

cat("✅ Individual shapefiles written to:", individual_files, "\n")

# === Identify Unique Station IDs ===
ids_a <- unique(shp_a$STATION_ID)
ids_b <- unique(shp_b$STATION_ID)

unique_to_2025 <- setdiff(ids_a, ids_b)
unique_to_pre2025 <- setdiff(ids_b, ids_a)

# === Write Unique ID Lists to CSV ===
write.csv(data.frame(STATION_ID = unique_to_2025),
          file.path(output_folder, "unique_to_2025.csv"),
          row.names = FALSE)

write.csv(data.frame(STATION_ID = unique_to_pre2025),
          file.path(output_folder, "unique_to_pre2025.csv"),
          row.names = FALSE)

cat("📝 Unique station ID lists saved:\n",
    "→ unique_to_2025.csv\n",
    "→ unique_to_pre2025.csv\n")
