##### Packages #####

library(sf)
library(terra)
library(tmap)
library(tidyverse)
library(readxl)
library(scales)

##### Initial Preparation to Create Maps #####

## Read shapefiles ##

# LSOAs (2021) #
wales_lsoa <- st_read("lsoa_2021_w_hwm.shp", quiet = TRUE)

# Local Authorities (2016) #
wales_la <- st_read("localauthorities.shp", quiet = TRUE)

# Local Health Boards (post-2019) #
wales_hb <- st_read("lhb_low_water_mark_post_apr_2019.shp", quiet = TRUE)

## Read and prepare raster data ##
tasmax_july <- rast("tasmax_12km_daily_july.nc")

# reformat days to be accessible #
names(tasmax_july) <- paste0("d", seq_len(nlyr(tasmax_july)))

# Visualise Data #
summary(tasmax_july)
plot(tasmax_july[["d1"]])

# Reproject raster to match the CRS of the shapefiles #
st_crs(wales_lsoa)$epsg
st_crs(wales_la)$epsg
st_crs(wales_hb)$epsg

crs(tasmax_july) <- "EPSG:27700"

# Crop to Wales border #
tasmax_july <- crop(tasmax_july, vect(wales_la))
tmax_jul.29_sf

##### Mapping 29th July 2024 #####

# Select the day to plot#
day_to_plot <- "d29"
tasmax_day <- tasmax_july[[day_to_plot]]

# Extract temperature values for each LSOA #
wales_lsoa$tasmax <- extract(
  tasmax_day,
  vect(wales_lsoa), 
  fun = mean,         
  na.rm = TRUE,       
  touches = TRUE     
)[, 2]  

# Check temperature range to set appropriate breaks #
temp_range <- range(tasmax_poly_sf$temp, na.rm = TRUE)
temp_breaks <- seq(
  from = floor(temp_range[1] * 2) / 2,
  to = ceiling(temp_range[2] * 2) / 2,
  by = 0.5
)

# Convert raster to polygons to show grid cells #
tasmax_poly <- as.polygons(tasmax_day)
tasmax_poly_sf <- st_as_sf(tasmax_poly)
names(tasmax_poly_sf)[1] <- "temp"

tasmax_poly_sf$temp_label <- round(tasmax_poly_sf$temp, 2)

## LA - Grid ##
tmap_mode("plot")
heatmap_la_grid <- tm_shape(wales_la) +
  tm_borders(col = "black", lwd = 2) +
  tm_shape(tasmax_poly_sf) +
  tm_polygons(
    fill = "temp",
    fill.scale = tm_scale_intervals(
      values = "plasma",
      style = "fixed",
      breaks = temp_breaks
    ),
    fill_alpha = 0.7,
    col = "white",
    lwd = 0.5,
    fill.legend = tm_legend(show = FALSE)
  ) +
  tm_credits(
    "A",
    position = c("left", "top"),
    size = 3,
    fontface = "bold"
  ) +
  tm_layout(
    frame = TRUE,
    inner.margins = c(0.02, 0.02, 0.02, 0.02),
    outer.margins = c(0.02, 0.02, 0.02, 0.02),
    title.position = c("center", "top"),
    title.size = 1.2
  )

heatmap_la_grid

## LA - Avg ##
# Extract temperature values for each Local Authority
wales_la$tasmax <- extract(
  tasmax_day,
  vect(wales_la),  
  fun = mean,          
  na.rm = TRUE,       
  touches = TRUE    
)[, 2]

heatmap_la_avg <- tm_shape(wales_la) +
  tm_polygons(
    fill = "tasmax",
    fill.scale = tm_scale_intervals(
      values = "plasma",
      style = "fixed",
      breaks = temp_breaks
    ),
    fill.legend = tm_legend(show = FALSE),
    col = "black",
    lwd = 1
  ) +
  tm_credits(
    "D",
    position = c("left", "top"),
    size = 3,
    fontface = "bold"
  ) +
  tm_layout(
    frame = TRUE,
    inner.margins = c(0.02, 0.02, 0.02, 0.02),
    outer.margins = c(0.02, 0.02, 0.02, 0.02)
  )

heatmap_la_avg

## LSOA - Grid ##
tmap_mode("plot")
heatmap_lsoa_grid <- tm_shape(wales_lsoa) +
  tm_borders(col = "black", lwd = 2) +
  tm_shape(tasmax_poly_sf) +
  tm_polygons(
    fill = "temp",
    fill.scale = tm_scale_intervals(
      values = "plasma",
      style = "fixed",
      breaks = temp_breaks
    ),
    fill_alpha = 0.7,
    col = "white",
    lwd = 0.5,
    fill.legend = tm_legend(show = FALSE)
  ) +
  tm_credits(
    "B",
    position = c("left", "top"),
    size = 3,
    fontface = "bold"
  ) +
  tm_layout(
    frame = TRUE,
    inner.margins = c(0.02, 0.02, 0.02, 0.02),
    outer.margins = c(0.02, 0.02, 0.02, 0.02),
    title.position = c("center", "top"),
    title.size = 1.2
  )

heatmap_lsoa_grid

## LSOA - Avg ##
heatmap_lsoa_avg <- tm_shape(wales_lsoa) +
  tm_polygons(
    fill = "tasmax",
    fill.scale = tm_scale_intervals(
      values = "plasma",
      style = "fixed",
      breaks = temp_breaks
    ),
    fill.legend = tm_legend(show = FALSE),
    col = "black",
    lwd = 1
  ) +
  tm_credits(
    "E",
    position = c("left", "top"),
    size = 3,
    fontface = "bold"
  ) +
  tm_layout(
    frame = TRUE,
    inner.margins = c(0.02, 0.02, 0.02, 0.02),
    outer.margins = c(0.02, 0.02, 0.02, 0.02)
  )

heatmap_lsoa_avg

## LHB - Grid ##
tmap_mode("plot")
heatmap_hb_grid <- tm_shape(wales_hb) +
  tm_borders(col = "black", lwd = 2) +
  tm_shape(tasmax_poly_sf) +
  tm_polygons(
    fill = "temp",
    fill.scale = tm_scale_intervals(
      values = "plasma",
      style = "fixed",
      breaks = temp_breaks
    ),
    fill_alpha = 0.7,
    col = "white",
    lwd = 0.5,
    fill.legend = tm_legend(show = FALSE)
  ) +
  tm_credits(
    "C",
    position = c("left", "top"),
    size = 3,
    fontface = "bold"
  ) +
  tm_layout(
    frame = TRUE,
    inner.margins = c(0.02, 0.02, 0.02, 0.02),
    outer.margins = c(0.02, 0.02, 0.02, 0.02),
    title.position = c("center", "top"),
    title.size = 1.2
  )

heatmap_hb_grid

## LHB - Avg ##
wales_hb$tasmax <- extract(
  tasmax_day,
  vect(wales_hb),  
  fun = mean,          
  na.rm = TRUE,       
  touches = TRUE    
)[, 2]

heatmap_hb_avg <- tm_shape(wales_hb) +
  tm_polygons(
    fill = "tasmax",
    fill.scale = tm_scale_intervals(
      values = "plasma",
      style = "fixed",
      breaks = temp_breaks
    ),
    fill.legend = tm_legend(show = FALSE),
    col = "black",
    lwd = 1
  ) +
  tm_credits(
    "F",
    position = c("left", "top"),
    size = 3,
    fontface = "bold"
  ) +
  tm_layout(
    frame = TRUE,
    inner.margins = c(0.02, 0.02, 0.02, 0.02),
    outer.margins = c(0.02, 0.02, 0.02, 0.02)
  )

heatmap_hb_avg

## Legend Map ##
tmap_options(component.autoscale = FALSE)

legend_map <- tm_shape(tasmax_poly_sf) +
  tm_polygons(
    fill = "temp",
    fill.scale = tm_scale_intervals(
      values = "plasma",
      style = "fixed",
      breaks = temp_breaks,
      labels = as.character(seq(min(temp_breaks), max(temp_breaks), by = 0.5))
    ),
    fill.legend = tm_legend(
      title = "Maximum Temperature Breaks (°C)",
      title.size = 1.5,
      text.size = 1.73,
      orientation = "landscape"
    )
  ) +
  tm_layout(
    legend.only = TRUE,
    legend.width = 22,
    legend.height = 3
  )

legend_map

##### Mapping July 2024 Average #####

tasmax_month <- mean(tasmax_july) 

# Extract temperature values for each LSOA #
wales_lsoa$tasmax <- extract(
  tasmax_month,
  vect(wales_lsoa),  
  fun = mean,        
  na.rm = TRUE,       
  touches = TRUE     
)[, 2]  

# Check temperature range to set appropriate breaks #
temp_range <- range(
  c(tasmax_poly_sf$temp, wales_lsoa$tasmax),
  na.rm = TRUE
)
temp_breaks <- seq(
  from = floor(temp_range[1] * 2) / 2,  
  to = ceiling(temp_range[2] * 2) / 2,  
  by = 0.5
)

# Convert raster to polygons to show grid cells #
tasmax_poly <- as.polygons(tasmax_month)
tasmax_poly_sf <- st_as_sf(tasmax_poly)
names(tasmax_poly_sf)[1] <- "temp"

## LA - Grid ##
tmap_mode("plot")
heatmap_la_grid_mth <- tm_shape(wales_la) +
  tm_borders(col = "black", lwd = 2) +
  tm_shape(tasmax_poly_sf) +
  tm_polygons(
    fill = "temp",
    fill.scale = tm_scale_intervals(
      values = "plasma",
      style = "fixed",
      breaks = temp_breaks
    ),
    fill_alpha = 0.7,
    col = "white",
    lwd = 0.5,
    fill.legend = tm_legend(show = FALSE)
  ) +
  tm_credits(
    "A",
    position = c("left", "top"),
    size = 3,
    fontface = "bold"
  ) +
  tm_layout(
    frame = TRUE,
    inner.margins = c(0.02, 0.02, 0.02, 0.02),
    outer.margins = c(0.02, 0.02, 0.02, 0.02),
    title.position = c("center", "top"),
    title.size = 1.2
  )

heatmap_la_grid_mth

## LA - Avg ##
# Extract temperature values for each Local Authority #
wales_la$tasmax <- extract(
  tasmax_month,
  vect(wales_la),  
  fun = mean,          
  na.rm = TRUE,       
  touches = TRUE    
)[, 2]

wales_la$tasmax_sd <- extract(
  tasmax_month,
  vect(wales_la),
  fun = sd,
  na.rm = TRUE,
  touches = TRUE
)[, 2]

heatmap_la_avg_mth <- tm_shape(wales_la) +
  tm_polygons(
    fill = "tasmax",
    fill.scale = tm_scale_intervals(
      values = "plasma",
      style = "fixed",
      breaks = temp_breaks
    ),
    fill.legend = tm_legend(show = FALSE),
    col = "black",
    lwd = 1
  ) +
  tm_credits(
    "D",
    position = c("left", "top"),
    size = 3,
    fontface = "bold"
  ) +
  tm_layout(
    frame = TRUE,
    inner.margins = c(0.02, 0.02, 0.02, 0.02),
    outer.margins = c(0.02, 0.02, 0.02, 0.02)
  )

heatmap_la_avg_mth

## LSOA - Grid ##
tmap_mode("plot")
heatmap_lsoa_grid_mth <- tm_shape(wales_lsoa) +
  tm_borders(col = "black", lwd = 2) +
  tm_shape(tasmax_poly_sf) +
  tm_polygons(
    fill = "temp",
    fill.scale = tm_scale_intervals(
      values = "plasma",
      style = "fixed",
      breaks = temp_breaks
    ),
    fill_alpha = 0.7,
    col = "white",
    lwd = 0.5,
    fill.legend = tm_legend(show = FALSE)
  ) +
  tm_credits(
    "B",
    position = c("left", "top"),
    size = 3,
    fontface = "bold"
  ) +
  tm_layout(
    frame = TRUE,
    inner.margins = c(0.02, 0.02, 0.02, 0.02),
    outer.margins = c(0.02, 0.02, 0.02, 0.02),
    title.position = c("center", "top"),
    title.size = 1.2
  )

heatmap_lsoa_grid_mth

## LSOA - Avg ##=
heatmap_lsoa_avg_mth <- tm_shape(wales_lsoa) +
  tm_polygons(
    fill = "tasmax",
    fill.scale = tm_scale_intervals(
      values = "plasma",
      style = "fixed",
      breaks = temp_breaks
    ),
    fill.legend = tm_legend(show = FALSE),
    col = "black",
    lwd = 1
  ) +
  tm_credits(
    "E",
    position = c("left", "top"),
    size = 3,
    fontface = "bold"
  ) +
  tm_layout(
    frame = TRUE,
    inner.margins = c(0.02, 0.02, 0.02, 0.02),
    outer.margins = c(0.02, 0.02, 0.02, 0.02)
  )

heatmap_lsoa_avg_mth

## LHB - Grid ##
tmap_mode("plot")
heatmap_hb_grid_mth <- tm_shape(wales_hb) +
  tm_borders(col = "black", lwd = 2) +
  tm_shape(tasmax_poly_sf) +
  tm_polygons(
    fill = "temp",
    fill.scale = tm_scale_intervals(
      values = "plasma",
      style = "fixed",
      breaks = temp_breaks
    ),
    fill_alpha = 0.7,
    col = "white",
    lwd = 0.5,
    fill.legend = tm_legend(show = FALSE)
  ) +
  tm_credits(
    "C",
    position = c("left", "top"),
    size = 3,
    fontface = "bold"
  ) +
  tm_layout(
    frame = TRUE,
    inner.margins = c(0.02, 0.02, 0.02, 0.02),
    outer.margins = c(0.02, 0.02, 0.02, 0.02),
    title.position = c("center", "top"),
    title.size = 1.2
  )

heatmap_hb_grid_mth

## LHB - Avg ##
wales_hb$tasmax <- extract(
  tasmax_month,
  vect(wales_hb),  
  fun = mean,          
  na.rm = TRUE,       
  touches = TRUE    
)[, 2]

wales_hb$tasmax_sd <- extract(
  tasmax_month,
  vect(wales_hb),
  fun = sd,
  na.rm = TRUE,
  touches = TRUE
)[, 2]


heatmap_hb_avg_mth <- tm_shape(wales_hb) +
  tm_polygons(
    fill = "tasmax",
    fill.scale = tm_scale_intervals(
      values = "plasma",
      style = "fixed",
      breaks = temp_breaks
    ),
    fill.legend = tm_legend(show = FALSE),
    col = "black",
    lwd = 1
  ) +
  tm_credits(
    "F",
    position = c("left", "top"),
    size = 3,
    fontface = "bold"
  ) +
  tm_layout(
    frame = TRUE,
    inner.margins = c(0.02, 0.02, 0.02, 0.02),
    outer.margins = c(0.02, 0.02, 0.02, 0.02)
  )

heatmap_hb_avg_mth

## Legend Map ##
tmap_options(component.autoscale = FALSE)

legend_map <- tm_shape(tasmax_poly_sf) +
  tm_polygons(
    fill = "temp",
    fill.scale = tm_scale_intervals(
      values = "plasma",
      style = "fixed",
      breaks = temp_breaks,
      labels = as.character(seq(min(temp_breaks), max(temp_breaks), by = 0.5))
    ),
    fill.legend = tm_legend(
      title = "Maximum Temperature Breaks (°C)",
      title.size = 1.5,
      text.size = 1.73,
      orientation = "landscape"
    )
  ) +
  tm_layout(
    legend.only = TRUE,
    legend.width = 22,
    legend.height = 3
  )

legend_map

##### Preparing to Extract Hospital Data #####

## Copy NetCDF to Shapefile - Month Average ##
tmax_july_sf <- rast("tasmax_12km_daily_july.nc")

tmax_mean <- mean(tmax_july_sf)

# Convert raster to points #
pts_tmax_mean <- as.points(tmax_mean, values = TRUE, na.rm = TRUE)
pts_sf_tmax_mean <- st_as_sf(pts_tmax_mean)
names(pts_sf_tmax_mean)[1] <- "tmax_mean" 

# Assign the correct CRS #
pts_sf_tmax_mean <- st_set_crs(pts_sf_tmax_mean, 27700)

# Write the shapefile #
st_write(pts_sf_tmax_mean, "tmax_12km_jul_mth.shp", delete_dsn = TRUE)

tmax_mean_sf <- st_read("tmax_12km_jul_mth.shp", quiet = TRUE)

## Copy NetCDF to Shapefile - 29th July 2024 ##
tmax_day <- tmax_july_sf[[29]]

# Convert raster to points #
pts_tmax_jul.29 <- as.points(tmax_day, values = TRUE, na.rm = TRUE) 
pts_sf_tmax_jul.29 <- st_as_sf(pts_tmax_jul.29)
names(pts_sf_tmax_jul.29)[1] <- "tmax_d29"

# Assign the correct CRS #
pts_sf_tmax_jul.29 <- st_set_crs(pts_sf_tmax_jul.29, 27700)

# Write and Read the shapefile #
st_write(pts_sf_tmax_jul.29, "tmax_12km_jul.29.shp", delete_dsn = TRUE)

tmax_jul.29_sf <- st_read("tmax_12km_jul.29.shp", quiet = TRUE)

## Copy NetCDF to GeoPackage - All July Days ##

tmax_day_sf <- as.points(tasmax_july) |>
  st_as_sf() |>
  setNames(c(paste0("tmax_d", 1:nlyr(tasmax_july)), "geometry"))

st_write(tmax_day_sf, "tasmax_july.gpkg", delete_layer = TRUE)

tmax_day_gpkg <- st_read("tasmax_july.gpkg", quiet = TRUE)
st_crs(tmax_day_gpkg) <- 27700

tmax_gpkg_day_cols <- grep("tmax_d", names(tmax_day_gpkg), value = TRUE)

## Hospital Coords ##
# Convert coordinates from degrees/minutes/seconds to decimal degrees

morriston <- st_sfc(st_point(c(-3.9431086, 51.6775611)), crs = 4326)
morriston <- st_transform(morriston, st_crs(27700))

uni_hosp_of_wales <- st_sfc(st_point(c(-3.1936691, 51.5067607)), crs = 4326)
uni_hosp_of_wales <- st_transform(uni_hosp_of_wales, st_crs(27700))

grange <- st_sfc(st_point(c(-2.9993299, 51.6483136)), crs = 4326)
grange <- st_transform(grange, st_crs(27700))

glan_clwyd <- st_sfc(st_point(c(-3.4996698, 53.2718079)), crs = 4326)
glan_clwyd <- st_transform(glan_clwyd, st_crs(27700))

royal_glam <- st_sfc(st_point(c(-3.3939551, 51.5481973)), crs = 4326)
royal_glam <- st_transform(royal_glam, st_crs(27700))

glan_gen <- st_sfc(st_point(c(-4.2864996, 51.8677927)), crs = 4326)
glan_gen <- st_transform(glan_gen, st_crs(27700))

##### Extract Hospital Temperature for 29th July 2024 #####

## Morriston Hospital ##

# Extract the temperature value at that location
morriston_day_temp <- tmax_jul.29_sf[morriston, ]

# Display the temperature for day 29
nearest_idx_morriston_day <- st_nearest_feature(morriston, tmax_jul.29_sf)
morriston_day_temp <- round(tmax_jul.29_sf[nearest_idx_morriston_day, ][["tmax_d29"]], digits = 2)
print(paste("Temperature:", morriston_day_temp, "°C"))

## University Hospital of Wales ##
uhow_day_temp <- tmax_jul.29_sf[uni_hosp_of_wales, ]

nearest_idx_uhow_day <- st_nearest_feature(uni_hosp_of_wales, tmax_jul.29_sf)
uhow_day_temp <- round(tmax_jul.29_sf[nearest_idx_uhow_day, ][["tmax_d29"]], digits = 2)
print(paste("Temperature:", uhow_day_temp, "°C"))


## The Grange Hospital ##
grange_day_temp <- tmax_jul.29_sf[grange, ]

nearest_idx_grange_day <- st_nearest_feature(grange, tmax_jul.29_sf)
grange_day_temp <- round(tmax_jul.29_sf[nearest_idx_grange_day, ][["tmax_d29"]], digits = 2)
print(paste("Temperature:", grange_day_temp, "°C"))


## Glan Clwyd Hospital ##
gch_day_temp <- tmax_jul.29_sf[glan_clwyd, ]

nearest_idx_gch_day <- st_nearest_feature(glan_clwyd, tmax_jul.29_sf)
gch_day_temp <- round(tmax_jul.29_sf[nearest_idx_gch_day, ][["tmax_d29"]], digits = 2)
print(paste("Temperature:", gch_day_temp, "°C"))


## Royal Glamorgan Hospital ##
r_glam_h_day_temp <- tmax_jul.29_sf[royal_glam, ]

nearest_idx_glam_day <- st_nearest_feature(royal_glam, tmax_jul.29_sf)
glam_day_temp <- round(tmax_jul.29_sf[nearest_idx_glam_day, ][["tmax_d29"]], digits = 2)
print(paste("Temperature:", glam_day_temp, "°C"))


##Glangwili General Hospital ##
ggh_day_temp <- tmax_jul.29_sf[glan_gen, ]

nearest_idx_ggh_day <- st_nearest_feature(glan_gen, tmax_jul.29_sf)
ggh_day_temp <- round(tmax_jul.29_sf[nearest_idx_ggh_day, ][["tmax_d29"]], digits = 2)
print(paste("Temperature:", ggh_day_temp, "°C"))








##### Extract July 2024 Average Temperature #####

## Morriston Hospital (Swansea Bay) ##

# Extract the temperature value at that location
morriston_mean_temp <- tmax_mean_sf[morriston, ]
morriston_sd_temp <- sd(tmax_july_sf[morriston, ])

# Display the temperature for day 29
nearest_idx_morriston_mean <- st_nearest_feature(morriston, tmax_mean_sf)
morriston_mean_temp <- round(tmax_mean_sf[nearest_idx_morriston_mean, ][["tmax_mean"]], digits = 2 )
print(paste("Temperature:", morriston_mean_temp, "°C"))

# mean and SD #
nearest_idx_morriston_gpkg <- st_nearest_feature(morriston, tmax_day_gpkg)
morriston_values <- as.numeric(st_drop_geometry(tmax_day_gpkg[nearest_idx_morriston_gpkg, tmax_gpkg_day_cols]))

sd(morriston_values)
mean(morriston_values)

## University Hospital of Wales (Cardiff and Vale) ##
uhow_mean_temp <- tmax_mean_sf[uni_hosp_of_wales, ]

nearest_idx_uhow_mean <- st_nearest_feature(uni_hosp_of_wales, tmax_mean_sf)
uhow_mean_temp <- round(tmax_mean_sf[nearest_idx_uhow_mean, ][["tmax_mean"]], digits = 2)
print(paste("Temperature:", uhow_mean_temp, "°C"))

# mean and SD # 
nearest_idx_uhow_gpkg <- st_nearest_feature(uni_hosp_of_wales, tmax_day_gpkg)
uhow_values <- as.numeric(st_drop_geometry(tmax_day_gpkg[nearest_idx_uhow_gpkg, tmax_gpkg_day_cols]))

sd(uhow_values)
mean(uhow_values)

## The Grange (Aneurin Bevan) ##

grange_mean_temp <- tmax_mean_sf[grange, ]

nearest_idx_grange_mean <- st_nearest_feature(grange, tmax_mean_sf)
grange_mean_temp <- round(tmax_mean_sf[nearest_idx_grange_mean, ][["tmax_mean"]], digits = 2)
print(paste("Temperature:", grange_mean_temp, "°C"))

# mean and SD #
nearest_idx_grange_gpkg <- st_nearest_feature(grange, tmax_day_gpkg)
grange_values <- as.numeric(st_drop_geometry(tmax_day_gpkg[nearest_idx_grange_gpkg, tmax_gpkg_day_cols]))

sd(grange_values)
mean(grange_values)

## Glan Clwyd Hospital (Betsi Cadwaladr) ##
gch_mean_temp <- tmax_mean_sf[glan_clwyd, ]

nearest_idx_gch_mean <- st_nearest_feature(glan_clwyd, tmax_mean_sf)
gch_mean_temp <- round(tmax_mean_sf[nearest_idx_gch_mean, ][["tmax_mean"]], digits = 2)
print(paste("Temperature:", gch_mean_temp, "°C"))

# mean and SD #
nearest_idx_gch_gpkg <- st_nearest_feature(glan_clwyd, tmax_day_gpkg)
gch_values <- as.numeric(st_drop_geometry(tmax_day_gpkg[nearest_idx_gch_gpkg, tmax_gpkg_day_cols]))

sd(gch_values)
mean(gch_values)

## Royal Glamorgan Hospital (Cwm Taf Morgannwg) ##
r_glam_h_mean_temp <- tmax_mean_sf[royal_glam, ]

nearest_idx_glam_mean <- st_nearest_feature(royal_glam, tmax_mean_sf)
glam_mean_temp <- round(tmax_mean_sf[nearest_idx_glam_mean, ][["tmax_mean"]], digits = 2)
print(paste("Temperature:", glam_mean_temp, "°C"))

# mean and SD #
nearest_idx_glam_gpkg <- st_nearest_feature(royal_glam, tmax_day_gpkg)
glam_values <- as.numeric(st_drop_geometry(tmax_day_gpkg[nearest_idx_glam_gpkg, tmax_gpkg_day_cols]))

sd(glam_values)
mean(glam_values)

## Glangwili General Hospital (Hywel Dda) ##
ggh_mean_temp <- tmax_mean_sf[glan_gen, ]

nearest_idx_ggh_mean <- st_nearest_feature(glan_gen, tmax_mean_sf)
ggh_mean_temp <- round(tmax_mean_sf[nearest_idx_ggh_mean, ][["tmax_mean"]], digits = 2)
print(paste("Temperature:", ggh_mean_temp, "°C"))

# mean and SD #
nearest_idx_ggh_gpkg <- st_nearest_feature(glan_gen, tmax_day_gpkg)
ggh_values <- as.numeric(st_drop_geometry(tmax_day_gpkg[nearest_idx_ggh_gpkg, tmax_gpkg_day_cols]))

sd(ggh_values)
mean(ggh_values)


