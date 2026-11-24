library(terra)
library(ggplot2)
library(sf)

##--------------------------------
#Lets try with one first
##--------------------------------

pit <- "900200000848282"

kde50 <- kde_results_march[[pit]]$kde50

est_index <- grepl("50% est", rownames(kde50))

kde50_est <- st_as_sf(kde50[est_index, ])

###-------------------------
#Coordinate system is a local Two Point Equidistant 
##(tpeqd) projection, in metres
#Transform the raster to UTM (EPSG:25832)
# KDE and LiDAR data in EPSG:25832
####------------------------
kde50_est <- st_transform(kde50_est, 25832)

# Get the original ctmm UD object
ud_object <- res[[pit]]

# Convert ctmm UD to RasterLayer
ud_raster <- raster::raster(ud_object)

# Convert RasterLayer to terra SpatRaster
ud_terra <- terra::rast(ud_raster)

# Project to UTM (EPSG:25832)
ud_utm <- terra::project(
  ud_terra,
  "EPSG:25832",
  method = "bilinear"
)

#Convert ctmm UD to RasterLayer
ud_raster <- raster::raster(ud_object)

# Convert RasterLayer to terra SpatRaster
ud_terra <- terra::rast(ud_raster)

# Project to UTM (EPSG:25832)
ud_utm <- terra::project(
  ud_terra,
  "EPSG:25832",
  method = "bilinear"
)

# Convert raster cells to points, retaining density values
ud_points <- terra::as.points(
  ud_utm,
  values = TRUE,
  na.rm = TRUE
)

# Convert to sf
ud_points_sf <- st_as_sf(ud_points)



ud_points_kde50 <- st_filter(
  ud_points_sf,
  kde50_est
)

nrow(ud_points_kde50)

ud_points_kde50 <- ud_points_kde50 %>%
  mutate(
    weight = layer,
    weight_normalized = weight / sum(weight, na.rm = TRUE)
  )

ggplot() +
  geom_sf(
    data = ud_points_kde50,
    aes(color = weight),
    size = 0.8
  ) +
  geom_sf(
    data = kde50_est,
    fill = NA,
    color = "red",
    linewidth = 1
  ) +
  scale_color_viridis_c(name = "UD density") +
  theme_minimal()

names(kde_results_march[[pit]]$lidar)

lapply(
  kde_results_march[[pit]]$lidar,
  function(x) {
    list(
      class = class(x),
      nrow = nrow(x),
      crs = st_crs(x)$epsg
    )
  }
)
# Convert the 50% KDE polygon to a terra vector
kde50_vect <- terra::vect(kde50_est)

# Make sure both objects have the same CRS
if (!terra::same.crs(ud_utm, kde50_vect)) {
  kde50_vect <- terra::project(
    kde50_vect,
    terra::crs(ud_utm)
  )
}

# Crop and mask the UD raster
ud_50 <- terra::crop(ud_utm, kde50_vect)
ud_50 <- terra::mask(ud_50, kde50_vect)

ud50_df <- as.data.frame(
  ud_50,
  xy = TRUE,
  na.rm = TRUE
)

##------------------------------
###Does this look right?
##------------------------------
ggplot() +
  geom_raster(
    data = ud50_df,
    aes(x = x, y = y, fill = layer)
  ) +
  geom_sf(
    data = kde50_est,
    fill = NA,
    color = "red",
    linewidth = 0.8
  ) +
  scale_fill_viridis_c(name = "UD density") +
  coord_sf(crs = st_crs(kde50_est)) +
  theme_minimal()


