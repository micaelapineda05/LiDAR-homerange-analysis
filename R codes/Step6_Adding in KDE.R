library(terra)
library(ggplot2)
library(sf)
library(lubridate)
library(plyr)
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


ud_object <- res[[pit]]


ud_raster <- raster::raster(ud_object)


ud_terra <- terra::rast(ud_raster)


ud_utm <- terra::project(
  ud_terra,
  "EPSG:25832",
  method = "bilinear"
)


ud_raster <- raster::raster(ud_object)

ud_terra <- terra::rast(ud_raster)

)
ud_utm <- terra::project(
  ud_terra,
  "EPSG:25832",
  method = "bilinear"
)


ud_points <- terra::as.points(
  ud_utm,
  values = TRUE,
  na.rm = TRUE
)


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

kde50_vect <- terra::vect(kde50_est)


if (!terra::same.crs(ud_utm, kde50_vect)) {
  kde50_vect <- terra::project(
    kde50_vect,
    terra::crs(ud_utm)
  )
}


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

###-----------------------------
### Something doesn't make sense about the values of the UD Density
###-----------------------------


global(ud_terra, range, na.rm = TRUE)


global(ud_utm, range, na.rm = TRUE)


summary(values(ud_terra))


summary(values(ud_utm))

plot(
  ud_terra,
  main = "Original ctmm UD"
)

plot(
  ud_utm,
  main = "Projected ctmm UD"
)


ud_object


str(ud_object)


slotNames(ud_object)


ud_raster

plot(
  ud_raster,
  main = "Raster converted from ctmm UD"
)


names(ud_object@.Data)


dim(ud_object@.Data[[9]])
dim(ud_object@.Data[[10]])


str(ud_object@.Data[[12]])


range(ud_object@.Data[[9]], na.rm = TRUE)
range(ud_object@.Data[[10]], na.rm = TRUE)

##----------------------
##used vaules from the wrong matrix
##---------------------


ud_raster <- raster::raster(
  ud_object,
  DF = "PDF"
)


ud_terra <- terra::rast(ud_raster)


terra::global(ud_terra, "range", na.rm = TRUE)
summary(terra::values(ud_terra))

plot(
  ud_terra,
  main = "ctmm utilization distribution (PDF)"
)

ud_utm <- terra::project(
  ud_terra,
  "EPSG:25832",
  method = "bilinear"
)


