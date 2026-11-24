library(sf)
library(dplyr)
library(ggplot2)
library(lubridate)
library(tidyverse)

rm(list = setdiff(ls(), c("plot_models", "laser_grid_stakes", "res", "joined_df")))

##----------------------
## Lidar habitat folders
##----------------------

base_dir <- "C:/Users/PinedaMicaelaTonatsi/Documents/LiDAR Collab/New_2026_normalized/wetransfer_results_2026-02-06/July"

layering_dir  <- file.path(base_dir, "layering csv")
filling_dir   <- file.path(base_dir, "filling csv")
filling2_dir  <- file.path(base_dir, "filling2 csv")
canopy_dir    <- file.path(base_dir, "canopy cover csv")
roughness_dir <- file.path(base_dir, "roughness csv")


# Empty list
lidar_corrected <- list()


# Loop through plots
for (plot_num in names(plot_models)) {
  
  message("Processing plot: ", plot_num)

  if (is.null(plot_models[[plot_num]])) {
    message("  No model found - skipping")
    next
  }
  
  ### --------------------------------------------------
  ### File names
  ### --------------------------------------------------
  
  layering_file <- file.path(
    layering_dir,
    paste0(
      plot_num,
      "_Subsampling_Remove Outliers_Normalize by Ground Points_Convert to ASCII.txt_xyLayering.csv"
    )
  )
  
  filling_file <- file.path(
    filling_dir,
    paste0(
      plot_num,
      "_Subsampling_Remove Outliers_Normalize by Ground Points_Convert to ASCII.txt_xyFilling_layer1-10.csv"
    )
  )
  
  filling2_file <- file.path(
    filling2_dir,
    paste0(
      plot_num,
      "_Subsampling_Remove Outliers_Normalize by Ground Points_Convert to ASCII.txt_xyFilling_layer11-20.csv"
    )
  )
  
  canopy_file <- file.path(
    canopy_dir,
    paste0(
      plot_num,
      "_Subsampling_Remove Outliers_Normalize by Ground Points_Convert to ASCII.txt_xyCanopycover.csv"
    )
  )
  
  roughness_file <- file.path(
    roughness_dir,
    paste0(
      plot_num,
      "_Subsampling_Remove Outliers_Normalize by Ground Points_Convert to ASCII.txt_xyRauigkeiten.csv"
    )
  )
  
  
  files <- c(
    layering = layering_file,
    filling = filling_file,
    filling2 = filling2_file,
    canopycover = canopy_file,
    roughness = roughness_file
  )
  
  if (!all(file.exists(files))) {
    
    message(
      "  Missing file(s): ",
      paste(names(files)[!file.exists(files)], collapse = ", ")
    )
    
    next
  }
  
  
  ### --------------------------------------------------
  ### Read CSVs
  ### --------------------------------------------------
  
  layering <- read.csv(
    layering_file,
    sep = ";",
    dec = ","
  )
  
  filling <- read.csv(
    filling_file,
    sep = ",",
    dec = "."
  )
  
  filling2 <- read.csv2(
    filling2_file,
    sep = ",",
    dec = "."
  )
  
  canopycover <- read.csv(
    canopy_file,
    sep = ";",
    dec = ","
  )
  
  roughness <- read.csv(
    roughness_file,
    sep = ";",
    dec = ","
  )
  
  
  ### --------------------------------------------------
  # Predict corrected UTM coordinates
  ### --------------------------------------------------
  
  datasets <- list(
    layering = layering,
    filling = filling,
    filling2 = filling2,
    canopycover = canopycover,
    roughness = roughness
  )
  
  
  datasets_corrected <- lapply(datasets, function(dat) {
    
    dat$UTM_X <- predict(
      plot_models[[plot_num]]$fit_x,
      newdata = dat
    )
    
    dat$UTM_Y <- predict(
      plot_models[[plot_num]]$fit_y,
      newdata = dat
    )
    
    # Convert to sf
    dat_sf <- st_as_sf(
      dat,
      coords = c("UTM_X", "UTM_Y"),
      crs = 25832,
      remove = FALSE
    )
    
    return(dat_sf)
  })
  
  ##----------------------------------------
  # Store results lat/lon stored as geometry
  ##-----------------------------------------
  lidar_corrected[[plot_num]] <- datasets_corrected
  
}

lidar_corrected_wgs84 <- lapply(
  lidar_corrected,
  function(plot) {
    
    lapply(
      plot,
      function(x) st_transform(x, 4326)
    )
    
  }
)

###-----------------------------
##Why are 4.2/4.4 not in the lidar_corrected_wgs84?
###-----------------------------
for (dir in list(
  layering = layering_dir,
  filling = filling_dir,
  filling2 = filling2_dir,
  canopy = canopy_dir,
  roughness = roughness_dir
)) {
  cat("\n---", names(dir), "---\n")
  print(list.files(dir, pattern = "^4\\.[24]", full.names = FALSE))
}

"4.2" %in% names(plot_models)
"4.4" %in% names(plot_models)

names(plot_models)[grepl("^4\\.[24]", names(plot_models))]

grep("4\\.[24]", names(plot_models), value = TRUE)

###----------------------------------------
##Its not in the plot_models which is not in the laser_grid.rda
###----------------------------------------

####----------------------------------
##Adding plot ID and species back into the UD
#####---------------------------------

joined_df <- joined_df %>%
  mutate(PITnum = format(PITnum, scientific = FALSE, trim = TRUE))

res[["900200000718590"]][["900200000718590"]]@info

for (id in names(res)) {
  
  # Only process nested ctmm objects
  if (!is.list(res[[id]])) next
  if (!id %in% names(res[[id]])) next
  if (!inherits(res[[id]][[id]], "ctmm")) next
  
  # Find matching plot
  plot_id <- pit_plot_lookup_clean$plot_id[pit_plot_lookup_clean$PITnum == id]
  
  if (length(plot_id) == 1) {
    res[[id]][[id]]@info$plot_id <- plot_id
  }
}

res[["900200000718590"]][["900200000718590"]]@info$plot_id

#####--------------------------------------
##for the forloop
####---------------------------------------

res[[somethingtoloopthroughPITs]]@info$plot_id

for (id in names(res)) {
  
  if (!is.list(res[[id]])) next
  if (!id %in% names(res[[id]])) next
  if (!inherits(res[[id]][[id]], "ctmm")) next
  
  cat(
    id, "->",
    res[[id]][[id]]@info$plot_id,
    "\n"
  )
}

successful_ids <- names(res)[!sapply(areas, is, "try-error")]

length(successful_ids)

head(successful_ids)

res_success <- res_ids %>%
  filter(PITnum %in% successful_ids)

View(res_success)

sum(is.na(res_success$plot_id))


####-------------------------
##Testing one
####-------------------------

pit <- ud_ids[55]

plot_id <- res_success %>%
  filter(PITnum == pit) %>%
  pull(plot_id_clean) %>%
  unique()

# Extract canopy layer in UTM
canopy <- lidar_corrected_wgs84[[as.character(plot_id)]]$canopycover

# Check CRS
st_crs(canopy)

ud <- res[[as.character(pit)]]

ud50 <- SpatialPolygonsDataFrame.UD(
  ud,
  level.UD = 0.50
)

ud50_sf <- st_as_sf(ud50)

st_crs(ud50_sf)

canopy_kde50 <- st_filter(
  canopy,
  ud50_sf
)

st_crs(canopy)
st_crs(ud50_sf)
st_bbox(canopy)
st_bbox(ud50_sf)

st_geometry_type(canopy)
st_geometry_type(ud50_sf)

st_crs(canopy)$epsg
st_crs(ud50_sf)$epsg

ud50_wgs84 <- st_transform(ud50_sf, 4326)

st_crs(ud50_wgs84)
st_bbox(ud50_wgs84)

# Previously successful individual
ud_working <- res[["900200000718873"]]

ud95_working <- SpatialPolygonsDataFrame.UD(
  ud_working,
  level.UD = 0.95
)

ud95_working_sf <- st_as_sf(ud95_working)

st_crs(ud95_working_sf)
st_bbox(ud95_working_sf)

st_crs(ud50_sf)
st_bbox(ud50_sf)

ud50_wgs84 <- st_transform(ud50_sf, 4326)

canopy_kde50 <- st_filter(
  canopy,
  ud50_wgs84
)

# Canopy layer
canopy_utm <- st_transform(canopy, 25832)

# Individual KDE
ud50_utm <- st_transform(ud50_sf, 25832)

# Extract canopy points within KDE
canopy_kde50 <- st_filter(
  canopy_utm,
  ud50_utm
)

##-----------------
#Visualize data
##-----------------

# Close any open graphics devices
graphics.off()

# Recreate the plot
p <- ggplot() +
  geom_sf(data = canopy_utm, color = "grey70", size = 0.5) +
  geom_sf(data = ud50_utm, fill = "red", color = "darkred",
          alpha = 0.25, linewidth = 0.8) +
  geom_sf(data = canopy_kde50, color = "blue", size = 0.8) +
  labs(
    title = paste("50% KDE and canopy cover -", pit),
    subtitle = "Blue points = canopy observations within the KDE",
    x = "UTM Easting (m)",
    y = "UTM Northing (m)"
  ) +
  theme_minimal()

print(p)

####------
##Now for all!!!
####------


# Create an empty list
kde_results <- list()

# Loop through all individuals
for (pit in names(res)) {
  
  message("Processing individual: ", pit)
  
  # Skip unsuccessful KDEs
  if (inherits(res[[pit]], "try-error") || is.null(res[[pit]])) {
    message("  Skipping: unsuccessful KDE")
    next
  }
  
  # Identify the individual's plot
  plot_ids <- ud_file_lookup %>%
    filter(as.character(ud_name) == pit) %>%
    pull(file_id) %>%
    as.character() %>%
    unique() %>%
    na.omit()
  
  if (length(plot_ids) != 1) {
    message("  Skipping: no unique plot ID")
    next
  }
  
  plot_id <- plot_ids[1]
  
  # Check plot availability
  if (!plot_id %in% names(lidar_corrected_wgs84)) {
    message("  Skipping: plot not found")
    next
  }
  
  # Extract all LiDAR layers for the plot
  lidar_layers <- lidar_corrected_wgs84[[plot_id]]
  
  # Extract the 50% KDE
  ud50 <- tryCatch(
    get_kde50(res[[pit]]),
    error = function(e) {
      message("  KDE extraction failed: ", e$message)
      NULL
    }
  )
  
  if (is.null(ud50)) next
  
  # Transform KDE to the LiDAR CRS
  ud50_utm <- st_transform(
    ud50,
    st_crs(lidar_layers$canopycover)
  )
  
  # Filter every LiDAR layer within the KDE
  lidar_kde50 <- lapply(lidar_layers, function(layer) {
    st_filter(layer, ud50_utm)
  })
  
  # Save results
  kde_results[[pit]] <- list(
    plot_id = plot_id,
    kde50 = ud50_utm,
    lidar = lidar_kde50
  )
  
  message("  Successfully processed!")
}


#####------------------------
##That didn't work, determining the error
#####------------------------

# What are the actual plot names in your LiDAR list?
names(lidar_corrected_wgs84)

# Check the plot assignments for the individuals being skipped
res_success %>%
  filter(PITnum %in% c(
    "900200000718590",
    "900200000718591",
    "900200000718611",
    "900200000718694"
  )) %>%
  select(PITnum, plot_id_clean) %>%
  distinct() %>%
  arrange(PITnum)

successful_kdes <- names(res)[
  !sapply(res, function(x) {
    inherits(x, "try-error") || is.null(x)
  })
]

# Create a table of plot assignments
plot_check <- res_success %>%
  mutate(
    PITnum = as.character(PITnum),
    plot_id_clean = trimws(as.character(plot_id_clean))
  ) %>%
  filter(PITnum %in% successful_kdes) %>%
  group_by(PITnum) %>%
  summarise(
    n_plots = n_distinct(plot_id_clean, na.rm = TRUE),
    plots = paste(unique(na.omit(plot_id_clean)), collapse = ", "),
    .groups = "drop"
  )

# Add individuals without plot assignments
plot_check <- data.frame(PITnum = successful_kdes) %>%
  left_join(plot_check, by = "PITnum") %>%
  mutate(
    n_plots = ifelse(is.na(n_plots), 0, n_plots),
    plots = ifelse(is.na(plots), "No plot assignment", plots)
  )

# Classify individuals
plot_check <- plot_check %>%
  mutate(
    status = case_when(
      n_plots == 0 ~ "No plot assignment",
      n_plots > 1 ~ "Multiple plots",
      !plots %in% names(lidar_corrected_wgs84) ~ "Plot missing LiDAR",
      TRUE ~ "Ready to process"
    )
  )

# Count individuals in each category
table(plot_check$status)


###-----------------------------------------------
## They are either have no plot assignment because no kde was created 
## They are in multiple plots, or the the liar data is missing 
##------------------------------------------------


##-------------------------------
###Try for loop again
##-------------------------------

###Adding in species-ID

plot_check <- plot_check %>%
  mutate(PITnum = as.character(PITnum)) %>%
  left_join(
    joined_df %>%
      mutate(PITnum = as.character(PITnum)) %>%
      select(PITnum, SpeciesID),
    by = "PITnum"
  )

## Remove duplicated rows
plot_check <- plot_check %>%
  filter(!is.na(SpeciesID))

# Select individuals with a valid KDE and matching LiDAR plot
ready_ids <- plot_check %>%
  filter(status == "Ready to process") %>%
  pull(PITnum) %>%
  as.character()

length(ready_ids)  # Should be 192

# Create result and error lists
kde_results <- list()
kde_errors <- list()

# Loop through ready individuals
for (pit in ready_ids) {
  
  message("\nProcessing individual: ", pit)
  
  tryCatch({
    
    # Get the individual's plot ID
    plot_id <- plot_check %>%
      filter(PITnum == pit) %>%
      pull(plots) %>%
      as.character()
    
    # Extract all LiDAR layers for that plot
    lidar_layers <- lidar_corrected_wgs84[[plot_id]]
    
    # Extract the individual's 50% KDE
    ud50 <- get_kde50(res[[pit]])
    
    # Repair KDE geometry if necessary
    ud50 <- st_make_valid(ud50)
    
    # Transform KDE to the LiDAR CRS
    ud50_common <- st_transform(
      ud50,
      st_crs(lidar_layers$canopycover)
    )
    
    # Extract all LiDAR layers within the KDE
    lidar_kde50 <- lapply(lidar_layers, function(layer) {
      
      st_filter(layer, ud50_common)
      
    })
    
    kde_results[[pit]] <- list(
      plot_id = plot_id,
      species_id = plot_check %>%
        filter(PITnum == pit) %>%
        pull(SpeciesID),
      kde50 = ud50_common,
      lidar = lidar_kde50
    )
    
    message("  Successfully processed!")
    
  }, error = function(e) {
    
    kde_errors[[pit]] <<- conditionMessage(e)
    
    message("  Error: ", conditionMessage(e))
    
  })
}

###------------------------
###Success for 186 individuals!!!
###------------------------

length(kde_results)

length(kde_errors)

# Individuals that were successfully processed
names(kde_results)

# Individuals that encountered errors
kde_errors

pit <- names(kde_results)[1]

# Canopy cover
kde_results[[pit]]$lidar$canopycover

# Roughness
kde_results[[pit]]$lidar$roughness

# Layering
kde_results[[pit]]$lidar$layering

# Filling
kde_results[[pit]]$lidar$filling

# Filling2
kde_results[[pit]]$lidar$filling2

lidar_counts <- do.call(rbind, lapply(names(kde_results), function(pit) {
  
  data.frame(
    PITnum = pit,
    plot_id = kde_results[[pit]]$plot_id,
    layer = names(kde_results[[pit]]$lidar),
    n_observations = sapply(
      kde_results[[pit]]$lidar,
      nrow
    )
  )
  
}))

head(lidar_counts)
