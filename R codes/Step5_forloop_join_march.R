library(sf)
library(dplyr)
library(ggplot2)
library(lubridate)
library(tidyverse)

##----------------------
## Lidar habitat folders
##----------------------
rm(list = setdiff(ls(), c("plot_models", "laser_grid_stakes", "res", "joined_df", "kde_results")))

base_dir_2 <- "C:/Users/PinedaMicaelaTonatsi/Documents/LiDAR Collab/New_2026_normalized/wetransfer_results_2026-02-06/March"

layering_dir_2  <- file.path(base_dir_2, "layering csv")
filling_dir_2   <- file.path(base_dir_2, "filling csv")
filling2_dir_2  <- file.path(base_dir_2, "filling2 csv")
canopy_dir_2    <- file.path(base_dir_2, "canopy cover csv")
roughness_dir_2 <- file.path(base_dir_2, "roughness csv")


# Empty list
lidar_corrected_march <- list()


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
  
  layering_file_2 <- file.path(
    layering_dir_2,
    paste0(
      plot_num,
      "_Subsampling_Remove Outliers_Normalize by Ground Points_Convert to ASCII.txt_xyLayering.csv"
    )
  )
  
  filling_file_2 <- file.path(
    filling_dir_2,
    paste0(
      plot_num,
      "_Subsampling_Remove Outliers_Normalize by Ground Points_Convert to ASCII.txt_xyFilling_layer1-10.csv"
    )
  )
  
  filling2_file_2 <- file.path(
    filling2_dir_2,
    paste0(
      plot_num,
      "_Subsampling_Remove Outliers_Normalize by Ground Points_Convert to ASCII.txt_xyFilling_layer11-20.csv"
    )
  )
  
  canopy_file_2 <- file.path(
    canopy_dir_2,
    paste0(
      plot_num,
      "_Subsampling_Remove Outliers_Normalize by Ground Points_Convert to ASCII.txt_xyCanopycover.csv"
    )
  )
  
  roughness_file_2 <- file.path(
    roughness_dir_2,
    paste0(
      plot_num,
      "_Subsampling_Remove Outliers_Normalize by Ground Points_Convert to ASCII.txt_xyRauigkeiten.csv"
    )
  )
  
  
  files_2 <- c(
    layering = layering_file_2,
    filling = filling_file_2,
    filling2 = filling2_file_2,
    canopycover = canopy_file_2,
    roughness = roughness_file_2
  )
  
  if (!all(file.exists(files_2))) {
    
    message(
      "  Missing file(s): ",
      paste(names(files_2)[!file.exists(files_2)], collapse = ", ")
    )
    
    next
  }
  
  
  ### --------------------------------------------------
  ### Read CSVs
  ### --------------------------------------------------
  
  layering <- read.csv(
    layering_file_2,
    sep = ";",
    dec = ","
  )
  
  filling <- read.csv(
    filling_file_2,
    sep = ",",
    dec = "."
  )
  
  filling2 <- read.csv2(
    filling2_file_2,
    sep = ",",
    dec = "."
  )
  
  canopycover <- read.csv(
    canopy_file_2,
    sep = ";",
    dec = ","
  )
  
  roughness <- read.csv(
    roughness_file_2,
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
  lidar_corrected_march[[plot_num]] <- datasets_corrected
  
}

###----------------------
#Data missing for 5.1 and 5.5 we already know this! Haven't been able to get this
###----------------------

lidar_corrected_wgs84_march <- lapply(
  lidar_corrected_march,
  function(plot) {
    
    lapply(
      plot,
      function(x) st_transform(x, 4326)
    )
    
  }
)

####------
##Now for combining all KDEs with Lidar csvs!!!
####------

successful_kdes <- names(res)[
  !sapply(res, function(x) {
    inherits(x, "try-error") || is.null(x)
  })
]

successful_ids <- names(res)[
  sapply(res, function(x) inherits(x, "UD"))
]

length(successful_ids)

res_ids <- joined_df %>%
  st_drop_geometry() %>%
  select(PITnum, plot_id_clean) %>%
  distinct()


res_success <- res_ids %>%
  filter(PITnum %in% successful_ids)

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
      !plots %in% names(lidar_corrected_wgs84_march) ~ "Plot missing LiDAR",
      TRUE ~ "Ready to process"
    )
  )

# Count individuals in each category
table(plot_check$status)

plot_check <- plot_check %>%
  mutate(PITnum = as.character(PITnum)) %>%
  left_join(
    joined_df %>%
      mutate(PITnum = as.character(PITnum)) %>%
      select(PITnum, SpeciesID),
    by = "PITnum"
  )

plot_check <- plot_check %>%
  filter(!is.na(SpeciesID))

# Select individuals with a valid KDE and matching LiDAR plot
ready_ids <- plot_check %>%
  filter(status == "Ready to process") %>%
  pull(PITnum) %>%
  as.character()

length(ready_ids)  # Should be 192

# Create result and error lists
kde_results_march <- list()
kde_errors_march <- list()

get_kde50 <- function(ud) {
  
  ud50 <- SpatialPolygonsDataFrame.UD(
    ud,
    level.UD = 0.50
  )
  
  ud50_sf <- st_as_sf(ud50)
  
  return(ud50_sf)
}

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
    lidar_layers <- lidar_corrected_wgs84_march[[plot_id]]
    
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
    
    kde_results_march[[pit]] <- list(
      plot_id = plot_id,
      species_id = plot_check %>%
        filter(PITnum == pit) %>%
        pull(SpeciesID),
      kde50 = ud50_common,
      lidar = lidar_kde50
    )
    
    message("  Successfully processed!")
    
  }, error = function(e) {
    
    kde_errors_march[[pit]] <<- conditionMessage(e)
    
    message("  Error: ", conditionMessage(e))
    
  })
}

###------------------------
###Success for 165 individuals!!!
###------------------------

length(kde_results_march)

length(kde_errors_march)

# Individuals that were successfully processed
names(kde_results_march)

# Individuals that encountered errors
kde_errors_march

pit <- names(kde_results_march)[1]

# Canopy cover
kde_results_march[[pit]]$lidar$canopycover

# Roughness
kde_results_march[[pit]]$lidar$roughness

# Layering
kde_results_march[[pit]]$lidar$layering

# Filling
kde_results[[pit]]$lidar$filling

# Filling2
kde_results_march[[pit]]$lidar$filling2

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
