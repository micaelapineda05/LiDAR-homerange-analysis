library(sf)
library(terra)
library(tidyverse)
library(tidyterra)
library(ggnewscale)
library(patchwork)

### Individuals in plot 3.3
ids_new <- joined_df |>
  st_drop_geometry() |>
  filter(plot_id_clean == "3.3") |>
  pull(PITnum) |> as.character() |> unique()

ids_new <- intersect(ids_new, names(uds))
ids_new       

# Individuals in plot 3.3 joined_df vs. those with a saved UD
ids_joined <- joined_df |>
  st_drop_geometry() |>
  filter(plot_id_clean == "3.3") |>
  pull(PITnum) |> as.character() |> unique()

# Individuals in plot 3.3 joined_df
length(ids_joined) 
# Individuals that also have a UD
length(ids_new)
# in joined_df but no UD (failed or missing)
setdiff(ids_joined, names(uds))          

# runs that succeeded for the plot 3.3 
sapply(uds[ids_new], `[[`, "n_ok")
# captures per animal
sapply(uds[ids_new], `[[`, "n_events")   

miss <- c("900200000848279", "900200000848282")

### Individuals in both versions
ids_old  <- unique(ud95_ml$individual)
ids_both <- intersect(ids_old, names(uds))
# should print the 3 IDs above
ids_both                          

### 95 and 50 contours 
new95 <- map(ids_both, ud_contour, level = 0.95) |> bind_rows()
new50 <- map(ids_both, ud_contour, level = 0.50) |> bind_rows()

old95 <- ud95_ml |> filter(individual %in% ids_both)
old50 <- ud50_ml |> filter(individual %in% ids_both)

### Palette and shared view
pal_use <- pal[ids_both]

bb <- st_bbox(bind_rows(new95 |> select(individual),
                        old95 |> select(individual)))
xlim_use <- c(bb["xmin"] - 0.0003, bb["xmax"] + 0.0003)
ylim_use <- c(bb["ymin"] - 0.0003, bb["ymax"] + 0.0003)

# Side-by-side: old vs new 
p_old <- make_map(old95, old50, "Previous UDs")
p_new <- make_map(new95, new50, "New UDs")

p_old + p_new + plot_layout(guides = "collect")

## Add capture points, keeps EPSG:25832
pts <- joined_df |>
  filter(as.character(PITnum) %in% ids_both) |>
  st_as_sf() |>                  
  st_transform(4326) |>
  mutate(individual = as.character(PITnum))

p_new + geom_sf(data = pts, aes(colour = individual), shape = 21,
                fill = "white", size = 2.5, stroke = 1)

##Plot both
(p_old + p_new) + plot_layout(guides = "collect") &
  scale_x_continuous(n.breaks = 3) &
  theme(plot.title = element_text(size = 11))