library(ctmm)
library(sf)
library(tidyverse)
library(terra)

rm(list = setdiff(ls(), c("joined_df", "xy_utm", "ctmm_dat", "crs_utm", "ind_rows", "sigma", "tmpl_for")))

## Just need joined_df
load("creating_mcps.RData")        

###Clean joined_df
xy_all <- st_coordinates(joined_df$geometry)
ts_all <- ymd_hm(paste0(as.character(joined_df$Date), " ",
                        ifelse(joined_df$Check == "AM", "6:00", "18:00")))

keep <- !is.na(xy_all[, 1]) & !is.na(xy_all[, 2]) &
  !is.na(joined_df$PITnum) & !is.na(ts_all)

joined_df <- joined_df[keep, ]

###Projection (EPSG:25832)

xy_utm <- st_coordinates(joined_df$geometry)                     
xy     <- joined_df$geometry |> st_transform(4326) |> st_coordinates()

ctmm_dat <- data.frame(
  individual.local.identifier = joined_df$PITnum,
  timestamp = ymd_hm(paste0(as.character(joined_df$Date), " ",
                            ifelse(joined_df$Check == "AM", "6:00", "18:00"))),
  lon = xy[, 1],
  lat = xy[, 2]
)

### DO NOT use st_crs(joined_df), which gives NA
crs_utm  <- st_crs(joined_df$geometry)      
ind_rows <- split(seq_len(nrow(ctmm_dat)), ctmm_dat$individual.local.identifier)

# These three must match
nrow(joined_df); nrow(xy_utm); nrow(ctmm_dat)

###--------------------------------
##Begin loop
###--------------------------------
# SD of the bivariate normal jitter (m)
sigma <- 3 
# use 5 while testing
n_rep <- 100      

### Template grid around one individual's captures
tmpl_for <- function(rows, pad = 100, res = 1) {
  p <- xy_utm[rows, , drop = FALSE]
  rast(xmin = min(p[, 1]) - pad, xmax = max(p[, 1]) + pad,
       ymin = min(p[, 2]) - pad, ymax = max(p[, 2]) + pad,
       resolution = res, crs = "EPSG:25832")
}

### Jittered UD 
one_ud <- function(rows, tmpl) {
  jit <- xy_utm[rows, , drop = FALSE] +
    matrix(rnorm(2 * length(rows), 0, sigma), ncol = 2)
  ll <- st_as_sf(as.data.frame(jit), coords = c(1, 2), crs = crs_utm) |>
    st_transform(4326) |> st_coordinates()
  
  d <- ctmm_dat[rows, ]
  d$lon <- ll[, 1]
  d$lat <- ll[, 2]
  ##create telem object
  x <- as.telemetry(d)
  uere(x) <- 1
  FIT <- ctmm.select(x, ctmm.guess(x, CTMM = ctmm(error = TRUE), interactive = FALSE))
  ud  <- akde(x, FIT)
  
  r <- rast(raster::raster(ud, DF = "PMF"))
  r <- project(r, tmpl, method = "bilinear")
  r[is.na(r)] <- 0
  s <- global(r, "sum")[[1]]
  if (s == 0) stop("empty UD after projecting")
  r / s
}

### n_rep jittered UDs for one individual-summed
run_ind <- function(rows, n_rep = 100) {
  tm <- tmpl_for(rows)
  runs <- vector("list", n_rep)
  for (i in seq_len(n_rep)) {
    runs[[i]] <- tryCatch(suppressMessages(one_ud(rows, tm)), error = function(e) e)
  }
  ok <- !sapply(runs, inherits, "error")
  if (!any(ok)) stop("all runs failed: ", conditionMessage(runs[[1]]))
  runs  <- runs[ok]
  total <- Reduce(`+`, runs)
  list(n_ok       = length(runs),
       sum_ud     = total,
       overall_ud = total / global(total, "sum")[[1]])
}

###Plot the first individual  

system.time(u1 <- run_ind(ind_rows[[1]], n_rep = n_rep))
u1$n_ok
plot(u1$overall_ud)
points(xy_utm[ind_rows[[1]], , drop = FALSE])

##--------------------------------
##Check for timing
##--------------------------------

rows <- ind_rows[[1]]
tm   <- tmpl_for(rows)

tm_it <- function(label, expr) {
  t <- system.time(val <- expr)[["elapsed"]]
  cat(sprintf("%-28s %7.2f s\n", label, t))
  invisible(val)
}

### Every step of ONE jittered 
jit <- xy_utm[rows, , drop = FALSE] +
  matrix(rnorm(2 * length(rows), 0, sigma), ncol = 2)

ll <- tm_it("jitter + transform", {
  st_as_sf(as.data.frame(jit), coords = c(1, 2), crs = crs_utm) |>
    st_transform(4326) |> st_coordinates()
})

d <- ctmm_dat[rows, ]; d$lon <- ll[, 1]; d$lat <- ll[, 2]

x     <- tm_it("as.telemetry", suppressMessages({ x <- as.telemetry(d); uere(x) <- 1; x }))
GUESS <- tm_it("ctmm.guess",   suppressMessages(ctmm.guess(x, CTMM = ctmm(error = TRUE), interactive = FALSE)))
FIT   <- tm_it("ctmm.select",  suppressMessages(ctmm.select(x, GUESS, trace = FALSE)))
ud    <- tm_it("akde",         suppressMessages(akde(x, FIT)))
r     <- tm_it("raster(ud, PMF)", rast(raster::raster(ud, DF = "PMF")))
r2    <- tm_it("project to template", project(r, tm, method = "bilinear"))

### Alternative: reuse FIT from step above on a new jitter
jit2 <- xy_utm[rows, , drop = FALSE] +
  matrix(rnorm(2 * length(rows), 0, sigma), ncol = 2)
ll2  <- st_as_sf(as.data.frame(jit2), coords = c(1, 2), crs = crs_utm) |>
  st_transform(4326) |> st_coordinates()
d2 <- ctmm_dat[rows, ]; d2$lon <- ll2[, 1]; d2$lat <- ll2[, 2]
x2 <- suppressMessages(as.telemetry(d2)); uere(x2) <- 1

ud2 <- tm_it("akde with reused FIT", suppressMessages(akde(x2, FIT)))

### Model fit
summary(FIT)$name
### Number of captures for this animal
length(rows)   

###------------------------
##Start here
###------------------------

library(parallel)

n_rep   <- 100
# one .rds per individual saved here
out_dir <- "ud_checkpoints_exact"           
dir.create(out_dir, showWarnings = FALSE)

### One jittered UD: re-fits the model every time
one_ud_exact <- function(rows, tmpl) {
  jit <- xy_utm[rows, , drop = FALSE] +
    matrix(rnorm(2 * length(rows), 0, sigma), ncol = 2)
  ll <- st_as_sf(as.data.frame(jit), coords = c(1, 2), crs = crs_utm) |>
    st_transform(4326) |> st_coordinates()
  
  d <- ctmm_dat[rows, ]; d$lon <- ll[, 1]; d$lat <- ll[, 2]
  x <- as.telemetry(d); uere(x) <- 1
  FIT <- ctmm.select(x, ctmm.guess(x, CTMM = ctmm(error = TRUE), interactive = FALSE),
                     trace = FALSE)
  ud <- akde(x, FIT)
  
  r <- rast(raster::raster(ud, DF = "PMF"))
  r <- project(r, tmpl, method = "bilinear")
  r[is.na(r)] <- 0
  s <- global(r, "sum")[[1]]
  if (s == 0) stop("empty UD after projecting")
  r / s
}

### One individual: 100 runs, sum, save
run_ind_exact <- function(id, n_rep = 100) {
  f <- file.path(out_dir, paste0(id, ".rds"))
  if (file.exists(f)) return("skipped (already done)")
## reproducible per individual
  set.seed(match(id, names(ind_rows)))      
  rows <- ind_rows[[id]]
  tm   <- tmpl_for(rows)
  t0   <- Sys.time()
  ##For fails so code will keep running if one indiv fails
  res <- tryCatch({
    runs <- lapply(seq_len(n_rep), function(i)
      tryCatch(suppressMessages(one_ud_exact(rows, tm)), error = function(e) e))
    ok <- !sapply(runs, inherits, "error")
    if (!any(ok)) stop("all runs failed: ", conditionMessage(runs[[1]]))
    total <- Reduce(`+`, runs[ok])
    ##out list to save
    out <- list(id = id, n_events = length(rows), n_ok = sum(ok), n_rep = n_rep,
                minutes = as.numeric(difftime(Sys.time(), t0, units = "mins")),
                sum_ud = wrap(total),
                overall_ud = wrap(total / global(total, "sum")[[1]]))
    tmp <- paste0(f, ".tmp")                
    saveRDS(out, tmp); file.rename(tmp, f)
    sprintf("done, %d/%d ok, %.1f min", out$n_ok, n_rep, out$minutes)
  }, error = function(e) {
    writeLines(conditionMessage(e), file.path(out_dir, paste0(id, ".FAILED.txt")))
    paste("FAILED:", conditionMessage(e))
  })
  res
}

### Test 2 individuals first, 3 runs each
out_dir_real <- out_dir
out_dir <- "ud_checkpoints_test"; dir.create(out_dir, showWarnings = FALSE)
for (id in names(ind_rows)[1:2]) print(run_ind_exact(id, n_rep = 3))
list.files(out_dir)
out_dir <- out_dir_real      

### Real run
### Leave 2 cores free so laptop doesn't crash
n_workers <- max(1, detectCores() - 2)       
cl <- makeCluster(n_workers)
clusterEvalQ(cl, { library(ctmm); library(sf); library(terra) })
clusterExport(cl, c("one_ud_exact", "run_ind_exact", "tmpl_for", "ind_rows",
                    "xy_utm", "ctmm_dat", "crs_utm", "sigma", "out_dir"))

status <- parLapplyLB(cl, names(ind_rows), run_ind_exact, n_rep = n_rep)
stopCluster(cl)

##-------------------------------------
###Finished! Let's check what happened
##-------------------------------------

files  <- list.files("ud_checkpoints_exact", pattern = "\\.rds$", full.names = TRUE)
failed <- list.files("ud_checkpoints_exact", pattern = "FAILED")

# finished, expected, failed
length(files); length(ind_rows); length(failed)  

uds <- lapply(files, readRDS)
names(uds) <- sapply(uds, `[[`, "id")

summ <- data.frame(
  id       = names(uds),
  n_events = sapply(uds, `[[`, "n_events"),
  n_ok     = sapply(uds, `[[`, "n_ok"),
  minutes  = sapply(uds, `[[`, "minutes")
)
summary(summ)
### Failed individuals 
table(summ$n_ok < 100)  
     

##Check one
ud1 <- unwrap(uds[[1]]$overall_ud)
plot(ud1)

# should be 1
global(ud1, "sum")   

###Check more
### Individuals with 2 or more captures

table(summ$n_events) 

### Individuals with 6 or more captures
summ[summ$n_events >= 6, ]              

### the animal with the most captures
id <- summ$id[summ$n_events == max(summ$n_events)][1]

### select by ID 
ud_big <- unwrap(uds[[id]]$overall_ud)                   
plot(ud_big)

# Add its capture points
points(xy_utm[ind_rows[[id]], , drop = FALSE])  

##----------------------------
# add the plot to each animal's entry in the list
##----------------------------


plot_col <- "plot_id_clean"    

id_plot <- joined_df |>
  st_drop_geometry() |>
  mutate(id = as.character(PITnum), plot = .data[[plot_col]]) |>
  distinct(id, plot)

# Individuals recorded in more than one plot
id_plot |> count(id) |> filter(n > 1)


# lookup: ID -> plot
plot_lookup <- setNames(id_plot$plot, id_plot$id)


uds <- Map(function(u, id) {
  u$plot <- unname(plot_lookup[id])
  u
}, uds, names(uds))

# checks
# Individuals per plot
sapply(uds, `[[`, "plot") |> table(useNA = "ifany")
# should be 0
sum(is.na(sapply(uds, `[[`, "plot"))) 
# quick look at one
uds[[1]]$plot                                          
# re-save with plots included
saveRDS(uds, "all_summed_uds.rds")                     
