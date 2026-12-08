## =========================================================================
## 06_colour_scales.R
## Colour scales shared by all figures, computed from the data actually used.
##   - Regions of the same group (REGION_GROUPS) share the historical scales.
##   - The Tropic mean SST/TA scale also covers ALL projection maps, so the same colour
##     means the same value in the historical and in the projected maps.
##   - Differences and trends use symmetric scales (white = 0).
##   - Projection differences (SST, TA) are symmetric across all horizons.
## Output: intermediate/colour_scales.rds, tables/Colour_scales_used.csv
## =========================================================================
if (!exists("PIPELINE_READY")) { source("00_config.R"); source("01_functions.R") }
log_msg("STEP 06 - colour scales")

datasets <- c(SpatialMean = "mean_data_all_years",
              SpatialIntraAnnualVariability = "mean_data_all_years",
              SpatialInterAnnualVariability = "mean_data_all_years",
              SpatialDiff = "difference",
              SpatialTrend = "slope")
symmetric_ds <- c("SpatialDiff", "SpatialTrend")

# Range of every historical dataset
ranges <- bind_rows(lapply(REGIONS, function(zona) bind_rows(lapply(ANALYSES, function(an) bind_rows(lapply(names(datasets), function(ds) {
  d <- read_csv(file.path(INT_DIR, paste0(zona, "_", an, "_", ds, ".csv")), show_col_types = FALSE)
  v <- d[[datasets[[ds]]]]
  v <- v[is.finite(v)]
  if (length(v) == 0) return(NULL)                  # nothing to scale (e.g. no trend pixels)
  data.frame(source = zona, group = REGION_GROUPS[[zona]], analysis = an, dataset = ds,
             min = min(v), max = max(v))
}))))))

# Add the projection maps to the mean-map scale of the projection group
proj_tables <- readRDS(file.path(INT_DIR, "Projection_tables.rds"))
col_values <- function(pattern) {
  unlist(lapply(proj_tables, function(w) unlist(select(w, matches(pattern, ignore.case = FALSE)), use.names = FALSE)), use.names = FALSE)
}
proj_ranges <- bind_rows(lapply(ANALYSES, function(an) {
  v <- col_values(if (an == "SST") "^sst_[0-9]" else "^TA_[0-9]")
  v <- v[is.finite(v)]
  if (length(v) == 0) return(NULL)
  data.frame(source = "Projections", group = REGION_GROUPS[[PROJECTION_REGION]], analysis = an,
             dataset = "SpatialMean", min = min(v), max = max(v))
}))
ranges <- bind_rows(ranges, proj_ranges)

scales_list <- list(hist = list(), proj = list())
for (g in unique(ranges$group)) for (an in ANALYSES) for (ds in names(datasets)) {
  r <- ranges[ranges$group == g & ranges$analysis == an & ranges$dataset == ds, ]
  if (nrow(r) == 0) next
  if (is.null(scales_list$hist[[g]]))       scales_list$hist[[g]] <- list()
  if (is.null(scales_list$hist[[g]][[an]])) scales_list$hist[[g]][[an]] <- list()
  scales_list$hist[[g]][[an]][[ds]] <- make_scale(min(r$min), max(r$max), symmetric = ds %in% symmetric_ds)
}
# Projection differences (symmetric around 0), over all horizons
sst_d <- col_values("^SST_diff_"); ta_d <- col_values("^TA_diff_")
scales_list$proj$sst_diff <- make_scale(0, max(abs(sst_d[is.finite(sst_d)]), 1e-6), symmetric = TRUE)
scales_list$proj$ta_diff  <- make_scale(0, max(abs(ta_d[is.finite(ta_d)]), 1e-6), symmetric = TRUE)

saveRDS(scales_list, file.path(INT_DIR, "colour_scales.rds"))
.scale_env$scales <- scales_list

# Table of the scales used (for the figure legends and the methods section)
flat <- list()
for (g in names(scales_list$hist)) for (an in names(scales_list$hist[[g]])) for (ds in names(scales_list$hist[[g]][[an]])) {
  sc <- scales_list$hist[[g]][[an]][[ds]]
  flat[[length(flat) + 1]] <- data.frame(group = g, analysis = an, dataset = ds,
                                         limit_min = sc$limits[1], limit_max = sc$limits[2],
                                         breaks = paste(sc$breaks, collapse = " "))
}
for (nm in names(scales_list$proj)) {
  sc <- scales_list$proj[[nm]]
  flat[[length(flat) + 1]] <- data.frame(group = "Projections", analysis = nm, dataset = "difference between scenarios",
                                         limit_min = sc$limits[1], limit_max = sc$limits[2],
                                         breaks = paste(sc$breaks, collapse = " "))
}
save_table(bind_rows(flat), "Colour_scales_used.csv", "Limits and breaks of every colour scale used in the figures")
log_msg("STEP 06 finished")
