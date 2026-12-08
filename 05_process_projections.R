## =========================================================================
## 05_process_projections.R
## CMIP6 projections (Copernicus Atlas): maps of the three horizons and the
## annual regional series of the models.
##
## Input : <PROJ_DIR>/<term>/<ssp>_TROPIC_CMIP6-MeanSST/map.nc
##         <PROJ_DIR>/long_term/<ssp>_TROPIC_sst-CMIP6_timeseries.csv
## Output: intermediate/Projection_tables.rds   (list by horizon, see combine_scenarios())
##         tables/Projection_netcdf_metadata.txt
##         tables/Projection_series_ensemble.csv
##         tables/Projection_series_excluded_model_years.csv
##         tables/Projection_maps_regional_means.csv
## TA uses the same function as the historical record (NA outside 20.5-30.5 degC).
## =========================================================================
if (!exists("PIPELINE_READY")) { source("00_config.R"); source("01_functions.R") }
log_msg("STEP 05 - projections")

# ---- 1. Horizons with all three scenario maps available ------------------------
available <- TERMS[vapply(TERMS, function(tm) all(file.exists(vapply(SCENARIOS, function(s) proj_map_file(tm, s), character(1)))), logical(1))]
if (length(setdiff(TERMS, available)) > 0) {
  warning("Map files missing for: ", paste(setdiff(TERMS, available), collapse = ", "))
}
if (length(available) == 0) stop("No projection maps found in ", PROJ_DIR, call. = FALSE)

# ---- 2. NetCDF structure and grid of the first file ----------------------------------
first_file <- proj_map_file(available[1], SCENARIOS[1])
nc <- nc_open(first_file)
lon <- ncvar_get(nc, PROJ_VARS$lon); lat <- ncvar_get(nc, PROJ_VARS$lat)
meta <- c(paste("File:", first_file), "", capture.output(print(nc)), "",
          "=== Grid ===",
          paste0("Longitude: ", length(lon), " values, ", min(lon), " to ", max(lon)),
          paste0("Latitude:  ", length(lat), " values, ", min(lat), " to ", max(lat)),
          paste0("Resolution (deg): ", abs(diff(lon)[1]), " x ", abs(diff(lat)[1])),
          paste0("SST units: ", ncatt_get(nc, PROJ_VARS$sst, "units")$value))
nc_close(nc)
save_text(meta, "Projection_netcdf_metadata.txt", "Structure, grid and units of a projection NetCDF (first file found)")

# ---- 3. Maps: one table per horizon -------------------------------------------------------
proj_tables <- cached_rds("Projection_tables.rds", function() {
  setNames(lapply(available, function(tm) {
    log_msg("Loading maps of ", tm)
    combine_scenarios(load_term_maps(tm))
  }), available)
})

# Plain (unweighted) means over the cells, as the historical regional means.
# pct_cells_SST_outside_range = share of cells whose time-mean SST is outside the TA curve
# range (20.5-30.5 degC), i.e. the cells whose TA is undefined with TA_OUT_OF_RANGE = "NA".
# This column is used by 10_tables_and_report.R for the historical-vs-projections table.
region_means <- bind_rows(lapply(names(proj_tables), function(tm) {
  w <- proj_tables[[tm]]
  bind_rows(lapply(SCENARIOS, function(s) {
    sst <- w[[paste0("sst_", s)]]
    ta  <- w[[paste0("TA_",  s)]]
    data.frame(term = tm, scenario = SSP_LABELS[[s]], n_cells = nrow(w),
               SST_mean = mean(sst),
               TA_mean  = mean(ta, na.rm = TRUE),
               pct_cells_TA_undefined      = 100 * mean(is.na(ta)),
               pct_cells_SST_outside_range = 100 * mean(sst < min(TA_MIDS) | sst > max(TA_MIDS)))
  }))
}))
save_table(region_means, "Projection_maps_regional_means.csv",
           "Mean SST and TA over the Tropic cells of each projection map (horizon x scenario); % cells with TA undefined and % cells with SST outside 20.5-30.5 degC")

# ---- 4. CMIP6 annual series -------------------------------------------------------------------
series_models <- bind_rows(lapply(SCENARIOS, read_projection_series)) %>%
  mutate(TA = thermal_adequacy(SST))          # TA of each model-year BEFORE averaging (NA outside range)
saveRDS(series_models, file.path(INT_DIR, "Projection_series_models.rds"))

ensemble <- series_models %>%
  group_by(Year, Scenario) %>%
  summarise(n_models = n(), n_models_TA = sum(!is.na(TA)),
            SST_mean = mean(SST, na.rm = TRUE), SST_sd = sd(SST, na.rm = TRUE),
            TA_mean  = mean(TA,  na.rm = TRUE), TA_sd  = sd(TA,  na.rm = TRUE),
            .groups = "drop")
save_table(ensemble, "Projection_series_ensemble.csv",
           "CMIP6 ensemble per year and scenario: mean and SD across models of SST and TA (TA of each model first); n_models_TA = models with TA defined")

excluded <- series_models %>%
  filter(is.na(TA)) %>%
  count(Scenario, name = "model_years_excluded") %>%
  right_join(count(series_models, Scenario, name = "model_years_total"), by = "Scenario") %>%
  mutate(model_years_excluded = coalesce(model_years_excluded, 0L),
         pct_excluded = round(100 * model_years_excluded / model_years_total, 2))
save_table(excluded, "Projection_series_excluded_model_years.csv",
           "Model-years whose regional-mean SST is outside 20.5-30.5 degC (TA undefined, left out of the TA mean)")
log_msg("STEP 05 finished")