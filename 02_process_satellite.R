## =========================================================================
## 02_process_satellite.R
## Historical record: daily satellite SST -> annual SST and TA per grid cell.
##
## Input : <SAT_DIR>/*.nc  (one file per year, daily SST in Kelvin)
## Output: intermediate/<region>_Spatial_SST.rds, <region>_Spatial_TA.rds
##           (one list element per year: annual mean and within-year SD per cell)
##         tables/Satellite_files_used.csv
## TA is computed on every DAY. Per cell and year we save the sums and day counts of the daily
## TA (not just a mean), so the annual TA for both TA_OUT_OF_RANGE settings ("NA" / "zero")
## can be derived later without reading the files again. SST and TA come from a single pass.
## =========================================================================
if (!exists("PIPELINE_READY")) { source("00_config.R"); source("01_functions.R") }
log_msg("STEP 02 - satellite daily SST -> annual SST and TA per cell")
sync_ta_mode()

sat_files <- list_satellite_files()
files_df <- data.frame(
  file    = basename(sat_files),
  year    = as.numeric(gsub(".*_(\\d{4})-.*", "\\1", basename(sat_files))),
  product = sub("_.*", "", basename(sat_files))     # product prefix of the file name
)
save_table(files_df, "Satellite_files_used.csv",
           "NetCDF files of the historical record (one per year) and SST product (file-name prefix)")
log_msg(length(sat_files), " yearly files, ", min(files_df$year), "-", max(files_df$year))
if (length(unique(files_df$product)) > 1) {
  log_msg("NOTE: the record mixes SST products (", paste(unique(files_df$product), collapse = ", "),
          "). Check for a discontinuity at the change of product.")
}

for (zona in REGIONS) {
  p <- AREA_PARAMS[[zona]]
  f_sst <- paste0(zona, "_Spatial_SST.rds")
  f_ta  <- paste0(zona, "_Spatial_TA.rds")
  f_fmt <- paste0(zona, "_Spatial_TA.format.txt")     # marks TA results that store sums / day counts
  has_sums <- restore_intermediate(f_fmt)
  # Older TA results (annual means only) are valid for "NA" but not for "zero"
  if (restore_intermediate(f_sst) && restore_intermediate(f_ta) && (has_sums || TA_OUT_OF_RANGE == "NA")) {
    log_msg(zona, ": intermediate files already available, skipping")
    next
  }
  log_msg("Region ", zona, " (", p$subtitle, ")")
  res <- lapply(sat_files, process_satellite_year, p = p)
  ok  <- !vapply(res, is.null, logical(1))
  if (any(!ok)) warning(sum(!ok), " file(s) failed in ", zona, "; see run_log.txt")
  res <- res[ok]
  saveRDS(lapply(res, `[[`, "sst"), file.path(INT_DIR, f_sst))
  saveRDS(lapply(res, `[[`, "ta"),  file.path(INT_DIR, f_ta))
  writeLines("sums-v1", file.path(INT_DIR, f_fmt))
  rm(res); gc()
}
log_msg("STEP 02 finished")
