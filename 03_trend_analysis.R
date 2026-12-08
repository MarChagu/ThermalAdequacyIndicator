## =========================================================================
## 03_trend_analysis.R
## Per-pixel linear trend (OLS of the annual value against year) of SST and TA.
##
## Input : intermediate/<region>_Spatial_<SST|TA>.rds
## Output: intermediate/<region>_<SST|TA>_SpatialTrend.csv  (lon, lat, slope, pvalue)
##         slope units: degC per year (SST) or TA units per year (TA)
## =========================================================================
if (!exists("PIPELINE_READY")) { source("00_config.R"); source("01_functions.R") }
suppressPackageStartupMessages({ library(foreach); library(doParallel) })
log_msg("STEP 03 - per-pixel trends (", N_CORES, " cores)")
sync_ta_mode()

value_field <- c(SST = "sst_anual", TA = "ta_anual")

for (zona in REGIONS) {
  for (analysis in ANALYSES) {
    out_csv <- paste0(zona, "_", analysis, "_SpatialTrend.csv")
    if (restore_intermediate(out_csv)) {
      log_msg(zona, " ", analysis, ": trend already available, skipping")
      next
    }
    log_msg("Trend: ", zona, " ", analysis)
    data_list <- readRDS(file.path(INT_DIR, paste0(zona, "_Spatial_", analysis, ".rds")))
    if (analysis == "TA") data_list <- ta_fields(data_list)     # annual TA for the TA_OUT_OF_RANGE setting
    trend_df  <- compute_trend(data_list, value_field[[analysis]])
    log_msg("  trend table: ", nrow(trend_df), " pixels; column classes: ",
            paste(names(trend_df), vapply(trend_df, function(x) class(x)[1], character(1)), sep = "=", collapse = ", "))
    write_csv_safe(trend_df, file.path(INT_DIR, out_csv))
    rm(data_list); gc()
  }
}
log_msg("STEP 03 finished")
