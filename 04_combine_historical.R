## =========================================================================
## 04_combine_historical.R
## Historical record: temporal means, spatial means, variability and mean
## year-to-year difference, per region and analysis (SST, TA).
##
## Input : intermediate/<region>_Spatial_<SST|TA>.rds
## Output: intermediate/<region>_<analysis>_<Dataset>.csv for Dataset in
##           SpatialMean, SpatialIntraAnnualVariability, SpatialInterAnnualVariability,
##           SpatialDiff, TemporalMean+StandardDeviation
##         tables/Historical_<region>_<analysis>_annual_series.csv  (Year, data_Mean, data_SD)
##   data_Mean = mean over the cells of the annual mean
##   data_SD   = mean over the cells of the within-year (daily) SD  -> NOT a spread between models
## =========================================================================
if (!exists("PIPELINE_READY")) { source("00_config.R"); source("01_functions.R") }
log_msg("STEP 04 - historical spatial and temporal summaries")
sync_ta_mode()

for (zona in REGIONS) {
  for (analysis in ANALYSES) {
    log_msg("Combining: ", zona, " ", analysis)
    data <- readRDS(file.path(INT_DIR, paste0(zona, "_Spatial_", analysis, ".rds")))
    if (analysis == "TA") data <- ta_fields(data)               # annual TA for the TA_OUT_OF_RANGE setting
    res  <- combine_historical(data, analysis)
    for (ds in names(res)) {
      write_csv_safe(res[[ds]], file.path(INT_DIR, paste0(zona, "_", analysis, "_", ds, ".csv")))
    }
    save_table(res[["TemporalMean+StandardDeviation"]],
               paste0("Historical_", zona, "_", analysis, "_annual_series.csv"),
               paste0("Annual region-mean ", analysis, " of ", zona,
                      " (data_Mean) and mean within-year SD (data_SD), satellite record"))
    rm(data, res); gc()
  }
}
log_msg("STEP 04 finished")
