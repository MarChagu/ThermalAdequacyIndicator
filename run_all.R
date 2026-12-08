## =========================================================================
## run_all.R -- Runs the whole pipeline in order.
##   1. Set the working directory to this folder (setwd("path/to/R_pipeline")).
##   2. Edit 00_config.R (paths, options).
##   3. source("run_all.R")
## To run only some steps, define RUN_STEPS before sourcing, e.g.
##   RUN_STEPS <- c("07_figures_historical.R", "08_figures_projections.R")
## (each step can also be sourced alone: it loads the configuration itself).
## =========================================================================
source("00_config.R")
source("01_functions.R")

steps <- c("02_process_satellite.R", "03_trend_analysis.R", "04_combine_historical.R",
           "05_process_projections.R", "06_colour_scales.R", "07_figures_historical.R",
           "08_figures_projections.R", "09_figures_timeseries.R", "10_tables_and_report.R")
if (exists("RUN_STEPS")) steps <- RUN_STEPS

for (s in steps) {
  log_msg("==================== ", s)
  t0 <- Sys.time()
  tryCatch(source(s), error = function(e) {
    log_msg("FAILED in ", s, ": ", conditionMessage(e))
    stop("Pipeline stopped at ", s, ": ", conditionMessage(e), call. = FALSE)
  })
  log_msg(s, " finished in ", round(as.numeric(difftime(Sys.time(), t0, units = "mins")), 1), " min")
}
log_msg("PIPELINE COMPLETE. Output folder: ", RUN_DIR)
