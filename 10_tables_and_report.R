## =========================================================================
## 10_tables_and_report.R
## Final comparison tables, historical summary report, documentation and run info.
##
## Output: tables/Historical_summary_statistics.csv, Historical_summary_report.txt
##         tables/Comparison_Historical_vs_Projections_Tropic.csv
##         tables/TA_curve.csv
##         README.md (run folder), docs/*.md, session_info.txt
## =========================================================================
if (!exists("PIPELINE_READY")) { source("00_config.R"); source("01_functions.R") }
log_msg("STEP 10 - tables and report")

fin <- function(x) x[is.finite(x)]
rd  <- function(zona, an, ds) read_csv(file.path(INT_DIR, paste0(zona, "_", an, "_", ds, ".csv")), show_col_types = FALSE)

# ---- 1. Historical summary statistics (one row per region and analysis) ---------------------------
stats <- bind_rows(lapply(REGIONS, function(zona) bind_rows(lapply(ANALYSES, function(an) {
  series <- rd(zona, an, "TemporalMean+StandardDeviation")
  mean_m <- fin(rd(zona, an, "SpatialMean")$mean_data_all_years)
  intra  <- fin(rd(zona, an, "SpatialIntraAnnualVariability")$mean_data_all_years)
  inter  <- fin(rd(zona, an, "SpatialInterAnnualVariability")$mean_data_all_years)
  tr     <- rd(zona, an, "SpatialTrend")
  if (!"constant" %in% names(tr)) tr$constant <- FALSE
  tr     <- tr[!tr$constant, ]                    # constant series have no trend to test
  bind_cols(
    data.frame(region = zona, analysis = an, first_year = min(series$Year), last_year = max(series$Year),
               mean_of_annual_values = mean(series$data_Mean, na.rm = TRUE),
               mean_within_year_SD = mean(series$data_SD, na.rm = TRUE),
               map_min = min(mean_m), map_mean = mean(mean_m), map_max = max(mean_m),
               intra_map_mean = mean(intra), inter_map_mean = mean(inter),
               pct_pixels_trend_positive = 100 * mean(tr$slope > 0),
               pct_pixels_trend_significant = 100 * mean(tr$pvalue < 0.05, na.rm = TRUE)),
    trend_stats(series))
}))))
save_table(stats, "Historical_summary_statistics.csv",
           "Satellite record per region and analysis: means, map ranges, variability, regional trend (slope, CI, p, R2) and pixel trend shares")

rep_lines <- c("HISTORICAL SUMMARY REPORT", paste("Run:", RUN_DATE), strrep("=", 70), "")
for (i in seq_len(nrow(stats))) {
  s <- stats[i, ]; unit <- if (s$analysis == "SST") "degC" else "TA"
  rep_lines <- c(rep_lines,
                 sprintf("%s - %s (%d-%d)", s$region, s$analysis, s$first_year, s$last_year),
                 sprintf("  Mean of the annual regional values: %.4f %s (mean within-year SD %.4f)", s$mean_of_annual_values, unit, s$mean_within_year_SD),
                 sprintf("  Mean map: min %.4f, mean %.4f, max %.4f", s$map_min, s$map_mean, s$map_max),
                 sprintf("  Regional trend: %+.4f per decade (95%% CI %+.4f to %+.4f per year), p = %.4g, R2 = %.3f, n = %d years",
                         s$slope_per_decade, s$ci95_low, s$ci95_high, s$p_value, s$r_squared, s$n_years),
                 sprintf("  Pixels: %.1f%% with positive trend, %.1f%% with significant trend (p < 0.05)", s$pct_pixels_trend_positive, s$pct_pixels_trend_significant),
                 "")
}
save_text(rep_lines, "Historical_summary_report.txt", "Readable version of Historical_summary_statistics.csv")

# ---- 2. Historical vs projections (Tropic) -----------------------------------------------------------------
zona <- PROJECTION_REGION
h_sst <- rd(zona, "SST", "SpatialMean")$mean_data_all_years
h_ta  <- rd(zona, "TA",  "SpatialMean")$mean_data_all_years
# Year range of the Tropic historical series (do NOT rely on row order of `stats`)
tropic_years <- stats[stats$region == zona & stats$analysis == "SST", c("first_year", "last_year")]
hist_row <- data.frame(dataset = "Satellite (historical)",
                       period = paste(tropic_years$first_year, tropic_years$last_year, sep = "-"),
                       scenario = "Observed", SST_mean = mean(h_sst, na.rm = TRUE), TA_mean = mean(h_ta, na.rm = TRUE),
                       pct_cells_TA_undefined = 100 * mean(!is.finite(h_ta)),
                       pct_cells_SST_outside_range = NA_real_)

proj_maps <- read_csv(file.path(TAB_DIR, "Projection_maps_regional_means.csv"), show_col_types = FALSE)
# Backwards compatibility: an older Projection_maps_regional_means.csv (written before
# pct_cells_SST_outside_range was added by step 05) may not have this column.
if (!"pct_cells_SST_outside_range" %in% names(proj_maps)) {
  proj_maps$pct_cells_SST_outside_range <- NA_real_
  log_msg("NOTE: Projection_maps_regional_means.csv has no pct_cells_SST_outside_range column; ",
          "it will be NA. Re-run step 05 to compute it.")
}
proj_maps <- proj_maps %>%
  mutate(dataset = paste0("CMIP6 maps, ", gsub("_", " ", term)),
         period = vapply(term, function(t) paste(TERM_WINDOWS[[t]], collapse = "-"), character(1))) %>%
  select(dataset, period, scenario, SST_mean, TA_mean,
         pct_cells_TA_undefined, pct_cells_SST_outside_range, term)

series_means <- read_csv(file.path(TAB_DIR, "Projection_series_period_means.csv"), show_col_types = FALSE) %>%
  select(term, scenario, SST_series_mean = SST_mean, TA_series_mean = TA_mean)
comparison <- bind_rows(hist_row, left_join(proj_maps, series_means, by = c("term", "scenario"))) %>%
  mutate(dSST_vs_historical = SST_mean - hist_row$SST_mean[1],
         dTA_vs_historical  = TA_mean  - hist_row$TA_mean[1]) %>%
  select(-term)
save_table(comparison, "Comparison_Historical_vs_Projections_Tropic.csv",
           "Tropic: satellite mean vs CMIP6 map means per horizon and scenario (SST, TA, % cells with TA undefined, change vs historical); *_series_mean = same window from the CMIP6 series")

save_table(data.frame(setting = c("TA_OUT_OF_RANGE", "TA_NA_BLANK", "CUT_YEAR", "TERM_WINDOWS (assumed)", "FORCE_RECOMPUTE"),
                      value = c(TA_OUT_OF_RANGE, TA_NA_BLANK, CUT_YEAR,
                                paste(names(TERM_WINDOWS), vapply(TERM_WINDOWS, paste, character(1), collapse = "-"), collapse = "; "),
                                FORCE_RECOMPUTE)),
           "Run_settings.csv", "Settings of this run that change the results (TA out-of-range handling, cut year, horizon windows)")

write_run_settings()
register("table", "docs/Run_settings.md", "Every switch of 00_config.R (TA out-of-range handling, panels, palettes, reuse of intermediate files...) with its value and meaning")

save_table(data.frame(SST_mid_bin_degC = TA_MIDS, relative_density = TA_DENSITY), "TA_curve.csv",
           "Thermal adequacy curve (Reglero et al. 2014): bin mid-points and relative density")

# ---- 2b. Numeric summary of every map shown in the figures -------------------------------------------------
summ <- function(v) {
  v <- v[is.finite(v)]
  if (length(v) == 0) return(NULL)
  data.frame(n_cells = length(v), min = min(v),
             p5 = quantile(v, 0.05, names = FALSE), median = median(v),
             mean = mean(v), p95 = quantile(v, 0.95, names = FALSE),
             max = max(v), sd = sd(v))
}

# Historical maps (panels b-d): mean, intra/inter-annual variability, year-to-year difference, trend
hist_cols <- c(SpatialMean = "mean_data_all_years",
               SpatialIntraAnnualVariability = "mean_data_all_years",
               SpatialInterAnnualVariability = "mean_data_all_years",
               SpatialDiff = "difference", SpatialTrend = "slope")
hist_rows <- list()
for (zona_h in REGIONS) for (an in ANALYSES) for (ds in names(hist_cols)) {
  f <- file.path(INT_DIR, paste0(zona_h, "_", an, "_", ds, ".csv"))
  if (!file.exists(f)) next
  s <- summ(read_csv(f, show_col_types = FALSE)[[hist_cols[[ds]]]])
  if (!is.null(s)) hist_rows[[length(hist_rows) + 1]] <- cbind(data.frame(region = zona_h, analysis = an, map = ds), s)
}
save_table(bind_rows(hist_rows), "Maps_summary_historical.csv",
           "Min, percentiles, mean, max and SD of every historical map (per region, analysis and map type)")

# Projection maps: SST, TA and hotter-minus-cooler differences, per horizon
proj_tabs <- readRDS(file.path(INT_DIR, "Projection_tables.rds"))
proj_rows <- list()
for (term in names(proj_tabs)) {
  d <- proj_tabs[[term]]
  for (cn in grep("^(sst|TA|SST_diff|TA_diff)_", names(d), value = TRUE)) {
    s <- summ(d[[cn]])
    if (!is.null(s)) proj_rows[[length(proj_rows) + 1]] <- cbind(data.frame(term = term, variable = cn), s)
  }
}
save_table(bind_rows(proj_rows), "Maps_summary_projections.csv",
           "Min, percentiles, mean, max and SD of every projection map (SST, TA and hotter-minus-cooler differences) per horizon")

# ---- 3. Documentation, indices and run information ----------------------------------------------------------------
dedupe <- function(f) { if (file.exists(f)) { d <- read_csv(f, show_col_types = FALSE); write_csv(d[!duplicated(d$file, fromLast = TRUE), ], f) } }
dedupe(file.path(TAB_DIR, "Figure_index.csv")); dedupe(file.path(TAB_DIR, "Table_index.csv"))

# Look for the .md files in ./docs/ or, if there is no such folder, in the working directory
find_md <- function(f) { p <- file.path(c("docs", "."), f); p[file.exists(p)][1] }
for (f in c("FUNCTIONS.md", "FIGURES.md", "METHODS.md")) {
  src <- find_md(f)
  if (is.na(src)) warning(f, " not found in ./docs or ./ (working dir: ", getwd(), ")")
  else file.copy(src, file.path(DOC_DIR, f), overwrite = TRUE)
}
src <- find_md("README.md")
if (!is.na(src)) file.copy(src, file.path(RUN_DIR, "README.md"), overwrite = TRUE) else
  warning("README.md not found (working dir: ", getwd(), ")")

as_md_list <- function(f) { if (!file.exists(f)) return("(none)"); d <- read_csv(f, show_col_types = FALSE); paste0("- `", d$file, "`: ", d$description) }
pkgs <- c("ncdf4", "dplyr", "tidyr", "readr", "ggplot2", "patchwork", "scales", "maps")
info <- c("", "---", "", paste0("## Run information (", RUN_DATE, ")"), "",
          paste0("- R: ", R.version.string, " on ", R.version$platform),
          paste0("- Packages: ", paste0(pkgs, " ", vapply(pkgs, function(p) as.character(utils::packageVersion(p)), character(1)), collapse = ", ")),
          paste0("- TA outside 20.5-30.5 degC (TA_OUT_OF_RANGE): ", TA_OUT_OF_RANGE),
          paste0("- Satellite files: ", length(list_satellite_files()), " (see tables/Satellite_files_used.csv)"),
          paste0("- Horizons: ", paste(TERMS, collapse = ", "), "; scenarios: ", paste(SCENARIOS, collapse = ", "),
                 "; historical/projection cut: ", CUT_YEAR),
          paste0("- Font: ", FONT_FAMILY, " ", FONT_BASE, " pt; figure width ", FIG_WIDTH_FULL, " in (full) / ", FIG_WIDTH_HALF, " in (half); ", DPI, " dpi"),
          "", "### Figures produced", "", as_md_list(file.path(TAB_DIR, "Figure_index.csv")),
          "", "### Tables produced", "", as_md_list(file.path(TAB_DIR, "Table_index.csv")), "")
cat(paste(info, collapse = "\n"), file = file.path(RUN_DIR, "README.md"), append = TRUE)
writeLines(capture.output(sessionInfo()), file.path(RUN_DIR, "session_info.txt"))
log_msg("STEP 10 finished. Everything is in: ", RUN_DIR)