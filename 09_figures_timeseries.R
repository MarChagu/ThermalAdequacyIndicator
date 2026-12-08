## =========================================================================
## 09_figures_timeseries.R
## Regional time series of SST and TA: satellite record up to CUT_YEAR followed by the
## CMIP6 projections, plus the checks that quantify how comparable the two parts are.
##
## Input : intermediate/Tropic_<SST|TA>_TemporalMean+StandardDeviation.csv (historical)
##         tables/Projection_series_ensemble.csv                           (CMIP6)
## Output: figures/Timeseries_SST_TA_HistoricalAndProjections  (a SST, b TA)
##         figures/TA_Thermal_Suitability_Curve
##         figures/TA_Thermal_Suitability_Histogram
##         figures/TA_from_MeanSST_Projections
##         tables/TA_decline_start_year.csv
##         tables/Method_check_TA_historical.csv, Method_check_CMIP6_vs_satellite.csv,
##                Projection_series_period_means.csv
## =========================================================================
if (!exists("PIPELINE_READY")) { source("00_config.R"); source("01_functions.R") }
log_msg("STEP 09 - time series historical + projections")

zona <- PROJECTION_REGION
hist_sst <- read_csv(file.path(INT_DIR, paste0(zona, "_SST_TemporalMean+StandardDeviation.csv")), show_col_types = FALSE) %>% filter(Year <= CUT_YEAR)
hist_ta  <- read_csv(file.path(INT_DIR, paste0(zona, "_TA_TemporalMean+StandardDeviation.csv")),  show_col_types = FALSE) %>% filter(Year <= CUT_YEAR)
ensemble <- read_csv(file.path(TAB_DIR, "Projection_series_ensemble.csv"),
                     col_types = cols(Scenario = col_character(), .default = col_double()))
proj <- filter(ensemble, Year > CUT_YEAR)

# ---- 0. Year in which TA starts to decline (CMIP6 ensemble, one year per scenario) ---------------------
# Definition: year of the MAXIMUM of the centred 5-year mean of the ensemble TA (roll_mean5, so the first
# and last 2 projected years cannot be the peak). After that year the smoothed TA is lower.
# It is computed on the projections only, so the step at the cut (historical vs projected TA) cannot interfere.
decline <- bind_rows(lapply(split(proj, proj$Scenario), function(d) {
  d  <- d[order(d$Year), ]
  sm <- roll_mean5(d$TA_mean)
  ok <- is.finite(sm)
  if (!any(ok)) return(NULL)
  i  <- which.max(replace(sm, !ok, -Inf))
  data.frame(Scenario = d$Scenario[1], scenario = unname(SSP_LABELS[d$Scenario[1]]),
             decline_start_year = d$Year[i], TA_smoothed_peak = sm[i], TA_yearly_at_peak = d$TA_mean[i],
             first_valid_year = min(d$Year[ok]), last_valid_year = max(d$Year[ok]), stringsAsFactors = FALSE)
}))
ta_marks <- NULL
if (nrow(decline) > 0) {
  decline$note <- ifelse(decline$decline_start_year >= decline$last_valid_year,
                         "no decline detected: TA still rising at the end of the series",
                         ifelse(decline$decline_start_year <= decline$first_valid_year,
                                "peak at the start of the series: TA already declining", "ok"))
  save_table(decline, "TA_decline_start_year.csv",
             "Year in which the CMIP6 ensemble TA starts to decline per scenario (maximum of the centred 5-year mean of TA)")
  for (k in seq_len(nrow(decline))) log_msg(sprintf("TA starts to decline in %s: %d (%s)",
                                                    decline$scenario[k], decline$decline_start_year[k], decline$note[k]))
  # Marks drawn on panel b: dotted line from the bottom of the panel (x axis) up to the TA curve + year label
  y_lo   <- min(c(proj$TA_mean - proj$TA_sd, hist_ta$data_Mean - if (HIST_BAND) hist_ta$data_SD else 0), na.rm = TRUE)
  y_hi   <- max(c(proj$TA_mean + proj$TA_sd, hist_ta$data_Mean + if (HIST_BAND) hist_ta$data_SD else 0), na.rm = TRUE)
  marked <- decline[!grepl("^no decline", decline$note), ]
  if (nrow(marked) > 0) {
    late <- marked$decline_start_year > max(proj$Year) - 15       # labels near the right edge go to the left
    ta_marks <- data.frame(Scenario = marked$Scenario, Year = marked$decline_start_year,
                           TA_at = marked$TA_yearly_at_peak, y_lo = y_lo,
                           y_lab = y_lo + (y_hi - y_lo) * 0.07 * seq_len(nrow(marked)),   # staggered so labels do not overlap
                           x_lab = marked$decline_start_year + ifelse(late, -1, 1), hj = ifelse(late, 1, 0),
                           lab = as.character(round(marked$decline_start_year)), stringsAsFactors = FALSE)
  }
}

# ---- 1. Historical + projections -------------------------------------------------------------------
# Black = satellite record (band: +/- mean within-year SD of the daily values);
# colours = CMIP6 scenarios (band: +/- 1 SD ACROSS MODELS). The two bands are different quantities.
plot_hist_proj <- function(hist, proj_mean, proj_sd, ylab, label, subtitle = NULL, marks = NULL) {
  fill_labels <- c(setNames(paste0(SSP_LABELS, " (\u00b11 SD, models)"), names(SSP_LABELS)),
                   Historical = "Satellite (\u00b11 SD, within-year)")
  ggplot() +
    geom_ribbon(data = proj, alpha = 0.15,
                aes(Year, ymin = .data[[proj_mean]] - .data[[proj_sd]], ymax = .data[[proj_mean]] + .data[[proj_sd]], fill = Scenario)) +
    geom_line(data = proj, linewidth = 0.6, aes(Year, .data[[proj_mean]], colour = Scenario)) +
    (if (HIST_BAND) geom_ribbon(data = hist, alpha = 0.10, aes(Year, ymin = data_Mean - data_SD, ymax = data_Mean + data_SD, fill = "Historical")) else NULL) +
    geom_line(data = hist, linewidth = 0.6, aes(Year, data_Mean, colour = "Historical")) +
    # Year in which TA starts to decline (only panel b): dotted line from the x axis to the curve + label
    (if (!is.null(marks) && nrow(marks) > 0) list(
      geom_segment(data = marks, aes(x = Year, xend = Year, y = y_lo, yend = TA_at, colour = Scenario),
                   linetype = "dotted", linewidth = 0.5, show.legend = FALSE),
      geom_point(data = marks, aes(x = Year, y = y_lo, colour = Scenario), shape = 17, size = 1.6, show.legend = FALSE),
      geom_text(data = marks, aes(x = x_lab, y = y_lab, label = lab, colour = Scenario, hjust = hj),
                size = (FONT_BASE - 1) / ggplot2::.pt, family = FONT_FAMILY, show.legend = FALSE)) else NULL) +
    geom_vline(xintercept = CUT_YEAR + 0.5, linetype = "dashed", colour = "grey40", linewidth = 0.3) +
    scale_colour_manual(name = "Series", values = c(SSP_COLOURS, Historical = COL_HIST),
                        labels = c(SSP_LABELS, Historical = paste0("Satellite (to ", CUT_YEAR, ")"))) +
    scale_fill_manual(name = "Shaded band", values = c(SSP_COLOURS, Historical = COL_HIST), labels = fill_labels) +
    labs(title = paste0(label, if (grepl("SST", proj_mean)) "Sea surface temperature" else "Thermal adequacy"),
         subtitle = subtitle, x = "Year", y = ylab) +
    guides(colour = guide_legend(order = 1, nrow = 1), fill = guide_legend(order = 2, nrow = 2)) +
    theme_pub() + theme(legend.box = "vertical", legend.key.width = unit(0.8, "cm"), legend.key.height = unit(0.4, "cm"))
}
# Expected step at the cut caused by the order of averaging (see Method_check_TA_historical.csv)
ta_offset <- mean(thermal_adequacy(hist_sst$data_Mean[match(hist_ta$Year, hist_sst$Year)]) - hist_ta$data_Mean, na.rm = TRUE)
sub_ta <- sprintf("Expected step at the cut from the order of averaging: %+.3f (TA of the regional-mean SST minus historical TA)", ta_offset)
p_sst <- plot_hist_proj(hist_sst, "SST_mean", "SST_sd", ANALYSIS_INFO$SST$ylab, panel_label(1))
p_ta  <- plot_hist_proj(hist_ta,  "TA_mean",  "TA_sd",  ANALYSIS_INFO$TA$ylab,  panel_label(2), subtitle = sub_ta, marks = ta_marks)
panels <- list(p_sst, p_ta)
heights <- c(1, 1)
if (TA_OUT_OF_RANGE == "NA") {
  # With "NA" the models in the TA mean change from year to year: show how many contribute
  p_n <- ggplot(proj, aes(Year, n_models_TA, colour = Scenario)) +
    geom_line(linewidth = 0.5) +
    scale_colour_manual(values = SSP_COLOURS, guide = "none") +
    labs(title = paste0(panel_label(3), "Models with TA defined (SST inside 20.5-30.5 \u00b0C)"), x = "Year", y = "Models") +
    theme_pub(legend = "none")
  panels <- c(panels, list(p_n)); heights <- c(heights, 0.5)
}
# The legends of all panels are collected into one dedicated area at the bottom (guide_area())
ts_fig <- wrap_plots(c(panels, list(guide_area())), ncol = 1, heights = c(heights, 0.6)) +
  plot_layout(guides = "collect")
save_fig(ts_fig, "Timeseries_SST_TA_HistoricalAndProjections", FIG_WIDTH_FULL, if (length(panels) == 3) 8.8 else 7.2,
         paste0("Regional mean (", AREA_PARAMS[[zona]]$subtitle, ") SST and TA: satellite record to ", CUT_YEAR,
                " and CMIP6 projections afterwards (dashed line = cut; panel b: dotted lines and triangles on the x axis = year in which the ensemble TA starts to decline, per scenario)"))

# ---- 2. Method checks ---------------------------------------------------------------------------------
# (a) Historical TA = region mean of cell-level TA of daily SST. Projected TA = TA of the
#     regional-mean SST of each model. How different are the two on the satellite record?
check_a <- inner_join(select(hist_sst, Year, SST = data_Mean), select(hist_ta, Year, TA_historical = data_Mean), by = "Year") %>%
  mutate(TA_of_regional_mean_SST = thermal_adequacy(SST), offset = TA_of_regional_mean_SST - TA_historical)
save_table(check_a, "Method_check_TA_historical.csv",
           "Satellite years: historical TA vs TA applied to the regional-mean SST (offset = expected step between the two parts of the series)")
log_msg(sprintf("Method check: TA of the regional-mean SST minus historical TA = %+.4f on average (historical mean TA = %.4f)",
                mean(check_a$offset, na.rm = TRUE), mean(check_a$TA_historical, na.rm = TRUE)))

# (b) CMIP6 vs satellite in the years both cover (only if the CMIP6 files include those years)
check_b <- ensemble %>% filter(Year <= CUT_YEAR) %>%
  inner_join(select(hist_sst, Year, SST_sat = data_Mean), by = "Year") %>%
  inner_join(select(hist_ta,  Year, TA_sat  = data_Mean), by = "Year") %>%
  group_by(Scenario) %>%
  summarise(n_years = n(), SST_bias = mean(SST_mean - SST_sat), TA_bias = mean(TA_mean - TA_sat, na.rm = TRUE), .groups = "drop")
if (nrow(check_b) > 0) {
  save_table(check_b, "Method_check_CMIP6_vs_satellite.csv",
             "CMIP6 ensemble minus satellite (SST and TA) in the years both cover")
} else {
  log_msg("The CMIP6 series have no years <= ", CUT_YEAR, ": no CMIP6-vs-satellite comparison possible.")
}

# ---- 3. Period means of the CMIP6 series ---------------------------------------------------------------
period_means <- bind_rows(lapply(names(TERM_WINDOWS), function(tm) {
  w <- TERM_WINDOWS[[tm]]
  ensemble %>% filter(Year >= w[1], Year <= w[2]) %>%
    group_by(Scenario) %>%
    summarise(n_years = n(), SST_mean = mean(SST_mean), TA_mean = mean(TA_mean, na.rm = TRUE), .groups = "drop") %>%
    mutate(term = tm, window = paste(w, collapse = "-"), scenario = unname(SSP_LABELS[Scenario]))
})) %>% select(term, window, scenario, n_years, SST_mean, TA_mean)
save_table(period_means, "Projection_series_period_means.csv",
           "CMIP6 ensemble SST and TA averaged over the 20-year window of each horizon (to compare with the map means)")

# ---- 4. The TA curve and the alternative TA of the mean SST --------------------------------------------
curve_df <- data.frame(Temperature = seq(19, 32, by = 0.1)) %>% mutate(Adequacy = thermal_adequacy(Temperature))
curve_fig <- ggplot(curve_df, aes(Temperature, Adequacy)) +
  geom_line(colour = "#1b7837", linewidth = 0.7, na.rm = TRUE) +
  geom_point(data = data.frame(mids = TA_MIDS, density = TA_DENSITY), aes(mids, density), colour = "#b2182b", size = 1.4) +
  labs(title = "Thermal adequacy curve", subtitle = paste0("Points: histogram bins (Reglero et al. 2014). Outside 20.5-30.5 \u00b0C: ",
                         if (TA_OUT_OF_RANGE == "zero") "TA = 0" else "TA undefined"),
       x = "SST (\u00b0C)", y = "Thermal adequacy (TA)") +
  theme_pub(legend = "none")
save_fig(curve_fig, "TA_Thermal_Suitability_Curve", FIG_WIDTH_HALF, 2.8,
         "TA as a function of SST: linear interpolation between the bin mid-points of the histogram")

# Same curve in the style of the original histogram: bars = relative larval density per 1 degC bin
# (bin edges 20-21, ..., 30-31), red line and points = the TA values at the bin mid-points
hist_df <- data.frame(mids = TA_MIDS, density = TA_DENSITY)
curve_hist <- ggplot(hist_df, aes(mids, density)) +
  geom_col(width = 0.92, fill = "#b8e0f2") +
  geom_line(colour = "#e31a1c", linewidth = 0.6) +
  geom_point(colour = "#e31a1c", size = 1.5) +
  scale_x_continuous(breaks = seq(20, 31, by = 1), limits = c(20, 31), expand = expansion(mult = 0.01)) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.05))) +
  labs(title = "Histogram for Thermal Adequacy Indicator (TA)", x = "SST (\u00b0C)", y = "Density") +
  theme_pub(legend = "none")
save_fig(curve_hist, "TA_Thermal_Suitability_Histogram", FIG_WIDTH_FULL, 3,
         "Histogram of the relative larval density per 1 degC SST bin (Reglero et al. 2014) with the TA values joined by a line (original histogram style)")

ta_mean_sst <- proj %>%
  mutate(TA_of_mean_SST = thermal_adequacy(SST_mean)) %>%
  arrange(Scenario, Year) %>% group_by(Scenario) %>%
  mutate(TA_smooth = roll_mean5(TA_of_mean_SST)) %>% ungroup()
alt_fig <- ggplot(ta_mean_sst, aes(Year, colour = Scenario)) +
  geom_line(aes(y = TA_of_mean_SST), linewidth = 0.4, alpha = 0.35, na.rm = TRUE) +
  geom_line(aes(y = TA_smooth), linewidth = 0.8, na.rm = TRUE) +
  scale_colour_manual(name = "Scenario", values = SSP_COLOURS, labels = SSP_LABELS) +
  labs(title = "TA of the ensemble-mean SST (projections)", subtitle = "Thin: yearly. Thick: centred 5-year mean",
       x = "Year", y = ANALYSIS_INFO$TA$ylab) +
  theme_pub()
save_fig(alt_fig, "TA_from_MeanSST_Projections", FIG_WIDTH_HALF, 3.4,
         "Alternative TA: curve applied to the ensemble-mean SST instead of to each model (compare with panel b of the time-series figure)")
log_msg("STEP 09 finished")
