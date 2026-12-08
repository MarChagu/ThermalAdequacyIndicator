## =========================================================================
## 07_figures_historical.R
## Figures of the historical (satellite) record, per region and analysis.
##
## Input : intermediate/<region>_<analysis>_<Dataset>.csv, colour_scales.rds
## Same composition as the original pipeline (07_plotting, 08, 08b):
## Output: figures/Fig01_Study_area
##         figures/Historical_<region>_<analysis>_Arrange                5 rows: locator globe | a) regional
##                                                                       series | b) mean | c) variability | d) rate
##         figures/Historical_<region>_<analysis>_VariabilityComparison  a) intra-annual | b) inter-annual
##         figures/Historical_<region>_<analysis>_RateComparison         a) year-to-year difference | b) per-pixel trend
##         tables/Historical_<region>_<analysis>_RegressionResults.csv, _pixel_summary.csv
## =========================================================================
if (!exists("PIPELINE_READY")) { source("00_config.R"); source("01_functions.R") }
log_msg("STEP 07 - historical figures")

fig_title_theme <- theme(plot.title = element_text(face = "bold", size = FONT_BASE + 2, family = FONT_FAMILY))

# ---- Figure 1: study areas ------------------------------------------------------------
region_cols <- c(EAUS = "#0072B2", Oceanic = "#D55E00", Tropic = "#009E73")
areas_df <- bind_rows(lapply(names(AREA_PARAMS), function(n) {
  a <- AREA_PARAMS[[n]]
  data.frame(region = n, label = a$subtitle, lon_min = a$lon_min, lon_max = a$lon_max,
             lat_min = a$lat_min, lat_max = a$lat_max)
}))
study_map <- ggplot() +
  annotation_borders("world", colour = "grey30", fill = "grey92", linewidth = 0.15) +
  geom_rect(data = areas_df, fill = NA, linewidth = 0.6,
            aes(xmin = lon_min, xmax = lon_max, ymin = lat_min, ymax = lat_max, colour = region)) +
  geom_text(data = areas_df, family = FONT_FAMILY, size = (FONT_BASE - 1) / .pt, hjust = 0.5,
            aes(x = (lon_min + lon_max) / 2, y = lat_max + 2.5, label = label, colour = region)) +
  scale_colour_manual(values = region_cols) +
  coord_fixed(xlim = c(-100, 20), ylim = c(-35, 36), expand = FALSE) +
  scale_x_continuous(labels = lab_lon, n.breaks = 6) + scale_y_continuous(labels = lab_lat, n.breaks = 5) +
  labs(title = "Study areas", x = "Longitude", y = "Latitude") +
  theme_pub(legend = "none")
save_fig(study_map, "Fig01_Study_area", FIG_WIDTH_FULL, 4.2,
         "Study areas (rectangles) over the extent of the satellite NetCDF files")

# ---- Figures per region and analysis (composition of the original pipeline) ------------------------
for (zona in REGIONS) for (an in ANALYSES) {
  area <- AREA_PARAMS[[zona]]; grp <- REGION_GROUPS[[zona]]; sub <- area$subtitle
  rd <- function(ds) read_csv(file.path(INT_DIR, paste0(zona, "_", an, "_", ds, ".csv")), show_col_types = FALSE)
  series  <- rd("TemporalMean+StandardDeviation")
  name    <- if (an == "SST") "Sea Surface Temperature" else "Thermal Adequacy"
  units   <- if (an == "SST") "\u00b0C" else "TA"
  y_units <- if (an == "SST") "Temperature (\u00b0C)" else "TA"
  pal_mean <- if (an == "SST") PAL_SST else PAL_TA
  pal_div  <- if (an == "SST") PAL_DIV_SST else PAL_DIV_TA
  na_col   <- if (an == "TA") COL_TA_NA else COL_OOR
  sc <- function(ds) get_scale(grp, an, ds)
  mk <- function(df, col, title, subtitle, colours, ds, legend, centre = FALSE)
    plot_map(df, col, title, "", colours = colours, sc = sc(ds), legend_name = legend, subtitle = subtitle,
             centre_zero = centre, area = area, overview = TRUE, na_colour = na_col)

  d_mean <- rd("SpatialMean");  d_intra <- rd("SpatialIntraAnnualVariability"); d_inter <- rd("SpatialInterAnnualVariability")
  d_diff <- rd("SpatialDiff");  d_trend <- rd("SpatialTrend")

  # a) regional annual series: line, +/- mean intra-annual SD ribbon, OLS line
  fit <- lm(data_Mean ~ Year, data = series)
  slope <- coef(fit)[[2]]; intercept <- coef(fit)[[1]]
  p_series <- ggplot(series, aes(x = as.numeric(Year), y = data_Mean)) +
    geom_line(color = "#525252", linewidth = 1) +
    geom_ribbon(aes(ymin = data_Mean - data_SD, ymax = data_Mean + data_SD), fill = "#bdbdbd", alpha = 0.5) +
    geom_abline(slope = slope, intercept = intercept, color = "black", linewidth = 1.2) +
    labs(title = paste("a)", name, "Mean Annual Trend"), subtitle = "Ribbon shows \u00b1 mean intra-annual SD",
         x = "Year", y = y_units) +
    scale_x_continuous(breaks = pretty(series$Year, n = 8)) +
    theme_overview() + theme(axis.text.x = element_text(angle = 45, hjust = 1))

  # b) mean map
  p_mean <- mk(d_mean, "mean_data_all_years", paste("b)", name, "Mean (all years)"), sub, pal_mean, "SpatialMean", units)

  # c) variability (PANEL_C_METRIC) and d) rate of change (PANEL_D_METRIC)
  if (PANEL_C_METRIC == "inter") {
    p_c <- mk(d_inter, "mean_data_all_years", paste("c)", name, "Mean Inter-annual Variability (year-to-year variability)"),
              sub, PAL_INTER, "SpatialInterAnnualVariability", units)
  } else {
    p_c <- mk(d_intra, "mean_data_all_years", paste("c)", name, "Mean Intra-annual Variability (thermal instability)"),
              sub, PAL_INTRA, "SpatialIntraAnnualVariability", units)
  }
  if (PANEL_D_METRIC == "diff") {
    p_d <- mk(d_diff, "difference", paste("d)", name, "Mean Rate of Change (year-to-year difference)"),
              sub, pal_div, "SpatialDiff", paste0(units, "/year"), centre = TRUE)
  } else {
    p_d <- mk(d_trend, "slope", paste("d)", name, "Mean Rate of Change (per-pixel linear trend)"),
              sub, pal_div, "SpatialTrend", paste0(units, "/year"), centre = TRUE)
  }

  # Arranged figure: locator globe (right third of a short first row) + a-d, one column
  top <- wrap_plots(plot_spacer(), make_locator_map(area), nrow = 1, widths = c(2, 1))
  arrange <- wrap_plots(list(top, p_series, p_mean, p_c, p_d), ncol = 1, heights = c(0.5, 1, 1, 1, 1))
  save_fig(arrange, paste0("Historical_", zona, "_", an, "_Arrange"), HIST_ARRANGE_SIZE[1], HIST_ARRANGE_SIZE[2],
           paste0(name, ", ", sub, ": locator; (a) regional annual series with OLS line; (b) mean map; (c) ",
                  PANEL_C_METRIC, "-annual variability; (d) ", PANEL_D_METRIC, " rate of change"))

  # Variability comparison: a) intra-annual | b) inter-annual
  p_intra <- mk(d_intra, "mean_data_all_years", paste("a)", name, "- Intra-annual Variability"),
                paste0(sub, " | thermal instability within a year"), PAL_INTRA, "SpatialIntraAnnualVariability", units)
  p_inter <- mk(d_inter, "mean_data_all_years", paste("b)", name, "- Inter-annual Variability"),
                paste0(sub, " | variability of the annual mean across years"), PAL_INTER, "SpatialInterAnnualVariability", units)
  save_fig(p_intra | p_inter, paste0("Historical_", zona, "_", an, "_VariabilityComparison"),
           HIST_COMPARISON_SIZE[1], HIST_COMPARISON_SIZE[2],
           paste0(name, ", ", sub, ": (a) mean within-year SD of the daily values; (b) SD of the annual means across years"))

  # Rate comparison: a) year-to-year difference | b) per-pixel trend
  p_diff  <- mk(d_diff, "difference", paste("a)", name, "- Year-to-year Difference"),
                paste0(sub, " | mean of consecutive-year differences"), pal_div, "SpatialDiff", paste0(units, "/year"), centre = TRUE)
  p_trend <- mk(d_trend, "slope", paste("b)", name, "- Per-pixel Linear Trend"),
                paste0(sub, " | OLS slope per grid cell"), pal_div, "SpatialTrend", paste0(units, "/year"), centre = TRUE)
  save_fig(p_diff | p_trend, paste0("Historical_", zona, "_", an, "_RateComparison"),
           HIST_COMPARISON_SIZE[1], HIST_COMPARISON_SIZE[2],
           paste0(name, ", ", sub, ": (a) mean year-to-year difference, equal to (last - first)/(n - 1) when there are no gaps; ",
                  "(b) per-pixel OLS slope. (a) is an alternative estimator, not an independent check of (b)"))

  # Regression of the regional series (same table as the original pipeline)
  save_table(data.frame(Statistic = c("slope", "intercept", "slope_decade", "p_value", "r_squared"),
                        Value = c(slope, intercept, slope * 10,
                                  summary(fit)$coefficients["Year", "Pr(>|t|)"], summary(fit)$r.squared)),
             paste0("Historical_", zona, "_", an, "_RegressionResults.csv"),
             paste0("OLS regression of the annual regional ", an, " series of ", zona, " (slope per year and per decade, intercept, p-value, R2)"))

  # Pixel summary of the trend. Constant series (e.g. TA = 0 in every year) have nothing to test and
  # are counted apart. The unadjusted share has NO multiple-testing correction; the BH column controls
  # the false discovery rate for independent tests and is still optimistic (neighbouring pixels are correlated).
  tr <- d_trend
  if (!"constant" %in% names(tr)) tr$constant <- FALSE
  tv <- tr[!tr$constant, ]
  p_bh <- p.adjust(tv$pvalue, method = "BH")
  save_table(data.frame(region = zona, analysis = an, n_pixels = nrow(tr), n_constant_pixels = sum(tr$constant),
                        pct_positive = round(100 * mean(tv$slope > 0), 1),
                        pct_significant_p05_unadjusted = round(100 * mean(tv$pvalue < 0.05, na.rm = TRUE), 1),
                        pct_significant_p05_BH = round(100 * mean(p_bh < 0.05, na.rm = TRUE), 1),
                        pct_significant_positive = round(100 * mean(tv$pvalue < 0.05 & tv$slope > 0, na.rm = TRUE), 1),
                        pct_significant_negative = round(100 * mean(tv$pvalue < 0.05 & tv$slope < 0, na.rm = TRUE), 1),
                        slope_median = median(tv$slope), slope_min = min(tv$slope), slope_max = max(tv$slope)),
             paste0("Historical_", zona, "_", an, "_pixel_summary.csv"),
             paste0("Share of non-constant pixels with positive / significant (p<0.05, unadjusted and BH) ", an, " trend in ", zona))
}
log_msg("STEP 07 finished")
