## =========================================================================
## 08_figures_projections.R
## Spatial comparison of the three SSP scenarios (CMIP6), per horizon.
##
## Input : intermediate/Projection_tables.rds, colour_scales.rds
## Output (per horizon <term>):
##   figures/Projection_<term>_SST_maps                 SST of the 3 scenarios (a-c)
##   figures/Projection_<term>_TA_maps_and_difference   TA of each pair + TA difference (a-i)
##   figures/Projection_<term>_SST_warming              SST of each pair + warming (a-i)
##   figures/Projection_<term>_TA_change_classes        loss / no change / gain / out of range
##   tables/Projection_scenario_pair_comparison.csv     numbers behind the figures
## TA difference = TA(hotter) - TA(cooler): negative (blue) = the hotter scenario loses adequacy.
## TA is undefined (grey) where SST is outside 20.5-30.5 degC (same rule as the historical record).
## =========================================================================
if (!exists("PIPELINE_READY")) { source("00_config.R"); source("01_functions.R") }
log_msg("STEP 08 - projection figures")

proj_tables <- readRDS(file.path(INT_DIR, "Projection_tables.rds"))
area <- AREA_PARAMS[[PROJECTION_REGION]]
grp  <- REGION_GROUPS[[PROJECTION_REGION]]
sc_sst <- get_scale(grp, "SST", "SpatialMean");  sc_ta <- get_scale(grp, "TA", "SpatialMean")
sc_dsst <- get_proj_scale("sst_diff");           sc_dta <- get_proj_scale("ta_diff")

oor_note <- TA_NA_NOTE   # caption of the TA maps (wording follows the TA_NA_BLANK switch)
map_sst  <- function(d, v, title, label) plot_map(d, v, title, label, colours = PAL_SST, sc = sc_sst,
                                                  legend_name = "SST (\u00b0C)", area = area, axis_titles = FALSE)
map_ta   <- function(d, v, title, label) plot_map(d, v, title, label, colours = PAL_TA, sc = sc_ta,
                                                  legend_name = "TA", area = area, axis_titles = FALSE, na_colour = COL_TA_NA)
map_dta  <- function(d, v, title, label) plot_map(d, v, title, label, colours = PAL_DIV_TA, sc = sc_dta,
                                                  legend_name = "\u0394 TA", centre_zero = TRUE, area = area, axis_titles = FALSE, na_colour = COL_TA_NA)
map_dsst <- function(d, v, title, label) plot_map(d, v, title, label, colours = PAL_DIV_SST, sc = sc_dsst,
                                                  legend_name = "\u0394 SST (\u00b0C)", centre_zero = TRUE, area = area, axis_titles = FALSE)

# Common finishing: one shared legend per scale at the bottom, figure title and caption
finish <- function(p, title, caption = NULL) {
  (p + plot_layout(guides = "collect") +
     plot_annotation(title = title, caption = caption,
                     theme = theme(plot.title = element_text(face = "bold", size = FONT_BASE + 2, family = FONT_FAMILY),
                                   plot.caption = element_text(size = FONT_BASE - 1.5, family = FONT_FAMILY, hjust = 0)))) &
    theme(legend.position = "bottom")
}

pair_rows <- list()
for (term in intersect(FIGURE_TERMS, names(proj_tables))) {
  comb <- proj_tables[[term]]
  win  <- TERM_WINDOWS[[term]]
  term_lab <- paste0(gsub("_", " ", term), " (", win[1], "-", win[2], ")")
  layer <- setNames(lapply(SCENARIOS, function(s) {
    tibble(lon = comb$lon, lat = comb$lat, sst = comb[[paste0("sst_", s)]], TA = comb[[paste0("TA_", s)]])
  }), SCENARIOS)
  labs3 <- panel_label(1:9)

  # 3 x 3 figure: one row per pair = [cooler | hotter | difference]
  build_matrix <- function(var, var_label, map_fun, diff_fun, diff_prefix, diff_title) {
    rows <- lapply(seq_along(SCENARIO_PAIRS), function(i) {
      cool <- SCENARIO_PAIRS[[i]][1]; hot <- SCENARIO_PAIRS[[i]][2]
      lab <- labs3[3 * (i - 1) + 1:3]
      map_fun(layer[[cool]], var, SSP_LABELS[[cool]], lab[1]) |
        map_fun(layer[[hot]], var, SSP_LABELS[[hot]], lab[2]) |
        diff_fun(comb, paste0(diff_prefix, hot, "_", cool), sprintf(diff_title, SSP_LABELS[[hot]], SSP_LABELS[[cool]]), lab[3])
    })
    Reduce(`/`, rows)
  }
  h_matrix <- 3 * map_h(area, FIG_WIDTH_FULL / 3) + 0.9

  # Figure A: SST of the three scenarios (one column)
  sst_col <- Reduce(`/`, lapply(seq_along(SCENARIOS), function(i)
    map_sst(layer[[SCENARIOS[i]]], "sst", paste0("SST, ", SSP_LABELS[[SCENARIOS[i]]]), panel_label(i))))
  save_fig(finish(sst_col, term_lab), paste0("Projection_", term, "_SST_maps"),
           FIG_WIDTH_HALF, 3 * map_h(area, FIG_WIDTH_HALF) + 1,
           paste0("Time-mean SST of the three scenarios, ", term_lab, " (CMIP6 ensemble)"))

  # Figure B: TA maps and TA difference
  ta_matrix <- build_matrix("TA", "TA", map_ta, map_dta, "TA_diff_", "\u0394 TA (%s \u2212 %s)")
  save_fig(finish(ta_matrix, term_lab, oor_note), paste0("Projection_", term, "_TA_maps_and_difference"),
           FIG_WIDTH_FULL, h_matrix,
           paste0("Thermal adequacy of each scenario and difference hotter minus cooler (blue = loss, red = gain), ", term_lab))

  # Figure C: SST maps and warming
  sst_matrix <- build_matrix("sst", "SST", map_sst, map_dsst, "SST_diff_", "Warming (%s \u2212 %s)")
  save_fig(finish(sst_matrix, term_lab), paste0("Projection_", term, "_SST_warming"),
           FIG_WIDTH_FULL, h_matrix,
           paste0("SST of each scenario and warming of the hotter relative to the cooler scenario, ", term_lab))

  # Figure D and table: loss / no change / gain / out of range per cell and pair
  # "Out of range" only exists if TA is undefined outside the curve (TA_OUT_OF_RANGE = "NA")
  change_levels  <- c("Loss", "No change", "Gain", if (TA_OUT_OF_RANGE == "NA") "Out of range")
  change_colours <- c("Loss" = COL_LOSS, "No change" = COL_NONE, "Gain" = COL_GAIN, "Out of range" = COL_OOR)[change_levels]
  area_w <- function(lat) cos(lat * pi / 180)        # a 1-degree cell is smaller towards the poles
  class_maps <- list()
  for (i in seq_along(SCENARIO_PAIRS)) {
    cool <- SCENARIO_PAIRS[[i]][1]; hot <- SCENARIO_PAIRS[[i]][2]
    d <- comb[[paste0("TA_diff_", hot, "_", cool)]]         # NA if TA undefined in either scenario
    cls <- factor(case_when(is.na(d) ~ "Out of range", d < -TA_TOL ~ "Loss", d > TA_TOL ~ "Gain", TRUE ~ "No change"),
                  levels = change_levels)
    w <- area_w(comb$lat)
    pct <- vapply(change_levels, function(l) round(100 * sum(w[cls == l]) / sum(w), 1), numeric(1))
    # inside the TA curve range in the cooler scenario but outside it in the hotter one (and the reverse)
    in_rng <- function(x) x >= min(TA_MIDS) & x <= max(TA_MIDS)
    lost_range   <- in_rng(comb[[paste0("sst_", cool)]]) & !in_rng(comb[[paste0("sst_", hot)]])
    gained_range <- !in_rng(comb[[paste0("sst_", cool)]]) & in_rng(comb[[paste0("sst_", hot)]])
    pair_rows[[length(pair_rows) + 1]] <- data.frame(
      term = term, window = paste(win, collapse = "-"), hotter = SSP_LABELS[[hot]], cooler = SSP_LABELS[[cool]],
      n_cells = nrow(comb),
      mean_dSST = mean(comb[[paste0("SST_diff_", hot, "_", cool)]]),
      mean_dTA_defined_cells = mean(d, na.rm = TRUE),
      pct_loss = pct[["Loss"]], pct_no_change = pct[["No change"]], pct_gain = pct[["Gain"]],
      pct_out_of_range = if ("Out of range" %in% names(pct)) pct[["Out of range"]] else 0,
      pct_leave_curve_range_hotter = round(100 * sum(w[lost_range]) / sum(w), 1),
      pct_enter_curve_range_hotter = round(100 * sum(w[gained_range]) / sum(w), 1))
    class_maps[[i]] <- plot_map(tibble(lon = comb$lon, lat = comb$lat, change = cls), "change",
                                paste0(SSP_LABELS[[hot]], " vs ", SSP_LABELS[[cool]], " (", pct[["Loss"]], "% loss)"),
                                panel_label(i), colours = change_colours, legend_name = "TA change",
                                discrete = TRUE, area = area, axis_titles = FALSE)
  }
  class_fig <- finish(wrap_plots(class_maps, nrow = 1), term_lab,
                      if (TA_OUT_OF_RANGE == "NA") "Out of range: SST outside the TA curve range (20.5-30.5 \u00b0C) in at least one of the two scenarios"
                      else "TA = 0 where SST is outside the TA curve range (20.5-30.5 \u00b0C)")
  save_fig(class_fig, paste0("Projection_", term, "_TA_change_classes"), FIG_WIDTH_FULL,
           map_h(area, FIG_WIDTH_FULL / 3) + 1.1,
           paste0("Cells classified as loss / no change / gain of TA (|delta| < ", TA_TOL, " = no change), ", term_lab))
}

pair_table <- bind_rows(pair_rows)
print(as.data.frame(pair_table))
save_table(pair_table, "Projection_scenario_pair_comparison.csv",
           "Per horizon and scenario pair: mean warming, mean TA difference, % of area in loss / no change / gain / out of range (area-weighted)")
log_msg("STEP 08 finished")
