## =========================================================================
## 00_config.R -- Settings of the whole pipeline.
## This is the ONLY file you need to edit (paths, options, appearance).
## Run order: run_all.R sources 02 ... 10 in sequence (or run them one by one).
## Set the working directory to this folder before sourcing anything.
## =========================================================================

# ---- 1. Packages ------------------------------------------------------------
required_pkgs <- c("ncdf4", "dplyr", "tidyr", "readr", "ggplot2", "patchwork",
                   "RColorBrewer", "scales", "maps", "foreach", "doParallel")
# Optional: "ragg" (better PNG text rendering); "sf", "rnaturalearth", "rnaturalearthdata" (globe locator map
# of the historical figures; without them a simple rectangle map is drawn instead)

missing_pkgs <- required_pkgs[!vapply(required_pkgs, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing_pkgs) > 0) {
  stop("Missing packages. Run: install.packages(c(",
       paste0('"', missing_pkgs, '"', collapse = ", "), "))", call. = FALSE)
}
if (utils::packageVersion("ggplot2") < "3.5.0") {
  stop("ggplot2 >= 3.5.0 is required (legend theme elements and annotation_borders).", call. = FALSE)
}
suppressPackageStartupMessages({
  library(ncdf4); library(dplyr); library(tidyr); library(readr)
  library(ggplot2); library(patchwork); library(RColorBrewer); library(scales)
})

# ---- 2. Data and output folders ---------------------------------------------
DATA_DIR <- ".../TA_data"
SAT_DIR   <- file.path(DATA_DIR, "satellite")    # one daily-SST NetCDF per year (1982-2021)
PROJ_DIR  <- file.path(DATA_DIR, "projection")   # <term>/<ssp>_TROPIC_CMIP6-MeanSST/map.nc
                                                 # long_term/<ssp>_TROPIC_sst-CMIP6_timeseries.csv

# Everything produced by a run goes into <OUTPUT_PARENT>/DD_MM_YYYY_output
OUTPUT_PARENT <- DATA_DIR
RUN_DATE      <- format(Sys.Date(), "%d_%m_%Y")   # to continue an older run, set e.g. "20_10_2026"
RUN_DIR       <- file.path(OUTPUT_PARENT, paste0(RUN_DATE, "_output"))
FIG_DIR       <- file.path(RUN_DIR, "figures")        # PNG (raster) + PDF (vector)
TAB_DIR       <- file.path(RUN_DIR, "tables")         # CSV / TXT tables for the comparison
INT_DIR       <- file.path(RUN_DIR, "intermediate")   # rds / csv between steps
DOC_DIR       <- file.path(RUN_DIR, "docs")           # .md explanations
if (!dir.exists(DATA_DIR)) {
  stop("DATA_DIR not found: ", DATA_DIR, call. = FALSE)
}
for (d in c(FIG_DIR, TAB_DIR, INT_DIR, DOC_DIR)) dir.create(d, recursive = TRUE, showWarnings = FALSE)
if (!dir.exists(RUN_DIR)) {
  stop("Could not create the output folder: ", RUN_DIR,
       "\nOUTPUT_PARENT must exist and be writable (check the drive letter).", call. = FALSE)
}

# ---- 3. Run options ----------------------------------------------------------
FORCE_RECOMPUTE <- FALSE   # TRUE: ignore existing intermediate files and recompute everything
# The satellite processing is slow (40 years of daily data). To avoid repeating it in a new
# dated folder, point this to a previous run folder, e.g. "E:/TA_data/20_10_2026_output"
REUSE_INTERMEDIATE_FROM <- "NULL"   # NULL = reuse nothing
# The figures, tables and docs always go to the NEW folder of this run (RUN_DIR); only the slow
# intermediate files are copied from the folder above, and only if they are compatible:
#   REUSE_CHECK         TRUE : reuse a group of files only if the data-related settings (areas, satellite
#                              and CMIP6 files, scenarios, horizons, TA curve) match that run. The satellite
#                              and CMIP6 groups are checked separately. Figure options never matter.
#                              FALSE: reuse without checking (not recommended).
#   REUSE_UNSIGNED_RUNS TRUE : also reuse runs made before this check existed (no compat_signature.rds);
#                              only the list of satellite files can be verified. FALSE: do not reuse them.
# TA_OUT_OF_RANGE may differ: the satellite sums serve both settings (see 01_functions.R, sync_ta_mode()).
# The result of the check is printed in the log and in <RUN_DIR>/docs/Run_settings.md.
# NOTE: if RUN_DATE is today's date and that folder already exists, the same folder is continued.
REUSE_CHECK         <- TRUE
REUSE_UNSIGNED_RUNS <- TRUE

N_CORES <- max(1, parallel::detectCores() - 1)   # cores for the per-pixel trend

# ---- 4. Study areas (historical pipeline) -----------------------------------
AREA_PARAMS <- list(
  EAUS    = list(subtitle = "Area 1: EAUS",
                 lon_min = -20, lon_max = 0,   lat_min = -3, lat_max = 3),
  Oceanic = list(subtitle = "Area 2: Oceanic",
                 lon_min = -45, lon_max = -25, lat_min = 5,  lat_max = 10),
  Tropic  = list(subtitle = "Area 3: Tropical Atlantic",
                 lon_min = -70, lon_max = 17,  lat_min = -5, lat_max = 20)
)
REGIONS           <- names(AREA_PARAMS)
PROJECTION_REGION <- "Tropic"      # the projections only exist for this region

# Regions in the same group share one colour scale (and the projections join the Tropic group)
REGION_GROUPS <- list(EAUS = "EAUS_Oceanic", Oceanic = "EAUS_Oceanic", Tropic = "Tropic")

ANALYSES <- c("SST", "TA")
ANALYSIS_INFO <- list(
  SST = list(name = "Sea surface temperature", unit = "\u00b0C",  ylab = "Temperature (\u00b0C)"),
  TA  = list(name = "Thermal adequacy",        unit = "TA",       ylab = "Thermal adequacy (TA)")
)

# ---- 5. Satellite data (historical) ------------------------------------------
# Variable names inside the daily NetCDF files; SST is in Kelvin
SAT_VARS <- list(lon = "longitude", lat = "latitude", time = "time", sst = "analysed_sst")

# ---- 6. Projection data (CMIP6, Copernicus Interactive Climate Atlas) ----------
PROJ_VARS      <- list(lon = "lon", lat = "lat", sst = "sst")
SCENARIOS      <- c("2.6", "4.5", "8.5")
SCENARIO_PAIRS <- list(c("2.6", "4.5"), c("2.6", "8.5"), c("4.5", "8.5"))  # always (cooler, hotter)
TERMS          <- c("near_term", "medium_term", "long_term")
FIGURE_TERMS   <- TERMS            # horizons for which map figures are drawn
# 20-year windows of each horizon: ASSUMED to be the Atlas defaults. CHECK them against the
# metadata of your files (they are only used to average the CMIP6 series into period means).
TERM_WINDOWS <- list(near_term = c(2021, 2040), medium_term = c(2041, 2060), long_term = c(2081, 2100))

CUT_YEAR <- 2021   # historical series up to this year (included); projections after it

# ---- 7. Thermal adequacy (TA) curve -------------------------------------------
# Reglero P, Tittensor DP, Alvarez-Berastegui D, Aparicio-Gonzalez A, Worm B (2014)
# Mar Ecol Prog Ser 501:207-224, https://doi.org/10.3354/meps10666
# TA_MIDS: mid-points (degC) of the 1 degC SST bins; TA_DENSITY: relative larval density per bin
# (sums to 1, NOT rescaled to 0-1 suitability; maximum ~0.31 in the bin centred at 28.5 degC).
TA_MIDS    <- c(20.5, 21.5, 22.5, 23.5, 24.5, 25.5, 26.5, 27.5, 28.5, 29.5, 30.5)
TA_DENSITY <- c(0.002923977, 0.011695906, 0.005847953, 0.008771930, 0.023391813,
                0.052631579, 0.116959064, 0.219298246, 0.312865497, 0.239766082,
                0.005847953)
# What to do with temperatures OUTSIDE the curve range (20.5-30.5 degC):
#   "NA"   : TA is undefined and left out of every average (identical to the original historical
#            pipeline). Averages are then conditional on being inside the range.
#   "zero" : TA = 0 (no adequacy). Averages cover ALL days / models / cells with data, so a cell
#            that is mostly too hot or too cold gets a low mean. Missing SST (land) stays NA.
# Applies to the satellite record AND the projections. Changing it needs step 02 to have been run
# with the current code once (it stores day counts so both options can be derived); the TA-dependent
# intermediate files are refreshed automatically.
TA_OUT_OF_RANGE <- "NA"
stopifnot(TA_OUT_OF_RANGE %in% c("NA", "zero"))
TA_TOL <- 0.001   # |delta TA| below this is "no change" (absolute TA units, NOT a percentage; TA max is ~0.31)

# ---- 8. Main-figure panel switches (07_figures_historical.R) -----------------------
PANEL_C_METRIC <- "intra"   # "intra" (within-year SD) or "inter" (SD of the annual means)
PANEL_D_METRIC <- "trend"   # "trend" (per-pixel OLS slope) or "diff" (mean year-to-year difference)

# ---- 9. Appearance shared by ALL figures -------------------------------------------
FONT_FAMILY <- "sans"       # "sans" = Arial/Helvetica-like on every system; use "Arial" if installed
FONT_BASE   <- 8            # pt; axis/legend text = base - 1, titles = base + 1
DPI         <- 300
FIG_WIDTH_FULL <- 7.09      # inches (180 mm, two-column journal width)
FIG_WIDTH_HALF <- 3.35      # inches (85 mm, one-column journal width)
# Historical figures keep the canvas of the original pipeline (their text sizes are then ~9 pt when
# the figure is scaled to journal width): 5-row arranged figure and 2-panel comparisons
HIST_ARRANGE_SIZE    <- c(10, 20)   # inches (width, height)
HIST_COMPARISON_SIZE <- c(16, 7)

# Palettes (absolute values)
PAL_SST    <- brewer.pal(9, "YlOrBr")
PAL_TA     <- brewer.pal(9, "Purples")
PAL_INTRA  <- brewer.pal(9, "Greys")
PAL_INTER  <- brewer.pal(9, "Blues")
# Diverging palettes, zero-centred (INVERTED): blue = warming (SST) / blue = loss of adequacy (TA), red = the opposite
PAL_DIV_SST <- c("#b2182b", "white", "#2166ac")
PAL_DIV_TA  <- rev(PAL_DIV_SST)
# Loss / no change / gain classes (mid-tones of the same red-blue ramp) and undefined TA
COL_LOSS <- "#4393c3"
COL_NONE <- "grey88"
COL_GAIN <- "#d6604d"
COL_OOR  <- "grey60"        # SST outside the TA curve range (TA undefined)
# Switch: draw the cells where TA is undefined (SST outside 20.5-30.5 degC, or never in range) in
# WHITE instead of grey in the continuous TA maps. Display only: the numbers do not change.
# Note that land is also white, so blank cells blend with it. The loss/gain classification map
# keeps its grey "Out of range" class.
TA_NA_BLANK <- FALSE
COL_TA_NA   <- if (TA_NA_BLANK) "white" else COL_OOR
TA_NA_NOTE  <- if (TA_OUT_OF_RANGE == "zero") {
  "SST outside the TA curve range (20.5-30.5 \u00b0C) counts as TA = 0"
} else {
  paste0(if (TA_NA_BLANK) "White" else "Grey",
         " cells: SST outside the TA curve range (20.5-30.5 \u00b0C), TA undefined",
         if (TA_NA_BLANK) " (land is also white)" else "")
}

# Scenario colours (IPCC AR6-like: dark blue / amber / dark red) and the historical record.
# Names must match the strings of SCENARIOS.
SSP_COLOURS <- c("2.6" = "#173c66", "4.5" = "#edad08", "8.5" = "#951b1e")
SSP_LABELS  <- c("2.6" = "SSP1-2.6", "4.5" = "SSP2-4.5", "8.5" = "SSP5-8.5")
COL_HIST    <- "#252525"
# Time-series figure: draw the satellite band (+/- mean within-year SD). That band is day-to-day
# variability, NOT the uncertainty of the mean, and is not comparable to the CMIP6 inter-model band.
HIST_BAND <- TRUE

cat("Configuration loaded. Output folder:", RUN_DIR, "\n")
