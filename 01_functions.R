## =========================================================================
## 01_functions.R -- Every function used by the pipeline (documented in
## docs/FUNCTIONS.md). Sourced automatically by the numbered scripts.
## =========================================================================
if (!exists("RUN_DIR")) stop("Source 00_config.R first.", call. = FALSE)

# ---- 1. Logging, output registry and intermediate-file cache ----------------
LOG_FILE <- file.path(RUN_DIR, "run_log.txt")

# Print a time-stamped message and append it to run_log.txt
log_msg <- function(...) {
  msg <- paste0(format(Sys.time(), "%H:%M:%S"), "  ", paste0(..., collapse = ""))
  cat(msg, "\n", sep = "")
  if (!dir.exists(dirname(LOG_FILE))) dir.create(dirname(LOG_FILE), recursive = TRUE, showWarnings = FALSE)
  try(cat(msg, "\n", file = LOG_FILE, append = TRUE, sep = ""), silent = TRUE)   # logging must never stop the run
}

# write_csv() that cannot fail because of odd column types: 1-d array columns are turned into
# plain vectors; if readr still refuses, the problem is logged (column classes/dims) and the
# file is written with base write.csv, which reads back identically with read_csv().
write_csv_safe <- function(df, path) {
  df <- as.data.frame(df)
  for (n in names(df)) if (length(dim(df[[n]])) == 1) df[[n]] <- as.vector(df[[n]])
  attr(df, "out.attrs") <- NULL
  tryCatch(write_csv(df, path), error = function(e) {
    desc <- vapply(df, function(x) paste0(paste(class(x), collapse = "/"),
                                          if (!is.null(dim(x))) paste0("{dim ", paste(dim(x), collapse = "x"), "}") else ""),
                   character(1))
    log_msg("write_csv failed for ", basename(path), " (", conditionMessage(e), "). Columns: ",
            paste0(names(df), " = ", desc, collapse = "; "), ". Using write.csv instead.")
    utils::write.csv(df, path, row.names = FALSE)
  })
}

# Add one line to tables/Figure_index.csv or tables/Table_index.csv
register <- function(type, file, description) {
  idx <- file.path(TAB_DIR, if (type == "figure") "Figure_index.csv" else "Table_index.csv")
  row <- data.frame(file = file, description = description, stringsAsFactors = FALSE)
  write_csv(row, idx, append = file.exists(idx))
}

# Save a data frame as CSV in tables/ and register it
save_table <- function(df, name, description) {
  write_csv_safe(df, file.path(TAB_DIR, name))
  register("table", name, description)
  log_msg("Table saved: ", name)
  invisible(df)
}

# Save lines of text in tables/ and register the file
save_text <- function(lines, name, description) {
  writeLines(lines, file.path(TAB_DIR, name))
  register("table", name, description)
  log_msg("Text saved: ", name)
}

# TRUE if an intermediate file is available in INT_DIR (copying it from
# REUSE_INTERMEDIATE_FROM when it only exists there); always FALSE if FORCE_RECOMPUTE
restore_intermediate <- function(name) {
  if (FORCE_RECOMPUTE) return(FALSE)
  f <- file.path(INT_DIR, name)
  if (file.exists(f)) return(TRUE)
  if (!is.null(REUSE_INTERMEDIATE_FROM)) {
    g <- file.path(REUSE_INTERMEDIATE_FROM, "intermediate", name)
    # Only reuse if the settings behind that group of files match the other run (see check_reuse())
    grp <- if (grepl("^Projection", name)) "proj" else "sat"
    if (!exists("REUSE_STATUS") || !isTRUE(REUSE_STATUS[[grp]])) return(FALSE)
    # TA-dependent files are only reused if that run used the same TA_OUT_OF_RANGE setting
    if (grepl("_TA_.*\\.csv$|^Projection_tables\\.rds$", name)) {
      st <- file.path(REUSE_INTERMEDIATE_FROM, "intermediate", "ta_mode.txt")
      if (!file.exists(st) || readLines(st, 1) != TA_OUT_OF_RANGE) return(FALSE)
    }
    if (file.exists(g)) {
      file.copy(g, f)
      log_msg("Reused intermediate file: ", g)
      return(TRUE)
    }
  }
  FALSE
}

# Read an rds from INT_DIR if it exists, otherwise compute(), save and return it
cached_rds <- function(name, compute) {
  f <- file.path(INT_DIR, name)
  if (restore_intermediate(name)) return(readRDS(f))
  obj <- compute()
  saveRDS(obj, f)
  obj
}

# ---- 1b. Compatibility of intermediate files (reuse of another run) -------------------------------
# Intermediate files are reused from REUSE_INTERMEDIATE_FROM only if the settings that determine
# their CONTENT are the same in both runs. Two groups are checked separately:
#   "sat"  : satellite-derived files (areas, variable names, TA curve, list and size of the .nc files)
#   "proj" : CMIP6-derived files     (scenarios, horizons and windows, area, TA curve, list and size of the files)
# TA_OUT_OF_RANGE is NOT in the signature: it is handled by ta_mode.txt / sync_ta_mode() (the
# satellite sums serve both settings). Figure options (colours, panels, TA_TOL, CUT_YEAR...) do not
# change the intermediate files either, so they can differ freely.
compat_signature <- function() {
  sat_files  <- tryCatch(list_satellite_files(), error = function(e) character(0))
  proj_files <- unlist(lapply(SCENARIOS, function(s)
    c(proj_series_file(s), vapply(TERMS, function(tm) proj_map_file(tm, s), character(1)))))
  with_size  <- function(f, label) { z <- file.size(f); paste(label, ifelse(is.na(z), "missing", z)) }
  box <- function(a) as.numeric(unlist(a[c("lon_min", "lon_max", "lat_min", "lat_max")]))
  list(
    sat  = list(areas = lapply(AREA_PARAMS, box), sat_vars = unlist(SAT_VARS),
                ta_mids = TA_MIDS, ta_density = TA_DENSITY,
                satellite_files = with_size(sat_files, basename(sat_files))),
    proj = list(proj_vars = unlist(PROJ_VARS), scenarios = SCENARIOS, terms = TERMS,
                term_windows = lapply(TERM_WINDOWS, as.numeric), projection_region = PROJECTION_REGION,
                projection_area = box(AREA_PARAMS[[PROJECTION_REGION]]),
                ta_mids = TA_MIDS, ta_density = TA_DENSITY,
                projection_files = with_size(proj_files, substring(proj_files, nchar(PROJ_DIR) + 1)))
  )
}

# Names of the items of `cur` (a group of compat_signature()) that differ from `old`
compat_diff <- function(cur, old) {
  keys <- names(cur)
  keys[!vapply(keys, function(k) !is.null(old[[k]]) && isTRUE(all.equal(cur[[k]], old[[k]], check.attributes = FALSE)), logical(1))]
}

# Decides, per group, whether the intermediate files of REUSE_INTERMEDIATE_FROM can be reused.
# Returns list(sat, proj, notes). Runs made before this check existed have no compat_signature.rds:
# they are reused (with what can be verified) only if REUSE_UNSIGNED_RUNS is TRUE.
check_reuse <- function() {
  sat <- FALSE; proj <- FALSE; notes <- character(0)
  fin <- function() list(sat = sat, proj = proj, notes = notes)
  if (FORCE_RECOMPUTE) { notes <- "No reuse: FORCE_RECOMPUTE = TRUE"; return(fin()) }
  if (is.null(REUSE_INTERMEDIATE_FROM)) {
    notes <- "No reuse: REUSE_INTERMEDIATE_FROM is NULL (everything is computed in this run)"; return(fin())
  }
  from_int <- file.path(REUSE_INTERMEDIATE_FROM, "intermediate")
  if (!dir.exists(from_int)) { notes <- paste0("No reuse: folder not found: ", from_int); return(fin()) }
  if (normalizePath(REUSE_INTERMEDIATE_FROM, mustWork = FALSE) == normalizePath(RUN_DIR, mustWork = FALSE)) {
    notes <- "REUSE_INTERMEDIATE_FROM is this run's own folder: its intermediate files are used directly (change RUN_DATE to get a new output folder)"
    return(fin())
  }
  if (!REUSE_CHECK) {
    sat <- TRUE; proj <- TRUE
    notes <- c(paste0("Source run: ", REUSE_INTERMEDIATE_FROM), "Compatibility check switched off (REUSE_CHECK = FALSE): everything reused")
    return(fin())
  }
  f <- file.path(from_int, "compat_signature.rds")
  if (file.exists(f)) {
    old <- readRDS(f); cur <- compat_signature()
    ds <- compat_diff(cur$sat, old$sat); dp <- compat_diff(cur$proj, old$proj)
    sat <- length(ds) == 0; proj <- length(dp) == 0
    notes <- c(if (sat) "Satellite-derived files: compatible, reused" else
                 paste0("Satellite-derived files: NOT compatible (different: ", paste(ds, collapse = ", "), "), recomputed"),
               if (proj) "CMIP6-derived files: compatible, reused" else
                 paste0("CMIP6-derived files: NOT compatible (different: ", paste(dp, collapse = ", "), "), recomputed"))
  } else if (REUSE_UNSIGNED_RUNS) {
    sf  <- file.path(REUSE_INTERMEDIATE_FROM, "tables", "Satellite_files_used.csv")
    now <- sort(basename(tryCatch(list_satellite_files(), error = function(e) character(0))))
    sat <- file.exists(sf) && identical(sort(as.character(read_csv(sf, show_col_types = FALSE)$file)), now)
    proj <- TRUE
    notes <- c("That run has no compat_signature.rds (made before the check existed): only what can be verified was verified",
               if (sat) "Satellite-derived files: same list of satellite files, reused (areas and TA curve NOT verified)" else
                 "Satellite-derived files: satellite file list differs or is missing, recomputed",
               "CMIP6-derived files: reused WITHOUT verification (scenarios, horizons, area)")
  } else {
    notes <- "That run has no compat_signature.rds (made before the check existed): nothing reused. Set REUSE_UNSIGNED_RUNS <- TRUE to reuse it anyway."
  }
  notes <- c(paste0("Source run: ", REUSE_INTERMEDIATE_FROM), notes)
  fin()
}

# Warns if the intermediate files already in THIS run folder were made with different settings
# (e.g. the same RUN_DATE continued after editing the areas or scenarios); stores the signature otherwise.
check_run_signature <- function() {
  f <- file.path(INT_DIR, "compat_signature.rds")
  cur <- compat_signature()
  if (!file.exists(f)) { saveRDS(cur, f); return(invisible(NULL)) }
  old <- readRDS(f)
  bad <- unlist(lapply(c("sat", "proj"), function(g) {
    d <- compat_diff(cur[[g]], old[[g]]); if (length(d)) paste0(g, ": ", paste(d, collapse = ", "))
  }))
  if (length(bad) > 0) {
    msg <- paste0("The intermediate files in ", INT_DIR, " were made with different settings (", paste(bad, collapse = "; "),
                  "). Use a new RUN_DATE or set FORCE_RECOMPUTE <- TRUE.")
    log_msg("WARNING: ", msg); warning(msg, call. = FALSE)
  }
  invisible(NULL)
}

# Writes docs/Run_settings.md: every switch of 00_config.R that changes results or figures, its value
# and what it means, plus whether intermediate files of another run were reused.
write_run_settings <- function() {
  v <- function(x) if (is.null(x) || length(x) == 0) "none" else paste(format(x), collapse = ", ")
  ta_meaning <- if (TA_OUT_OF_RANGE == "zero")
    "TA = 0 outside 20.5-30.5 degC; means cover all days / models / cells with SST (land stays NA)" else
    "TA undefined (NA) outside 20.5-30.5 degC and left out of every average (original historical method)"
  sw <- rbind(
    c("TA_OUT_OF_RANGE", v(TA_OUT_OF_RANGE), ta_meaning),
    c("TA_NA_BLANK", v(TA_NA_BLANK), "TRUE: cells with TA undefined are white in the continuous TA maps; FALSE: grey (display only)"),
    c("TA_TOL", v(TA_TOL), "abs(delta TA) below this is 'No change' in the loss/gain classification (absolute TA units)"),
    c("PANEL_C_METRIC", v(PANEL_C_METRIC), "Panel c of the historical figures: intra = within-year SD, inter = SD of the annual means"),
    c("PANEL_D_METRIC", v(PANEL_D_METRIC), "Panel d of the historical figures: trend = per-pixel OLS slope, diff = mean year-to-year difference"),
    c("HIST_BAND", v(HIST_BAND), "Satellite band (+/- mean within-year SD) drawn in the time-series figure"),
    c("CUT_YEAR", v(CUT_YEAR), "Last satellite year of the time series; projections start the next year"),
    c("TERM_WINDOWS", paste(names(TERM_WINDOWS), vapply(TERM_WINDOWS, paste, character(1), collapse = "-"), collapse = "; "), "20-year window of each horizon (assumed Atlas defaults)"),
    c("FIGURE_TERMS", v(FIGURE_TERMS), "Horizons for which projection maps are drawn"),
    c("SCENARIOS", v(SCENARIOS), "SSP scenarios (2.6 = SSP1-2.6, 4.5 = SSP2-4.5, 8.5 = SSP5-8.5)"),
    c("REGIONS / PROJECTION_REGION", paste0(v(REGIONS), " / ", v(PROJECTION_REGION)), "Historical regions; the projections only exist for the second"),
    c("PAL_DIV_SST", paste(PAL_DIV_SST, collapse = " -> "), "Diverging palette of SST differences and trends (negative -> zero -> positive)"),
    c("PAL_DIV_TA", paste(PAL_DIV_TA, collapse = " -> "), "Diverging palette of TA differences and trends (negative -> zero -> positive)"),
    c("COL_LOSS / COL_NONE / COL_GAIN", paste(COL_LOSS, COL_NONE, COL_GAIN, sep = " / "), "Colours of the loss / no change / gain classification"),
    c("FORCE_RECOMPUTE", v(FORCE_RECOMPUTE), "TRUE: ignore existing intermediate files and recompute everything"),
    c("REUSE_INTERMEDIATE_FROM", v(REUSE_INTERMEDIATE_FROM), "Previous run whose intermediate files can be reused"),
    c("REUSE_CHECK", v(REUSE_CHECK), "TRUE: reuse only if the data-related settings match the previous run"),
    c("REUSE_UNSIGNED_RUNS", v(REUSE_UNSIGNED_RUNS), "TRUE: also reuse runs made before the compatibility check existed (checked only partially)")
  )
  sat_files <- tryCatch(basename(list_satellite_files()), error = function(e) character(0))
  lines <- c("# Run settings", "",
             paste0("Run folder: `", basename(RUN_DIR), "` (written ", format(Sys.time(), "%Y-%m-%d %H:%M"), ")"), "",
             paste0("**TA outside 20.5-30.5 degC: `", TA_OUT_OF_RANGE, "`** - ", ta_meaning), "",
             "## Switches", "", "| Switch | Value | Meaning |", "|---|---|---|",
             paste0("| `", sw[, 1], "` | ", sw[, 2], " | ", sw[, 3], " |"), "",
             "## Reuse of intermediate files from another run", "", paste0("- ", REUSE_STATUS$notes), "",
             "## Data", "", paste0("- Satellite files: ", length(sat_files), " in `", SAT_DIR, "`"),
             paste0("- Projections: `", PROJ_DIR, "`"), "")
  writeLines(lines, file.path(DOC_DIR, "Run_settings.md"))
  invisible(NULL)
}

# ---- 2. Thermal adequacy (TA) -----------------------------------------------
# Linear interpolation of the TA curve (TA_MIDS, TA_DENSITY) at the given temperature(s).
# As in the original calcular_idoneidad(), approx() does NOT extrapolate: temperatures outside
# 20.5-30.5 degC have no TA. What happens then depends on out_of_range (default: the
# TA_OUT_OF_RANGE switch of 00_config.R):
#   "NA"   : TA stays NA and is dropped when averaging (days, model-years)
#   "zero" : TA = 0; only missing temperatures (NA, e.g. land) stay NA
thermal_adequacy <- function(temp, mids = TA_MIDS, density = TA_DENSITY, out_of_range = TA_OUT_OF_RANGE) {
  ta <- approx(mids, density, xout = temp)$y
  if (out_of_range == "zero") ta[which(is.na(ta) & !is.na(temp))] <- 0
  ta
}

# Annual TA mean and within-year SD per cell, for the chosen TA_OUT_OF_RANGE, from the sums and
# day counts saved by process_satellite_year() (one list element = one year):
#   "NA"   : over the days with TA defined (n_ta)    "zero": over all days with SST (n_sst)
ta_from_sums <- function(x, mode = TA_OUT_OF_RANGE) {
  n  <- if (mode == "zero") x$n_sst else x$n_ta
  x$ta_anual <- x$ta_sum / n                                    # NaN where n = 0 (like mean(numeric(0)))
  v <- (x$ta_sum2 - x$ta_sum^2 / n) / (n - 1)                   # sample variance from the sums
  x$ta_sd <- ifelse(n > 1, sqrt(pmax(v, 0)), NA_real_)
  x
}

# Apply ta_from_sums() to the yearly list of TA. Older results (annual means only) are valid
# for the "NA" setting only.
ta_fields <- function(data_list, mode = TA_OUT_OF_RANGE) {
  lapply(data_list, function(x) {
    if (!is.null(x$ta_sum)) return(ta_from_sums(x, mode))
    if (mode == "NA" && !is.null(x$ta_anual)) return(x)
    stop("The saved satellite TA has no day counts, needed for TA_OUT_OF_RANGE = \"zero\". ",
         "Set FORCE_RECOMPUTE <- TRUE (or delete the *_Spatial_TA.rds files) and run step 02 once.", call. = FALSE)
  })
}

# Remove the intermediate files that depend on TA_OUT_OF_RANGE when the setting changed since
# they were written (stamp in intermediate/ta_mode.txt). Called at the start of steps 02-05.
sync_ta_mode <- function() {
  stamp <- file.path(INT_DIR, "ta_mode.txt")
  old <- if (file.exists(stamp)) readLines(stamp, 1) else NA_character_
  if (!is.na(old) && old != TA_OUT_OF_RANGE) {
    stale <- c(list.files(INT_DIR, pattern = "_TA_.*\\.csv$", full.names = TRUE),
               file.path(INT_DIR, c("Projection_tables.rds", "colour_scales.rds")))
    unlink(stale[file.exists(stale)])
    log_msg("TA_OUT_OF_RANGE changed (", old, " -> ", TA_OUT_OF_RANGE, "): TA-dependent intermediate files removed")
  }
  writeLines(TA_OUT_OF_RANGE, stamp)
  invisible(NULL)
}

# ---- 3. Historical (satellite) processing -------------------------------------
# Paths of all yearly NetCDF files in SAT_DIR, ordered by the year in the file name
list_satellite_files <- function(dir = SAT_DIR) {
  files <- list.files(dir, pattern = "\\.nc$", full.names = TRUE)
  if (length(files) == 0) stop("No .nc files found in ", dir, call. = FALSE)
  years <- as.numeric(gsub(".*_(\\d{4})-.*", "\\1", basename(files)))
  if (anyDuplicated(years)) warning("Several files share the same year in ", dir)
  files[order(years)]
}

# Read one yearly daily-SST file, cut it to the area p and return, per cell, the annual mean
# and within-year SD of SST (degC) and the sums/day counts of the daily TA (see ta_from_sums()).
process_satellite_year <- function(file_path, p) {
  tryCatch({
    log_msg("  Processing: ", basename(file_path))
    nc <- nc_open(file_path)
    on.exit(nc_close(nc), add = TRUE)

    # as.vector(): ncvar_get() returns 1-d arrays, which break expand.grid()/write_csv() later
    lon   <- as.vector(ncvar_get(nc, SAT_VARS$lon))
    lat   <- as.vector(ncvar_get(nc, SAT_VARS$lat))
    times <- as.vector(ncvar_get(nc, SAT_VARS$time))
    time_units <- ncatt_get(nc, SAT_VARS$time, "units")$value      # how to interpret 'times'
    unit_secs  <- switch(tolower(strsplit(time_units, " ")[[1]][1]),     # "seconds since ..." etc.
                         seconds = 1, minutes = 60, hours = 3600, days = 86400,
                         stop("Unknown time unit: ", time_units))
    fecha_base <- as.POSIXct(substr(trimws(sub(".*since ", "", time_units)), 1, 10), tz = "UTC")
    year <- unique(format(as.Date(fecha_base + times * unit_secs, tz = "UTC"), "%Y"))

    lon_idx <- which(lon >= p$lon_min & lon <= p$lon_max)
    lat_idx <- which(lat >= p$lat_min & lat <= p$lat_max)
    if (length(lon_idx) == 0 || length(lat_idx) == 0) {
      stop("No grid cells inside the area. File longitudes range ", round(min(lon), 2), " to ", round(max(lon), 2),
           " (stored as 0-360?)")
    }
    if (any(diff(lon_idx) != 1) || any(diff(lat_idx) != 1)) stop("Selected cells are not contiguous in the file grid")
    sst_kelvin <- ncvar_get(nc, SAT_VARS$sst,
                            start = c(min(lon_idx), min(lat_idx), 1),
                            count = c(length(lon_idx), length(lat_idx), -1))
    sst <- sst_kelvin - 273.15                                     # Kelvin -> Celsius
    # Daily TA, NA outside 20.5-30.5 degC. Instead of one annual mean we keep, per cell, the sums
    # and day counts: the annual mean and SD for BOTH TA_OUT_OF_RANGE settings follow from them
    # (ta_from_sums()), so switching the setting does not require reading the files again.
    ta <- array(thermal_adequacy(as.vector(sst), out_of_range = "NA"), dim = dim(sst))

    list(
      sst = list(year = year, lon = lon[lon_idx], lat = lat[lat_idx],
                 sst_anual = apply(sst, c(1, 2), mean, na.rm = TRUE),
                 sst_sd    = apply(sst, c(1, 2), sd,   na.rm = TRUE)),
      ta  = list(year = year, lon = lon[lon_idx], lat = lat[lat_idx],
                 ta_sum  = rowSums(ta,   na.rm = TRUE, dims = 2),   # sum of daily TA
                 ta_sum2 = rowSums(ta^2, na.rm = TRUE, dims = 2),   # sum of squares
                 n_ta    = rowSums(!is.na(ta),  dims = 2),          # days with TA defined
                 n_sst   = rowSums(!is.na(sst), dims = 2))          # days with SST
    )
  }, error = function(e) {
    log_msg("  ERROR processing ", file_path, ": ", conditionMessage(e))
    NULL
  })
}

# Mean and SD across the elements of a list of equally sized matrices (e.g. across years),
# cell by cell, ignoring NA. All-NA cells give NaN (mean) and NA (SD), as mean()/sd() do.
across_mean_sd <- function(mats) {
  d <- dim(mats[[1]])
  m <- matrix(unlist(mats, use.names = FALSE), nrow = prod(d), ncol = length(mats))
  n  <- rowSums(!is.na(m))
  mu <- rowSums(m, na.rm = TRUE) / n
  ss <- rowSums((m - mu)^2, na.rm = TRUE)
  list(mean = matrix(mu, d[1], d[2]),
       sd   = matrix(ifelse(n > 1, sqrt(ss / (n - 1)), NA_real_), d[1], d[2]))
}

# From the yearly list of one region and analysis ("SST" or "TA") build the five tables:
# SpatialMean, SpatialIntraAnnualVariability, SpatialInterAnnualVariability, SpatialDiff
# (data frames lon/lat/value) and TemporalMean+StandardDeviation (Year, data_Mean, data_SD)
combine_historical <- function(data, analysis) {
  f_ann <- if (analysis == "SST") "sst_anual" else "ta_anual"
  f_sd  <- if (analysis == "SST") "sst_sd"    else "ta_sd"
  ann <- lapply(data, `[[`, f_ann)
  sds <- lapply(data, `[[`, f_sd)
  lon_v <- as.numeric(data[[1]]$lon); lat_v <- as.numeric(data[[1]]$lat)    # plain vectors
  grid <- data.frame(lon = rep(lon_v, times = length(lat_v)), lat = rep(lat_v, each = length(lon_v)))
  as_table <- function(mat, col) { d <- grid; d[[col]] <- as.vector(mat); d }

  inter <- across_mean_sd(ann)    # mean and SD (across years) of the annual mean
  intra <- across_mean_sd(sds)    # mean (across years) of the within-year SD
  diffs <- lapply(seq_len(length(ann) - 1), function(i) ann[[i + 1]] - ann[[i]])

  list(
    SpatialMean                   = as_table(inter$mean, "mean_data_all_years"),
    SpatialIntraAnnualVariability = as_table(intra$mean, "mean_data_all_years"),
    SpatialInterAnnualVariability = as_table(inter$sd,   "mean_data_all_years"),
    SpatialDiff                   = as_table(across_mean_sd(diffs)$mean, "difference"),   # mean of the available differences
    `TemporalMean+StandardDeviation` = data.frame(
      Year      = vapply(data, function(x) as.numeric(x$year), numeric(1)),
      data_Mean = vapply(ann,  mean, numeric(1), na.rm = TRUE),   # region mean of the annual means
      data_SD   = vapply(sds,  mean, numeric(1), na.rm = TRUE))   # region mean of the within-year SD
  )
}

# Per-pixel OLS trend (value ~ year) in parallel. Returns lon, lat, slope, p-value and a flag
# `constant` for series with a single value (slope 0, p 1: nothing to test). Cells without enough
# data are dropped. value_field is "sst_anual" or "ta_anual".
compute_trend <- function(data_list, value_field) {
  years   <- vapply(data_list, function(x) as.numeric(x$year), numeric(1))
  lon_vec <- as.vector(data_list[[1]]$lon)   # plain vectors (older rds files hold 1-d arrays)
  lat_vec <- as.vector(data_list[[1]]$lat)
  lat_dim <- length(lat_vec)
  lon_dim <- length(lon_vec)

  `%dopar%` <- foreach::`%dopar%`
  cl <- parallel::makeCluster(N_CORES)
  doParallel::registerDoParallel(cl)
  on.exit(parallel::stopCluster(cl), add = TRUE)

  res <- foreach::foreach(i = seq_len(lon_dim), .combine = "c") %dopar% {
    column <- vector("list", lat_dim)
    for (j in seq_len(lat_dim)) {
      series <- vapply(data_list, function(x) x[[value_field]][i, j], numeric(1))
      ok <- is.finite(series)
      if (sum(ok) > 2 && length(unique(series[ok])) == 1) {
        column[[j]] <- list(slope = 0, pvalue = 1, constant = TRUE)   # constant series (e.g. always TA = 0): no trend to test
      } else if (sum(ok) > 2) {
        s <- summary(lm(series[ok] ~ years[ok]))$coefficients
        column[[j]] <- list(slope = s[2, 1], pvalue = s[2, 4], constant = FALSE)
      } else {
        column[[j]] <- list(slope = NA_real_, pvalue = NA_real_, constant = FALSE)
      }
    }
    list(column)
  }

  slope <- matrix(NA_real_, lon_dim, lat_dim)
  pval  <- matrix(NA_real_, lon_dim, lat_dim)
  const <- matrix(FALSE, lon_dim, lat_dim)
  for (i in seq_len(lon_dim)) for (j in seq_len(lat_dim)) {
    slope[i, j] <- res[[i]][[j]]$slope
    pval[i, j]  <- res[[i]][[j]]$pvalue
    const[i, j] <- res[[i]][[j]]$constant
  }
  # lon varies fastest (same order as as.vector() of a [lon, lat] matrix)
  out <- data.frame(lon = as.numeric(rep(lon_vec, times = lat_dim)),
                    lat = as.numeric(rep(lat_vec, each = lon_dim)),
                    slope = as.vector(slope), pvalue = as.vector(pval), constant = as.vector(const))
  out[!is.na(out$slope), ]
}

# Linear regression statistics of a region-mean annual series (columns Year, data_Mean)
trend_stats <- function(series) {
  m <- lm(data_Mean ~ Year, data = series)
  s <- summary(m)
  ci <- confint(m, "Year", level = 0.95)
  data.frame(n_years = nrow(series),
             slope_per_year = coef(m)[["Year"]], slope_per_decade = 10 * coef(m)[["Year"]],
             ci95_low = ci[1], ci95_high = ci[2],
             p_value = s$coefficients["Year", "Pr(>|t|)"],
             r_squared = s$r.squared, r_squared_adj = s$adj.r.squared,
             row.names = NULL)
}

# ---- 4. Projections (CMIP6, Copernicus Atlas) -----------------------------------
proj_map_file    <- function(term, scen) file.path(PROJ_DIR, term, paste0(scen, "_TROPIC_CMIP6-MeanSST"), "map.nc")
proj_series_file <- function(scen)       file.path(PROJ_DIR, "long_term", paste0(scen, "_TROPIC_sst-CMIP6_timeseries.csv"))

# Read a time-mean SST map (lon, lat, sst in degC) of the Atlas
read_projection_map <- function(nc_file) {
  nc <- nc_open(nc_file)
  on.exit(nc_close(nc))
  grid <- expand.grid(lon = as.vector(ncvar_get(nc, PROJ_VARS$lon)), lat = as.vector(ncvar_get(nc, PROJ_VARS$lat)))
  grid$sst <- as.vector(ncvar_get(nc, PROJ_VARS$sst))        # matrix [lon, lat] -> vector
  grid
}

# Keep the cells inside an area (an element of AREA_PARAMS)
crop_to_area <- function(df, area) {
  dplyr::filter(df, between(lon, area$lon_min, area$lon_max), between(lat, area$lat_min, area$lat_max))
}

# SST and TA maps of the three scenarios of one horizon (named list of data frames)
load_term_maps <- function(term) {
  area <- AREA_PARAMS[[PROJECTION_REGION]]
  setNames(lapply(SCENARIOS, function(scen) {
    read_projection_map(proj_map_file(term, scen)) %>%
      crop_to_area(area) %>%
      mutate(TA = thermal_adequacy(sst))
  }), SCENARIOS)
}

# One row per grid cell, columns sst_<ssp> and TA_<ssp>, keeping only the cells with SST in
# EVERY scenario (all panels and statistics use the same cells). TA may be NA (SST outside
# 20.5-30.5 degC). For every pair (cooler, hotter) two difference columns are added:
#   TA_diff_<hot>_<cool>  = TA(hotter) - TA(cooler)   negative = the hotter scenario LOSES adequacy
#   SST_diff_<hot>_<cool> = SST(hotter) - SST(cooler) positive = warming
combine_scenarios <- function(maps) {
  wide <- bind_rows(maps, .id = "scenario") %>%
    pivot_wider(names_from = scenario, values_from = c(sst, TA)) %>%
    drop_na(starts_with("sst_"))
  for (p in SCENARIO_PAIRS) {
    cool <- p[1]; hot <- p[2]
    wide[[paste0("TA_diff_",  hot, "_", cool)]] <- wide[[paste0("TA_",  hot)]] - wide[[paste0("TA_",  cool)]]
    wide[[paste0("SST_diff_", hot, "_", cool)]] <- wide[[paste0("sst_", hot)]] - wide[[paste0("sst_", cool)]]
  }
  wide
}

# CMIP6 SST series of one scenario in long format (Year, Scenario, Model, SST in degC)
read_projection_series <- function(scen) {
  read_csv(proj_series_file(scen), skip = 1, col_types = cols(.default = col_double())) %>%
    mutate(Scenario = scen) %>%
    pivot_longer(-c(Year, Scenario), names_to = "Model", values_to = "SST") %>%
    filter(!is.na(SST))
}

# Centred 5-point moving average, ignoring NA (first and last two values are NA)
roll_mean5 <- function(x) {
  n <- length(x)
  vapply(seq_len(n), function(i) if (i < 3 || i > n - 2) NA_real_ else mean(x[(i - 2):(i + 2)], na.rm = TRUE), numeric(1))
}

# ---- 5. Colour scales ---------------------------------------------------------------
# Scale from a data range: breaks = pretty(); limits = first and last break (so no cell can
# fall outside the scale). symmetric = TRUE gives limits -L..+L for zero-centred maps.
make_scale <- function(lo, hi, symmetric = FALSE, n = 6) {
  if (symmetric) {
    m <- max(abs(c(lo, hi)))
    brks <- pretty(c(-m, m), n = n)
    m <- max(abs(brks))
    return(list(limits = c(-m, m), breaks = brks))
  }
  brks <- pretty(c(lo, hi), n = n)
  list(limits = range(brks), breaks = brks)
}

.scale_env <- new.env()   # holds the scales computed by 06_colour_scales.R

# Scale of a historical dataset: group (e.g. "Tropic"), analysis ("SST"/"TA"), dataset name
get_scale <- function(group, analysis, dataset) {
  if (is.null(.scale_env$scales)) {
    f <- file.path(INT_DIR, "colour_scales.rds")
    if (!file.exists(f)) stop("Run 06_colour_scales.R first.", call. = FALSE)
    .scale_env$scales <- readRDS(f)
  }
  sc <- .scale_env$scales$hist[[group]][[analysis]][[dataset]]
  if (is.null(sc)) stop("No colour scale for ", group, "/", analysis, "/", dataset, call. = FALSE)
  sc
}

# Scale of the projection differences: "sst_diff" or "ta_diff"
get_proj_scale <- function(name) {
  get_scale(REGION_GROUPS[[PROJECTION_REGION]], "SST", "SpatialMean")   # loads the scales
  .scale_env$scales$proj[[name]]
}

# ---- 6. Plotting -----------------------------------------------------------------------
lab_lon <- function(x) paste0(abs(x), "\u00b0", ifelse(x < 0, "W", ifelse(x > 0, "E", "")))
lab_lat <- function(x) paste0(abs(x), "\u00b0", ifelse(x < 0, "S", ifelse(x > 0, "N", "")))
panel_label <- function(i) paste0(letters[i], ") ")

# One theme for every figure (same font family and sizes everywhere)
theme_pub <- function(legend = "bottom") {
  theme_minimal(base_size = FONT_BASE, base_family = FONT_FAMILY) +
    theme(
      plot.title    = element_text(face = "bold", size = FONT_BASE + 1, hjust = 0, margin = margin(0, 0, 2, 0)),
      plot.subtitle = element_text(size = FONT_BASE - 1, hjust = 0, colour = "grey25", margin = margin(0, 0, 3, 0)),
      plot.caption  = element_text(size = FONT_BASE - 1.5, hjust = 0, colour = "grey25"),
      axis.title    = element_text(size = FONT_BASE),
      axis.text     = element_text(size = FONT_BASE - 1, colour = "black"),
      axis.ticks    = element_line(colour = "black", linewidth = 0.25),
      panel.grid.minor = element_blank(),
      panel.grid.major = element_line(colour = "grey92", linewidth = 0.2),
      panel.border  = element_rect(colour = "black", fill = NA, linewidth = 0.3),
      legend.position = legend,
      legend.title  = element_text(size = FONT_BASE, face = "bold"),
      legend.text   = element_text(size = FONT_BASE - 1),
      legend.title.position = "top",
      legend.key.width  = unit(1.3, "cm"),
      legend.key.height = unit(0.25, "cm"),
      legend.frame  = element_rect(colour = "black", linewidth = 0.3),
      legend.ticks  = element_line(colour = "black", linewidth = 0.3),
      legend.margin = margin(0, 0, 0, 0),
      plot.margin   = margin(3, 5, 3, 3)
    )
}

# Look of the historical figures of the original pipeline: large titles, enlarged legend on the right
theme_overview <- function() {
  theme_minimal(base_family = FONT_FAMILY) +
    theme(plot.title    = element_text(hjust = 0, face = "bold", size = 13),
          plot.subtitle = element_text(size = 11),
          legend.position = "right",
          legend.key.height = unit(1.4, "cm"), legend.key.width = unit(0.7, "cm"),
          legend.title = element_text(size = 13, face = "bold"),
          legend.text  = element_text(size = 11))
}

# Globe with the area's rectangle (orthographic view), as in the original pipeline. Needs sf and
# rnaturalearth; without them a plain rectangle map is drawn so the figure layout is unchanged.
.world_cache <- new.env()
make_locator_map <- function(area) {
  have_sf <- all(vapply(c("sf", "rnaturalearth", "rnaturalearthdata"), requireNamespace, logical(1), quietly = TRUE))
  if (!have_sf) {
    return(ggplot() +
      annotation_borders("world", colour = "black", fill = "lightgray", linewidth = 0.1) +
      annotate("rect", xmin = area$lon_min, xmax = area$lon_max, ymin = area$lat_min, ymax = area$lat_max,
               fill = alpha("pink", 0.5), colour = "red", linewidth = 1) +
      coord_fixed(xlim = c(-100, 20), ylim = c(-35, 36), expand = FALSE) + theme_void())
  }
  if (is.null(.world_cache$world)) .world_cache$world <- rnaturalearth::ne_countries(scale = "medium", returnclass = "sf")
  proj <- "+proj=ortho +lat_0=7.5 +lon_0=-26.5"
  rectangle <- sf::st_polygon(list(matrix(
    c(area$lon_min, area$lat_min, area$lon_max, area$lat_min, area$lon_max, area$lat_max,
      area$lon_min, area$lat_max, area$lon_min, area$lat_min), ncol = 2, byrow = TRUE))) %>%
    sf::st_sfc(crs = 4326) %>% sf::st_transform(proj)
  ggplot() +
    geom_sf(data = .world_cache$world, fill = "lightgray", color = "black", linewidth = 0.1) +
    geom_sf(data = rectangle, fill = alpha("pink", 0.5), color = "red", linewidth = 1) +
    coord_sf(crs = proj, expand = FALSE, default_crs = sf::st_crs(4326)) +
    theme_void()
}

# Raster map with coastlines on top (land in white).
#   fill        : column to colour by (string); colours: palette (or named vector if discrete)
#   sc          : list(limits, breaks) from get_scale()/make_scale()
#   centre_zero : diverging maps, white = 0 (needs symmetric limits)
#   discrete    : fill is a factor and colours a named vector
#   overview    : TRUE = look of the original historical figures (theme_overview(): large titles,
#                 big legend on the right); FALSE = compact look (theme_pub()) used for the projections
#   na_colour   : colour of NA/NaN cells (grey by default; white if TA_NA_BLANK for TA maps)
plot_map <- function(data, fill, title, label = "", colours, sc = list(limits = NULL, breaks = waiver()),
                     legend_name = NULL, subtitle = NULL, centre_zero = FALSE, discrete = FALSE,
                     area = AREA_PARAMS[[PROJECTION_REGION]], axis_titles = TRUE, na_colour = COL_OOR,
                     overview = FALSE) {
  fill_scale <- if (discrete) {
    scale_fill_manual(values = colours, name = legend_name, drop = FALSE)
  } else {
    scale_fill_gradientn(colours = colours, limits = sc$limits, breaks = sc$breaks,
                         name = legend_name, na.value = na_colour, oob = scales::squish,
                         values = if (centre_zero) rescale(c(sc$limits[1], 0, sc$limits[2])) else NULL)
  }
  p <- ggplot(data, aes(x = lon, y = lat, fill = .data[[fill]])) +
    geom_raster() +
    annotation_borders("world", colour = "black", fill = "white", linewidth = 0.15) +
    coord_fixed(xlim = c(area$lon_min, area$lon_max), ylim = c(area$lat_min, area$lat_max), expand = FALSE) +
    scale_x_continuous(labels = lab_lon, n.breaks = 4) +
    scale_y_continuous(labels = lab_lat, n.breaks = 3) +
    fill_scale +
    labs(title = paste0(label, title), subtitle = subtitle, x = "Longitude", y = "Latitude") +
    (if (overview) theme_overview() else theme_pub())
  if (!axis_titles) p <- p + theme(axis.title = element_blank())
  p
}

# Save a figure as PNG (DPI) and PDF (vector) in figures/ and register it with its description
save_fig <- function(plot, name, width, height, description) {
  png_file <- file.path(FIG_DIR, paste0(name, ".png"))
  pdf_file <- file.path(FIG_DIR, paste0(name, ".pdf"))
  if (requireNamespace("ragg", quietly = TRUE)) {
    ggsave(png_file, plot, width = width, height = height, dpi = DPI, device = ragg::agg_png, bg = "white")
  } else {
    ggsave(png_file, plot, width = width, height = height, dpi = DPI, type = "cairo", bg = "white")
  }
  ggsave(pdf_file, plot, width = width, height = height, device = cairo_pdf)
  register("figure", paste0(name, ".png / .pdf"), description)
  log_msg("Figure saved: ", name, " (", width, " x ", height, " in)")
  invisible(plot)
}

# Height (inches) of one map panel of a given width: map area (keeps the lat/lon aspect of
# the region) + title, axis labels and horizontal colour bar. Used to size every figure.
map_h <- function(area, width) {
  width * 0.78 * (area$lat_max - area$lat_min) / (area$lon_max - area$lon_min) + 0.85
}

# ---- 12. Compatibility check and run-settings printout (every time this file is sourced) -------------
REUSE_STATUS <- check_reuse()
for (m in REUSE_STATUS$notes) log_msg("Reuse: ", m)
check_run_signature()
try(write_run_settings(), silent = TRUE)

PIPELINE_READY <- TRUE
