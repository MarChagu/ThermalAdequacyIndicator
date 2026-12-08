---

editor_options: 
  markdown: 
    wrap: 72
---

# Thermal adequacy (TA) pipeline for bigeye tuna larvae in the Tropical Atlantic

R pipeline that processes the satellite sea surface temperature (SST) record (1982-2021) and CMIP6 projections (SSP1-2.6, SSP2-4.5, SSP5-8.5) and computes a **Thermal Adequacy indicator (TA)** derived from the relationship between SST and bigeye tuna (*Thunnus obesus*) larval occurrence (Reglero et al. 2014, *Mar Ecol Prog Ser* 501:207-224). The same code processes both datasets with the **same TA method, colours, fonts and figure sizes**, so that they can be compared directly.

[![DOI](https://zenodo.org/badge/DOI/10.5281/zenodo.XXXXXXX.svg)](https://doi.org/10.5281/zenodo.XXXXXXX) <!-- FILL: DOI badge from Zenodo -->

## Citation

If you use this code, please cite it (see `CITATION.cff`; GitHub shows a "Cite this repository" button):

> Chaguaceda Sarmiento, M. (2026). *Thermal Adequacy (TA) pipeline for bigeye tuna larvae in the Tropical Atlantic* (v1.0.0). Zenodo. <https://doi.org/10.5281/zenodo.XXXXXXX> <!-- FILL -->

and the associated article: <!-- FILL: full reference of the article when published -->

## License

Released under the **PolyForm Noncommercial License 1.0.0** (see `LICENSE`). The code is free to use, modify and share for noncommercial purposes, including research, education and use by public research or non-profit organisations, as long as the copyright notice is kept. **Commercial use requires a separate agreement**: contact <!-- FILL: contact e-mail -->.

## Data (not included)

The input data are not stored in this repository. Download them and set the folder in `DATA_DIR` (`00_config.R`). Their own terms of use apply.

- **Historical SST**: ESA SST CCI / C3S global SST reprocessed analysis (E.U. Copernicus Marine Service, DOI 10.48670/moi-00169); one daily NetCDF file per year, 1982-2021, in `<DATA_DIR>/satellite/`.
- **CMIP6 SST projections**: gridded dataset underpinning the Copernicus Interactive Climate Atlas (Copernicus Climate Change Service, DOI 10.24381/cds.h35hb680), in `<DATA_DIR>/projection/`:
  - `<term>/<ssp>_TROPIC_CMIP6-MeanSST/map.nc` (time-mean SST maps; `<term>` = `near_term`, `medium_term`, `long_term`)
  - `long_term/<ssp>_TROPIC_sst-CMIP6_timeseries.csv` (annual SST of each model)
- **TA curve**: relative larval density per 1 degC SST bin, from Reglero et al. (2014); stored in `00_config.R` (`TA_MIDS`, `TA_DENSITY`).

## How to run

1.  Download or clone this repository and set the R working directory to its folder.
2.  Edit `00_config.R` (data paths, options). It is the only file you need to change. In particular, set `DATA_DIR`, and leave `REUSE_INTERMEDIATE_FROM <- NULL` unless you want to reuse the intermediate files of a previous run.
3.  `source("run_all.R")`. Each step can also be sourced alone (it loads the configuration itself).

| Step | Script | What it does |
|------------------------|------------------------|------------------------|
| 00 | `00_config.R` | Paths, regions, scenarios, TA curve, fonts, colours, options |
| 01 | `01_functions.R` | Every function (see `docs/FUNCTIONS.md`) |
| 02 | `02_process_satellite.R` | Daily satellite SST to annual SST and TA per cell |
| 03 | `03_trend_analysis.R` | Per-pixel linear trend of SST and TA |
| 04 | `04_combine_historical.R` | Means, variability, year-to-year change and regional series |
| 05 | `05_process_projections.R` | CMIP6 maps (3 horizons) and annual series of the models |
| 06 | `06_colour_scales.R` | Colour scales shared by all figures |
| 07 | `07_figures_historical.R` | Historical figures |
| 08 | `08_figures_projections.R` | Projection maps, differences and loss/gain classification |
| 09 | `09_figures_timeseries.R` | Satellite + projection time series, method checks |
| 10 | `10_tables_and_report.R` | Comparison tables, report, documentation |

## Repository contents

```         
00_config.R ... 10_tables_and_report.R, run_all.R   pipeline scripts
docs/FUNCTIONS.md   what each function does
docs/FIGURES.md     how to read the figures
docs/METHODS.md     TA method, conventions and comparability caveats
LICENSE, CITATION.cff, README.md
```

## Output of a run (`DD_MM_YYYY_output`)

Each run creates a folder in `OUTPUT_PARENT` (by default `DATA_DIR`); step 10 copies this README and the files of `docs/` into it and adds the run information (R and package versions, TA setting, files produced).

- `figures/`: every figure as PNG (300 dpi) and PDF (vector). How to read them: `docs/FIGURES.md`.
- `tables/`: CSV and TXT tables with the numbers behind the figures and for the historical vs projection comparison. `Figure_index.csv` and `Table_index.csv` list every file with a one-line description.
- `docs/`: `FUNCTIONS.md`, `FIGURES.md`, `METHODS.md` and `Run_settings.md` (every switch of the run, its value and meaning, and whether intermediate files of another run were reused).
- `intermediate/`: files passed between steps (rds/csv). Slow to produce; reuse them in a new run with `REUSE_INTERMEDIATE_FROM` in `00_config.R`.
- `run_log.txt`, `session_info.txt`: log of the run and R/package versions.

## Requirements

- R packages: ncdf4, dplyr, tidyr, readr, ggplot2 (\>= 3.5.0), patchwork, RColorBrewer, scales, maps, foreach, doParallel.
- Optional: ragg (better PNG text rendering); sf, rnaturalearth and rnaturalearthdata (globe locator map of the historical figures; without them a simple rectangle map is drawn).
- Results of the associated article were obtained with R <!-- FILL: version used for the results, e.g. 4.4.2 -->. The pipeline was also run with R 4.6.2 (see `session_info.txt` of each run for package versions).
