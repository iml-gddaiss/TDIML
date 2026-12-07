# TDIML
<!-- badges: start -->
[![R-CMD-check](https://github.com/inSileco/TDIML/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/iml-gddaiss/TDIML/actions/workflows/R-CMD-check.yaml)
[![Lifecycle: stable](https://img.shields.io/badge/lifecycle-stable-brightgreen.svg)](https://lifecycle.r-lib.org/articles/stages.html#stable)
<!-- badges: end -->

TDIML downloads satellite ocean data for the Estuary and Gulf of
St. Lawrence, from two sources:

- the file server of Fisheries and Oceans Canada (`tdi_download()`): daily
  netCDF files, and monthly and climatology GeoTIFF files, for the whole grid;
- the [SLGO ERDDAP server](https://erddap.ogsl.ca/erddap/) (`tdi_fetch()`):
  daily data for an area and a date or a short period.

See the vignette, `vignette("TDIML", package = "TDIML")`, for further
information: how the servers are organised, the data available, caching, and
maps.

## Installation

```r
# install.packages("pak")
pak::pak("iml-gddaiss/TDIML")
```

## Usage

```r
library(TDIML)

# files of the file server, saved to a folder
tdi_download("sst", c("2026-04-01", "2026-04-07"), dest_dir = "data")
tdi_download("chl", c("2025-01-01", "2025-06-01"), "monthly")
tdi_download("sst", 1:3, "climatology", statistic = "sd")

# data of the ERDDAP server, as a data frame
sst <- tdi_fetch("sst", "2026-04-22")
tdi_plot_map(sst)

estuary <- tdi_fetch(
  "chl",
  c("2026-06-01", "2026-06-03"),
  latitude = c(48, 49.5),
  longitude = c(-69, -66)
)
tdi_plot_map(estuary)
```

| `variable` | Description                 |
|------------|-----------------------------|
| `"chl"`    | Chlorophyll-a concentration |
| `"mld"`    | Mixed layer depth           |
| `"sic"`    | Sea ice concentration       |
| `"sss"`    | Sea surface salinity        |
| `"sst"`    | Sea surface temperature     |
| `"wsp"`    | Wind speed                  |

## Shiny app

The package includes a Shiny app, built with
[golem](https://github.com/ThinkR-open/golem) from the inSileco Shiny
template, to explore the data on a map and as boxplots:

```r
TDIML::run_app()
```

The data come from one of three sources, chosen under "Server":

- **File server**: a variable, a time resolution (daily, monthly, or
  climatology), and a date, a month, or a range;
- **ERDDAP server**: a variable, a date or a date range, and an area;
- **Local files**: the files of a local folder (see `path_local` below), read
  without any download. Files are found in any subfolder, and recognised by
  their name only, as on the file server: `sst_daily_2026-04-22.nc`,
  `chl_monthly_2026-04-01.tif`, `chl_monthlycount_2026-04-01.tif`,
  `sst_climatology_04.tif`, or `sst_climatologystandarddeviation_04.tif`.
  The range of the daily or monthly files read is chosen in the data explorer,
  below "Time resolution"; all the files of the climatology are read.

The data explorer lists the variables, time resolutions, and dates
available, and the files explored can be downloaded one by one or as a zip.
Date and month ranges are limited (see `max_days_files` and
`max_months_files` below), which also limits the data plotted and zipped.

`app.R` is the entry point for deployment on Posit Connect.

Settings are in `inst/golem-config.yml`, picked with the `GOLEM_CONFIG_ACTIVE`
environment variable (`default`, `production`, or `dev`):

| Key                | Description                                                                 |
|--------------------|-----------------------------------------------------------------------------|
| `log_level`        | Log threshold: `DEBUG`, `INFO`, `WARN`, or `ERROR`.                         |
| `map_bbox`         | Default map view and request area (`lng1`, `lat1`, `lng2`, `lat2`).         |
| `default_date`     | Default date of the request.                                                |
| `max_days_files`   | Longest date range of daily files, downloaded or read at once (days).       |
| `max_months_files` | Longest month range of monthly files, downloaded or read at once (months). |
| `path_local`       | Folder of the local files.                                                  |
| `path_local_rel`   | `yes`: `path_local` is in the installed package (`inst/`); `no`: an absolute path. |

The demo local files, in `inst/local_files/`, are a small area of the Gulf,
built by `inst/extdata/demo_data.R`.

The welcome message is in `inst/app/www/static_docs/disclaimer.md`; the
inSileco brand assets are in `inst/app/insileco/`.


## Data

Fisheries and Oceans Canada, & Laliberté, J. (2026). *Données sur les conditions
océanographiques de surface dans l'estuaire et le golfe du St-Laurent issues
principalement de la télédétection satellitaire* [Data set].
<https://catalogue.ogsl.ca/dataset/ca-cioos_28435c4a-f309-47d1-905c-c89e27a3d3f9>
