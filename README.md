# gulfwatch
<!-- badges: start -->
[![R-CMD-check](https://github.com/inSileco/gulfwatch/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/inSileco/gulfwatch/actions/workflows/R-CMD-check.yaml)
[![Lifecycle: experimental](https://img.shields.io/badge/lifecycle-experimental-orange.svg)](https://lifecycle.r-lib.org/articles/stages.html#experimental)
<!-- badges: end -->

gulfwatch downloads daily satellite ocean data for the Estuary and Gulf of
St. Lawrence from the [SLGO ERDDAP server](https://erddap.ogsl.ca/erddap/).

## Installation

```r
# install.packages("devtools")
devtools::install("gulfwatch")
```

## Usage

```r
library(gulfwatch)

sst <- glf_fetch("sst", "2026-04-22")
glf_plot_map(sst)

estuary <- glf_fetch(
  "chl",
  c("2026-06-01", "2026-06-03"),
  latitude = c(48, 49.5),
  longitude = c(-69, -66)
)
glf_plot_map(estuary)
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
template, to download a variable for an area and a date or a period, and map
it:

```r
gulfwatch::run_app()
```

During development, use `source("dev/run_dev.R")`. `app.R` is the entry point
for deployment on Posit Connect.

Settings are in `inst/golem-config.yml`, picked with the `GOLEM_CONFIG_ACTIVE`
environment variable (`default`, `production`, or `dev`):

| Key            | Description                                                       |
|----------------|-------------------------------------------------------------------|
| `log_level`    | Log threshold: `DEBUG`, `INFO`, `WARN`, or `ERROR`.               |
| `map_bbox`     | Default map view and request area (`lng1`, `lat1`, `lng2`, `lat2`). |
| `default_date` | Default date of the request.                                      |

The welcome message is in `inst/app/www/static_docs/disclaimer.md`; the
inSileco brand assets are in `inst/app/insileco/`.


## Data

Fisheries and Oceans Canada, & Laliberté, J. (2026). *Données sur les conditions
océanographiques de surface dans l'estuaire et le golfe du St-Laurent issues
principalement de la télédétection satellitaire* [Data set].
<https://catalogue.ogsl.ca/dataset/ca-cioos_28435c4a-f309-47d1-905c-c89e27a3d3f9>
