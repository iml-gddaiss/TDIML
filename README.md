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


## Data

Fisheries and Oceans Canada, & Laliberté, J. (2026). *Données sur les conditions
océanographiques de surface dans l'estuaire et le golfe du St-Laurent issues
principalement de la télédétection satellitaire* [Data set].
<https://catalogue.ogsl.ca/dataset/ca-cioos_28435c4a-f309-47d1-905c-c89e27a3d3f9>
