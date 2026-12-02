# One row per variable. To add a variable, add a row here, run this script, and
# list it in the documentation of `variable` in `tdi_fetch()` (R/server.R).
dfo_registry <- data.frame(
  variable = c("chl", "mld", "sic", "sss", "sst", "wsp"),
  dataset_id = paste0(
    "mpoDailySatelliteData",
    c("Chl", "Mld", "Sic", "Sss", "Sst", "Wsp")
  ),
  long_name = c(
    "Chlorophyll-a concentration",
    "Mixed layer depth",
    "Sea ice concentration",
    "Sea surface salinity",
    "Sea surface temperature",
    "Wind speed"
  ),
  units = c("mg m-3", "m", "%", "g kg-1", "°C", "m s-1"),
  trans = c(
    "log10",
    "identity",
    "identity",
    "identity",
    "identity",
    "identity"
  ),
  # viridisLite palette (`option`) used to map the variable
  palette = c("viridis", "cividis", "mako", "plasma", "inferno", "rocket")
)

usethis::use_data(dfo_registry, overwrite = TRUE)
