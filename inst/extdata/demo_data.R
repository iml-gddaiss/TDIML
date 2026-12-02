pkgload::load_all(export_all = FALSE, helpers = FALSE, attach_testthat = FALSE)
# downloaded to path0, then cropped and saved to path1 (same file names)
path0 <- "inst/local_files0"
path1 <- "inst/local_files"
for (var in dfo_registry$variable) {
  tdi_download(
    var,
    c("2026-04-01", "2026-04-05"),
    dest_dir = file.path(path0, "daily", var)
  )
  tdi_download(
    var,
    c("2026-04-01"),
    time_resolution = "monthly",
    dest_dir = file.path(path0, "monthly", var)
  )
  tdi_download(
    var,
    4,
    time_resolution = "climatology",
    dest_dir = file.path(path0, "climatology", var)
  )
}

library(terra)
# small area of the northeastern Gulf (1 x 1 degrees)
# 121MB -> 1.5MB
demo_ext <- ext(-61.3, -60.3, 48.4, 49.4)
lsf <- list.files(path0, recursive = TRUE)
for (f in lsf) {
  r <- rast(file.path(path0, f))
  small <- crop(r, demo_ext, snap = "near")
  out <- file.path(path1, f)
  dir.create(dirname(out), recursive = TRUE, showWarnings = FALSE)
  if (grepl("\\.nc$", f)) {
    writeCDF(
      small,
      out,
      varname = varnames(r),
      longname = longnames(r),
      unit = units(r),
      compression = 9,
      overwrite = TRUE
    )
  } else {
    writeRaster(small, out, gdal = "COMPRESS=LZW", overwrite = TRUE)
  }
}
