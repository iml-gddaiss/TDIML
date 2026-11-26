#' Data shown on the map
#'
#' @description `r$data` holds the data shown on the map, whichever server
#' they come from: a list with
#' * `source`: `"erddap"` or `"file"`;
#' * `kind`: the kind of data, e.g. `"file_monthly_count"` (see
#'   `kind_label()`); data of the same variable and kind are shown together
#'   (see `add_shown()`);
#' * `spec`: the row of [tdi_datasets()] of the variable, with the name,
#'   units, and scale of the statistic shown;
#' * `labels`: what can be shown (dates, months), listed in "Date shown";
#' * `raster(label)`: a function returning the raster of a label;
#' * `palette`: the palette shared by all labels (see `scaled_palette()`);
#' * `file(label)`: a function returning the file of a label, as a list with
#'   `path` and `name` (the name given to the user).
#'
#' `shown_erddap()` builds it from [tdi_fetch()]; `shown_files()` from the
#' files of [tdi_download()].
#'
#' @noRd
shown_erddap <- function(values, spec) {
  list(
    source = "erddap",
    kind = "erddap_daily",
    spec = spec,
    labels = format(sort(unique(values$time))),
    raster = function(label) data_to_raster(values, spec$variable, label),
    palette = data_palette(values, spec$variable, spec$trans, spec$palette),
    # the netCDF file holds all dates
    file = function(label) {
      list(path = nc_file(values), name = nc_filename(values, spec$variable))
    }
  )
}

#' @param paths Paths to the files downloaded.
#' @param args The arguments of [tdi_download()] (see `files_request()`).
#' @noRd
shown_files <- function(paths, args) {
  spec <- file_spec(args$variable, args$statistic)
  names(paths) <- file_label(paths, args$time_resolution)
  ranges <- lapply(paths, raster_range, trans = spec$trans)
  list(
    source = "file",
    kind = paste("file", args$time_resolution, args$statistic, sep = "_"),
    spec = spec,
    labels = names(paths),
    raster = function(label) terra::rast(paths[[label]]),
    palette = scaled_palette(unlist(ranges), spec$palette),
    file = function(label) {
      list(path = paths[[label]], name = basename(paths[[label]]))
    }
  )
}

# Kinds of data, as listed in "Time resolution".
kind_label <- function(kind) {
  labels <- c(
    file_daily_mean = "Daily",
    erddap_daily = "Daily (ERDDAP server)",
    file_monthly_mean = "Monthly",
    file_monthly_count = "Monthly: number of days",
    file_climatology_mean = "Climatology",
    file_climatology_sd = "Climatology: standard deviation"
  )
  unname(labels[kind])
}

# Name of data in the list of the data kept: its variable and kind.
shown_key <- function(shown) {
  paste(shown$spec$variable, shown$kind, sep = "/")
}

# Add the data downloaded (`new`) to the data kept, a list named by
# shown_key(): with those of the same variable and kind if any (see
# merge_shown()). Without `keep`, only `new` is kept.
add_shown <- function(datasets, new, keep) {
  if (!keep) {
    datasets <- list()
  }
  key <- shown_key(new)
  old <- datasets[[key]]
  datasets[[key]] <- if (is.null(old)) new else merge_shown(old, new)
  datasets
}

# Data of the same variable and kind, shown together: the labels of both, in
# chronological order, with a palette spanning both. A label of both is taken
# from `new`.
merge_shown <- function(old, new) {
  pick <- function(label) if (label %in% new$labels) new else old
  domain <- c(attr(old$palette, "domain"), attr(new$palette, "domain"))
  utils::modifyList(
    new,
    list(
      labels = sort_labels(c(old$labels, new$labels)),
      raster = function(label) pick(label)$raster(label),
      palette = scaled_palette(domain, new$spec$palette),
      file = function(label) pick(label)$file(label)
    )
  )
}

# Labels in chronological order, each once: months of the climatology by
# month, dates and months as text.
sort_labels <- function(labels) {
  if (all(labels %in% month.name)) {
    return(month.name[month.name %in% labels])
  }
  sort(unique(labels))
}

# The data kept, as a data frame of `key` (see shown_key()), `variable`, and
# `kind`.
shown_kinds <- function(datasets) {
  data.frame(
    key = names(datasets) %||% character(),
    variable = vapply(
      datasets,
      function(x) x$spec$variable,
      "",
      USE.NAMES = FALSE
    ),
    kind = vapply(datasets, `[[`, "", "kind", USE.NAMES = FALSE)
  )
}

# Key of the data to show when `variable` is chosen: of the kind shown
# (`current`, a key) when that variable has it, else the first downloaded.
switch_variable <- function(kinds, current, variable) {
  same <- kinds[kinds$variable == variable, ]
  kind <- kinds$kind[kinds$key == current]
  c(same$key[same$kind %in% kind], same$key)[1]
}

# Label shown `step` positions after `label` (before, when negative) in
# `labels`; NULL when there is none.
neighbour_label <- function(labels, label, step) {
  i <- match(label, labels) + step
  if (length(i) != 1 || is.na(i) || i < 1 || i > length(labels)) {
    return(NULL)
  }
  labels[[i]]
}

# Row of tdi_datasets() for a statistic of the file server: counts are a
# number of days, standard deviations are mapped on a linear scale.
file_spec <- function(variable, statistic) {
  spec <- dfo_spec(variable)
  if (statistic == "count") {
    spec$long_name <- glue::glue("{spec$long_name}: number of days")
    spec$units <- "days"
    spec$trans <- "identity"
  }
  if (statistic == "sd") {
    spec$long_name <- glue::glue("{spec$long_name}: standard deviation")
    spec$trans <- "identity"
  }
  spec
}

# What a file shows, from its name: the date of a daily file (2026-04-22),
# the month of a monthly file (2026-04), or the month of the climatology
# (April).
file_label <- function(paths, time_resolution) {
  name <- basename(paths)
  switch(
    time_resolution,
    daily = sub(".*_(\\d{4}-\\d{2}-\\d{2})\\.nc$", "\\1", name),
    monthly = sub(".*_(\\d{4}-\\d{2})-\\d{2}\\.tif$", "\\1", name),
    climatology = month.name[as.integer(sub(".*_(\\d{2})\\.tif$", "\\1", name))]
  )
}

# Range of the values of a raster file, on the scale used for colours.
raster_range <- function(path, trans) {
  values <- scale_values(terra::values(terra::rast(path), mat = FALSE), trans)
  values <- values[is.finite(values)]
  if (length(values) == 0) {
    return(NULL)
  }
  range(values)
}

# Path to the netCDF file behind `values` (from tdi_fetch()); NULL when there
# is none or it has left the cache.
nc_file <- function(values) {
  path <- attr(values, "nc_file")
  if (is.null(path) || !file.exists(path)) {
    return(NULL)
  }
  path
}

# Name of the file given to the user, e.g. TDIML_sst_2026-04-01_2026-04-07.nc
nc_filename <- function(values, variable) {
  dates <- format(range(values$time))
  paste0(paste(c("TDIML", variable, unique(dates)), collapse = "_"), ".nc")
}

# Files downloaded in a session (r$explored): a data frame of `path` and
# `name`, with the files of `shown` (all its labels) added.
add_explored <- function(explored, shown) {
  files <- lapply(shown$labels, shown$file)
  new <- data.frame(
    path = vapply(files, function(f) f$path %||% NA_character_, ""),
    name = vapply(files, `[[`, "", "name")
  )
  out <- rbind(explored, new[!is.na(new$path), ])
  out[!duplicated(out$name, fromLast = TRUE), ]
}

no_explored <- function() {
  data.frame(path = character(), name = character())
}

# Zip the explored files still on disk into `file`, each under its name.
zip_explored <- function(explored, file) {
  explored <- explored[file.exists(explored$path), ]
  dir <- tempfile("TDIML_zip_")
  dir.create(dir)
  on.exit(unlink(dir, recursive = TRUE))
  file.copy(explored$path, file.path(dir, explored$name))
  zip::zip(file, explored$name, root = dir)
  invisible(file)
}
