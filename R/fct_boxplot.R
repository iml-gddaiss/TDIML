#' Boxplots of the data shown
#'
#' @description The "Plot" tab summarises the values of the maps (see
#' `shown_erddap()` for `shown`) as boxplots. `raster_box()` gives the five
#' numbers of the boxplot of one map, `shown_boxes()` those of several maps,
#' and `plot_boxes()` draws them.
#'
#' The numbers are computed on the scale used for colours (see
#' `scale_values()`), so that the boxplot of a variable mapped on a log scale
#' is that of its logarithm. Whiskers extend to the most extreme value within
#' 1.5 times the interquartile range of the box; values beyond are not drawn
#' (a map has many).
#'
#' @noRd
raster_box <- function(rst, trans) {
  values <- scale_values(terra::values(rst, mat = FALSE), trans)
  values <- values[is.finite(values)]
  if (length(values) == 0) {
    return(NULL)
  }
  stats <- grDevices::boxplot.stats(values, do.out = FALSE)$stats
  if (identical(trans, "log10")) {
    stats <- 10^stats
  }
  data.frame(
    ymin = stats[1],
    lower = stats[2],
    middle = stats[3],
    upper = stats[4],
    ymax = stats[5],
    n = length(values)
  )
}

# One row per label of `shown` with values, in the order of `labels`.
shown_boxes <- function(shown, labels = shown$labels) {
  boxes <- lapply(labels, function(label) {
    box <- raster_box(shown$raster(label), shown$spec$trans)
    if (is.null(box)) {
      return(NULL)
    }
    cbind(label = label, box)
  })
  boxes <- do.call(rbind, boxes)
  if (is.null(boxes)) {
    return(NULL)
  }
  boxes$label <- factor(boxes$label, levels = labels)
  boxes
}

# Boxplots of `boxes` (from shown_boxes()), one per label; the box of
# `highlight` (a label) stands out. `dark` draws for a dark background. `log`
# puts the y-axis on a log scale; by default, when the variable is mapped on
# one. Boxes with a value that is not positive cannot be drawn on a log scale:
# the y-axis then stays linear, and a caption says why.
plot_boxes <- function(
  boxes,
  spec,
  highlight = NULL,
  dark = FALSE,
  log = identical(spec$trans, "log10")
) {
  ink <- if (dark) "#edf3f7" else "#07485e"
  log <- isTRUE(log)
  no_log <- log && !all(boxes$ymin > 0)
  log <- log && !no_log
  boxes$highlight <- boxes$label %in% highlight
  many <- nrow(boxes) > 8
  p <- ggplot2::ggplot(boxes, ggplot2::aes(x = label)) +
    ggplot2::geom_boxplot(
      ggplot2::aes(
        ymin = ymin,
        lower = lower,
        middle = middle,
        upper = upper,
        ymax = ymax,
        fill = highlight
      ),
      stat = "identity",
      colour = ink,
      # a single box does not span the plot
      width = if (nrow(boxes) == 1) 0.3 else 0.6
    ) +
    ggplot2::scale_fill_manual(
      values = c(
        `TRUE` = "#67c78e",
        `FALSE` = if (dark) "#396d7e" else "#cddadf"
      ),
      guide = "none"
    ) +
    ggplot2::scale_x_discrete(drop = FALSE) +
    ggplot2::labs(
      x = NULL,
      y = glue::glue("{spec$long_name} ({spec$units})"),
      caption = if (no_log) {
        "Linear scale: a log scale needs values above zero, and some are not."
      }
    ) +
    ggplot2::theme_minimal(base_size = 16) +
    ggplot2::theme(
      text = ggplot2::element_text(colour = ink),
      axis.text = ggplot2::element_text(colour = ink),
      axis.text.x = if (many) {
        ggplot2::element_text(angle = 45, hjust = 1, colour = ink)
      } else {
        ggplot2::element_text(colour = ink)
      },
      panel.grid.major.x = ggplot2::element_blank(),
      panel.grid = ggplot2::element_line(
        colour = if (dark) "#396d7e" else "#cddadf"
      ),
      plot.background = ggplot2::element_rect(fill = NA, colour = NA),
      plot.caption = ggplot2::element_text(colour = ink, hjust = 0)
    )
  if (log) {
    p <- p + ggplot2::scale_y_log10()
  }
  p
}
