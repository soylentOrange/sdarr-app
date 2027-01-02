# Run the functions of sdarr

#' Settings selected when the app starts
#' @noRd
default_edition <- "2025"

#' Evaluate a test record
#'
#' @param offset plastic deformation at the yield point, NULL to skip the yield point
#' @param options options beyond the standard, see [search_arguments()]
#'
#' @returns list with result (of [sdarr::sdar()]), yield (see [find_yield()]), and notes on
#'   the yield point
#' @noRd
evaluate_record <- function(data, x, y, edition = "2025", offset = NULL, options = list()) {
  x <- as.name(x)
  y <- as.name(y)
  # quality metrics are part of the result, warnings are not needed
  search <- if (isTRUE(options$downsample)) sdarr::sdar_downsample else sdarr::sdar
  result <- suppressWarnings(do.call(search, c(
    list(data, x, y, verbose = FALSE, plot = FALSE, edition = edition), search_arguments(options)
  )))
  yield <- if (!is.null(offset)) find_yield(data, x, y, offset, result)
  yield$upper <- upper_yield(result, yield)
  list("result" = result, "yield" = yield, "notes" = yield_notes(result, yield))
}

#' Warnings of sdarr on a fit range that is probably not within the linear region
#'
#' The quality metrics may pass nevertheless, e.g. for a toe region with a constant slope.
#'
#' @returns list with a short text (`label`), used next to the quality metrics, an
#'   explanation (`text`), and the `limit` of y that may help. NULL when there is no warning
#' @noRd
fit_range_warning <- function(result) {
  if (isTRUE(result$settings$beyond_yield)) {
    list(
      "label" = "Fit range probably beyond the yield point",
      "text" = paste(
        "The fitted line is far above the start of the test record, so the slope is probably far too",
        "low. Check the plot of the final fit."
      ),
      "limit" = "upper"
    )
  } else if (isTRUE(result$settings$toe)) {
    list(
      "label" = "Fit range probably affected by a toe region",
      "text" = "Slope increases after the start of the fit range. Check the plot of the final fit.",
      "limit" = "lower"
    )
  }
}

#' Range of the Ramberg-Osgood fit in multiples of the offset, the default of sdarr
#' @noRd
fit_interval <- function() eval(formals(sdarr::fit_ramberg_osgood)$interval)

#' Yield point by a Ramberg-Osgood fit and by the offset method
#'
#' @description
#' The fit uses all points around the yield point, so that it is less sensitive to noise. The
#' offset method gives the intersection of the test record with the elastic line shifted by the
#' offset. Both use the final slope of the SDAR-algorithm and are calculated by sdarr.
#'
#' @returns list with the `offset`, the yield point by the `fit` and by the `intersection`
#'   (NA when there is none), the plastic deformation used for the fit (`range`), and the
#'   fitted curve within this range (`curve`, NULL when it is not available)
#' @noRd
find_yield <- function(data, x, y, offset, result) {
  range <- offset * fit_interval()
  yield <- list("offset" = offset, "fit" = NA_real_, "intersection" = NA_real_, "range" = range)
  fit <- tryCatch(
    # missing values are explained by yield_notes(), the exponent is not used
    suppressWarnings(do.call(sdarr::fit_ramberg_osgood, list(
      data, x, y, verbose = FALSE, plot = FALSE, offset = offset, sdar.result = result
    ))),
    # there are neither points around the yield point nor an intersection
    error = function(e) NULL
  )
  if (is.null(fit)) return(yield)

  values <- lapply(fit$ramberg_osgood[c("yield.y", "yield.y.offset", "exponent")], as.numeric)
  yield$fit <- values$yield.y
  yield$intersection <- values$yield.y.offset
  if (!is.na(values$yield.y) && !is.na(values$exponent)) {
    limits <- values$yield.y * (range / offset)^(1 / values$exponent)
    curve <- seq(limits[1], limits[2], length.out = 50)
    yield$curve <- data.frame("x" = as.numeric(fit$fun(curve)), "y" = curve)
  }
  yield
}

#' The yield point to be used: by the fit, or by the offset method when there is no fit
#' @noRd
best_yield <- function(yield) if (is.na(yield$fit)) yield$intersection else yield$fit

#' First maximum of a curve that drops before the yield point is reached
#'
#' @returns data.frame with `x` and `y`, NULL when there is no upper yield point
#' @noRd
upper_yield <- function(result, yield) {
  if (is.null(yield) || is.na(best_yield(yield)) || !is.null(fit_range_warning(result)) || is_noisy(result)) {
    return(NULL)
  }
  data <- used_record(result)
  plastic <- data$x - (data$y - as.numeric(result$sdar$trueIntercept)) / as.numeric(result$sdar$finalSlope)
  reached <- which(plastic >= yield$offset)
  if (length(reached) == 0 || reached[1] == 1) return(NULL)
  first <- which.max(data$y[seq_len(reached[1] - 1)])
  if (data$y[first] > yield_drop * best_yield(yield)) data[first, c("x", "y")]
}

#' The noise exceeds the limit of the standard
#' @noRd
is_noisy <- function(result) {
  noise <- result$Data_Quality_Metrics$Noise
  !isTRUE(noise$x$passed.check) || !isTRUE(noise$y$passed.check)
}

#' Notes on a yield point which is missing or not reliable
#' @noRd
yield_notes <- function(result, yield) {
  if (is.null(yield)) return(character())
  best <- best_yield(yield)
  if (is.na(best)) {
    unit <- attr(result$sdar$y.upperBound, "label", exact = TRUE)
    return(paste0(
      "No yield point: the test record does not intersect the shifted elastic line before its ",
      "maximum of ", trimws(paste(c(format_value(max(used_record(result)$y)), unit), collapse = " ")),
      ". Either the test ended too early, the offset does not match ",
      "the unit of x, or this maximum is the upper yield point."
    ))
  }
  if (!is.null(fit_range_warning(result))) {
    return("The yield point is not reliable because it depends on the slope, which is probably wrong.")
  }
  # marked in the plot and given in the table
  if (!is.null(yield$upper)) return(character())
  if (best < as.numeric(result$sdar$y.upperBound)) {
    # e.g. for a wrong unit of x
    return(paste(
      "The yield point may not be reliable because it is within the linear region used for the slope.",
      "Check the unit of x and the offset."
    ))
  }
  difference <- 100 * abs(yield$intersection / yield$fit - 1)
  if (is.na(yield$fit)) {
    paste(
      "The Ramberg-Osgood fit needs at least five points with a plastic deformation of",
      paste0(paste(signif(yield$range, 3), collapse = " to "), ".")
    )
  } else if (is.na(yield$intersection)) {
    paste(
      "The test record does not intersect the shifted elastic line, so the yield point is only given",
      "by the fit."
    )
  } else if (is_noisy(result)) {
    paste(
      "The noise exceeds the limit. Use the result of the Ramberg-Osgood fit, because the offset",
      "method depends on only a few data points."
    )
  } else if (difference > yield_difference) {
    paste0(
      "The results of both methods differ by ", signif(difference, 2), " %. Check the plot: ",
      "the fit needs a smooth transition from elastic to plastic deformation."
    )
  } else {
    character()
  }
}
# difference of both methods in percent, where the plot should be checked: it is 0.2 % at most for
# the TENSTAND data files of real tensile tests
yield_difference <- 1
# ratio of the first maximum and the yield point for an upper yield point
yield_drop <- 1.01

#' Test record used for the results, without missing values
#'
#' @returns data.frame with x and y, and the labels of the axes as attribute
#' @noRd
used_record <- function(result) {
  plot <- ggplot2::autoplot(result, "otr")
  data <- data.frame(
    "x" = as.numeric(rlang::eval_tidy(plot$mapping$x, plot$data)),
    "y" = as.numeric(rlang::eval_tidy(plot$mapping$y, plot$data))
  )
  attr(data, "axes") <- plot$labels[c("x", "y")]
  data[is.finite(data$x) & is.finite(data$y), ]
}

#' Evaluate several test records with the same settings
#'
#' @param records list from read_records()
#' @param settings list with `edition` and `add_yield` (TRUE for the yield point).
#'   Optional: `offset` (default: depends on the unit, no yield point without a default), the
#'   names of the columns `x` and `y` (default: detect), and `x_unit` and `y_unit` (default:
#'   as given in the files), and the options beyond the standard, see [search_arguments()]
#' @param columns optional list with settings for each of the test records, e.g. when the
#'   names of the columns differ
#' @param progress function, called with the number of each test record
#'
#' @returns list with the evaluations. There is a message in `error` for test records
#'   that can not be evaluated, the others are not affected.
#' @noRd
evaluate_records <- function(records, settings, columns = NULL, progress = function(i) NULL) {
  lapply(seq_along(records), function(i) {
    progress(i)
    record <- records[[i]]
    evaluation <- if (is.null(record$error)) {
      tryCatch(evaluate_with_settings(record$data, c(columns[[i]], settings)),
        error = function(e) list("error" = error_text(e))
      )
    } else {
      record["error"]
    }
    c(list("name" = record$name, "specimen" = tools::file_path_sans_ext(record$name)), evaluation)
  })
}

#' Message of an error, with the names used by the app
#' @noRd
error_text <- function(e) {
  text <- gsub("y.min", "the lower limit of y", trimws(conditionMessage(e)), fixed = TRUE)
  text <- gsub("y.max", "the upper limit of y", text, fixed = TRUE)
  text <- sub("limits given by the lower limit of y and the upper limit of y", "limits of y", text, fixed = TRUE)
  paste0(toupper(substr(text, 1, 1)), substring(text, 2))
}

evaluate_with_settings <- function(data, settings) {
  guess <- guess_columns(names(data))
  # `$` would also find the units
  if (is.null(settings[["x"]])) settings[["x"]] <- guess[1]
  if (is.null(settings[["y"]])) settings[["y"]] <- guess[2]
  if (settings$x == settings$y) stop("Select different columns for x and y.", call. = FALSE)
  for (axis in c("x", "y")) {
    column <- settings[[axis]]
    if (!column %in% names(data)) {
      stop("There is no column \"", column, "\" in this file.", call. = FALSE)
    }
    unit <- paste0(axis, "_unit")
    if (is.null(settings[[unit]])) settings[[unit]] <- unit_of(data, column)
    attr(data[[column]], "label") <- if (nzchar(settings[[unit]])) settings[[unit]]
  }
  yield <- isTRUE(settings$add_yield)
  if (yield && is.null(settings$offset)) settings$offset <- default_offset(settings$x_unit)
  missing_offset <- yield && is.na(settings$offset)
  if (!yield || missing_offset) settings["offset"] <- list(NULL)
  # names shown in the plots
  used <- c(settings$x, settings$y)
  shown <- c(axis_name(settings$x, settings$x_unit), axis_name(settings$y, settings$y_unit))
  named <- stats::setNames(data[used], shown)
  evaluation <- evaluate_record(
    named, shown[1], shown[2], settings$edition, settings$offset, settings
  )
  evaluation$result <- set_slope_unit(evaluation$result, settings)
  if (missing_offset) {
    evaluation$notes <- paste("No yield point:", offset_text(settings$x_unit))
  }
  evaluation$hint <- unit_hint(data[[settings$x]], settings$x_unit, yield)
  evaluation$data <- as.data.frame(
    lapply(data[c(settings$x, settings$y)], as.numeric), check.names = FALSE
  )
  evaluation$settings <- settings
  evaluation
}

#' Group test records with the same columns and units
#'
#' @returns number of the group for each test record, NA for files that can not be read
#' @noRd
group_records <- function(records) {
  keys <- vapply(records, function(record) {
    if (!is.null(record$error)) return(NA_character_)
    names <- names(record$data)
    units <- vapply(names, function(name) unit_of(record$data, name), "")
    paste(names, units, sep = "\r", collapse = "\n")
  }, "")
  match(keys, unique(keys[!is.na(keys)]))
}

#' Select the evaluations without an error
#' @noRd
succeeded <- function(evaluations) {
  Filter(function(evaluation) is.null(evaluation$error), evaluations)
}

#' Plots of the results with a common appearance
#'
#' @param type "record", "tangency", "residuals", "final.fit", or "yield"
#' @noRd
record_plot <- function(evaluation, type, title = NULL) {
  result <- evaluation$result
  plot <- switch(type,
    "record" = plot_record(result),
    "yield" = plot_yield(result, evaluation$yield),
    "final.fit" = {
      plot <- ggplot2::autoplot(result, "final.fit")
      # the label inside the plot is hidden by the curve at the origin
      plot$layers <- Filter(function(layer) !inherits(layer$geom, "GeomText"), plot$layers)
      plot
    },
    ggplot2::autoplot(result, type)
  )
  plot + ggplot2::labs(title = title) + ggplot2::theme_bw(base_size = 12) +
    ggplot2::theme(
      legend.position = "top", legend.justification = "left",
      legend.text = ggplot2::element_text(size = 9), legend.margin = ggplot2::margin(),
      legend.box.margin = ggplot2::margin(), legend.box = "vertical",
      legend.box.just = "left", legend.spacing.y = ggplot2::unit(2, "pt"),
      plot.title = ggplot2::element_text(size = 12),
      # space for the last label of the x-axis
      plot.margin = ggplot2::margin(5, 14, 5, 5),
      panel.grid.minor = ggplot2::element_blank()
    )
}

#' Original test record with the final slope
#' @noRd
plot_record <- function(result) {
  data <- used_record(result)
  labels <- attr(data, "axes")
  # the line ends at the limits of the test record
  slope <- as.numeric(result$sdar$finalSlope)
  intercept <- as.numeric(result$sdar$trueIntercept)
  y <- range(data$y, na.rm = TRUE)
  line <- data.frame("x" = sort((y - intercept) / slope))
  line$x <- pmin(pmax(line$x, min(data$x, na.rm = TRUE)), max(data$x, na.rm = TRUE))
  line$y <- intercept + slope * line$x

  colors <- c("test record" = "red", "final slope" = "black")
  ggplot2::ggplot(data, ggplot2::aes(.data$x, .data$y)) +
    ggplot2::geom_path(ggplot2::aes(color = "test record"), na.rm = TRUE) +
    ggplot2::geom_line(ggplot2::aes(color = "final slope"), data = line, linetype = "dashed") +
    ggplot2::scale_color_manual(
      name = NULL, values = colors, breaks = names(colors),
      guide = ggplot2::guide_legend(override.aes = list(linetype = c("solid", "dashed")))
    ) +
    ggplot2::labs(x = labels$x, y = labels$y)
}

#' Vicinity of the yield point
#'
#' @description
#' It is hardly visible in the whole test record for a large deformation. A band marks the data
#' used for the slope. The fitted curve is only shown for the range used.
#' @noRd
plot_yield <- function(result, yield) {
  slope <- as.numeric(result$sdar$finalSlope)
  intercept <- as.numeric(result$sdar$trueIntercept)
  elastic <- function(y) (y - intercept) / slope
  best <- best_yield(yield)

  data <- used_record(result)
  labels <- attr(data, "axes")
  data <- data[seq_len(which.max(data$y)), ]
  end <- min(elastic(best) + 5 * yield$offset, max(data$x))
  # one more point, so that the line ends at the limit of the plot
  data <- data[seq_len(min(sum(cumsum(data$x > end) == 0) + 1, nrow(data))), ]
  start <- min(data$x, 0)
  top <- max(data$y[data$x <= end], best)
  # the shifted line ends slightly above the yield point
  shifted <- data.frame("y" = c(0, min(1.1 * best, 1.05 * top)))
  shifted$x <- elastic(shifted$y) + yield$offset
  points <- data.frame(
    "y" = c(yield$fit, yield$intersection),
    "series" = c("yield point (fit)", "yield point (offset method)")
  )
  points <- points[!is.na(points$y), ]
  points$x <- elastic(points$y) + yield$offset
  if (!is.null(yield$upper)) {
    points <- rbind(points, data.frame("y" = yield$upper$y, "series" = "possible upper yield point", "x" = yield$upper$x))
  }
  shapes <- c("yield point (fit)" = 16, "yield point (offset method)" = 1, "possible upper yield point" = 17)

  band <- "fit range of the slope"
  series <- data.frame(
    "name" = c("test record", "shifted elastic line", "Ramberg-Osgood fit",
      "yield point (fit)", "yield point (offset method)",
      "possible upper yield point"),
    "color" = c("red", "#565d66", "black", "blue", "black", "#0b5c7a"),
    "line" = c("solid", "dotted", "solid", "blank", "blank", "blank"), "shape" = c(NA, NA, NA, shapes),
    "width" = c(0.7, 0.7, 1.3, 0.7, 0.7, 0.7)
  )
  series <- series[series$name %in% c(
    "test record", "shifted elastic line", points$series,
    if (!is.null(yield$curve)) "Ramberg-Osgood fit"
  ), ]
  aes <- ggplot2::aes
  ggplot2::ggplot() +
    ggplot2::geom_rect(
      aes(xmin = -Inf, xmax = Inf, ymin = .data$lower, ymax = .data$upper, fill = band),
      data = data.frame(
        "lower" = as.numeric(result$sdar$y.lowerBound),
        "upper" = as.numeric(result$sdar$y.upperBound)
      )
    ) +
    ggplot2::geom_path(aes(.data$x, .data$y, color = "test record"),
      data = data, linewidth = 0.7
    ) +
    ggplot2::geom_path(aes(.data$x, .data$y, color = "shifted elastic line"),
      data = shifted, linewidth = 0.7, linetype = "dotted"
    ) +
    (if (!is.null(yield$curve)) {
      ggplot2::geom_path(aes(.data$x, .data$y, color = "Ramberg-Osgood fit"),
        data = yield$curve, linewidth = 1.3
      )
    }) +
    # the result of the offset method is a circle around the one of the fit
    ggplot2::geom_point(aes(.data$x, .data$y, color = .data$series),
      data = points, shape = shapes[points$series],
      size = ifelse(points$series == "yield point (fit)", 2.2, 4), stroke = 0.9
    ) +
    ggplot2::scale_fill_manual(
      name = NULL, values = stats::setNames("#CCE9DA", band),
      guide = ggplot2::guide_legend(order = 2)
    ) +
    ggplot2::scale_color_manual(
      name = NULL, values = stats::setNames(series$color, series$name), breaks = series$name,
      guide = ggplot2::guide_legend(order = 1, nrow = 2, byrow = FALSE, override.aes = list(
        linetype = series$line, shape = series$shape, linewidth = series$width, size = 2.5
      ))
    ) +
    ggplot2::coord_cartesian(xlim = c(start, end), ylim = c(min(0, data$y), 1.05 * top)) +
    ggplot2::labs(x = labels$x, y = labels$y)
}
