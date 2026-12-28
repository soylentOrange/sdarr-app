# Run the functions of sdarr

#' Settings selected when the app starts
#' @noRd
default_edition <- "2025"
default_offset <- function(x_unit) if (x_unit == "%") 0.2 else 0.002

#' Evaluate a test record
#'
#' @param offset plastic deformation at the yield point for the Ramberg-Osgood fit,
#'   NULL to skip it
#' @param whole_curve find the exponent from all data up to the maximum of y instead of
#'   the vicinity of the yield point
#'
#' @returns list with result (of sdarr) and notes (warnings on the Ramberg-Osgood fit)
#' @noRd
evaluate_record <- function(data, x, y, edition = "2025", offset = NULL,
                            whole_curve = FALSE) {
  x <- as.name(x)
  y <- as.name(y)
  # quality metrics are part of the result, warnings are not needed
  result <- suppressWarnings(do.call(sdarr::sdar, list(
    data, x, y, verbose = FALSE, plot = FALSE, edition = edition
  )))
  if (is.null(offset)) {
    return(list("result" = result, "notes" = character()))
  }

  # plastic deformation used for the yield point and the exponent, in multiples of the offset
  interval <- eval(formals(sdarr::fit_ramberg_osgood)$interval)
  range <- if (whole_curve) {
    c(interval[1], max(interval[2], largest_deformation(result) / offset))
  } else {
    interval
  }

  notes <- character()
  fit <- tryCatch(
    withCallingHandlers(
      do.call(sdarr::fit_ramberg_osgood, list(
        data, x, y, verbose = FALSE, plot = FALSE, offset = offset, sdar.result = result,
        interval = interval, interval.exponent = range
      )),
      warning = function(w) {
        notes <<- c(notes, trimws(conditionMessage(w)))
        invokeRestart("muffleWarning")
      }
    ),
    error = function(e) {
      notes <<- c(notes, paste("No Ramberg-Osgood fit:", trimws(conditionMessage(e))))
      result
    }
  )
  list("result" = fit, "notes" = unique(notes), "range" = range * offset)
}

#' Test record used for the results, without missing values
#'
#' @returns data.frame with x and y, and the labels of the axes as attribute
#' @noRd
used_record <- function(result) {
  plot <- ggplot2::autoplot(sdar_result(result), "otr")
  data <- data.frame(
    "x" = as.numeric(rlang::eval_tidy(plot$mapping$x, plot$data)),
    "y" = as.numeric(rlang::eval_tidy(plot$mapping$y, plot$data))
  )
  attr(data, "axes") <- plot$labels[c("x", "y")]
  data[is.finite(data$x) & is.finite(data$y), ]
}

#' Plastic deformation at the maximum of y
#' @noRd
largest_deformation <- function(result) {
  data <- used_record(result)
  data <- data[which.max(data$y), ]
  slope <- as.numeric(result$sdar$finalSlope)
  data$x - (data$y - as.numeric(result$sdar$trueIntercept)) / slope
}

#' Text on the range used for the Ramberg-Osgood fit and on its deviation above this range
#' @noRd
range_text <- function(evaluation) {
  values <- evaluation$result$ramberg_osgood
  if (is.null(values) || is.na(values$exponent)) return(NULL)
  settings <- evaluation$settings
  range <- trimws(paste(paste(signif(evaluation$range, 3), collapse = " to "), settings$x_unit))
  if (isTRUE(settings$whole_curve)) {
    return(paste0(
      "The exponent was found from the whole curve up to the maximum (plastic deformation of ",
      range, "), so that the fit may deviate around the yield point."
    ))
  }

  # deviation of y for the same deformation
  data <- used_record(evaluation$result)
  data <- data[seq_len(which.max(data$y)), ]
  y <- seq(0, 2 * max(data$y), length.out = 5000)
  fitted <- stats::approx(evaluation$result$fun(y), y, data$x, ties = "ordered")$y
  upper <- as.numeric(values$yield.y) * (evaluation$range[2] / settings$offset)^(1 / as.numeric(values$exponent))
  deviation <- 100 * abs(fitted / data$y - 1)[data$y > upper]
  deviation <- deviation[is.finite(deviation)]
  paste0(
    "Yield point and exponent were found for a plastic deformation of ", range,
    " (orange band). The curve is extrapolated above this band",
    if (length(deviation) > 0) {
      paste0(" and deviates by up to ", max(1, round(max(deviation))), " % from the test record")
    },
    "."
  )
}

#' Hint in case of strains that seem to be given in %
#'
#' @returns text, NULL otherwise
#' @noRd
percent_hint <- function(x, unit) {
  ratio <- tolower(gsub(" ", "", unit)) %in% c("mm/mm", "in/in", "in./in.", "m/m")
  largest <- suppressWarnings(max(abs(as.numeric(x)), na.rm = TRUE))
  if (!ratio || !is.finite(largest) || largest <= 1) return(NULL)
  paste0(
    "x reaches ", signif(largest, 3), ", but its unit is ", unit, ". These seem to be values in %."
  )
}

#' Evaluate several test records with the same settings
#'
#' @param records list from read_records()
#' @param settings list with `edition` and `fit` (TRUE for the Ramberg-Osgood fit).
#'   Optional: `offset` (default: depends on the unit), `whole_curve` (TRUE to find the
#'   exponent from the whole curve), the names of the columns `x` and `y`
#'   (default: detect), and `x_unit` and `y_unit` (default: as given in the files)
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
        error = function(e) list("error" = trimws(conditionMessage(e)))
      )
    } else {
      record["error"]
    }
    c(list("name" = record$name, "specimen" = tools::file_path_sans_ext(record$name)), evaluation)
  })
}

evaluate_with_settings <- function(data, settings) {
  guess <- guess_columns(names(data))
  if (is.null(settings$x)) settings$x <- guess[1]
  if (is.null(settings$y)) settings$y <- guess[2]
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
  if (!isTRUE(settings$fit)) {
    settings["offset"] <- list(NULL)
  } else if (is.null(settings$offset)) {
    settings$offset <- default_offset(settings$x_unit)
  }
  evaluation <- evaluate_record(data, settings$x, settings$y, settings$edition, settings$offset,
    whole_curve = isTRUE(settings$whole_curve)
  )
  evaluation$hint <- percent_hint(as.numeric(data[[settings$x]]), settings$x_unit)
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

#' Result of the SDAR-algorithm, also for a Ramberg-Osgood fit
#' @noRd
sdar_result <- function(result) {
  if (is.null(result$ramberg_osgood)) result else result$sdar
}

#' Plots of the results with a common appearance
#'
#' @param type "record", "tangency", "residuals", "final.fit" (of the SDAR-algorithm),
#'   or "ramberg-osgood"
#' @param range plastic deformation used for the exponent, for "ramberg-osgood" only
#' @noRd
record_plot <- function(result, type, title = NULL, range = NULL) {
  plot <- switch(type,
    "record" = plot_record(sdar_result(result)),
    "ramberg-osgood" = plot_ramberg_osgood(result, range),
    "final.fit" = {
      plot <- ggplot2::autoplot(sdar_result(result), "final.fit")
      # the label inside the plot is hidden by the curve at the origin
      plot$layers <- Filter(function(layer) !inherits(layer$geom, "GeomText"), plot$layers)
      plot
    },
    ggplot2::autoplot(sdar_result(result), type)
  )
  plot + ggplot2::labs(title = title) + ggplot2::theme_bw(base_size = 12) +
    ggplot2::theme(
      legend.position = "top", legend.justification = "left",
      legend.text = ggplot2::element_text(size = 9), legend.margin = ggplot2::margin(),
      legend.box.margin = ggplot2::margin(), legend.box = "vertical",
      legend.box.just = "left", legend.spacing.y = ggplot2::unit(2, "pt"),
      plot.title = ggplot2::element_text(size = 12),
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

#' Test record with the Ramberg-Osgood fit
#'
#' @description
#' The whole curve is shown on the left, and the vicinity of the yield point on the right.
#' Bands mark the data used for the slope, and for the yield point and the exponent.
#' @noRd
plot_ramberg_osgood <- function(result, range) {
  values <- result$ramberg_osgood
  offset <- as.numeric(values$offset)
  exponent <- as.numeric(values$exponent)
  yield <- as.numeric(if (is.na(values$yield.y)) values$yield.y.offset else values$yield.y)
  elastic <- function(y) (y - as.numeric(values$intercept)) / as.numeric(values$slope)

  data <- used_record(result)
  labels <- attr(data, "axes")
  data <- data[seq_len(which.max(data$y)), ]
  largest <- max(data$y)

  # the vicinity of the yield point is hardly visible for a large deformation
  zoom <- elastic(yield) + 5 * offset
  panels <- "up to the maximum"
  limits <- list(c(max(data$x), largest))
  if (max(data$x) > 2 * zoom) {
    panels <- c(panels, "around the yield point")
    limits[[2]] <- c(zoom, 1.15 * max(data$y[data$x <= zoom], yield))
  }

  bands <- c("fit range of the slope" = "#CCE9DA", "yield point and exponent" = "#FCDFBD")
  slope <- sdar_result(result)$sdar
  marked <- data.frame(
    "band" = names(bands),
    "lower" = c(as.numeric(slope$y.lowerBound), yield * (range[1] / offset)^(1 / exponent)),
    "upper" = c(as.numeric(slope$y.upperBound), yield * (range[2] / offset)^(1 / exponent))
  )
  marked <- marked[!is.na(marked$upper), ]

  # parts of a line within a panel
  parts <- function(line) {
    do.call(rbind, lapply(seq_along(panels), function(i) {
      inside <- line[line$x <= limits[[i]][1] & line$y <= limits[[i]][2], ]
      if (nrow(inside) > 0) cbind(inside, "panel" = panels[i])
    }))
  }
  panel <- function(line) {
    if (!is.null(line)) line$panel <- factor(line$panel, panels)
    line
  }
  # starts with the smallest values, for a smooth line in both of the panels
  y <- largest * seq(0, 1, length.out = 2000)
  fit <- if (!is.na(exponent)) {
    data.frame("x" = elastic(y) + offset * (y / yield)^exponent, "y" = y)
  }
  start <- min(data$x, 0)
  marked <- do.call(rbind, lapply(seq_along(panels), function(i) {
    shown <- marked[marked$lower < limits[[i]][2], ]
    shown$upper <- pmin(shown$upper, limits[[i]][2])
    cbind(shown, "start" = start, "end" = limits[[i]][1], "panel" = panels[i])
  }))

  series <- c(
    "test record" = "red", "Ramberg-Osgood fit" = "black",
    "shifted elastic line" = "#565d66", "yield point" = "blue"
  )
  lines <- c("solid", "dashed", "dotted", "blank")
  shapes <- c(NA, NA, NA, 16)
  shown <- if (is.null(fit)) c(1, 3, 4) else 1:4
  aes <- ggplot2::aes
  ggplot2::ggplot() +
    ggplot2::geom_rect(
      aes(
        xmin = .data$start, xmax = .data$end, ymin = .data$lower, ymax = .data$upper,
        fill = .data$band
      ),
      data = panel(marked)
    ) +
    ggplot2::geom_path(aes(.data$x, .data$y, color = "test record"),
      data = panel(parts(data)), linewidth = 0.7
    ) +
    (if (!is.null(fit)) {
      ggplot2::geom_path(aes(.data$x, .data$y, color = "Ramberg-Osgood fit"),
        data = panel(parts(fit)), linewidth = 0.7, linetype = "dashed"
      )
    }) +
    ggplot2::geom_path(aes(.data$x, .data$y, color = "shifted elastic line"),
      data = panel(parts(data.frame("x" = elastic(y) + offset, "y" = y))),
      linewidth = 0.7, linetype = "dotted"
    ) +
    ggplot2::geom_point(aes(.data$x, .data$y, color = "yield point"),
      data = panel(parts(data.frame("x" = elastic(yield) + offset, "y" = yield))), size = 2
    ) +
    (if (length(panels) > 1) ggplot2::facet_wrap("panel", scales = "free")) +
    ggplot2::scale_fill_manual(
      name = NULL, values = bands, breaks = names(bands), guide = ggplot2::guide_legend(order = 2)
    ) +
    ggplot2::scale_color_manual(
      name = NULL, values = series[shown], breaks = names(series)[shown],
      guide = ggplot2::guide_legend(order = 1, override.aes = list(
        linetype = lines[shown], shape = shapes[shown]
      ))
    ) +
    ggplot2::labs(x = labels$x, y = labels$y)
}
