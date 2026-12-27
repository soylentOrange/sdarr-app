# Run the functions of sdarr

#' Settings selected when the app starts
#' @noRd
default_edition <- "2025"
default_offset <- function(x_unit) if (x_unit == "%") 0.2 else 0.002

#' Evaluate a test record
#'
#' @param offset plastic deformation at the yield point for the Ramberg-Osgood fit,
#'   NULL to skip it
#'
#' @returns list with result (of sdarr) and notes (warnings on the Ramberg-Osgood fit)
#' @noRd
evaluate_record <- function(data, x, y, edition = "2025", offset = NULL) {
  x <- as.name(x)
  y <- as.name(y)
  # quality metrics are part of the result, warnings are not needed
  result <- suppressWarnings(do.call(sdarr::sdar, list(
    data, x, y, verbose = FALSE, plot = FALSE, edition = edition
  )))
  if (is.null(offset)) {
    return(list("result" = result, "notes" = character()))
  }

  notes <- character()
  fit <- tryCatch(
    withCallingHandlers(
      do.call(sdarr::fit_ramberg_osgood, list(
        data, x, y, verbose = FALSE, plot = FALSE, offset = offset, sdar.result = result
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
  list("result" = fit, "notes" = unique(notes))
}

#' Evaluate several test records with the same settings
#'
#' @param records list from read_records()
#' @param settings list with the names of the columns `x` and `y`, `edition`, and `fit`
#'   (TRUE for the Ramberg-Osgood fit). Optional: `offset` (default: depends on the unit),
#'   and `x_unit` and `y_unit` (default: as given in the files)
#' @param progress function, called with the number of each test record
#'
#' @returns list with the evaluations. There is a message in `error` for test records
#'   that can not be evaluated, the others are not affected.
#' @noRd
evaluate_records <- function(records, settings, progress = function(i) NULL) {
  lapply(seq_along(records), function(i) {
    progress(i)
    record <- records[[i]]
    evaluation <- if (is.null(record$error)) {
      tryCatch(evaluate_with_settings(record$data, settings),
        error = function(e) list("error" = trimws(conditionMessage(e)))
      )
    } else {
      record["error"]
    }
    c(list("name" = record$name, "specimen" = tools::file_path_sans_ext(record$name)), evaluation)
  })
}

evaluate_with_settings <- function(data, settings) {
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
  evaluation <- evaluate_record(data, settings$x, settings$y, settings$edition, settings$offset)
  evaluation$data <- as.data.frame(
    lapply(data[c(settings$x, settings$y)], as.numeric), check.names = FALSE
  )
  evaluation$settings <- settings
  evaluation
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
#' @noRd
record_plot <- function(result, type, title = NULL) {
  plot <- switch(type,
    "record" = plot_record(sdar_result(result)),
    "ramberg-osgood" = ggplot2::autoplot(result, "final.fit"),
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
      legend.box.margin = ggplot2::margin(),
      plot.title = ggplot2::element_text(size = 12),
      panel.grid.minor = ggplot2::element_blank()
    )
}

#' Original test record with the final slope
#' @noRd
plot_record <- function(result) {
  plot <- ggplot2::autoplot(result, "otr")
  labels <- plot$labels
  data <- data.frame(
    "x" = as.numeric(rlang::eval_tidy(plot$mapping$x, plot$data)),
    "y" = as.numeric(rlang::eval_tidy(plot$mapping$y, plot$data))
  )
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
