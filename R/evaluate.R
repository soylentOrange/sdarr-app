# Run the functions of sdarr

#' Settings selected when the app starts
default_edition <- "2025"
default_offset <- function(x_unit) if (x_unit == "%") 0.2 else 0.002

#' Evaluate a test record
#'
#' @param offset plastic deformation at the yield point for the Ramberg-Osgood fit,
#'   NULL to skip it
#'
#' @returns list with result (of sdarr) and notes (warnings on the Ramberg-Osgood fit)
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

#' Result of the SDAR-algorithm, also for a Ramberg-Osgood fit
sdar_result <- function(result) {
  if (is.null(result$ramberg_osgood)) result else result$sdar
}

#' Plots of the results with a common appearance
#'
#' @param type "record", "tangency", "residuals", "final.fit" (of the SDAR-algorithm),
#'   or "ramberg-osgood"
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
