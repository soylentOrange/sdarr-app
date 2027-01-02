# Results as csv files

# Rows of the csv file. All of them are always given in this order, so that files for the same edition
# have the same length. Values that do not apply are empty.
metric_rows <- c("Relative x-resolution", "Relative y-resolution", "Relative x-noise", "Relative y-noise",
  "1st Quartile relative residual slope", "1st Quartile number of points",
  "4th Quartile relative residual slope", "4th Quartile number of points", "Relative fit range")
value_rows <- list(
  "General" = c("Error", "Specimen", "Edition", "Software", "Column of x", "Column of y", "Unit of x", "Unit of y"),
  "Digital Resolution" = c(
    "Relative x-resolution", "Bin number z (x)", "% at this resolution (x)", "% in zeroth bin (x)",
    "Relative y-resolution", "Bin number z (y)", "% at this resolution (y)", "% in zeroth bin (y)"
  ),
  "Noise" = metric_rows[3:4], "Curvature" = metric_rows[5:8], "Fit Range" = metric_rows[9],
  "Slope Determination Results" = c("Final slope", "True intercept", "Lower y bound of fit range",
    "Upper y bound of fit range"),
  "Yield Point" = c("Yield point (Ramberg-Osgood fit)", "Yield point (offset method)", "Offset",
    "Possible upper yield point"),
  "Modified Procedure" = c("Lower limit of y", "Upper limit of y", "Smoothing", "Subsampling"),
  "Checks" = c(metric_rows, "All quality metrics", "Warning")
)
# not part of the edition of 2025
former_rows <- c("Bin number z (x)", "% at this resolution (x)", "% in zeroth bin (x)",
  "Bin number z (y)", "% at this resolution (y)", "% in zeroth bin (y)")

#' Ten digits are enough for a result, all of them would show the round-off, e.g. 249.99999999999989
#' @noRd
result_text <- function(x) ifelse(is.na(x), "", trimws(formatC(x, digits = 10, format = "g", width = 1)))

#' Results with one column for each of the test records
#' @noRd
result_values <- function(evaluations) {
  columns <- lapply(evaluations, function(evaluation) {
    general <- function(parameter, value) {
      data.frame("section" = "General", "parameter" = parameter, "unit" = "", "limit" = "",
        "text" = value
      )
    }
    if (!is.null(evaluation$error)) {
      return(rbind(general("Error", evaluation$error), general("Specimen", evaluation$specimen)))
    }
    settings <- evaluation$settings
    values <- as.data.frame(evaluation_report(evaluation))
    yield <- yield_values(evaluation)
    if (!is.null(yield)) values <- rbind(values, yield[names(values)])
    options <- option_values(evaluation)
    if (!is.null(options)) values <- rbind(values, options[names(values)])
    checks <- values[!is.na(values$check), ]
    warning <- fit_range_warning(evaluation$result)
    rbind(
      general("Specimen", evaluation$specimen), general("Edition", settings$edition),
      # a version alone would be changed to a date by spreadsheet software
      general("Software", software_text()),
      general("Column of x", settings$x), general("Column of y", settings$y),
      general("Unit of x", settings$x_unit), general("Unit of y", settings$y_unit),
      cbind(values[c("section", "parameter", "unit", "limit")], "text" = result_text(values$value)),
      data.frame("section" = "Checks", "parameter" = c(checks$parameter, "All quality metrics"),
        "unit" = "", "limit" = "", "text" = c(checks$check, all(checks$check))
      ),
      if (!is.null(warning)) {
        data.frame("section" = "Checks", "parameter" = "Warning", "unit" = "", "limit" = "",
          "text" = warning$label
        )
      }
    )
  })

  key <- function(table) paste(table$section, table$parameter, sep = "\r")
  rows <- do.call(rbind, columns)
  combined <- data.frame("section" = rep(names(value_rows), lengths(value_rows)),
    "parameter" = unlist(value_rows, use.names = FALSE))
  # the same edition is used for all test records
  valid <- succeeded(evaluations)
  if (length(valid) == 0 || valid[[1]]$settings$edition != "2018") {
    combined <- combined[!combined$parameter %in% former_rows, ]
  }
  for (column in c("unit", "limit")) {
    text <- rows[[column]][match(key(combined), key(rows))]
    combined[[column]] <- ifelse(is.na(text), "", text)
  }
  # units are only given when they are the same for all test records
  units <- tapply(rows$unit, key(rows), function(unit) length(unique(unit)))
  combined$unit[which(units[key(combined)] > 1)] <- "(see unit of x and y)"
  for (i in seq_along(columns)) {
    text <- columns[[i]]$text[match(key(combined), key(columns[[i]]))]
    combined[[length(combined) + 1]] <- ifelse(is.na(text), "", text)
  }
  names(combined)[-(1:4)] <- vapply(evaluations, `[[`, "", "name")
  combined
}

#' Save the results in a single csv file
#' @noRd
write_values <- function(evaluations, file) {
  utils::write.csv(result_values(evaluations), file, row.names = FALSE, na = "", fileEncoding = "UTF-8")
}

#' Results with the names and in the order of the csv files of pySDAR
#'
#' @description
#' The indices start at 0, the upper one is the first point after the fit range. The
#' percentages of the digital resolution are not defined by the edition of 2025. Their rows
#' are kept without a value.
#' @noRd
pysdar_values <- function(evaluation) {
  result <- evaluation$result
  slope <- result$sdar
  resolution <- result$Data_Quality_Metrics$digitalResolution
  noise <- result$Data_Quality_Metrics$Noise
  first <- result$Fit_Quality_Metrics$Curvature$first_quartile
  fourth <- result$Fit_Quality_Metrics$Curvature$fourth_quartile
  range <- result$Fit_Quality_Metrics$Fit_range
  data <- evaluation$data
  # the bounds were scaled, so that they differ by the round-off
  distance <- abs(data[[1]] - as.numeric(slope$x.lowerBound)) / diff(range(data[[1]], na.rm = TRUE)) +
    abs(data[[2]] - as.numeric(slope$y.lowerBound)) / diff(range(data[[2]], na.rm = TRUE))
  lower <- which.min(distance) - 1
  upper <- lower + as.numeric(slope$Num.Obs.fit)
  # the bounds are given by the range of y here, not by the first and the last point
  y_range <- range(data[[2]][(lower + 1):upper], na.rm = TRUE)
  checks <- as.data.frame(sdarr::sdar_report(result))
  checks <- checks[!is.na(checks$check), ]
  check <- function(parameter) {
    if (isTRUE(checks$check[checks$parameter == parameter])) "True" else "False"
  }

  percentage <- function(value) if (is.null(value)) "" else exact_text(value)

  c(
    "Relative x-resolution" = exact_text(resolution$x$Relative_resolution),
    "% at x-resolution" = percentage(resolution$x$Percent_at_this_resolution),
    "% in zeroth bin x" = percentage(resolution$x$Percent_in_zeroth_bin),
    "Relative y-resolution" = exact_text(resolution$y$Relative_resolution),
    "% at y-resolution" = percentage(resolution$y$Percent_at_this_resolution),
    "% in zeroth bin y" = percentage(resolution$y$Percent_in_zeroth_bin),
    "Relative noise x" = exact_text(noise$x$Relative_noise),
    "Relative noise y" = exact_text(noise$y$Relative_noise),
    "1st Quartile relative residual slope" = exact_text(first$relative_residual_slope),
    "1st Quartile number of points" = exact_text(first$Number_of_points),
    "4th Quartile relative residual slope" = exact_text(fourth$relative_residual_slope),
    "4th Quartile number of points" = exact_text(fourth$Number_of_points),
    "Relative fit range" = exact_text(range$relative_fit_range),
    "Relative x-resolution Pass" = check("Relative x-resolution"),
    "Relative y-resolution Pass" = check("Relative y-resolution"),
    "Relative noise x Pass" = check("Relative x-noise"),
    "Relative noise y Pass" = check("Relative y-noise"),
    "1st Quartile Slope Pass" = check("1st Quartile relative residual slope"),
    "1st Quartile Number of Points Pass" = check("1st Quartile number of points"),
    "4th Quartile Slope Pass" = check("4th Quartile relative residual slope"),
    "4th Quartile Number of Points Pass" = check("4th Quartile number of points"),
    "Relative fit range Pass" = check("Relative fit range"),
    "Final slope" = exact_text(as.numeric(slope$finalSlope)),
    "True intercept" = exact_text(as.numeric(slope$trueIntercept)),
    "Lower y bound" = exact_text(y_range[1]),
    "Upper y bound" = exact_text(y_range[2]),
    "Regression Lower Index" = exact_text(lower),
    "Regression Upper Index" = exact_text(upper),
    "Kernel abort" = "False: No problems encountered"
  )
}

#' Save the results as pySDAR does. The names of the test records are only given for
#' combined results.
#' @noRd
write_pysdar <- function(evaluations, file, combined = length(evaluations) > 1) {
  values <- vapply(evaluations, pysdar_values, character(29))
  header <- if (combined) paste(c("", vapply(evaluations, `[[`, "", "specimen")), collapse = ",")
  lines <- c(header, paste(rownames(values), apply(values, 1, paste, collapse = ","), sep = ","))
  writeLines(enc2utf8(lines), file, useBytes = TRUE)
}
