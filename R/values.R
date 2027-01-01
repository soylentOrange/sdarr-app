# Results as csv files

#' Results of a single test record
#' @noRd
single_values <- function(evaluation) {
  report <- sdarr::sdar_report(evaluation$result, specimen = evaluation$specimen)
  values <- as.data.frame(report)
  yield <- yield_values(evaluation)
  if (!is.null(yield)) values <- rbind(values, yield[names(values)])
  options <- option_values(evaluation)
  if (!is.null(options)) values <- rbind(values, options[names(values)])
  warning <- fit_range_warning(evaluation$result)
  if (!is.null(warning)) {
    values <- rbind(values, data.frame(
      "section" = "Warning", "parameter" = warning$label, "value" = NA, "unit" = "",
      "limit" = "", "check" = NA
    )[names(values)])
  }
  cbind(
    "specimen" = evaluation$specimen, "record" = evaluation$name, "edition" = report$edition,
    "sdarr" = as.character(utils::packageVersion("sdarr")), values
  )
}

#' Results of several test records, with one column for each of them
#' @noRd
combined_values <- function(evaluations) {
  columns <- lapply(evaluations, function(evaluation) {
    general <- function(parameter, value) {
      data.frame("section" = "General", "parameter" = parameter, "unit" = "", "limit" = "",
        "text" = value
      )
    }
    if (!is.null(evaluation$error)) return(general("Error", evaluation$error))
    settings <- evaluation$settings
    values <- as.data.frame(sdarr::sdar_report(evaluation$result))
    yield <- yield_values(evaluation)
    if (!is.null(yield)) values <- rbind(values, yield[names(values)])
    options <- option_values(evaluation)
    if (!is.null(options)) values <- rbind(values, options[names(values)])
    checks <- values[!is.na(values$check), ]
    warning <- fit_range_warning(evaluation$result)
    rbind(
      general("Edition", settings$edition),
      general("Version of sdarr", as.character(utils::packageVersion("sdarr"))),
      general("Column of x", settings$x), general("Column of y", settings$y),
      general("Unit of x", settings$x_unit), general("Unit of y", settings$y_unit),
      cbind(values[c("section", "parameter", "unit", "limit")], "text" = exact_text(values$value)),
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
  # messages are shown at the top
  rows <- rows[order(rows$parameter != "Error"), ]
  combined <- rows[!duplicated(key(rows)), c("section", "parameter", "unit", "limit")]
  # units are only given when they are the same for all test records
  units <- tapply(rows$unit, key(rows), function(unit) length(unique(unit)))
  combined$unit[units[key(combined)] > 1] <- "(see unit of x and y)"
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
  values <- if (length(evaluations) == 1) {
    single_values(evaluations[[1]])
  } else {
    combined_values(evaluations)
  }
  utils::write.csv(values, file, row.names = FALSE, na = "", fileEncoding = "UTF-8")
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
