# Verify the installation by test records with known results

#' Limit for the relative deviation
#' @noRd
verification_tolerance <- 1e-6

verification_labels <- c(
  points_normalized = "Points in the search range",
  points_fit = "Points in the fit range",
  slope = "Final slope",
  intercept = "True intercept",
  y_lower = "Lower y bound of fit range",
  y_upper = "Upper y bound of fit range",
  noise_x = "Relative x-noise",
  noise_y = "Relative y-noise",
  resolution_2018_x = "Relative x-resolution (2018)",
  percent_x = "% at x-resolution (2018)",
  zeroth_x = "% in zeroth bin x (2018)",
  resolution_2018_y = "Relative y-resolution (2018)",
  percent_y = "% at y-resolution (2018)",
  zeroth_y = "% in zeroth bin y (2018)",
  resolution_2025_x = "Relative x-resolution (2025)",
  resolution_2025_y = "Relative y-resolution (2025)",
  curvature_first = "1st Quartile relative residual slope",
  points_first = "1st Quartile number of points",
  curvature_fourth = "4th Quartile relative residual slope",
  points_fourth = "4th Quartile number of points",
  fit_range = "Relative fit range",
  passed = "All quality metrics passed"
)

#' Get all values from the results for both editions of the standard
#' @noRd
collect_values <- function(data, x, y) {
  run <- function(edition) evaluate_record(data, x, y, edition)$result
  former <- run("2018")
  current <- run("2025")
  resolution <- former$Data_Quality_Metrics$digitalResolution
  noise <- current$Data_Quality_Metrics$Noise
  curvature <- current$Fit_Quality_Metrics$Curvature
  slope <- current$sdar

  c(
    points_normalized = as.numeric(slope$Num.Obs.normalized),
    points_fit = as.numeric(slope$Num.Obs.fit),
    slope = as.numeric(slope$finalSlope),
    intercept = as.numeric(slope$trueIntercept),
    y_lower = as.numeric(slope$y.lowerBound),
    y_upper = as.numeric(slope$y.upperBound),
    noise_x = noise$x$Relative_noise,
    noise_y = noise$y$Relative_noise,
    resolution_2018_x = resolution$x$Relative_resolution,
    percent_x = resolution$x$Percent_at_this_resolution,
    zeroth_x = resolution$x$Percent_in_zeroth_bin,
    resolution_2018_y = resolution$y$Relative_resolution,
    percent_y = resolution$y$Percent_at_this_resolution,
    zeroth_y = resolution$y$Percent_in_zeroth_bin,
    resolution_2025_x = current$Data_Quality_Metrics$digitalResolution$x$Relative_resolution,
    resolution_2025_y = current$Data_Quality_Metrics$digitalResolution$y$Relative_resolution,
    curvature_first = curvature$first_quartile$relative_residual_slope,
    points_first = curvature$first_quartile$Number_of_points,
    curvature_fourth = curvature$fourth_quartile$relative_residual_slope,
    points_fourth = curvature$fourth_quartile$Number_of_points,
    fit_range = current$Fit_Quality_Metrics$Fit_range$relative_fit_range,
    passed = as.numeric(former$sdar$passed.check && current$sdar$passed.check)
  )
}

#' Compare with the expected values
#' @noRd
compare_values <- function(calculated, expected) {
  calculated <- unname(calculated[expected$quantity])
  deviation <- abs(calculated / expected$expected - 1)
  data.frame(
    "quantity" = unname(verification_labels[expected$quantity]),
    "expected" = expected$expected,
    "calculated" = calculated,
    "deviation" = deviation,
    "passed" = is.finite(deviation) & deviation <= verification_tolerance
  )
}

#' Built-in test record. The expected values were calculated independently of sdarr
#' with exact fractions, see tools/make_verification.py
#' @noRd
verify_builtin <- function(directory = app_file("data")) {
  data <- read_record(file.path(directory, "verification_record.csv"))$data
  expected <- utils::read.csv(file.path(directory, "verification_values.csv"))
  expected <- rbind(expected, data.frame(quantity = "passed", expected = 1))
  compare_values(collect_values(data, "strain", "stress"), expected)
}

#' Reference Data Set E3076-DS1(2018) File 01, selected by the user. The file is not
#' part of the app. The expected values were calculated with pySDAR.
#' @noRd
verify_reference <- function(path, directory = app_file("data")) {
  data <- read_record(path)$data
  columns <- guess_columns(names(data))
  expected <- utils::read.csv(file.path(directory, "reference_values.csv"))
  expected <- rbind(expected, data.frame(quantity = "passed", expected = 1))

  # other files can not be compared
  if (nrow(data) != 3127) {
    stop("This is not File 01 of the Reference Data Set: it has ", nrow(data),
      " instead of 3127 points.",
      call. = FALSE
    )
  }
  compare_values(collect_values(data, columns[1], columns[2]), expected)
}

#' Result of the comparison as text
#' @noRd
verification_text <- function(comparison) {
  count <- nrow(comparison)
  if (all(comparison$passed)) {
    paste("Verification passed:", count, "of", count, "values agree")
  } else {
    paste("Verification failed:", sum(!comparison$passed), "of", count, "values differ")
  }
}
