settings <- list("x" = "strain", "y" = "stress", "edition" = "2025", "add_yield" = FALSE)

test_that("the built-in test record is verified", {
  comparison <- verify_builtin()
  expect_true(all(comparison$passed))
  expect_equal(verification_text(comparison), "Verification passed: all values agree")
})

test_that("errors do not affect other test records", {
  folder <- local_folder(list("broken.csv" = "text", "other.csv" = c("a,b,c", rows())))
  records <- read_records(c(example_file(), file.path(folder, c("broken.csv", "other.csv"))))
  evaluations <- evaluate_records(records, settings)
  expect_null(evaluations[[1]]$error)
  expect_match(evaluations[[2]]$error, "Fewer than 10 lines")
  expect_match(evaluations[[3]]$error, "no column \"strain\"")
  expect_length(succeeded(evaluations), 1)

  values <- result_values(evaluations)
  expect_named(values, c("section", "parameter", "unit", "limit",
    "verification_record.csv", "broken.csv", "other.csv"))
  slope <- values[values$parameter == "Final slope", ]
  expect_equal(as.numeric(slope$verification_record.csv),
    as.numeric(evaluations[[1]]$result$sdar$finalSlope))
  expect_equal(slope$broken.csv, "")

  html <- html_report(evaluations)
  expect_match(html, "Not evaluated: Fewer than 10 lines", fixed = TRUE)
  expect_match(html, "id=\"record-1\"", fixed = TRUE)
  expect_no_match(html, "id=\"record-2\"", fixed = TRUE)
})

test_that("names of columns may differ", {
  record <- readLines(example_file())
  renamed <- sub("strain", "X", sub("stress", "Y", record))
  expect_false(identical(record, renamed))
  folder <- local_folder(list("a.csv" = record, "b.csv" = renamed, "c.csv" = "text", "d.csv" = renamed))
  records <- read_records(list.files(folder, full.names = TRUE))
  expect_equal(group_records(records), c(1, 2, NA, 2))

  evaluations <- evaluate_records(records, list("edition" = "2025", "add_yield" = TRUE))
  expect_equal(vapply(evaluations, columns_text, ""),
    c("strain (x), stress (y)", "X (x), Y (y)", "", "X (x), Y (y)"))
  expect_equal(evaluations[[1]]$result$sdar, evaluations[[2]]$result$sdar)
  expect_match(as.character(overview_table(evaluations)), "X (x), Y (y)", fixed = TRUE)

  # given for each of the test records
  columns <- list(list("x" = "stress", "y" = "strain"), NULL, NULL, list("x" = "X", "y" = "X"))
  evaluations <- evaluate_records(records, list("edition" = "2025", "add_yield" = FALSE), columns)
  expect_equal(columns_text(evaluations[[1]]), "stress (x), strain (y)")
  expect_match(evaluations[[4]]$error, "different columns")
})

test_that("units and the default offset are taken from the files unless given", {
  record <- read_records(example_file())
  evaluate <- function(...) {
    evaluate_records(record, utils::modifyList(settings, list(...)))[[1]]$settings
  }
  expect_equal(evaluate()$y_unit, "MPa")
  expect_null(evaluate()$offset)
  expect_equal(evaluate(add_yield = TRUE)$offset, 0.002)
  expect_equal(evaluate(add_yield = TRUE, x_unit = "%")$offset, 0.2)
  expect_equal(evaluate(y_unit = "ksi")$y_unit, "ksi")
})

test_that("the test record in the report gives the same results", {
  evaluation <- evaluate_records(read_records(example_file()), settings)[[1]]
  folder <- local_folder(list("again.csv" = record_csv(evaluation)))
  again <- evaluate_records(read_records(file.path(folder, "again.csv")), settings)[[1]]
  expect_identical(again$result$sdar, evaluation$result$sdar)
})

test_that("files of the app are complete", {
  expect_s3_class(app_ui(), "shiny.tag.list")
  expect_true(file.exists(app_file("www", "print.js")))
  expect_true(file.exists(app_file("www", "status.js")))
})

test_that("the kind of a unit is known", {
  units <- c("", "mm/mm", "-", "[ mm/mm ]", "%", "\u00b5m/m", "mm", "kN", "N/mm\u00b2", "N/mm^2", "V")
  expect_equal(vapply(units, unit_kind, "", USE.NAMES = FALSE),
    c("none", "ratio", "ratio", "ratio", "percent", "micro", "length", "force", "stress", "stress", "other"))
  expect_equal(unit_kind(NULL), "none")
  expect_equal(vapply(c("", "in/in", "%", "um/m", "mm"), default_offset, 1, USE.NAMES = FALSE),
    c(0.002, 0.002, 0.2, 2000, NA))
})

test_that("strains in % with another unit are found", {
  expect_null(unit_hint(c(0, 0.2, NA), "mm/mm"))
  expect_match(unit_hint(c(0, -20.7), "in/in"), "reaches 20.7, but its unit is in/in. The values may be in % or an extension")
  expect_null(unit_hint(c(0, 20.7), "%"))
  expect_null(unit_hint(NULL, "in/in"))
  expect_null(unit_hint(c(0, 20.7), "mm"))
  # only needed for the yield point
  expect_null(unit_hint(c(0, 20.7), ""))
  expect_match(unit_hint(c(0, 20.7), "", yield = TRUE), "but has no unit")
  expect_null(unit_hint(c(0, 0.2), "", yield = TRUE))
})

test_that("the slope has the unit of y for a strain without dimension", {
  record <- read_records(example_file())
  slope <- function(...) {
    evaluation <- evaluate_records(record, utils::modifyList(settings, list(...)))[[1]]
    table <- evaluation_report(evaluation)$table
    table$unit[table$parameter == "Final slope"]
  }
  expect_equal(slope(), "MPa")
  expect_equal(slope(add_yield = TRUE), "MPa")
  expect_equal(slope(x_unit = "%"), "MPa")
  expect_equal(slope(x_unit = "mm", y_unit = "kN"), "kN/mm")
  expect_equal(slope(y_unit = ""), slope(y_unit = "", add_yield = TRUE))

  # the same slope for a strain in % and in um/m
  value <- function(factor, unit) {
    record[[1]]$data$strain <- record[[1]]$data$strain * factor
    evaluation <- evaluate_records(record, utils::modifyList(settings, list(x_unit = unit)))[[1]]
    values <- result_values(list(evaluation))
    as.numeric(values[values$parameter == "Final slope", 5])
  }
  expect_equal(value(100, "%"), value(1, "mm/mm"))
  expect_equal(value(1e6, "um/m"), value(1, "mm/mm"))
})

test_that("the yield point is found by both methods", {
  record <- read_records(example_file())
  evaluation <- evaluate_records(record, utils::modifyList(settings, list(add_yield = TRUE)))[[1]]
  slope <- as.numeric(evaluation$result$sdar$finalSlope)
  intercept <- as.numeric(evaluation$result$sdar$trueIntercept)
  data <- evaluation$data[seq_len(which.max(evaluation$data$stress)), ]
  data <- data[data$stress > as.numeric(evaluation$result$sdar$y.upperBound), ]
  # first point with a plastic strain of more than 0.002, and the one before
  after <- which(data$strain - (data$stress - intercept) / slope >= 0.002)[1]
  value <- evaluation$yield$intersection
  expect_gte(value, min(data$stress[after - 0:1]))
  expect_lte(value, max(data$stress[after - 0:1]))
  # synthesized with a yield point of 160 MPa
  expect_equal(value, 160, tolerance = 0.01)
  expect_equal(evaluation$yield$fit, 160, tolerance = 0.005)

  # neither slope nor quality metrics are affected
  without <- evaluate_records(record, settings)[[1]]
  expect_identical(evaluation$result, without$result)
  expect_null(yield_values(without))

  expect_match(cli_line(evaluation), "yield point 1[56][0-9.]+ MPa \\(offset method: 1[56]")
  html <- html_report(list(evaluation))
  expect_match(html, "<td>Ramberg-Osgood fit</td>.*<td>Offset method</td>.*<td>Offset</td>")
  expect_match(html, "Not part of ASTM E3076", fixed = TRUE)
  # range of the fit
  expect_match(html, "0.8 to 1.25 times the offset strain,", fixed = TRUE)
  expect_match(html, "see the\\s+<a href=\"https://[^\"]*\"[^>]*>sdarr documentation</a>")
  single <- result_values(list(evaluation))
  expect_equal(as.numeric(single[single$section == "Yield Point", 5]), c(evaluation$yield$fit, value, 0.002, NA))
  # no version that is changed to a date by spreadsheet software
  expect_match(single[single$parameter == "Software", 5], "^sdarr-app ")
  combined <- result_values(list(evaluation, without))
  expect_equal(combined[combined$parameter == "Yield point (offset method)", 5], result_text(value))
  expect_match(as.character(overview_table(list(evaluation, evaluation))), "Yield point")
  expect_no_match(as.character(overview_table(list(without, without))), "Yield point")
  expect_match(changed_settings(evaluation), "Select the yield point there")
})

test_that("a missing yield point is reported", {
  # the test ends before a plastic strain of 0.002
  record <- read_records(example_file())
  data <- record[[1]]$data
  record[[1]]$data <- data[data$stress < 150, ]
  evaluation <- evaluate_records(record, utils::modifyList(settings, list(add_yield = TRUE)))[[1]]
  expect_null(evaluation$error)
  expect_true(is.na(best_yield(evaluation$yield)))
  expect_null(yield_values(evaluation))
  expect_match(cli_line(evaluation), "No yield point: the test record does not intersect")
  expect_match(html_report(list(evaluation)), "does not intersect", fixed = TRUE)
  expect_match(as.character(overview_table(list(evaluation, evaluation))), "none")
})

test_that("noise is reported for the yield point only", {
  evaluate <- function(yield) {
    evaluate_records(record, utils::modifyList(settings, list(add_yield = yield)))[[1]]
  }
  record <- read_records(example_file())
  set.seed(50041180)
  record[[1]]$data$stress <- record[[1]]$data$stress + stats::rnorm(nrow(record[[1]]$data), sd = 3)
  expect_match(evaluate(TRUE)$notes, "noise exceeds the limit", all = FALSE)
  expect_length(evaluate(FALSE)$notes, 0)
})

test_that("notes explain a missing method or a difference of the methods", {
  evaluation <- evaluate_records(
    read_records(example_file()), utils::modifyList(settings, list(add_yield = TRUE))
  )[[1]]
  notes <- function(...) {
    evaluation$yield <- utils::modifyList(evaluation$yield, list(...))
    list("notes" = yield_notes(evaluation$result, evaluation$yield), "values" = yield_values(evaluation))
  }
  expect_length(notes()$notes, 0)
  expect_match(notes(fit = 163)$notes, "differ by")
  only_offset <- notes(fit = NA_real_)
  expect_match(only_offset$notes, "at least five points with a plastic deformation of 0.0016 to 0.0025")
  expect_equal(only_offset$values$parameter, c("Yield point (offset method)", "Offset"))
  expect_match(notes(intersection = NA_real_)$notes, "only given by the fit")
})

test_that("few points around the yield point give the offset method only", {
  record <- read_records(example_file())
  data <- record[[1]]$data
  slope <- 69000
  plastic <- data$strain - data$stress / slope
  around <- plastic > 0.0014 & plastic < 0.0027
  record[[1]]$data <- data[!around | seq_along(plastic) %in% which(around)[1:3], ]
  evaluation <- evaluate_records(record, utils::modifyList(settings, list(add_yield = TRUE)))[[1]]
  expect_true(is.na(evaluation$yield$fit))
  expect_equal(evaluation$yield$intersection, 160, tolerance = 0.02)
  expect_no_warning(ggplot2::ggplot_build(record_plot(evaluation, "yield")))
  expect_match(html_report(list(evaluation)), "at least five points", fixed = TRUE)
  expect_match(cli_line(evaluation), "yield point 1[56][0-9.]+, all")
})

test_that("the yield point needs an offset for an extension", {
  record <- read_records(example_file())
  evaluate <- function(...) {
    evaluate_records(record, utils::modifyList(settings, list(add_yield = TRUE, ...)))[[1]]
  }
  extension <- evaluate(x_unit = "mm", y_unit = "kN")
  expect_null(extension$yield)
  expect_match(extension$notes, "0.002 times the gauge length")
  expect_match(cli_line(extension), "No yield point")
  expect_match(html_report(list(extension)), "No yield point", fixed = TRUE)

  extension <- evaluate(x_unit = "mm", y_unit = "kN", offset = 0.002)
  expect_false(is.na(extension$yield$fit))
  expect_match(html_report(list(extension)), "0.8 to 1.25 times the offset,", fixed = TRUE)
  expect_match(offset_text("mm"), "gauge length for a tensile test, or 0.002 times the center span")
  # the kind of test is not known
  expect_equal(offset_label("%"), "Offset (%)")
  expect_equal(offset_label(""), "Offset")
})

test_that("a strain with the unit of a length is shown as extension", {
  expect_equal(axis_name("Strain", "mm"), "Extension")
  expect_equal(axis_name("Strain", "%"), "Strain")
  expect_equal(axis_name("Dehnung", "mm"), "Extension")
  expect_equal(axis_name("Displacement", "mm"), "Displacement")
  expect_equal(axis_name("stress", "kN"), "Force")

  record <- read_records(example_file())
  evaluation <- evaluate_records(
    record, utils::modifyList(settings, list(x_unit = "mm", y_unit = "kN"))
  )[[1]]
  expect_match(columns_text(evaluation), "strain (x, extension in mm), stress (y, force in kN)", fixed = TRUE)
  expect_match(attr(used_record(evaluation$result), "axes")$x, "Extension")
  # the slope does not depend on the names
  expect_equal(
    as.numeric(evaluation$result$sdar$finalSlope),
    as.numeric(evaluate_records(record, settings)[[1]]$result$sdar$finalSlope)
  )
})

test_that("a yield point within the linear region is reported", {
  record <- read_records(example_file())
  evaluate <- function(offset) {
    evaluate_records(record, utils::modifyList(settings, list(add_yield = TRUE, offset = offset)))[[1]]
  }
  expect_length(evaluate(0.002)$notes, 0)
  expect_match(evaluate(1e-6)$notes[1], "within the linear region")
})

test_that("the plot of the yield point agrees with the results", {
  evaluation <- evaluate_records(
    read_records(example_file()), utils::modifyList(settings, list("add_yield" = TRUE))
  )[[1]]
  expect_no_warning(built <- ggplot2::ggplot_build(record_plot(evaluation, "yield")))
  slope <- evaluation$result$sdar
  expect_equal(built$data[[1]]$ymin, as.numeric(slope$y.lowerBound))
  expect_equal(built$data[[1]]$ymax, as.numeric(slope$y.upperBound))
  # the points are on the shifted line, the fitted curve passes the first one
  line <- built$data[[3]]
  curve <- built$data[[4]]
  points <- built$data[[5]]
  expect_equal(points$y, c(evaluation$yield$fit, evaluation$yield$intersection))
  expect_equal(stats::approx(line$x, line$y, points$x)$y, points$y)
  expect_equal(stats::approx(curve$x, curve$y, points$x[1])$y, points$y[1], tolerance = 1e-5)
})

test_that("a fit range outside of the linear region is reported next to the quality metrics", {
  records <- rep(read_records(example_file()), 3)
  records[[2]]$data <- seating_record()
  records[[3]]$data <- hardening_record()
  evaluations <- evaluate_records(records, settings)
  label <- function(i) fit_range_warning(evaluations[[i]]$result)$label
  text <- function(i) as.character(verdict(evaluations[[i]]))

  expect_null(label(1))
  expect_match(text(1), "verdict pass.*All quality metrics passed\\s*</div>")
  expect_no_match(html_report(evaluations[1]), "class=\"verdict", fixed = TRUE)

  # all of the metrics are passed, although the slope is too low
  expect_equal(check_summary(evaluations[[2]])$failed, 0)
  expect_lt(as.numeric(evaluations[[2]]$result$sdar$finalSlope), 45000)
  expect_match(text(2), "verdict warn.*toe region. All quality metrics passed.")
  expect_match(html_report(evaluations[2]), "verdict warn", fixed = TRUE)

  expect_match(text(3), "verdict fail.*beyond the yield point. [1-9] of 9 quality checks")

  expect_match(as.character(overview(evaluations[1:2])), "verdict warn.*for\\s+1 test record")
  expect_match(as.character(overview_table(evaluations)), "class=\"warn\">Fit range probably affected")
  expect_match(as.character(overview(evaluations[c(1, 1)])), "verdict pass")

  single <- result_values(evaluations[2])
  expect_equal(single[single$parameter == "Warning", 5], label(2))
  single <- result_values(evaluations[1])
  expect_equal(single[single$parameter == "Warning", 5], "")
  combined <- result_values(evaluations)
  expect_equal(unlist(combined[combined$parameter == "Warning", 5:7], use.names = FALSE), c("", label(2), label(3)))
})

test_that("the yield point is not reliable for a wrong slope", {
  record <- read_records(example_file())
  record[[1]]$data <- seating_record()
  evaluation <- evaluate_records(record, utils::modifyList(settings, list(add_yield = TRUE)))[[1]]
  expect_match(evaluation$notes, "not reliable because it depends on the slope")
})

test_that("a maximum before the yield point is explained", {
  # upper yield strength, which is not reached again
  strain <- seq(0, 0.2, length.out = 10000)
  record <- read_records(example_file())
  set.seed(1)
  record[[1]]$data <- data.frame("strain" = strain,
    "stress" = ifelse(strain <= 280 / 210000, 210000 * strain, 250) + stats::rnorm(10000, 0, 0.1))
  evaluation <- evaluate_records(record, utils::modifyList(settings, list(add_yield = TRUE)))[[1]]
  expect_match(evaluation$notes, "maximum of 27[0-9.]+\\. .*is the upper yield point")

  # reached again due to hardening
  strain <- seq(0, 0.04, length.out = 8001)
  record[[1]]$data <- data.frame("strain" = strain, "stress" = pmin(
    70000 * strain, pmax(250, 270 - 30000 * (strain - 270 / 70000)) + 2500 * pmax(0, strain - 0.02)
  ))
  evaluation <- evaluate_records(record, utils::modifyList(settings, list(add_yield = TRUE)))[[1]]
  expect_length(evaluation$notes, 0)
  expect_equal(evaluation$yield$upper$y, 270, tolerance = 0.005)
  expect_equal(evaluation$yield$fit, 250, tolerance = 0.005)
  values <- result_values(list(evaluation))
  expect_equal(as.numeric(values[values$parameter == "Possible upper yield point", 5]), evaluation$yield$upper$y)
  expect_match(html_report(list(evaluation)), "<td>Possible upper yield point</td>", fixed = TRUE)
  expect_match(cli_line(evaluation), "yield point 250.* \\(offset method: 250")
  expect_no_warning(ggplot2::ggplot_build(record_plot(evaluation, "yield")))

  # not for a curve without a drop
  evaluation <- evaluate_records(read_records(example_file()), utils::modifyList(settings, list(add_yield = TRUE)))[[1]]
  expect_null(evaluation$yield$upper)
  values <- result_values(list(evaluation))
  expect_equal(values[values$parameter == "Possible upper yield point", 5], "")
})

test_that("results are rounded for the csv file", {
  expect_equal(result_text(c(249.99999999999989, 70000.008434949967, 0, 200, 0.002, NA)),
    c("250", "70000.00843", "0", "200", "0.002", ""))
})

test_that("csv files have the same rows for all settings", {
  records <- read_records(c(example_file(), file.path(local_folder(list("broken.csv" = "text")), "broken.csv")))
  rows <- function(..., used = 1:2) {
    evaluations <- evaluate_records(records, utils::modifyList(settings, list(...)))[used]
    # no value is missing in the list of the rows
    valid <- succeeded(evaluations)
    for (evaluation in valid) {
      names <- c(evaluation_report(evaluation)$table$parameter, yield_values(evaluation)$parameter,
        option_values(evaluation)$parameter)
      values <- result_values(list(evaluation))
      expect_true(all(nzchar(values[match(names, values$parameter), 5])))
    }
    result_values(evaluations)[c("section", "parameter")]
  }
  expected <- rows(used = 1)
  expect_equal(nrow(expected), sum(lengths(value_rows)) - length(former_rows))
  expect_identical(rows(), expected)
  expect_identical(rows(used = 2), expected)

  # more rows for the digital resolution
  former <- rows(edition = "2018", used = 1)
  expect_equal(nrow(former), sum(lengths(value_rows)))
  expect_identical(rows(edition = "2018", add_yield = TRUE), former)
  expect_equal(former[!former$parameter %in% former_rows, ], expected, ignore_attr = TRUE)
  expect_identical(rows(add_yield = TRUE, lower_limit = 10, upper_limit = 150, smooth = TRUE, downsample = TRUE), expected)
})
