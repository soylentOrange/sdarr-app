settings <- list("x" = "strain", "y" = "stress", "edition" = "2025", "fit" = FALSE)

test_that("the built-in test record is verified", {
  comparison <- verify_builtin()
  expect_true(all(comparison$passed))
  expect_match(verification_text(comparison), "passed")
})

test_that("errors do not affect other test records", {
  folder <- local_folder(list("broken.csv" = "text", "other.csv" = c("a,b,c", rows())))
  records <- read_records(c(example_file(), file.path(folder, c("broken.csv", "other.csv"))))
  evaluations <- evaluate_records(records, settings)
  expect_null(evaluations[[1]]$error)
  expect_match(evaluations[[2]]$error, "Less than 10 lines")
  expect_match(evaluations[[3]]$error, "no column \"strain\"")
  expect_length(succeeded(evaluations), 1)

  values <- combined_values(evaluations)
  expect_named(values, c("section", "parameter", "unit", "limit",
    "verification_record.csv", "broken.csv", "other.csv"))
  slope <- values[values$parameter == "Final slope", ]
  expect_equal(as.numeric(slope$verification_record.csv),
    as.numeric(evaluations[[1]]$result$sdar$finalSlope))
  expect_equal(slope$broken.csv, "")

  html <- html_report(evaluations)
  expect_match(html, "Not evaluated: Less than 10 lines", fixed = TRUE)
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

  evaluations <- evaluate_records(records, list("edition" = "2025", "fit" = FALSE))
  expect_equal(vapply(evaluations, columns_text, ""),
    c("strain (x), stress (y)", "X (x), Y (y)", "", "X (x), Y (y)"))
  expect_equal(evaluations[[1]]$result$sdar, evaluations[[2]]$result$sdar)
  expect_match(as.character(overview_table(evaluations)), "X (x), Y (y)", fixed = TRUE)

  # given for each of the test records
  columns <- list(list("x" = "stress", "y" = "strain"), NULL, NULL, list("x" = "X", "y" = "X"))
  evaluations <- evaluate_records(records, list("edition" = "2025", "fit" = FALSE), columns)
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
  expect_equal(evaluate(fit = TRUE)$offset, 0.002)
  expect_equal(evaluate(fit = TRUE, x_unit = "%")$offset, 0.2)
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
})

test_that("strains in % with another unit are found", {
  expect_null(percent_hint(c(0, 0.2, NA), "mm/mm"))
  expect_match(percent_hint(c(0, -20.7), "in/in"), "reaches 20.7, but its unit is in/in")
  expect_null(percent_hint(c(0, 20.7), "%"))
  expect_null(percent_hint(NULL, "in/in"))
  expect_null(percent_hint(c(0, 20.7), "mm"))
})

test_that("the exponent is found near the yield point or from the whole curve", {
  record <- read_records(example_file())
  evaluate <- function(...) {
    evaluate_records(record, utils::modifyList(settings, list("fit" = TRUE, ...)))[[1]]
  }
  near <- evaluate()
  expect_equal(near$range, c(0.8, 1.25) * 0.002)
  whole <- evaluate(whole_curve = TRUE)
  expect_gt(whole$range[2], 0.05)
  expect_equal(whole$result$ramberg_osgood$yield.y, near$result$ramberg_osgood$yield.y)
  # the test record follows the Ramberg-Osgood equation with an exponent of 12
  expect_equal(as.numeric(whole$result$ramberg_osgood$exponent), 12, tolerance = 0.05)
  expect_match(range_text(near), "0.0016 to 0.0025 .*deviates by up to [0-9]+ %")
  expect_match(range_text(whole), "whole curve")
  expect_match(changed_settings(whole$settings), "exponent from the whole curve")
})

test_that("the plot of the fit agrees with the fit by sdarr", {
  evaluation <- evaluate_records(
    read_records(example_file()), utils::modifyList(settings, list("fit" = TRUE))
  )[[1]]
  plot <- record_plot(evaluation$result, "ramberg-osgood", range = evaluation$range)
  expect_no_warning(built <- ggplot2::ggplot_build(plot))
  bands <- built$data[[1]]
  slope <- evaluation$result$sdar$sdar
  expect_equal(bands$ymin[1], as.numeric(slope$y.lowerBound))
  expect_equal(bands$ymax[1], as.numeric(slope$y.upperBound))
  fit <- built$data[[3]]
  expect_equal(evaluation$result$fun(fit$y), fit$x)
  expect_setequal(levels(built$layout$layout$panel), c("up to the maximum", "around the yield point"))
})
