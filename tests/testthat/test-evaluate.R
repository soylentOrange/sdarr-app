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
