evaluate_data <- function(data, ...) {
  record <- list("name" = "a.csv", "data" = data)
  evaluate_records(list(record), utils::modifyList(list("edition" = "2025", "add_yield" = FALSE), list(...)))[[1]]
}
final_slope <- function(evaluation) as.numeric(evaluation$result$sdar$finalSlope)

test_that("the procedure of the standard is used by default", {
  evaluation <- evaluate_data(seating_record(), smooth = FALSE, downsample = FALSE, lower_limit = NA, upper_limit = NA)
  expect_false(is_modified(evaluation))
  expect_null(option_notice(evaluation))
  expect_equal(procedure_text(list(evaluation)), "Report according to ASTM E3076-25")
  values <- result_values(list(evaluation))
  expect_equal(values[values$section == "Modified Procedure", 5], rep("", 4))
})

test_that("a lower limit skips a toe region", {
  data <- seating_record()
  expect_lt(final_slope(evaluate_data(data)), 45000)
  evaluation <- evaluate_data(data, lower_limit = 55)
  expect_equal(final_slope(evaluation), 69000, tolerance = 0.01)
  expect_null(fit_range_warning(evaluation$result))
  expect_match(as.character(option_notice(evaluation)), "searched above 55 only")
})

test_that("an upper limit helps for strong hardening", {
  data <- hardening_record()
  expect_lt(final_slope(evaluate_data(data)), 10000)
  evaluation <- evaluate_data(data, upper_limit = 145)
  expect_equal(final_slope(evaluation), 69000, tolerance = 0.01)
})

test_that("the advice names the limit that may help", {
  data <- seating_record()
  text <- function(...) as.character(verdict(evaluate_data(data, ...), advice = TRUE))
  expect_match(text(), "set a lower limit for y")
  expect_match(text(lower_limit = 1), "change the lower limit for y")
  expect_match(
    as.character(verdict(evaluate_data(hardening_record()), advice = TRUE)), "set an upper limit for y"
  )
  # the report does not belong to the app
  expect_no_match(as.character(verdict(evaluate_data(data))), "limit for y")
})

test_that("results agree with sdarr for each of the options", {
  data <- seating_record()
  strain <- stress <- NULL
  arguments <- list(verbose = FALSE, plot = FALSE)
  compare <- function(evaluation, search, ...) {
    expected <- suppressWarnings(do.call(search, c(list(data, quote(strain), quote(stress)), arguments, list(...))))
    expect_equal(final_slope(evaluation), as.numeric(expected$sdar$finalSlope))
  }
  compare(evaluate_data(data, smooth = TRUE, lower_limit = 55), sdarr::sdar, smooth = "auto", y.min = 55)
  compare(evaluate_data(data, downsample = TRUE), sdarr::sdar_downsample)
})

test_that("the options are saved and given in the report", {
  evaluation <- evaluate_data(seating_record(),
    lower_limit = 55, upper_limit = 150, smooth = TRUE, downsample = TRUE, y_unit = "MPa"
  )
  values <- result_values(list(evaluation))
  values <- values[values$section == "Modified Procedure", ]
  expect_equal(values$parameter, c("Lower limit of y", "Upper limit of y", "Smoothing", "Subsampling"))
  expect_equal(values[1:2, 5], c("55", "150"))
  expect_equal(values$unit[1], "MPa")

  report <- html_report(list(evaluation), include_data = TRUE)
  expect_match(report, "Report based on ASTM E3076-25 with a modified procedure, see the remarks")
  expect_match(report, "Modified procedure, not according to ASTM E3076-25: fit range was searched above 55 MPa")
  expect_match(report, paste(
    "Select a lower limit of 55 for y, an upper limit of 150 for y, smoothing, and subsampling there."
  ))
})

test_that("options may differ between the test records", {
  records <- lapply(c("a.csv", "b.csv"), function(name) list("name" = name, "data" = seating_record()))
  evaluations <- evaluate_records(records, list("edition" = "2025", "add_yield" = FALSE),
    list(list("lower_limit" = 55), list("lower_limit" = NA))
  )
  expect_equal(vapply(evaluations, is_modified, NA), c(TRUE, FALSE))
  expect_match(procedure_text(evaluations), "for 1 of 2 test records")
  expect_match(as.character(overview(evaluations)), "not according to ASTM E3076-25, for 1 of 2 test records.")
  expect_match(as.character(overview(evaluations[1])), "not according to ASTM E3076-25.", fixed = TRUE)
  expect_no_match(as.character(overview(evaluations[2])), "modified procedure")
  combined <- result_values(evaluations)
  expect_equal(unlist(combined[combined$parameter == "Lower limit of y", c("a.csv", "b.csv")], use.names = FALSE), c("55", ""))
})

test_that("values of the sidebar are used for the same unit", {
  expect_equal(shared_value(NULL, "MPa", 50, "MPa"), 50)
  expect_equal(shared_value(NA, "MPa", 50, "MPa"), 50)
  expect_equal(shared_value(20, "MPa", 50, "MPa"), 20)
  expect_equal(shared_value(NA, "kN", 50, "MPa"), NA_real_)
  expect_equal(shared_value(NA, "MPa", NA, "MPa"), NA_real_)
})

test_that("limits outside of the test record are explained", {
  expect_match(evaluate_data(seating_record(), lower_limit = 1000)$error, "^The lower limit of y must be lower than the maximum of y")
  expect_match(evaluate_data(seating_record(), lower_limit = 50, upper_limit = 50.1)$error, "points within the limits of y")
})

test_that("many points in the search range are found", {
  expect_null(many_search_points(seating_record(), "strain", "stress"))
  strain <- seq(0, 0.012, length.out = 1e5)
  stress <- seq(0, 215, length.out = 1e5)
  data <- data.frame("strain" = strain,
    "stress" = stats::approx(stress / 69000 + 0.002 * (stress / 160)^12.35, stress, strain)$y)
  expect_gt(many_search_points(data, "strain", "stress"), many_points)
  expect_null(many_search_points(data, "strain", "none"))
  # most of the points are above the search range
  expect_null(many_search_points(data[seq(1, 1e5, by = 5), ], "strain", "stress"))
})
