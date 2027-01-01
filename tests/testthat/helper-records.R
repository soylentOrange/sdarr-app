example_file <- function() app_file("data", "verification_record.csv")

# folder with files for a test, deleted afterwards
local_folder <- function(files, envir = parent.frame()) {
  folder <- tempfile("records")
  dir.create(folder)
  withr::defer(unlink(folder, recursive = TRUE), envir = envir)
  for (name in names(files)) writeLines(files[[name]], file.path(folder, name))
  folder
}
rows <- function(count = 15) sprintf("%g,%g,%g", seq_len(count), seq_len(count) / 1e4, seq_len(count) * 7)

# test record with a lower slope up to a given stress, e.g. due to seating of the specimen
seating_record <- function() {
  set.seed(1)
  stress <- seq(0, 215, length.out = 1e5)
  strain <- stress / 69000 + 0.002 * (stress / 160)^12.35 + (1 / 40000 - 1 / 69000) * pmin(stress, 50)
  data <- data.frame("strain" = seq(0, 0.012, length.out = 1500))
  data$stress <- stats::approx(strain, stress, data$strain)$y + stats::rnorm(1500, 0, 0.1)
  data
}
# test record with strong hardening, where the fit range is found beyond the yield point
hardening_record <- function() {
  set.seed(1)
  stress <- seq(0, 934, length.out = 1e5)
  strain <- stress / 69000 + (pmax(stress - 145, 0) / 1496)^(1 / 0.54)
  data <- data.frame("strain" = seq(0, max(strain), length.out = 6000))
  data$stress <- stats::approx(strain, stress, data$strain)$y + stats::rnorm(6000, 0, 0.1)
  data
}
