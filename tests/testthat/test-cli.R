run <- function(...) {
  status <- NULL
  output <- utils::capture.output(status <- cli(c(...)), type = "output")
  list("status" = status, "output" = output)
}

test_that("options are read", {
  options <- parse_arguments(c("-p", "data", "-f", "a.csv", "-f", "b.csv", "--xdata=Strain", "-c", "c.csv"))
  expect_equal(options$path, "data")
  expect_equal(options$filename, c("a.csv", "b.csv"))
  expect_equal(options$xdata, "Strain")
  expect_true(options$combine)
  expect_equal(options$files, "c.csv")
  expect_error(parse_arguments("--unknown"), "Unknown option")
  expect_error(parse_arguments("-p"), "needs a value")
})

test_that("all options are explained", {
  flags <- unlist(lapply(cli_options, `[[`, "flags"))
  expect_true(all(vapply(flags, function(flag) any(grepl(paste0("\\", flag, "\\b"), cli_help)), NA)))
})

test_that("a folder is evaluated", {
  record <- readLines(example_file())
  folder <- local_folder(list("a.csv" = record, "b.dat" = record, "broken.txt" = "text"))
  result <- run("-p", folder, "-o", file.path(folder, "results"))
  expect_equal(result$status, 1)
  expect_match(result$output, "a.csv: strain \\(x\\), stress \\(y\\), slope .* MPa, all quality metrics passed", all = FALSE)
  expect_match(result$output, "broken.txt: not evaluated", all = FALSE)
  expect_setequal(
    list.files(file.path(folder, "results")),
    c("a_output.csv", "a_output.html", "b_output.csv", "b_output.html")
  )
})

test_that("results are combined with the layout of pySDAR", {
  record <- readLines(example_file())
  folder <- local_folder(list("a.csv" = record, "b.csv" = record))
  result <- run("-p", folder, "-o", folder, "--combine", "--pysdar", "-x", "strain", "-y", "stress")
  expect_equal(result$status, 0)
  values <- utils::read.csv(file.path(folder, "sdar_output.csv"), check.names = FALSE)
  expect_equal(names(values)[-1], c("a", "b"))
  expect_equal(nrow(values), 29)
  expect_equal(values$a, values$b)
  expect_error(run_cli(c("--pysdar", "-e", "2025")), "only available for the edition of 2018")

  # a single test record without the option --combine
  run("-p", folder, "-f", "a.csv", "-o", folder, "--pysdar")
  single <- utils::read.csv(file.path(folder, "a_output.csv"), header = FALSE)
  expect_equal(single$V1[1], "Relative x-resolution")
  expect_equal(nrow(single), 29)

  # former results are not evaluated
  expect_length(find_files(list("path" = folder)), 2)
})

test_that("errors give the exit status 1", {
  expect_message(result <- run("-f", "missing.csv"), "File not found")
  expect_equal(result$status, 1)
  expect_message(run("-r", "0"), "has to be a number above 0")
  expect_equal(run("--verify")$status, 0)
})
