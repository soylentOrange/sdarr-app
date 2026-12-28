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

test_that("the edition is found when it was taken by Rscript", {
  call <- c("R", "--no-echo", "-e", "sdarrapp::cli()")
  expect_equal(edition_argument(c(call, "--args", "-p", ".", "-e", "2018")), character())
  expect_equal(edition_argument(c(call, "-e", "2018", "--args", "-p", ".")), c("-e", "2018"))
  expect_equal(edition_argument(c(call, "-e", "2018")), c("-e", "2018"))
  expect_equal(edition_argument(c("R", "--no-echo", "-e", "testthat::test_local()")), character())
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

  # the edition of 2025 is used by default, it does not define the percentages
  percentages <- grepl("^%", values[[1]])
  expect_equal(sum(percentages), 4)
  expect_true(all(values$a[percentages] %in% c("", NA)))
  expect_false(any(values$a[!percentages] %in% c("", NA)))
  run("-p", folder, "-o", folder, "--combine", "--pysdar", "-e", "2018")
  former <- utils::read.csv(file.path(folder, "sdar_output.csv"), check.names = FALSE)
  expect_equal(former[[1]], values[[1]])
  expect_false(any(former$a %in% c("", NA)))
  expect_equal(former$a[former[[1]] == "Final slope"], values$a[values[[1]] == "Final slope"])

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
