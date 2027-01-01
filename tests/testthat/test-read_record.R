read_lines <- function(..., header = NULL) {
  read_record(file.path(local_folder(list("record.csv" = c(...))), "record.csv"), header = header)
}
units <- function(record) vapply(names(record$data), function(name) unit_of(record$data, name), "")

test_that("names and units are detected", {
  expected <- c("Time" = "s", "Strain" = "mm/mm", "Load" = "N")
  expect_equal(units(read_lines("Time,Strain,Load", "s,mm/mm,N", rows())), expected)
  expect_equal(units(read_lines("Time (s),Strain [mm/mm],Load (N)", rows())), expected)
  record <- read_lines("Machine", "Operator: A, B", "", "Time,Strain,Load", "s,mm/mm,N", rows())
  expect_equal(units(record), expected)
  expect_equal(nrow(record$data), 15)
})

test_that("the line with the names can be given", {
  record <- read_lines("Machine", "", "Time,Strain,Load", "s,mm/mm,N", rows(), header = 3)
  expect_equal(units(record), c("Time" = "s", "Strain" = "mm/mm", "Load" = "N"))
  record <- read_lines("a,b,c", "Time,Strain,Load", rows(), header = 2)
  expect_named(record$data, c("Time", "Strain", "Load"))
  expect_error(read_lines("Machine", "", "Time,Strain,Load", rows(), header = 2), "column names")
  expect_error(read_lines("Machine", "Time,Strain,Load", rows(), header = 1), "each of the 3")
})

test_that("other separators and decimal marks are detected", {
  lines <- gsub(".", ",", gsub(",", ";", rows()), fixed = TRUE)
  record <- read_lines("Zeit;Dehnung;Kraft", lines)
  expect_equal(record[c("separator", "decimal")], list("separator" = ";", "decimal" = ","))
  expect_equal(record$data$Dehnung, seq_len(15) / 1e4)
})
