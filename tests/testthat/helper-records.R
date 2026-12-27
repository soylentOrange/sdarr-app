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
