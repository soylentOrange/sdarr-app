# Test the installed package sdarrapp: file formats, command line, reports, and local app.
#
# usage: Rscript test_installation.R [folder with reference data sets]
#
# Runs on Windows, macOS, and Linux, and needs no additional packages. The results are saved
# in the folder sdarrapp_test. The reference data sets are not part of the repository, as no
# license is stated: ASTM_01.csv and SDARrr-1.csv to SDARrr-8.csv are available with the
# validation data of pySDAR, and 01.txt to 63.txt (TENSTAND) from the National Physical
# Laboratory. They are recognized by these names.

# slopes calculated with pySDAR 2.0.2, for TENSTAND converted to force and extension
reference <- c(
  "ASTM_01.csv" = 328.10850808712405,
  "SDARrr-1.csv" = 56264.62533980137, "SDARrr-2.csv" = 120.83481157038972,
  "SDARrr-3.csv" = 128.47213339558516, "SDARrr-4.csv" = 97474.96274336672,
  "SDARrr-5.csv" = 55486.81495515867, "SDARrr-6.csv" = 15611.248581072601,
  "SDARrr-7.csv" = 13804.172887486922, "SDARrr-8.csv" = 15701.978075300527,
  "01.txt" = 328.10850808712485, "06.txt" = 293.5881101932719, "10.txt" = 282.47219666282564,
  "13.txt" = 356.5264570606296, "17.txt" = 300.5082652233273, "22.txt" = 9.949167230305708,
  "30.txt" = 34.5733562499775, "38.txt" = 3.9973495477572025, "42.txt" = 12.9635295171943,
  "46.txt" = 25.911948593194115, "50.txt" = 28.697919794288293, "53.txt" = 48.41689465455229,
  "57.txt" = 325.94100006901004, "61.txt" = 324.15488516165874, "63.txt" = 321.9221361061347
)
slope <- 68973.8123398086 # built-in test record
tolerance <- 1e-6

folder <- normalizePath("sdarrapp_test", winslash = "/", mustWork = FALSE)
unlink(folder, recursive = TRUE)
dir.create(folder)
references <- commandArgs(trailingOnly = TRUE)
if (length(references) > 0) references <- normalizePath(references[1], winslash = "/", mustWork = TRUE)

# --- helpers -------------------------------------------------------------------------------

results <- data.frame("group" = character(), "test" = character(), "result" = character(),
  "details" = character())
note <- function(group, test, result, details = "") {
  results[nrow(results) + 1, ] <<- list(group, test, result, paste(details, collapse = " | "))
  cat(sprintf("%-8s %-10s %s%s\n", result, group, test,
    if (result == "passed" || !any(nzchar(details))) "" else paste0("\n         ", paste(details, collapse = "\n         "))
  ))
}
check <- function(group, test, expression) {
  details <- tryCatch({
    problems <- expression
    if (is.character(problems)) problems[nzchar(problems)] else character()
  }, error = function(e) paste("Error:", conditionMessage(e)))
  note(group, test, if (length(details) == 0) "passed" else "FAILED", details)
}
expect <- function(condition, message) if (isTRUE(all(condition))) "" else message

rscript <- file.path(R.home("bin"), if (.Platform$OS.type == "windows") "Rscript.exe" else "Rscript")
quoted <- function(x) shQuote(x, type = if (.Platform$OS.type == "windows") "cmd" else "sh")

# use of the command line in a new process, as from a terminal
cli <- function(...) {
  output <- suppressWarnings(system2(rscript, c("-e", quoted("sdarrapp::cli()"), quoted(c(...))),
    stdout = TRUE, stderr = TRUE
  ))
  status <- attr(output, "status")
  list("status" = if (is.null(status)) 0 else status, "output" = as.character(output))
}
new_folder <- function(...) {
  path <- file.path(folder, ...)
  dir.create(path, recursive = TRUE, showWarnings = FALSE)
  path
}
# values of the first test record in a csv file
read_values <- function(file, parameter) {
  values <- utils::read.csv(file, encoding = "UTF-8", colClasses = "character")
  values[values$section != "Checks" & grepl(parameter, values$parameter), 5]
}
read_slope <- function(file) as.numeric(read_values(file, "^Final slope$"))
agrees <- function(value, expected) {
  length(value) == 1 && !is.na(value) && abs(value / expected - 1) <= tolerance
}
write_bytes <- function(text, path, encoding = "UTF-8", mark = NULL, end = "\n") {
  text <- paste0(paste(enc2utf8(text), collapse = end), end)
  bytes <- iconv(text, "UTF-8", encoding, toRaw = TRUE)[[1]]
  writeBin(c(as.raw(mark), bytes), path)
  invisible(path)
}

# --- installation --------------------------------------------------------------------------

system <- c(
  R.version.string, paste(utils::osVersion, R.version$arch),
  paste("locale", Sys.getlocale("LC_CTYPE")), paste("decimal mark", Sys.localeconv()[["decimal_point"]]),
  vapply(c("sdarrapp", "sdarr", "shiny", "bslib", "ggplot2"), function(package) {
    paste(package, tryCatch(as.character(utils::packageVersion(package)), error = function(e) "is not installed"))
  }, "")
)
cat(system, "", sep = "\n")

check("start", "the versions are shown", {
  result <- cli("--version")
  c(expect(result$status == 0, result$output), expect(any(grepl("sdarr", result$output)), result$output))
})
check("start", "the help is shown", {
  result <- cli("--help")
  c(expect(result$status == 0, result$output), expect(any(grepl("usage:", result$output)), "no help"))
})
check("start", "the verification is passed", {
  result <- cli("--verify")
  c(expect(result$status == 0, result$output), expect(any(grepl("Verification passed", result$output)), result$output))
})

# --- file formats --------------------------------------------------------------------------

record <- readLines(system.file("app", "data", "verification_record.csv", package = "sdarrapp"))
data <- utils::read.csv(text = record[-2], colClasses = "character")
x <- data[[1]]
y <- data[[2]]
rows <- function(separator, ..., decimal = ".") {
  gsub(".", decimal, paste(..., sep = separator), fixed = TRUE)
}
umlaut <- c("Pr\u00fcfkraft", "M\u00e4rz")

formats <- new_folder("formats")
save_record <- function(name, ...) write_bytes(..., path = file.path(formats, name))
save_record("comma.csv", record)
save_record("windows.csv", record, end = "\r\n")
save_record("german.csv", c("Dehnung;Spannung", "-;MPa", rows(";", x, y, decimal = ",")))
save_record("tab.txt", c("strain\tstress", rows("\t", x, y)))
save_record("tab_german.txt", c("Dehnung\tSpannung", rows("\t", x, y, decimal = ",")))
save_record("spaces.dat", c("strain   stress", rows("   ", x, y)))
save_record("byte_order_mark.csv", record, mark = c(0xef, 0xbb, 0xbf))
save_record("utf16.txt", c("Dehnung\tSpannung", rows("\t", x, y, decimal = ",")), "UTF-16LE", c(0xff, 0xfe))
save_record("latin1.csv", c(paste0("Dehnung;", umlaut[1]), rows(";", x, y, decimal = ",")), "latin1")
save_record(paste0("Messung 1 (", umlaut[2], ").csv"), record)
save_record("units_in_names.csv", c("strain (mm/mm),stress [MPa]", rows(",", x, y)))
save_record("several_columns.csv", c("time,displacement,strain,load,stress", "s,mm,mm/mm,N,MPa",
  rows(",", seq_along(x) / 50, "0.5", x, "100.0", y)))
save_record("lines_above.csv", c("Lab;UKSH", "Material;EN AW-6060", "Date;28.12.2026", "Specimen;1;A", "",
  "Dehnung;Spannung", "mm/mm;MPa", rows(";", x, y, decimal = ",")))
save_record("no_names.csv", rows(",", x, y))
save_record("percent.csv", c("strain,stress", "%,MPa", rows(",", format(100 * as.numeric(x), digits = 15, trim = TRUE), y)))
valid <- list.files(formats)

invalid <- c(
  "empty.csv" = "The file is empty", "text.csv" = "Fewer than 10 lines", "short.csv" = "Fewer than 10 lines",
  "excel.csv" = "Excel or zip file", "reversed.csv" = "unfit for processing"
)
save_record("empty.csv", character(), end = "")
save_record("text.csv", rep("no numbers here", 20))
save_record("short.csv", utils::head(record, 8))
writeBin(as.raw(c(0x50, 0x4b, 0x03, 0x04, 1:50)), file.path(formats, "excel.csv"))
save_record("reversed.csv", c(record[1:2], rev(record[-(1:2)])))

output <- new_folder("formats_output")
all_formats <- cli("-p", formats, "-o", output)
for (name in valid) {
  check("format", name, {
    file <- file.path(output, sub("[.][^.]*$", "_output.csv", name))
    if (!file.exists(file)) {
      c("not evaluated", grep(name, all_formats$output, fixed = TRUE, value = TRUE))
    } else {
      value <- read_slope(file)
      # also for a strain in %
      expect(agrees(value, slope), paste("slope", format(value, digits = 12)))
    }
  })
}
for (name in names(invalid)) {
  check("format", paste(name, "is refused"), {
    line <- all_formats$output[startsWith(all_formats$output, name)]
    c(
      expect(length(line) == 1, "no message"),
      expect(grepl(invalid[[name]], line, ignore.case = TRUE), line),
      expect(!file.exists(file.path(output, sub(".csv", "_output.csv", name, fixed = TRUE))), "a result was saved")
    )
  })
}
check("format", "the exit status is 1 when files are refused", expect(all_formats$status == 1, all_formats$status))

# --- options of the command line -----------------------------------------------------------

file <- file.path(formats, "comma.csv")
single <- function(name, ..., status = 0) {
  output <- new_folder("options", name)
  result <- cli("-p", formats, "-f", "comma.csv", "-o", output, ...)
  result$csv <- file.path(output, "comma_output.csv")
  result$html <- file.path(output, "comma_output.html")
  result$pdf <- file.path(output, "comma_output.pdf")
  result$problem <- expect(result$status == status, c(paste("exit status", result$status), result$output))
  result
}
text_of <- function(file) paste(readLines(file, encoding = "UTF-8", warn = FALSE), collapse = "\n")

check("option", "a single file without options, report and csv file", {
  result <- single("default")
  html <- text_of(result$html)
  c(result$problem, expect(agrees(read_slope(result$csv), slope), "slope"),
    expect(identical(read_values(result$csv, "^Edition$"), "2025"), "edition"),
    expect(grepl("68974", html), "slope in the report"), expect(!grepl("data:text/csv", html), "test record is included"),
    expect(!grepl("(src|href)=\"https?://[^\"]*[.](js|css|png|woff2?)", html), "report needs files from the internet"))
})
check("option", "--edition 2018", {
  result <- single("edition", "--edition", "2018")
  c(result$problem, expect(identical(read_values(result$csv, "^Edition$"), "2018"), "edition"),
    expect(agrees(read_slope(result$csv), slope), "slope"))
})
check("option", "--edition as the first option, where it is taken by Rscript", {
  output <- new_folder("options", "first")
  result <- cli("-e", "2018", "-p", formats, "-f", "comma.csv", "-o", output)
  c(expect(result$status == 0, result$output),
    expect(identical(read_values(file.path(output, "comma_output.csv"), "^Edition$"), "2018"), "edition"))
})
check("option", "--pysdar", {
  read <- function(result) utils::read.csv(result$csv, header = FALSE)
  current <- single("pysdar", "--pysdar")
  former <- single("pysdar_2018", "--pysdar", "-e", "2018")
  c(current$problem, former$problem, expect(nrow(read(current)) == 29 && nrow(read(former)) == 29, "number of rows"),
    expect(agrees(as.numeric(read(former)$V2[23]), slope), "slope"))
})
check("option", "--yield and --offset", {
  yield <- function(result) as.numeric(read_values(result$csv, "^Yield point"))
  default <- single("yield", "--yield")
  offset <- single("yield_offset", "--offset", "0.001")
  c(default$problem, offset$problem, expect(length(yield(default)) == 2, "no yield point"),
    expect(isTRUE(all(abs(yield(default) / 160 - 1) < 0.01)), "yield point"),
    expect(isTRUE(all(yield(offset) < yield(default))), "the option --offset has no effect"))
})
check("option", "names of the columns, units, line with names", {
  names <- single("names", "-x", "strain", "-y", "stress", "-r", "1", "--x-unit", "mm/mm", "--y-unit", "N/mm2")
  wrong <- cli("-p", formats, "-f", "comma.csv", "-o", folder, "-x", "unknown")
  c(names$problem, expect(agrees(read_slope(names$csv), slope), "slope"),
    expect(any(grepl("N/mm2", utils::read.csv(names$csv)$unit)), "unit"),
    expect(wrong$status == 1, "a wrong name is not reported"))
})
check("option", "--lab and --include-data", {
  result <- single("lab", "--lab", paste("Labor", umlaut[1]), "--include-data")
  html <- text_of(result$html)
  c(result$problem, expect(grepl("data:text/csv", html), "test record is not included"),
    expect(grepl(paste("Labor", umlaut[1]), html, fixed = TRUE), "name of the lab"))
})
check("option", "--combine", {
  output <- new_folder("options", "combine")
  result <- cli("-p", formats, "-o", output, "--combine", "-f", "comma.csv", "-f", "german.csv", "-f", "text.csv")
  values <- utils::read.csv(file.path(output, "sdar_output.csv"), check.names = FALSE)
  slopes <- values[values$parameter == "Final slope", ]
  c(expect(result$status == 1, "exit status"), expect(setequal(list.files(output), c("sdar_output.csv", "sdar_output.html")), list.files(output)),
    expect(agrees(as.numeric(slopes$comma.csv), slope) && agrees(as.numeric(slopes$german.csv), slope), "slopes"),
    expect(nzchar(values$text.csv[values$parameter == "Error"]), "no message for the file without numbers"))
})
check("option", "folder with spaces and umlauts", {
  input <- new_folder(paste("Ordner", umlaut[2]), "in")
  output <- file.path(folder, paste("Ordner", umlaut[2]), "neuer Ordner")
  file.copy(file, file.path(input, paste0(umlaut[1], " 1.csv")))
  result <- cli("-p", input, "-o", output)
  c(expect(result$status == 0, result$output), expect(length(list.files(output)) == 2, "no results"))
})
check("option", "wrong options are refused", {
  wrong <- list("--unknown", c("-e", "2020"), c("-p", file.path(folder, "missing")), c("-p", formats, "-f", "missing.csv"), "--lab")
  unlist(lapply(wrong, function(arguments) {
    result <- cli(arguments)
    expect(result$status == 1 && any(grepl("Error", result$output)), c(paste(arguments, collapse = " "), result$output))
  }))
})
browser <- tryCatch(sdarrapp:::find_browser(), error = function(e) NULL)
if (is.null(browser)) {
  note("option", "--pdf", "skipped", "neither Chrome, Edge, nor Chromium was found")
} else {
  check("option", paste0("--pdf (", basename(browser), ")"), {
    result <- single("pdf", "--pdf", "--yield")
    c(result$problem, expect(file.exists(result$pdf) && file.size(result$pdf) > 20000 &&
      identical(readBin(result$pdf, "raw", 4), charToRaw("%PDF")), "no valid pdf file"))
  })
}

# --- app -----------------------------------------------------------------------------------

check("app", "the app starts on this computer", {
  port <- 7000 + Sys.getpid() %% 900
  code <- sprintf("later::later(shiny::stopApp, 60); sdarrapp::run_app(port = %d, launch.browser = FALSE)", port)
  script <- file.path(folder, "app.R")
  writeLines(code, script)
  system2(rscript, quoted(script), wait = FALSE, stdout = file.path(folder, "app.txt"), stderr = file.path(folder, "app_messages.txt"))
  page <- NULL
  for (i in 1:50) {
    Sys.sleep(1)
    page <- tryCatch(suppressWarnings(paste(readLines(sprintf("http://127.0.0.1:%d", port), warn = FALSE), collapse = "\n")),
      error = function(e) NULL)
    if (!is.null(page)) break
  }
  if (is.null(page)) {
    c("no answer", readLines(file.path(folder, "app_messages.txt"), warn = FALSE))
  } else {
    expect(grepl("id=\"evaluate\"", page) && grepl("id=\"file\"", page), "the page is not complete")
  }
})

# --- reference data sets -------------------------------------------------------------------

if (length(references) == 0) {
  note("reference", "reference data sets", "skipped", "no folder was given")
} else {
  found <- list.files(references)
  found <- found[tolower(found) %in% tolower(names(reference))]
  if (length(found) == 0) note("reference", "reference data sets", "FAILED", "none of the files was found in this folder")
  output <- new_folder("reference")
  if (length(found) > 0) result <- cli("-p", references, unlist(lapply(found, function(name) c("-f", name))), "-o", output)
  for (name in found) {
    expected <- reference[[match(tolower(name), tolower(names(reference)))]]
    check("reference", name, {
      value <- read_slope(file.path(output, sub("[.][^.]*$", "_output.csv", name)))
      expect(agrees(value, expected), paste("slope", format(value, digits = 12), "instead of", format(expected, digits = 12)))
    })
  }
}

# --- summary -------------------------------------------------------------------------------

counts <- table(factor(results$result, c("passed", "FAILED", "skipped")))
summary <- sprintf("%d passed, %d failed, %d skipped", counts[1], counts[2], counts[3])
cat("", summary, sep = "\n")
report <- file.path(folder, sprintf("test_%s.txt", tolower(Sys.info()[["sysname"]])))
writeLines(enc2utf8(c(system, "", summary, "",
  sprintf("%-8s %-10s %s%s", results$result, results$group, results$test,
    ifelse(nzchar(results$details), paste0("\n         ", results$details), "")),
  "", "Output for all file formats:", all_formats$output
)), report, useBytes = TRUE)
cat("Saved as", report, "\n")
if (counts[["FAILED"]] > 0) quit(save = "no", status = 1)
