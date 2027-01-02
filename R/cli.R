# Use of the app from the command line

# options, `value` is TRUE when they are followed by a value
cli_options <- list(
  path = list(flags = c("-p", "--path"), value = TRUE),
  output_path = list(flags = c("-o", "--output-path"), value = TRUE),
  filename = list(flags = c("-f", "--filename"), value = TRUE),
  xdata = list(flags = c("-x", "--xdata"), value = TRUE),
  ydata = list(flags = c("-y", "--ydata"), value = TRUE),
  header = list(flags = c("-r", "--row-with-header-names"), value = TRUE),
  edition = list(flags = c("-e", "--edition"), value = TRUE),
  lab = list(flags = "--lab", value = TRUE),
  offset = list(flags = "--offset", value = TRUE),
  yield = list(flags = "--yield", value = FALSE),
  x_unit = list(flags = "--x-unit", value = TRUE),
  y_unit = list(flags = "--y-unit", value = TRUE),
  combine = list(flags = c("-c", "--combine"), value = FALSE),
  include_data = list(flags = "--include-data", value = FALSE),
  pdf = list(flags = "--pdf", value = FALSE),
  pysdar = list(flags = "--pysdar", value = FALSE),
  verify = list(flags = "--verify", value = FALSE),
  version = list(flags = c("-v", "--version"), value = FALSE),
  help = list(flags = c("-h", "--help"), value = FALSE)
)

cli_help <- c(
  "Slope determination in the linear region of test records according to ASTM E3076",
  "",
  "usage: Rscript -e \"sdarrapp::cli()\" [options] [files]",
  "",
  "Input:",
  "  -p, --path PATH         Folder with the test records, default: current folder",
  "  -f, --filename FILE     File in this folder. All csv, dat, and txt files in the folder",
  "                          are evaluated when no file is given",
  "  -x, --xdata NAME        Name of the column for x, default: detect",
  "  -y, --ydata NAME        Name of the column for y, default: detect",
  "  -r, --row-with-header-names NUMBER",
  "                          Line with the names of the columns, default: detect",
  "      --x-unit UNIT       Unit of x, default: as given in the file",
  "      --y-unit UNIT       Unit of y, default: as given in the file",
  "",
  "Evaluation:",
  "  -e, --edition YEAR      Edition of ASTM E3076, 2025 (default) or 2018",
  "      --yield             Add the yield point, not part of ASTM E3076",
  "      --offset VALUE      Plastic deformation at the yield point, in units of x,",
  "                          default: 0.002, or 0.2 when the unit of x is %. Needed for an",
  "                          extension or displacement: use 0.002 times the gauge length for a",
  "                          tensile test",
  "",
  "Output:",
  "  -o, --output-path PATH  Folder for the results, default: current folder",
  "  -c, --combine           Save a single report and a single csv file for all test records",
  "      --pdf               Save the report as pdf instead of html, needs Chrome, Edge, or",
  "                          Chromium",
  "      --include-data      Include the test records in the html report",
  "      --lab NAME          Name of the lab, shown in the report",
  "      --pysdar            Save the csv file with the layout of pySDAR",
  "",
  "Other:",
  "      --verify            Compare the results of a built-in test record with known values",
  "  -v, --version           Show the versions",
  "  -h, --help              Show this help"
)

#' Read the command line arguments
#' @noRd
parse_arguments <- function(arguments) {
  parsed <- list("files" = character())
  i <- 1
  while (i <= length(arguments)) {
    argument <- arguments[i]
    value <- NULL
    if (grepl("^--[^=]+=", argument)) {
      value <- sub("^[^=]+=", "", argument)
      argument <- sub("=.*$", "", argument)
    }
    if (!startsWith(argument, "-")) {
      parsed$files <- c(parsed$files, argument)
    } else {
      found <- vapply(cli_options, function(option) argument %in% option$flags, NA)
      if (!any(found)) stop("Unknown option ", argument, ", see --help.", call. = FALSE)
      name <- names(cli_options)[found]
      if (cli_options[[name]]$value) {
        if (is.null(value)) {
          i <- i + 1
          if (i > length(arguments)) stop("Option ", argument, " needs a value.", call. = FALSE)
          value <- arguments[i]
        }
        # several files can be given
        parsed[[name]] <- if (name == "filename") c(parsed[[name]], value) else value
      } else {
        parsed[[name]] <- TRUE
      }
    }
    i <- i + 1
  }
  parsed
}

#' Files to be evaluated
#' @noRd
find_files <- function(options) {
  folder <- if (is.null(options$path)) "." else options$path
  if (!dir.exists(folder)) stop("There is no folder ", folder, ".", call. = FALSE)
  files <- c(if (!is.null(options$filename)) file.path(folder, options$filename), options$files)
  if (length(files) == 0) {
    files <- list.files(folder, "[.](csv|dat|txt)$", ignore.case = TRUE, full.names = TRUE)
    # results of former evaluations
    files <- files[!grepl("_output[.]csv$", files)]
    if (length(files) == 0) {
      stop("There are no csv, dat, or txt files in the folder ", folder, ".", call. = FALSE)
    }
  }
  missing <- files[!file.exists(files)]
  if (length(missing) > 0) {
    stop("File not found: ", paste(missing, collapse = ", "), call. = FALSE)
  }
  files
}

to_value <- function(text, name) {
  if (is.null(text)) return(NULL)
  number <- suppressWarnings(as.numeric(text))
  if (is.na(number) || number <= 0) {
    stop("The value for ", name, " has to be a number above 0.", call. = FALSE)
  }
  number
}

#' Find a web browser to save the report as pdf
#' @noRd
find_browser <- function() {
  names <- c("google-chrome", "google-chrome-stable", "chromium", "chromium-browser",
    "microsoft-edge", "chrome", "msedge")
  folders <- Sys.getenv(c("PROGRAMFILES", "PROGRAMFILES(X86)", "LOCALAPPDATA"))
  paths <- c(
    Sys.getenv("CHROMOTE_CHROME"), unname(Sys.which(names)),
    "/Applications/Google Chrome.app/Contents/MacOS/Google Chrome",
    "/Applications/Microsoft Edge.app/Contents/MacOS/Microsoft Edge",
    "/Applications/Chromium.app/Contents/MacOS/Chromium",
    file.path(folders, "Google/Chrome/Application/chrome.exe"),
    file.path(folders, "Microsoft/Edge/Application/msedge.exe")
  )
  paths <- paths[nzchar(paths) & file.exists(paths)]
  if (length(paths) == 0) {
    stop("Chrome, Edge, or Chromium is needed to save the report as pdf. ",
      "Set the environment variable CHROMOTE_CHROME to its path when it is not found.",
      call. = FALSE
    )
  }
  paths[1]
}

#' Save html as pdf
#' @noRd
save_pdf <- function(html, file, browser = find_browser()) {
  folder <- tempfile("report")
  dir.create(folder)
  on.exit(unlink(folder, recursive = TRUE))
  source <- file.path(folder, "report.html")
  writeLines(html, source, useBytes = TRUE)
  target <- file.path(folder, "report.pdf")
  address <- normalizePath(source, winslash = "/")
  address <- utils::URLencode(paste0(if (startsWith(address, "/")) "file://" else "file:///", address))
  root <- .Platform$OS.type == "unix" && identical(Sys.info()[["effective_user"]], "root")
  suppressWarnings(system2(browser, shQuote(c(
    "--headless", "--disable-gpu", "--no-first-run", "--no-pdf-header-footer",
    # the sandbox of the browser is not available for root, e.g. in containers
    if (root) "--no-sandbox",
    paste0("--user-data-dir=", file.path(folder, "profile")),
    paste0("--print-to-pdf=", target), address
  )), stdout = FALSE, stderr = FALSE))
  if (!file.exists(target)) stop("The web browser did not create the pdf file.", call. = FALSE)
  if (!file.copy(target, file, overwrite = TRUE)) {
    stop("Can not write ", file, ".", call. = FALSE)
  }
  invisible(file)
}

#' Evaluate test records from the command line
#'
#' @description
#' Evaluates one or more test records and saves the reports and the results as csv files.
#' The names of the options are the same as for pySDAR, some are added.
#'
#' ```
#' Rscript -e "sdarrapp::cli()" --help
#' Rscript -e "sdarrapp::cli()" -p test/data -f ASTM_01.csv --xdata Strain --ydata Load -o .
#' ```
#'
#' @details
#' All files in the folder are evaluated when no file is given. The names of the columns are
#' detected for each of the files unless they are given. The results are saved for each of the
#' test records as `<name>_output.html` and `<name>_output.csv`, or as `sdar_output.html` and
#' `sdar_output.csv` for all of them with the option `--combine`.
#'
#' Files that can not be evaluated are reported, the others are not affected. The exit
#' status is 1 in this case. Failed quality checks do not change the exit status.
#'
#' The csv files have the layout of pySDAR with the option `--pysdar`. It does not change the
#' evaluation, so add `--edition 2018` to use the same edition as pySDAR. The percentages of
#' the digital resolution are empty for the edition of 2025, which does not define them.
#'
#' @param arguments command line arguments
#'
#' @returns The exit status, invisibly: 0 when all of the test records were evaluated and
#'   1 otherwise. R is quit with this status when it is not used interactively.
#'
#' @examples
#' cli("--help")
#'
#' @export
cli <- function(arguments = c(edition_argument(), commandArgs(trailingOnly = TRUE))) {
  status <- tryCatch(run_cli(arguments), error = function(e) {
    message("Error: ", conditionMessage(e))
    1
  })
  # only when started by Rscript, not in tests or examples
  if (missing(arguments) && !interactive()) quit(save = "no", status = status)
  invisible(status)
}

#' The option `-e` is taken by Rscript when it is the first one after the call of `cli()`,
#' as further code to run. The edition would be ignored without any message.
#' @noRd
edition_argument <- function(call = commandArgs()) {
  call <- call[seq_len(match("--args", call, nomatch = length(call) + 1) - 1)]
  code <- call[which(call == "-e") + 1]
  position <- match(TRUE, grepl("cli(", code, fixed = TRUE), nomatch = length(code))
  values <- code[-seq_len(position)]
  if (length(values) == 0) character() else as.character(rbind("-e", values))
}

run_cli <- function(arguments) {
  options <- parse_arguments(arguments)
  if (isTRUE(options$help) || length(arguments) == 0) {
    cat(cli_help, sep = "\n")
    return(0)
  }
  if (isTRUE(options$version)) {
    cat(software_text(), "\n", sep = "")
    return(0)
  }
  notice <- version_text()
  if (!is.null(notice)) message(notice)
  if (isTRUE(options$verify)) {
    comparison <- verify_builtin()
    cat(verification_text(comparison), "\n", sep = "")
    return(if (all(comparison$passed)) 0 else 1)
  }

  pysdar <- isTRUE(options$pysdar)
  edition <- if (is.null(options$edition)) default_edition else options$edition
  if (!edition %in% c("2018", "2025")) stop("The edition has to be 2018 or 2025.", call. = FALSE)
  header <- to_value(options$header, "the line with the names")
  offset <- to_value(options$offset, "the offset")
  browser <- if (isTRUE(options$pdf)) find_browser()
  folder <- if (is.null(options$output_path)) "." else options$output_path
  if (!dir.exists(folder) && !dir.create(folder, recursive = TRUE)) {
    stop("Can not create the folder ", folder, ".", call. = FALSE)
  }

  files <- find_files(options)
  # columns are detected for each of the test records when they are not given
  evaluations <- evaluate_records(read_records(files, header = header), list(
    "x" = options$xdata, "y" = options$ydata,
    "x_unit" = options$x_unit, "y_unit" = options$y_unit, "edition" = edition,
    "add_yield" = isTRUE(options$yield) || !is.null(offset), "offset" = offset
  ))
  for (evaluation in evaluations) cat(cli_line(evaluation), "\n", sep = "")
  valid <- succeeded(evaluations)

  save <- function(evaluations, name) {
    valid <- succeeded(evaluations)
    file <- file.path(folder, paste0(name, "_output"))
    # pySDAR has no messages in the csv file
    if (pysdar) {
      write_pysdar(valid, paste0(file, ".csv"), isTRUE(options$combine))
    } else {
      write_values(evaluations, paste0(file, ".csv"))
    }
    lab <- if (is.null(options$lab)) "" else options$lab
    html <- html_report(evaluations, lab, isTRUE(options$include_data) && is.null(browser))
    if (is.null(browser)) {
      writeLines(html, paste0(file, ".html"), useBytes = TRUE)
    } else {
      save_pdf(html, paste0(file, ".pdf"), browser)
    }
  }
  if (length(valid) > 0) {
    if (isTRUE(options$combine)) {
      save(evaluations, "sdar")
    } else {
      # files may only differ in the folder or the extension
      names <- make.unique(vapply(valid, `[[`, "", "specimen"), sep = "_")
      for (i in seq_along(valid)) save(valid[i], names[i])
    }
    cat("Results saved in ", normalizePath(folder), "\n", sep = "")
  }
  if (length(valid) == length(evaluations)) 0 else 1
}

#' Result of a test record in a single line
#' @noRd
cli_line <- function(evaluation) {
  if (!is.null(evaluation$error)) {
    return(paste0(evaluation$name, ": not evaluated, ", evaluation$error))
  }
  table <- evaluation_report(evaluation)$table
  slope <- value_text(table[table$parameter == "Final slope", ])
  yield <- yield_values(evaluation)
  checks <- check_summary(evaluation)
  paste0(
    evaluation$name, ": ", columns_text(evaluation), ", slope ", slope, ", ",
    if (!is.null(yield)) {
      paste0("yield point ", value_text(yield[1, ]), if (!anyNA(evaluation$yield[c("fit", "intersection")])) {
        paste0(" (offset method: ", value_text(yield[2, ]), ")")
      }, ", ")
    },
    if (checks$failed == 0) "all quality metrics passed" else paste("quality metrics:", checks$text),
    if (!is.null(evaluation$hint)) paste0(
      "\n  ", evaluation$hint, " Set the unit with --x-unit, and --offset for an extension."
    ),
    if (length(evaluation$notes) > 0) paste0("\n  ", evaluation$notes, collapse = "")
  )
}
