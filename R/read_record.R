# Read test records from text files with unknown format

# size of a file in MB, limited by the memory of the web browser
largest_file <- 50

#' Read all lines of a text file, also from testing software using UTF-16
#' @noRd
read_text <- function(path) {
  bytes <- readBin(path, "raw", file.size(path))
  if (length(bytes) == 0) stop("The file is empty.", call. = FALSE)
  starts_with <- function(...) identical(utils::head(bytes, ...length()), as.raw(c(...)))
  if (starts_with(0x50, 0x4b)) {
    stop("This is an Excel or zip file. Please save the test record as a csv or txt file first.",
      call. = FALSE
    )
  }

  encoding <- if (starts_with(0xff, 0xfe)) {
    "UTF-16LE"
  } else if (starts_with(0xfe, 0xff)) {
    "UTF-16BE"
  }
  text <- if (is.null(encoding)) {
    if (starts_with(0xef, 0xbb, 0xbf)) bytes <- bytes[-(1:3)]
    rawToChar(bytes[bytes != as.raw(0)])
  } else {
    iconv(list(bytes[-(1:2)]), encoding, "UTF-8")
  }
  if (is.na(text)) stop("The file is not a text file.", call. = FALSE)
  if (!validUTF8(text)) text <- iconv(text, "latin1", "UTF-8")
  strsplit(enc2utf8(text), "\r\n|\n|\r")[[1]]
}

#' Split lines into fields
#' @noRd
split_fields <- function(lines, separator) {
  if (separator == " ") {
    return(strsplit(trimws(lines), "[ \t]+"))
  }
  # a trailing separator would be dropped by strsplit()
  fields <- strsplit(paste0(lines, separator, "|"), separator, fixed = TRUE)
  # all fields at once, this is much faster for large files
  count <- lengths(fields)
  text <- gsub("^\"|\"$", "", trimws(unlist(fields)[-cumsum(count)]))
  unname(split(text, rep(seq_along(lines), count - 1)))
}

#' Convert to numbers, NA for everything else
#' @noRd
to_number <- function(x, decimal) {
  if (decimal == ",") {
    x[grepl(".", x, fixed = TRUE)] <- NA
    x <- sub(",", ".", x, fixed = TRUE)
  }
  number <- "^[+-]?([0-9]+\\.?[0-9]*|\\.[0-9]+)([eE][+-]?[0-9]+)?$"
  x[!grepl(number, x)] <- NA
  as.numeric(x)
}

#' Guess separator and decimal mark: most lines with at least two numbers
#' @noRd
guess_format <- function(lines) {
  sample <- lines[unique(round(seq(1, length(lines), length.out = min(200, length(lines)))))]
  formats <- data.frame(
    "separator" = c("\t", "\t", ";", ";", ",", " ", " "),
    "decimal" = c(".", ",", ".", ",", ".", ".", ",")
  )
  formats$score <- mapply(function(separator, decimal) {
    numbers <- vapply(split_fields(sample, separator), function(fields) {
      # every field has to be a number, or empty
      values <- to_number(fields, decimal)
      if (any(is.na(values) & nzchar(fields))) 0 else sum(!is.na(values))
    }, numeric(1))
    mean(numbers >= 2)
  }, formats$separator, formats$decimal)
  # the first one is used for equal scores
  formats[which.max(formats$score), ]
}

#' Check for a line with units
#' @noRd
are_units <- function(fields) {
  units <- c(
    "%", "-", "1", "um", "\u00b5m", "mm", "cm", "m", "in", "in.", "inch", "mm/mm", "m/m",
    "in/in", "um/m", "\u00b5m/m", "n", "kn", "mn", "lbf", "lb", "kip", "klbf", "pa", "kpa",
    "mpa", "gpa", "psi", "ksi", "msi", "n/mm\u00b2", "n/mm2", "n/mm^2", "nm", "nmm",
    "s", "sec", "ms", "min", "h", "\u00b0c", "\u00b0", "deg", "v", "mv/v"
  )
  fields <- tolower(trimws(gsub("[][()]", "", fields)))
  fields <- fields[nzchar(fields)]
  length(fields) == 0 || mean(fields %in% units) >= 0.5
}

#' Read a test record
#'
#' @param header number of the line with the names of the columns, NULL to detect it
#'
#' @returns list with data (a data.frame, units are stored as labels), separator,
#'   decimal, and the number of lines skipped
#' @noRd
read_record <- function(path, separator = "auto", decimal = "auto", header = NULL) {
  lines <- read_text(path)
  filled <- which(nzchar(trimws(lines)))
  lines <- lines[filled]
  guess <- guess_format(lines)
  if (separator == "auto") separator <- guess$separator
  if (decimal == "auto") decimal <- if (separator == ",") "." else guess$decimal

  fields <- split_fields(lines, separator)
  # all fields at once, with the number of the line and the column
  text <- unlist(fields)
  values <- to_number(text, decimal)
  line <- rep(seq_along(fields), lengths(fields))
  column <- sequence(lengths(fields))
  count <- function(condition) tabulate(line[condition], length(fields))
  is_data <- count(!is.na(values)) >= 2 & count(is.na(values) & nzchar(text)) == 0
  if (sum(is_data) < 10) {
    stop("Fewer than 10 lines with at least two numbers were found. ",
      "Check the column separator and the decimal mark.",
      call. = FALSE
    )
  }

  if (!is.null(header)) {
    header <- match(header, filled)
    if (is.na(header)) stop("The given line does not contain column names.", call. = FALSE)
    is_data[seq_len(header)] <- FALSE
    if (!any(is_data)) stop("There is no data below the given line.", call. = FALSE)
  }

  # the test record is the longest block of data
  blocks <- rle(is_data)
  block <- which(blocks$values)[which.max(blocks$lengths[blocks$values])]
  last <- sum(blocks$lengths[seq_len(block)])
  first <- last - blocks$lengths[block] + 1
  columns <- max(lengths(fields[first:last]))
  data <- matrix(NA_real_, last - first + 1, columns)
  used <- line >= first & line <= last
  data[cbind(line[used] - first + 1, column[used])] <- values[used]
  data <- as.data.frame(data)

  # names are given by the line above the data, or by the one above the units
  header_line <- function(i) {
    if (i < 1 || length(fields[[i]]) != columns) NULL else fields[[i]]
  }
  names <- header_line(first - 1)
  units <- rep("", columns)
  if (is.null(header) && !is.null(names) && are_units(names)) {
    units <- names
    names <- header_line(first - 2)
  }
  if (!is.null(header)) {
    names <- header_line(header)
    if (is.null(names)) {
      stop("The given line does not have a name for each of the ", columns, " columns.",
        call. = FALSE
      )
    }
    # units are expected in the line below
    if (first > header + 1 && !is.null(header_line(header + 1))) {
      units <- header_line(header + 1)
    }
  }
  if (is.null(names)) names <- paste("column", seq_len(columns))

  # units as part of the name, e.g. force (N) or force [N]
  pattern <- "^(.*[^ ]) *[[(]([^])]*)[])]$"
  combined <- grepl(pattern, names)
  units[combined] <- sub(pattern, "\\2", names[combined])
  names[combined] <- sub(pattern, "\\1", names[combined])
  units <- trimws(gsub("[][()]", "", units))
  names[!nzchar(names)] <- paste("column", which(!nzchar(names)))
  names(data) <- make.unique(names)

  for (i in seq_len(columns)) {
    if (nzchar(units[i])) attr(data[[i]], "label") <- units[i]
  }
  # columns without any data
  data <- data[vapply(data, function(x) any(!is.na(x)), logical(1))]

  list(
    "data" = data, "separator" = separator, "decimal" = decimal,
    "skipped" = length(lines) - nrow(data)
  )
}

#' Read several test records
#'
#' @param names names of the files, shown to the user
#'
#' @returns list with the test records, or with the message in `error` for files that
#'   can not be read
#' @noRd
read_records <- function(paths, names = basename(paths), ...) {
  lapply(seq_along(paths), function(i) {
    record <- tryCatch(read_record(paths[i], ...),
      error = function(e) list("error" = conditionMessage(e))
    )
    c(list("name" = names[i]), record)
  })
}

#' Unit of a column, "" when there is none
#' @noRd
unit_of <- function(data, column) {
  unit <- attr(data[[column]], "label", exact = TRUE)
  if (is.null(unit)) "" else unit
}

#' Guess the columns used for x and y
#' @noRd
guess_columns <- function(names) {
  find <- function(patterns, other) {
    for (pattern in patterns) {
      found <- setdiff(grep(pattern, names, ignore.case = TRUE), other)
      if (length(found) > 0) return(found[1])
    }
    setdiff(seq_along(names), other)[1]
  }
  y <- find(c("stress|spannung", "force|load|kraft|last", "moment|torque"), 1)
  x <- find(c("strain|dehnung", "extenso", "displ|disp|weg|deflection|durchbiegung"), y)
  names[c(x, y)]
}
