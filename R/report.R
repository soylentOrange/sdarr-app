# Report as a self-contained html file, without the need for pandoc

# sections of the table in sdar_report() for each part of the report
report_parts <- list(
  results = "Slope Determination Results",
  metrics = c("Digital Resolution", "Noise", "Curvature", "Fit Range"),
  ramberg_osgood = "Ramberg-Osgood Fitting"
)

#' Name of the edition
#' @noRd
standard <- function(edition) paste0("ASTM E3076-", substr(edition, 3, 4))

#' Values with units
#' @noRd
value_text <- function(table) trimws(paste(trimws(table$text), table$unit))

#' Table for one part of the report
#' @noRd
report_table <- function(report, part) {
  table <- report$table
  metrics <- part == "metrics"
  failed <- if (report$edition == "2018") "Fail" else "Does not pass"
  limit <- gsub("<= ", "\u2264\u00a0", gsub(">= ", "\u2265\u00a0", table$limit))

  sections <- intersect(unique(table$section), report_parts[[part]])
  rows <- lapply(sections, function(section) {
    selected <- which(table$section == section)
    c(
      # a single section is named by the heading above
      if (metrics) {
        list(htmltools::tags$tr(
          class = "section", htmltools::tags$th(colspan = 4, scope = "colgroup", section)
        ))
      },
      lapply(selected, function(i) {
        check <- table$check[i]
        htmltools::tags$tr(
          htmltools::tags$td(table$parameter[i]),
          htmltools::tags$td(class = "number", value_text(table[i, ])),
          if (metrics) htmltools::tags$td(class = "number limit", limit[i]),
          if (metrics) {
            htmltools::tags$td(
              class = paste("check", if (isTRUE(check)) "pass" else if (isFALSE(check)) "fail"),
              if (isTRUE(check)) "Pass" else if (isFALSE(check)) failed
            )
          }
        )
      })
    )
  })
  htmltools::tags$table(class = "values", htmltools::tags$tbody(rows))
}

#' Plot as embedded png
#' @noRd
embedded_plot <- function(plot, alt, width = 7, height = 3.4) {
  file <- shiny::plotPNG(function() print(plot),
    width = width * 150, height = height * 150, res = 150
  )
  on.exit(unlink(file))
  image <- jsonlite::base64_enc(readBin(file, "raw", file.size(file)))
  htmltools::tags$img(
    alt = alt, src = paste0("data:image/png;base64,", gsub("[\r\n]", "", image))
  )
}

#' Numbers with all digits needed to get the same value again
#' @noRd
exact_text <- function(x) {
  text <- formatC(x, digits = 15, format = "g", width = 1)
  inexact <- which(!is.na(x) & suppressWarnings(as.numeric(text)) != x)
  text[inexact] <- formatC(x[inexact], digits = 17, format = "g", width = 1)
  text[is.na(x)] <- ""
  text
}

#' The columns used for the evaluation as csv, can be read again by the app
#' @noRd
record_csv <- function(evaluation) {
  settings <- evaluation$settings
  quote <- function(x) paste0("\"", gsub("\"", "'", x), "\"")
  paste(c(
    paste(quote(c(settings$x, settings$y)), collapse = ","),
    paste(quote(c(settings$x_unit, settings$y_unit)), collapse = ","),
    paste(exact_text(evaluation$data[[1]]), exact_text(evaluation$data[[2]]), sep = ",")
  ), collapse = "\n")
}

#' Settings to be changed in the app to get the same results, NULL for the defaults
#' @noRd
changed_settings <- function(settings) {
  offset <- settings$offset
  changed <- c(
    if (settings$edition != default_edition) paste("the edition of", settings$edition),
    if (!is.null(offset)) {
      paste0("the Ramberg-Osgood fit", if (offset != default_offset(settings$x_unit)) {
        paste(" with a plastic deformation of", format(offset, digits = 15), "at the yield point")
      }, if (isTRUE(settings$whole_curve)) " and the exponent from the whole curve")
    }
  )
  if (length(changed) > 0) paste0(" Select ", paste(changed, collapse = " and "), " there.")
}

#' Section with the test record for download
#' @noRd
data_section <- function(evaluation, file_name, heading = htmltools::tags$h2) {
  content <- jsonlite::base64_enc(charToRaw(enc2utf8(record_csv(evaluation))))
  htmltools::tags$section(
    heading("Re-evaluate the test record"),
    htmltools::tags$p(
      htmltools::tags$a(
        download = file_name,
        href = paste0("data:text/csv;base64,", gsub("[\r\n]", "", content)),
        "Save the test record (csv)", .noWS = "outside"
      ),
      " and open it in the ", external_link(app_info$url, "sdarr web app"),
      paste0(".", changed_settings(evaluation$settings))
    )
  )
}

#' Versions used for the report
#' @noRd
software_line <- function() {
  htmltools::tags$p(
    class = "software", paste("Calculated with", software_text()),
    # the DOI belongs to this version only
    if (is.null(version_notice())) {
      htmltools::tagList(
        htmltools::tags$br(), paste0("sdarr ", app_info$sdarr_version, ": "),
        doi_link(app_info$sdarr_doi)
      )
    },
    if (!is.null(app_info$doi)) {
      htmltools::tagList(
        htmltools::tags$br(), paste0("sdarr-app ", app_info$version, ": "),
        doi_link(app_info$doi)
      )
    }
  )
}

#' Number and text of the quality checks
#' @noRd
check_summary <- function(evaluation) {
  report <- sdarr::sdar_report(evaluation$result)
  checks <- report$table$check
  failed <- sum(!checks, na.rm = TRUE)
  count <- sum(!is.na(checks))
  verb <- if (report$edition == "2018") {
    "failed"
  } else if (failed == 1) {
    "does not pass"
  } else {
    "do not pass"
  }
  text <- if (failed == 0) "Pass" else paste(failed, "of", count, verb)
  list("failed" = failed, "count" = count, "text" = text)
}

#' Names of the columns used, "" for test records with an error
#' @noRd
columns_text <- function(evaluation) {
  settings <- evaluation$settings
  if (is.null(settings)) "" else paste0(settings$x, " (x), ", settings$y, " (y)")
}

#' Summary of several test records
#'
#' @param link function to change the names of the test records to links
#' @noRd
overview_table <- function(evaluations, link = function(i, name) name) {
  tags <- htmltools::tags
  columns <- vapply(evaluations, columns_text, "")
  # columns are only shown when they differ
  differ <- length(unique(columns[nzchar(columns)])) > 1
  rows <- lapply(seq_along(evaluations), function(i) {
    evaluation <- evaluations[[i]]
    if (!is.null(evaluation$error)) {
      return(tags$tr(
        tags$td(evaluation$name),
        tags$td(class = "fail", colspan = 2 + differ, paste("Not evaluated:", evaluation$error))
      ))
    }
    table <- sdarr::sdar_report(evaluation$result)$table
    slope <- table[table$parameter == "Final slope", ]
    checks <- check_summary(evaluation)
    tags$tr(
      tags$td(link(i, evaluation$name)), if (differ) tags$td(columns[i]),
      tags$td(class = "number", value_text(slope)),
      tags$td(class = if (checks$failed == 0) "pass" else "fail", checks$text)
    )
  })
  tags$table(
    class = "values overview",
    tags$thead(tags$tr(
      tags$th(scope = "col", "Test record"), if (differ) tags$th(scope = "col", "Columns"),
      tags$th(scope = "col", class = "number", "Final slope"),
      tags$th(scope = "col", "Quality metrics")
    )),
    tags$tbody(rows)
  )
}

#' Report on a single test record
#'
#' @param heading,subheading functions for the headings
#' @param include_data add the test record for download
#' @noRd
record_report <- function(evaluation, lab = "", include_data = FALSE,
                          heading = htmltools::tags$h1, subheading = htmltools::tags$h2) {
  tags <- htmltools::tags
  result <- evaluation$result
  report <- sdarr::sdar_report(result, specimen = evaluation$specimen, lab = lab)
  line <- function(label, value) {
    if (nzchar(value)) tags$tr(tags$th(scope = "row", label), tags$td(value))
  }
  small_plot <- function(type, title, alt) {
    embedded_plot(record_plot(result, type, title), alt, width = 5.8, height = 4.2)
  }

  htmltools::tagList(
    heading("Slope Determination in the Linear Region of a Test Record"),
    tags$p(paste("Report according to", standard(report$edition))),
    tags$table(
      class = "head",
      line("Specimen", evaluation$specimen), line("Lab", lab), line("Date", report$date),
      line("Test record", evaluation$name), line("Columns", columns_text(evaluation))
    ),
    subheading("Slope determination results"),
    report_table(report, "results"),
    subheading("Quality metrics"),
    report_table(report, "metrics"),
    subheading("Remarks"),
    tags$ul(lapply(c(evaluation$hint, report$remarks), tags$li)),
    subheading("Plots"),
    tags$div(
      class = "plots",
      small_plot("record", "Test record", "Test record with the final slope"),
      small_plot(
        "tangency", "Truncation of the test record",
        "Tangent line from the offset point to the tangency point"
      ),
      small_plot(
        "residuals", "Residuals of the final fit",
        "Residuals of the final fit with the 1st and the 4th quartile"
      ),
      small_plot(
        "final.fit", "Final fit with the fit range",
        "Truncated test record with the final fit and the bounds of the fit range"
      )
    ),
    if (!is.null(evaluation$settings$offset)) {
      tags$section(
        subheading("Ramberg-Osgood fit"),
        tags$p(
          "This fit is an addition by sdarr and not part of ASTM E3076.",
          "It uses the final slope from above.", range_text(evaluation)
        ),
        if (length(evaluation$notes) > 0) tags$ul(lapply(evaluation$notes, tags$li)),
        if (!is.null(result$ramberg_osgood)) {
          htmltools::tagList(
            report_table(report, "ramberg_osgood"),
            embedded_plot(
              record_plot(result, "ramberg-osgood", range = evaluation$range),
              "Test record with the Ramberg-Osgood fit, the yield point, and the ranges used",
              height = 4
            )
          )
        }
      )
    },
    if (include_data) {
      data_section(evaluation, paste0(file_stem(evaluation$specimen), "_data.csv"), subheading)
    }
  )
}

#' Assemble the report as html, with a summary for several test records
#'
#' @param evaluations list from evaluate_records()
#' @param progress function, called with the number of each test record
#' @noRd
html_report <- function(evaluations, lab = "", include_data = FALSE,
                        progress = function(i) NULL) {
  tags <- htmltools::tags
  valid <- succeeded(evaluations)
  several <- length(evaluations) > 1
  content <- if (several) {
    c(
      list(
        tags$h1("Slope Determination in the Linear Region of Test Records"),
        tags$p(paste("Report according to", standard(valid[[1]]$settings$edition))),
        overview_table(evaluations, link = function(i, name) {
          tags$a(href = paste0("#record-", i), name)
        })
      ),
      lapply(seq_along(evaluations), function(i) {
        progress(i)
        if (!is.null(evaluations[[i]]$error)) return(NULL)
        tags$article(
          id = paste0("record-", i),
          record_report(evaluations[[i]], lab, include_data, tags$h2, tags$h3)
        )
      })
    )
  } else {
    record_report(valid[[1]], lab, include_data)
  }

  style <- paste(readLines(app_file("www", "report.css"), encoding = "UTF-8"), collapse = "\n")
  title <- if (several) "SDAR report" else paste("SDAR report", valid[[1]]$specimen)
  page <- tags$html(
    lang = "en",
    tags$head(
      tags$meta(charset = "utf-8"),
      tags$meta(name = "viewport", content = "width=device-width"),
      tags$title(trimws(title)),
      tags$style(htmltools::HTML(style))
    ),
    tags$body(content, software_line())
  )
  # as.character() would drop the head
  enc2utf8(paste0("<!DOCTYPE html>\n", htmltools::doRenderTags(page)))
}

#' Name used for files
#' @noRd
file_stem <- function(name) {
  name <- gsub("^_+|_+$", "", gsub("[^A-Za-z0-9.-]+", "_", name))
  if (nzchar(name)) name else "record"
}
