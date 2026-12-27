# Report as a self-contained html file, without the need for pandoc

# sections of the table in sdar_report() for each part of the report
report_parts <- list(
  results = "Slope Determination Results",
  metrics = c("Digital Resolution", "Noise", "Curvature", "Fit Range"),
  ramberg_osgood = "Ramberg-Osgood Fitting"
)

#' Name of the edition
standard <- function(edition) paste0("ASTM E3076-", substr(edition, 3, 4))

#' Values with units
value_text <- function(table) trimws(paste(trimws(table$text), table$unit))

#' Table for one part of the report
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
exact_text <- function(x) {
  text <- formatC(x, digits = 15, format = "g", width = 1)
  inexact <- which(!is.na(x) & suppressWarnings(as.numeric(text)) != x)
  text[inexact] <- formatC(x[inexact], digits = 17, format = "g", width = 1)
  text[is.na(x)] <- ""
  text
}

#' The columns used for the evaluation as csv, can be read again by the app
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
changed_settings <- function(settings) {
  offset <- settings$offset
  changed <- c(
    if (settings$edition != default_edition) paste("the edition of", settings$edition),
    if (!is.null(offset)) {
      paste0("the Ramberg-Osgood fit", if (offset != default_offset(settings$x_unit)) {
        paste(" with a plastic deformation of", format(offset, digits = 15), "at the yield point")
      })
    }
  )
  if (length(changed) > 0) paste0(" Select ", paste(changed, collapse = " and "), " there.")
}

#' Section with the test record for download
data_section <- function(evaluation, file_name) {
  content <- jsonlite::base64_enc(charToRaw(enc2utf8(record_csv(evaluation))))
  htmltools::tags$section(
    htmltools::tags$h2("Re-evaluate the test record"),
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

#' Assemble the report as html
#'
#' @param include_data add the test record for download
html_report <- function(evaluation, specimen = "", lab = "", record = "",
                        include_data = FALSE, file_name = "test_record.csv") {
  result <- evaluation$result
  report <- sdarr::sdar_report(result, specimen = specimen, lab = lab)
  line <- function(label, value) {
    if (nzchar(value)) {
      htmltools::tags$tr(htmltools::tags$th(scope = "row", label), htmltools::tags$td(value))
    }
  }
  small_plot <- function(type, title, alt) {
    embedded_plot(record_plot(result, type, title), alt, width = 5.8, height = 4.2)
  }
  style <- paste(readLines("www/report.css", encoding = "UTF-8"), collapse = "\n")

  page <- htmltools::tags$html(
    lang = "en",
    htmltools::tags$head(
      htmltools::tags$meta(charset = "utf-8"),
      htmltools::tags$meta(name = "viewport", content = "width=device-width"),
      htmltools::tags$title(trimws(paste("SDAR report", specimen))),
      htmltools::tags$style(htmltools::HTML(style))
    ),
    htmltools::tags$body(
      htmltools::tags$h1("Slope Determination in the Linear Region of a Test Record"),
      htmltools::tags$p(paste("Report according to", standard(report$edition))),
      htmltools::tags$table(
        class = "head",
        line("Specimen", specimen), line("Lab", lab), line("Date", report$date),
        line("Test record", record)
      ),
      htmltools::tags$h2("Slope determination results"),
      report_table(report, "results"),
      htmltools::tags$h2("Quality metrics"),
      report_table(report, "metrics"),
      htmltools::tags$h2("Remarks"),
      htmltools::tags$ul(lapply(report$remarks, htmltools::tags$li)),
      htmltools::tags$h2("Plots"),
      htmltools::tags$div(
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
        htmltools::tags$section(
          htmltools::tags$h2("Ramberg-Osgood fit"),
          htmltools::tags$p(
            "This fit is an addition by sdarr and not part of ASTM E3076.",
            "It uses the final slope from above."
          ),
          if (length(evaluation$notes) > 0) {
            htmltools::tags$ul(lapply(evaluation$notes, htmltools::tags$li))
          },
          if (!is.null(result$ramberg_osgood)) {
            htmltools::tagList(
              report_table(report, "ramberg_osgood"),
              embedded_plot(
                record_plot(result, "ramberg-osgood"),
                "Test record with the Ramberg-Osgood fit and the yield point"
              )
            )
          }
        )
      },
      if (include_data) data_section(evaluation, file_name),
      software_line()
    )
  )
  # as.character() would drop the head
  enc2utf8(paste0("<!DOCTYPE html>\n", htmltools::doRenderTags(page)))
}

#' Results in a single csv file
write_values <- function(evaluation, file, specimen = "", record = "") {
  report <- sdarr::sdar_report(evaluation$result, specimen = specimen)
  values <- as.data.frame(report)
  values <- cbind(
    "specimen" = specimen, "record" = record, "edition" = report$edition,
    "sdarr" = as.character(utils::packageVersion("sdarr")), values
  )
  utils::write.csv(values, file, row.names = FALSE, na = "", fileEncoding = "UTF-8")
}
