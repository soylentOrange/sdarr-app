# Version and origin of the app

app_info <- list(
  version = "0.2.0",
  # address of the published app and its repository
  url = "https://soylentorange.github.io/sdarr-app/",
  repository = "https://github.com/soylentOrange/sdarr-app",
  # DOI of the app at Zenodo, available after the first release
  doi = NULL,
  # the app is built with this release of sdarr
  sdarr_version = "0.10.1",
  sdarr_doi = "10.5281/zenodo.25685816",
  sdarr_url = "https://soylentorange.github.io/sdarr/"
)

external_link <- function(href, ...) {
  htmltools::tags$a(href = href, target = "_blank", rel = "noopener", ..., .noWS = "outside")
}
doi_link <- function(doi) external_link(paste0("https://doi.org/", doi), paste0("doi:", doi))

#' Versions used for the calculation
software_text <- function() {
  paste0(
    "sdarr-app ", app_info$version, ", sdarr ", utils::packageVersion("sdarr"),
    ", R ", getRversion()
  )
}

#' Notice in case of another version of sdarr, NULL otherwise
version_notice <- function() {
  installed <- as.character(utils::packageVersion("sdarr"))
  if (installed == app_info$sdarr_version) return(NULL)
  htmltools::tags$div(class = "message fail", paste0(
    "This app was made for sdarr ", app_info$sdarr_version, ", but sdarr ", installed,
    " is installed. Results may differ."
  ))
}

#' Check that the app runs on the computer of the user: in the web browser, or started
#' locally. This is not the case when it is hosted by a Shiny server.
runs_locally <- function(hostname) {
  identical(R.version$os, "emscripten") || hostname %in% c("127.0.0.1", "localhost", "[::1]")
}

privacy_notice <- function(local) {
  if (local) {
    paste(
      "Your test records stay on this computer: they are evaluated locally and are not",
      "sent to any server."
    )
  } else {
    "Your test records are sent to the server of this app for evaluation."
  }
}

#' @param local the app runs on the computer of the user
about_text <- function(local) {
  row <- function(label, ...) {
    htmltools::tags$tr(htmltools::tags$th(scope = "row", label), htmltools::tags$td(...))
  }
  htmltools::tagList(
    version_notice(),
    htmltools::tags$p(
      "This app determines the slope in the linear region of a test record by Slope",
      "Determination by Analysis of Residuals (SDAR) as standardized in ASTM E3076.",
      "All calculations are done by the R package sdarr."
    ),
    htmltools::tags$table(
      class = "about",
      row(
        "App", paste("sdarr-app", app_info$version),
        if (!is.null(app_info$doi)) htmltools::tagList(", ", doi_link(app_info$doi)),
        htmltools::tags$br(), external_link(app_info$repository, "Source code")
      ),
      row(
        "Calculation", external_link(app_info$sdarr_url, paste("sdarr", app_info$sdarr_version)),
        ", ", doi_link(app_info$sdarr_doi)
      ),
      row("R", as.character(getRversion())),
      row(
        "Author", "Robert Wendlandt, ",
        external_link("https://orcid.org/0000-0001-6368-1622", "ORCID"),
        htmltools::tags$br(),
        "Department of Orthopedics and Trauma Surgery, University of Luebeck,",
        "Luebeck, Germany"
      ),
      row("License", "MIT")
    ),
    htmltools::tags$h2("Privacy"),
    htmltools::tags$p(
      privacy_notice(local),
      if (local) {
        paste(
          "Reports are created locally, too. The app uses neither cookies nor any analysis",
          "of its usage."
        )
      }
    ),
    if (identical(R.version$os, "emscripten")) {
      htmltools::tags$p(
        "Only the app itself is downloaded. It is hosted by GitHub Pages, and GitHub logs",
        "the IP address of visitors for security purposes, see ",
        external_link(
          "https://docs.github.com/en/pages/getting-started-with-github-pages/what-is-github-pages",
          "About GitHub Pages"
        ), "."
      )
    },
    htmltools::tags$h2("Notes"),
    htmltools::tags$p(
      "This is an independent implementation, which is neither affiliated with nor",
      "endorsed by ASTM International. Refer to the standard for the requirements."
    ),
    htmltools::tags$p("Please cite sdarr with the version and DOI above when you publish results.")
  )
}
