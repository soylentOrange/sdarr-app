# User interface of the app

# the attribute download prevents downloads with shinylive in some browsers
download_button <- function(id, label) {
  button <- downloadButton(id, label, class = "btn-outline-primary")
  button$attribs$download <- NULL
  button
}

# limit of y, empty when it is not used
limit_input <- function(id, side, unit) {
  numericInput(id, limit_label(side, unit), value = NA)
}
limit_label <- function(side, unit) {
  paste0(side, " limit of y", if (nzchar(unit)) paste0(" (", unit, ")"))
}

# two inputs next to each other
input_pair <- function(...) div(class = "input-pair", ...)

#' @import shiny bslib
#' @importFrom rlang .data
#' @noRd
app_ui <- function() {
  addResourcePath("sdarr-app", app_file("www"))
  page_sidebar(
    title = div(
      class = "app-title",
      h1("sdarr"),
      span("Slope determination according to ASTM E3076"),
      actionButton("verify", "Verify installation", class = "btn-sm btn-outline-primary"),
      actionButton("about", "About", class = "btn-sm btn-outline-primary")
    ),
    window_title = "sdarr",
    lang = "en",
    theme = bs_theme(
      version = 5, primary = "#0b5c7a", success = "#1f6b3a", danger = "#a8201a",
      "body-color" = "#1b1f24", "border-radius" = "3px",
      base_font = "\"Helvetica Neue\", Helvetica, Arial, sans-serif"
    ),
    fillable = FALSE,
    sidebar = sidebar(
      width = 330, bg = "#f1f4f5",
      fileInput("file", "Test records (csv or txt)",
        multiple = TRUE, buttonLabel = "Browse", placeholder = "One or more files",
        accept = c(".csv", ".txt", ".dat", ".tsv", ".asc", "text/plain", "text/csv")
      ),
      conditionalPanel(
        "output.has_record",
        input_pair(
          selectInput("x", "x column", choices = NULL),
          selectInput("y", "y column", choices = NULL)
        ),
        input_pair(
          # the names of the files are used for several test records
          conditionalPanel("!output.several", textInput("specimen", "Specimen")),
          textInput("lab", "Lab")
        ),
        radioButtons("edition", "ASTM E3076",
          choices = c("2025", "2018"), selected = default_edition, inline = TRUE
        ),
        tags$details(
          tags$summary("File format and units"),
          input_pair(
            selectInput("separator", "Column separator",
              choices = c(
                "detect" = "auto", "comma" = ",", "semicolon" = ";", "tab" = "\t", "space" = " "
              )
            ),
            selectInput("decimal", "Decimal mark",
              choices = c("detect" = "auto", "point" = ".", "comma" = ",")
            )
          ),
          input_pair(textInput("x_unit", "Unit of x"), textInput("y_unit", "Unit of y"))
        ),
        h2("Beyond the standard", class = "sidebar-heading"),
        p(class = "note", "Not part of ASTM E3076."),
        checkboxInput("yield", "Determine the yield point"),
        conditionalPanel(
          "input.yield",
          numericInput("offset", offset_label(""),
            value = default_offset(""), min = 0, step = 0.001
          ),
          offset_help()
        ),
        tags$details(
          id = "options",
          tags$summary("Fit range options", textOutput("options_used", inline = TRUE)),
          input_pair(limit_input("lower_limit", "Lower", ""), limit_input("upper_limit", "Upper", "")),
          p(
            class = "note", "The fit range is only searched within the limits, e.g. above a ",
            external_link(option_url("fit-range-within-the-toe-region"), "toe region"), " or below the ",
            external_link(option_url("fit-range-beyond-the-yield-point"), "yield point"), ". ",
            textOutput("limits_scope", inline = TRUE)
          ),
          checkboxInput("smooth", "Smoothing"),
          p(
            class = "note", "For noisy data. The slope is still calculated from the original data. ",
            external_link(option_url("smoothing"), "When does it help?")
          ),
          checkboxInput("downsample", "Subsampling"),
          p(
            class = "note",
            "Faster for large test records. Fewer fit ranges are evaluated, but each with all of its data points. ",
            external_link(option_url("subsampling"), "How does it affect the slope?")
          )
        ),
        tags$hr(class = "sidebar-line"),
        actionButton("evaluate", "Evaluate", class = "btn-primary w-100")
      )
    ),
    tags$head(
      tags$link(rel = "stylesheet", href = "sdarr-app/app.css"),
      tags$script(src = "sdarr-app/print.js"),
      tags$script(src = "sdarr-app/status.js")
    ),
    div(
      id = "no-response", class = "message fail", role = "alert", hidden = NA,
      "The app has been busy for more than a minute. Large test records can take several minutes.",
      "If nothing happens, try the current version of Chrome, Edge, or Brave."
    ),
    uiOutput("many_points"),
    uiOutput("hints"),
    conditionalPanel("!output.detail", uiOutput("groups")),
    uiOutput("main"),
    tags$footer(
      class = "app-footer",
      div(textOutput("privacy", inline = TRUE)),
      div(software_text())
    )
  )
}
