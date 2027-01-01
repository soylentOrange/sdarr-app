# User interface of the app

# the attribute download prevents downloads with shinylive in some browsers
download_button <- function(id, label) {
  button <- downloadButton(id, label, class = "btn-outline-primary")
  button$attribs$download <- NULL
  button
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
        radioButtons("edition", "Edition of ASTM E3076",
          choices = c("2025", "2018"), selected = default_edition, inline = TRUE
        ),
        checkboxInput("yield", "Determine the yield point"),
        conditionalPanel(
          "input.yield",
          numericInput("offset", offset_label(""),
            value = default_offset(""), min = 0, step = 0.001
          ),
          p(class = "note", "Additional evaluation, not part of ASTM E3076")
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
      "The app has not responded for more than a minute. This web browser may not be supported:",
      "try the current version of Chrome, Edge, Brave, or Firefox, or ",
      external_link(app_info$repository, "install the app on your computer"), "."
    ),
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
