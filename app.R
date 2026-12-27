# Web app for the R package sdarr, https://github.com/soylentOrange/sdarr
# All files in the folder R are loaded automatically.
library(shiny)
library(bslib)
library(ggplot2)

# shinylive adds sdarr as a library in a folder of the same name. This folder would be
# mistaken for the package, so search inside of it first.
sdarr_library <- "/shinylive/webr/packages/sdarr"
if (dir.exists(file.path(sdarr_library, "sdarr"))) {
  .libPaths(c(sdarr_library, .libPaths()))
}
library(sdarr)

reference_links <- list(
  pysdar = "https://sourceforge.net/projects/pysdar/files/ValidationData/",
  nist = "https://doi.org/10.6028/NIST.TN.2050"
)

# the attribute download prevents downloads with shinylive in some browsers
download_button <- function(id, label) {
  button <- downloadButton(id, label, class = "btn-outline-primary")
  button$attribs$download <- NULL
  button
}

ui <- page_sidebar(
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
    width = 310, bg = "#f1f4f5",
    fileInput("file", "Test record (csv or txt)",
      accept = c(".csv", ".txt", ".dat", ".tsv", ".asc", "text/plain", "text/csv")
    ),
    conditionalPanel(
      "output.has_record",
      selectInput("x", "x column", choices = NULL),
      selectInput("y", "y column", choices = NULL),
      textInput("specimen", "Specimen"),
      textInput("lab", "Lab"),
      radioButtons("edition", "Edition of ASTM E3076",
        choices = c("2025", "2018"), selected = default_edition, inline = TRUE
      ),
      checkboxInput("fit", "Ramberg-Osgood fit"),
      conditionalPanel(
        "input.fit",
        numericInput("offset", "Plastic deformation at the yield point (in units of x)",
          value = default_offset(""), min = 0, step = 0.001
        )
      ),
      tags$details(
        tags$summary("File format and units"),
        selectInput("separator", "Column separator",
          choices = c(
            "detect" = "auto", "comma" = ",", "semicolon" = ";", "tab" = "\t", "space" = " "
          )
        ),
        selectInput("decimal", "Decimal mark",
          choices = c("detect" = "auto", "point" = ".", "comma" = ",")
        ),
        textInput("x_unit", "Unit of x"),
        textInput("y_unit", "Unit of y")
      ),
      actionButton("evaluate", "Evaluate", class = "btn-primary w-100")
    )
  ),
  tags$head(
    tags$link(rel = "stylesheet", href = "app.css"),
    tags$script(src = "print.js")
  ),
  uiOutput("main"),
  tags$footer(
    class = "app-footer",
    div(textOutput("privacy", inline = TRUE)),
    div(software_text())
  )
)

server <- function(input, output, session) {
  local <- reactive(runs_locally(session$clientData$url_hostname))
  output$privacy <- renderText(privacy_notice(local()))

  record <- reactiveVal(NULL)
  problem <- reactiveVal(NULL)
  evaluation <- reactiveVal(NULL)

  # ---- read the test record -------------------------------------------------------------
  source_file <- reactiveVal(NULL)
  observeEvent(input$file, {
    source_file(list("path" = input$file$datapath, "name" = input$file$name))
  })
  observeEvent(input$example, {
    source_file(list("path" = "data/verification_record.csv", "name" = "example record"))
  })

  observeEvent(list(source_file(), input$separator, input$decimal), {
    req(source_file())
    evaluation(NULL)
    problem(NULL)
    loaded <- tryCatch(
      read_record(source_file()$path, input$separator, input$decimal),
      error = function(e) conditionMessage(e)
    )
    if (is.character(loaded)) {
      problem(loaded)
      # keep the selection of the file format accessible
      if (!is.null(record())) record(utils::modifyList(record(), list("data" = NULL)))
      if (is.null(record())) record(list("name" = source_file()$name, "data" = NULL))
      return()
    }
    loaded$name <- source_file()$name
    record(loaded)

    columns <- guess_columns(names(loaded$data))
    updateSelectInput(session, "x", choices = names(loaded$data), selected = columns[1])
    updateSelectInput(session, "y", choices = names(loaded$data), selected = columns[2])
    updateTextInput(session, "specimen",
      value = if (loaded$name == "example record") {
        "Example (synthetic)"
      } else {
        tools::file_path_sans_ext(loaded$name)
      }
    )
  })

  output$has_record <- reactive(!is.null(record()))
  outputOptions(output, "has_record", suspendWhenHidden = FALSE)

  unit_of <- function(column) {
    unit <- attr(record()$data[[column]], "label")
    if (is.null(unit)) "" else unit
  }
  observeEvent(list(record(), input$x), {
    req(record()$data, input$x %in% names(record()$data))
    updateTextInput(session, "x_unit", value = unit_of(input$x))
    updateNumericInput(session, "offset", value = default_offset(unit_of(input$x)))
  })
  observeEvent(list(record(), input$y), {
    req(record()$data, input$y %in% names(record()$data))
    updateTextInput(session, "y_unit", value = unit_of(input$y))
  })

  selected <- reactive({
    data <- record()$data
    req(data, input$x %in% names(data), input$y %in% names(data))
    for (axis in c("x", "y")) {
      unit <- trimws(input[[paste0(axis, "_unit")]])
      attr(data[[input[[axis]]]], "label") <- if (nzchar(unit)) unit
    }
    data
  })

  # ---- evaluate -------------------------------------------------------------------------
  # results are only shown for the current settings
  observeEvent(
    list(input$x, input$y, input$edition, input$fit, input$offset, input$x_unit, input$y_unit),
    evaluation(NULL)
  )
  observeEvent(input$evaluate, {
    problem(NULL)
    evaluation(NULL)
    if (input$x == input$y) {
      problem("Select different columns for x and y.")
      return()
    }
    if (isTRUE(input$fit) && !isTRUE(input$offset > 0)) {
      problem("Enter a plastic deformation above 0 for the yield point.")
      return()
    }
    result <- withProgress(message = "Evaluating the test record", value = 0.5, {
      tryCatch(
        evaluate_record(selected(), input$x, input$y, input$edition,
          offset = if (isTRUE(input$fit)) input$offset
        ),
        error = function(e) conditionMessage(e)
      )
    })
    if (is.character(result)) {
      problem(result)
      return()
    }
    result$data <- lapply(selected()[c(input$x, input$y)], as.numeric) |> as.data.frame()
    result$settings <- list(
      "x" = input$x, "y" = input$y,
      "x_unit" = trimws(input$x_unit), "y_unit" = trimws(input$y_unit),
      "edition" = input$edition, "offset" = if (isTRUE(input$fit)) input$offset
    )
    evaluation(result)
  })

  # ---- show the results -----------------------------------------------------------------
  output$main <- renderUI({
    if (is.null(record())) {
      return(div(
        class = "start",
        h2("Choose a test record to begin"),
        p(
          "The file needs one column for x (strain or displacement) and one for y",
          "(stress or force). Column names, units, separator and decimal mark are detected."
        ),
        if (!is.null(problem())) div(class = "message fail", role = "alert", problem()),
        actionButton("example", "Try the example record", class = "btn-outline-primary")
      ))
    }
    message <- if (!is.null(problem())) div(class = "message fail", role = "alert", problem())
    if (is.null(record()$data)) return(message)

    if (is.null(evaluation())) {
      return(tagList(
        message,
        h2(record()$name),
        p(sprintf("%d points, %d lines of header skipped.", nrow(record()$data), record()$skipped)),
        plotOutput("preview", height = "420px")
      ))
    }

    result <- evaluation()$result
    report <- sdarr::sdar_report(result)
    checks <- report$table$check
    failed <- sum(!checks, na.rm = TRUE)
    has_fit <- !is.null(result$ramberg_osgood)
    verb <- if (report$edition == "2018") "failed" else if (failed == 1) "does not pass" else "do not pass"
    tagList(
      div(
        class = paste("verdict", if (failed == 0) "pass" else "fail"), role = "status",
        if (failed == 0) {
          "All quality metrics passed"
        } else {
          paste(failed, "of", sum(!is.na(checks)), "quality checks", verb)
        }
      ),
      layout_columns(
        col_widths = breakpoints(sm = 12, xl = c(7, 5)),
        div(
          navset_underline(
            id = "plots",
            nav_panel("Final fit", plotOutput("plot_final", height = "420px")),
            nav_panel("Residuals", plotOutput("plot_residuals", height = "420px")),
            nav_panel("Truncation", plotOutput("plot_tangency", height = "420px")),
            nav_panel("Test record", plotOutput("plot_record", height = "420px"))
          ),
          h2("Remarks"),
          tags$ul(lapply(report$remarks, tags$li))
        ),
        div(
          h2("Slope determination results"),
          report_table(report, "results"),
          h2("Quality metrics"),
          report_table(report, "metrics")
        )
      ),
      if (!is.null(evaluation()$settings$offset)) {
        tags$section(
          class = "extra",
          h2("Ramberg-Osgood fit"),
          p("This fit is an addition by sdarr and not part of ASTM E3076."),
          if (length(evaluation()$notes) > 0) tags$ul(lapply(evaluation()$notes, tags$li)),
          if (has_fit) {
            layout_columns(
              col_widths = breakpoints(sm = 12, xl = c(7, 5)),
              plotOutput("plot_fit", height = "420px"),
              report_table(report, "ramberg_osgood")
            )
          }
        )
      },
      tags$section(
        class = "extra",
        h2("Save the report"),
        checkboxInput("include_data", "Include the test record in the html report", width = "100%"),
        div(
          class = "downloads",
          download_button("report", "Save report (html)"),
          actionButton("print", "Print or save as PDF", class = "btn-outline-primary"),
          download_button("values", "Save values (csv)")
        )
      )
    )
  })

  output$preview <- renderPlot(
    {
      data <- selected()
      label <- function(name) {
        unit <- attr(data[[name]], "label")
        if (is.null(unit)) name else paste0(name, " (", unit, ")")
      }
      shown <- data.frame("x" = as.numeric(data[[input$x]]), "y" = as.numeric(data[[input$y]]))
      ggplot(shown, aes(x, y)) +
        geom_path(color = "red", na.rm = TRUE) +
        labs(x = label(input$x), y = label(input$y)) +
        theme_bw(base_size = 12) +
        theme(panel.grid.minor = element_blank())
    },
    res = 96
  )
  show_plot <- function(type) {
    renderPlot(record_plot(req(evaluation())$result, type), res = 96)
  }
  output$plot_final <- show_plot("final.fit")
  output$plot_residuals <- show_plot("residuals")
  output$plot_tangency <- show_plot("tangency")
  output$plot_record <- show_plot("record")
  output$plot_fit <- show_plot("ramberg-osgood")

  # ---- save -----------------------------------------------------------------------------
  file_name <- function(extension) {
    name <- gsub("[^A-Za-z0-9.-]+", "_", input$specimen)
    name <- gsub("^_+|_+$", "", name)
    paste0("sdar_", if (nzchar(name)) name else "record", extension)
  }
  make_report <- function(include_data) {
    html_report(evaluation(), input$specimen, input$lab, record()$name,
      include_data = include_data, file_name = file_name("_data.csv")
    )
  }
  output$report <- downloadHandler(
    filename = function() file_name(".html"),
    content = function(file) {
      writeLines(make_report(isTRUE(input$include_data)), file, useBytes = TRUE)
    }
  )
  output$values <- downloadHandler(
    filename = function() file_name(".csv"),
    content = function(file) write_values(evaluation(), file, input$specimen, record()$name)
  )

  # the browser saves the report as PDF, a link to the data would not work there
  observeEvent(input$print, {
    req(evaluation())
    session$sendCustomMessage("print_report", list(
      "html" = make_report(FALSE), "title" = file_name("")
    ))
  })

  # ---- about ----------------------------------------------------------------------------
  observeEvent(input$about, {
    showModal(modalDialog(
      title = "About", size = "l", easyClose = TRUE, footer = modalButton("Close"),
      about_text(local())
    ))
  })

  # ---- verify the installation ----------------------------------------------------------
  verification_table <- function(comparison) {
    passed <- all(comparison$passed)
    number <- function(x) format(x, digits = 10, trim = TRUE)
    tagList(
      div(
        class = paste("verdict", if (passed) "pass" else "fail"), role = "status",
        if (passed) {
          paste("Verification passed:", nrow(comparison), "of", nrow(comparison), "values agree")
        } else {
          paste("Verification failed:", sum(!comparison$passed), "of", nrow(comparison), "values differ")
        }
      ),
      tags$details(
        open = if (!passed) NA,
        tags$summary("Show all values"),
        tags$table(
          class = "values",
          tags$thead(tags$tr(
            tags$th("Value"), tags$th(class = "number", "Expected"),
            tags$th(class = "number", "Calculated"), tags$th("Check")
          )),
          tags$tbody(lapply(seq_len(nrow(comparison)), function(i) {
            row <- comparison[i, ]
            is_flag <- row$quantity == verification_labels[["passed"]]
            text <- function(x) if (!is_flag) number(x) else if (isTRUE(x == 1)) "yes" else "no"
            tags$tr(
              tags$td(row$quantity), tags$td(class = "number", text(row$expected)),
              tags$td(class = "number", text(row$calculated)),
              tags$td(
                class = if (row$passed) "pass" else "fail",
                if (row$passed) "agrees" else "differs"
              )
            )
          }))
        )
      )
    )
  }
  failure <- function(e) div(class = "message fail", role = "alert", conditionMessage(e))

  observeEvent(input$verify, {
    showModal(modalDialog(
      title = "Verify installation", size = "l", easyClose = TRUE,
      footer = modalButton("Close"),
      p(
        paste0(software_text(), ", ", R.version$platform, "."),
        "Values agree when their relative deviation is 1e-6 or less."
      ),
      version_notice(),
      h2("Built-in test record"),
      p(
        "A synthetic test record. The expected values were calculated independently",
        "of sdarr with exact fractions."
      ),
      uiOutput("verify_builtin"),
      h2("ASTM Reference Data Set, File 01"),
      p(
        "Download E3076-DS1(2018) File 01 from ASTM or as part of the ",
        tags$a(href = reference_links$pysdar, target = "_blank", "validation data of pySDAR"),
        " and select it here. The expected values were calculated with pySDAR."
      ),
      fileInput("reference", NULL, buttonLabel = "Select File 01"),
      uiOutput("verify_reference")
    ))
  })
  output$verify_builtin <- renderUI({
    req(input$verify)
    tryCatch(verification_table(verify_builtin()), error = failure)
  })
  output$verify_reference <- renderUI({
    req(input$reference)
    tryCatch(verification_table(verify_reference(input$reference$datapath)), error = failure)
  })
}

shinyApp(ui, server)
