# Server of the app

reference_links <- list(
  pysdar = "https://sourceforge.net/projects/pysdar/files/ValidationData/",
  nist = "https://doi.org/10.6028/NIST.TN.2050"
)

#' Results of a single test record as shown in the app
#' @noRd
result_view <- function(evaluation, back = NULL) {
  result <- evaluation$result
  report <- sdarr::sdar_report(result)
  checks <- check_summary(evaluation)
  tagList(
    back,
    if (!is.null(back)) h2(evaluation$name),
    div(
      class = paste("verdict", if (checks$failed == 0) "pass" else "fail"), role = "status",
      if (checks$failed == 0) {
        "All quality metrics passed"
      } else {
        sub("^([0-9]+ of [0-9]+)", "\\1 quality checks", checks$text)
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
    if (!is.null(evaluation$settings$offset)) {
      tags$section(
        class = "extra",
        h2("Ramberg-Osgood fit"),
        p("This fit is an addition by sdarr and not part of ASTM E3076."),
        if (length(evaluation$notes) > 0) tags$ul(lapply(evaluation$notes, tags$li)),
        if (!is.null(result$ramberg_osgood)) {
          layout_columns(
            col_widths = breakpoints(sm = 12, xl = c(7, 5)),
            plotOutput("plot_fit", height = "420px"),
            report_table(report, "ramberg_osgood")
          )
        }
      )
    }
  )
}

#' Results of several test records as shown in the app
#' @noRd
overview <- function(evaluations) {
  valid <- succeeded(evaluations)
  passed <- sum(vapply(valid, function(evaluation) check_summary(evaluation)$failed == 0, NA))
  all_passed <- passed == length(evaluations)
  tagList(
    div(
      class = paste("verdict", if (all_passed) "pass" else "fail"), role = "status",
      if (all_passed) {
        paste("All quality metrics passed for all", passed, "test records")
      } else {
        paste("All quality metrics passed for", passed, "of", length(evaluations), "test records")
      }
    ),
    p("Select a test record for its plots and quality metrics."),
    overview_table(evaluations, link = function(i, name) {
      tags$button(
        type = "button", class = "btn btn-link record-link",
        onclick = sprintf("Shiny.setInputValue('show_record', %d, {priority: 'event'})", i), name
      )
    })
  )
}

#' Section to save the results
#' @noRd
save_section <- function(count) {
  tags$section(
    class = "extra",
    h2(if (count > 1) paste("Save the report on", count, "test records") else "Save the report"),
    checkboxInput("include_data",
      if (count > 1) {
        "Include the test records in the html report"
      } else {
        "Include the test record in the html report"
      },
      width = "100%"
    ),
    div(
      class = "downloads",
      download_button("report", "Save report (html)"),
      actionButton("print", "Print or save as PDF", class = "btn-outline-primary"),
      download_button("values", "Save values (csv)")
    )
  )
}

#' Plot of all test records before the evaluation
#' @noRd
preview_plot <- function(records, x, y) {
  curves <- do.call(rbind, lapply(records, function(record) {
    if (!all(c(x, y) %in% names(record$data))) return(NULL)
    data.frame(
      "x" = as.numeric(record$data[[x]]), "y" = as.numeric(record$data[[y]]),
      "record" = record$name
    )
  }))
  curves$record <- factor(curves$record, levels = unique(curves$record))
  count <- nlevels(curves$record)
  label <- function(name) {
    unit <- unit_of(records[[1]]$data, name)
    if (nzchar(unit)) paste0(name, " (", unit, ")") else name
  }
  colors <- if (count == 1) "red" else grDevices::hcl.colors(count, "viridis", rev = TRUE)
  ggplot2::ggplot(curves, ggplot2::aes(.data$x, .data$y, color = .data$record)) +
    ggplot2::geom_path(na.rm = TRUE) +
    ggplot2::scale_color_manual(name = NULL, values = colors) +
    ggplot2::labs(x = label(x), y = label(y)) +
    ggplot2::theme_bw(base_size = 12) +
    ggplot2::theme(
      panel.grid.minor = ggplot2::element_blank(),
      # names are listed below the plot
      legend.position = if (count > 1 && count <= 8) "right" else "none"
    )
}

app_server <- function(input, output, session) {
  local <- reactive(runs_locally(session$clientData$url_hostname))
  output$privacy <- renderText(privacy_notice(local()))

  files <- reactiveVal(NULL)
  records <- reactiveVal(list())
  problem <- reactiveVal(NULL)
  evaluations <- reactiveVal(NULL)
  # number of the test record shown, NULL for the overview
  shown <- reactiveVal(NULL)

  # ---- read the test records ------------------------------------------------------------
  observeEvent(input$file, {
    files(list("path" = input$file$datapath, "name" = input$file$name))
  })
  observeEvent(input$example, {
    files(list("path" = app_file("data", "verification_record.csv"), "name" = "example record"))
  })

  readable <- reactive(succeeded(records()))
  observeEvent(list(files(), input$separator, input$decimal), {
    req(files())
    evaluations(NULL)
    problem(NULL)
    records(read_records(files()$path, files()$name, input$separator, input$decimal))
    if (length(records()) == 1) problem(records()[[1]]$error)
    if (length(readable()) == 0) {
      if (length(records()) > 1) problem("None of the files can be read.")
      return()
    }

    first <- readable()[[1]]
    columns <- guess_columns(names(first$data))
    updateSelectInput(session, "x", choices = names(first$data), selected = columns[1])
    updateSelectInput(session, "y", choices = names(first$data), selected = columns[2])
    updateTextInput(session, "specimen",
      value = if (first$name == "example record") {
        "Example (synthetic)"
      } else {
        tools::file_path_sans_ext(first$name)
      }
    )
  })

  output$has_record <- reactive(length(records()) > 0)
  outputOptions(output, "has_record", suspendWhenHidden = FALSE)
  output$several <- reactive(length(records()) > 1)
  outputOptions(output, "several", suspendWhenHidden = FALSE)

  # units are shown for the first test record
  first_unit <- function(column) {
    data <- readable()[[1]]$data
    if (column %in% names(data)) unit_of(data, column) else ""
  }
  observeEvent(list(records(), input$x), {
    req(length(readable()) > 0, input$x)
    updateTextInput(session, "x_unit", value = first_unit(input$x))
    updateNumericInput(session, "offset", value = default_offset(first_unit(input$x)))
  })
  observeEvent(list(records(), input$y), {
    req(length(readable()) > 0, input$y)
    updateTextInput(session, "y_unit", value = first_unit(input$y))
  })

  # ---- evaluate -------------------------------------------------------------------------
  settings <- reactive({
    # units of the files are used unless they were changed
    changed <- function(unit, column) {
      unit <- trimws(unit)
      if (unit != first_unit(column)) unit
    }
    list(
      "x" = input$x, "y" = input$y,
      "x_unit" = changed(input$x_unit, input$x), "y_unit" = changed(input$y_unit, input$y),
      "edition" = input$edition, "fit" = isTRUE(input$fit),
      "offset" = if (!isTRUE(input$offset == default_offset(first_unit(input$x)))) input$offset
    )
  })

  # results are only shown for the current settings
  observeEvent(
    list(input$x, input$y, input$edition, input$fit, input$offset, input$x_unit, input$y_unit),
    evaluations(NULL)
  )
  observeEvent(input$evaluate, {
    problem(NULL)
    evaluations(NULL)
    shown(NULL)
    if (length(readable()) == 0) {
      problem("There is no test record to evaluate.")
      return()
    }
    if (input$x == input$y) {
      problem("Select different columns for x and y.")
      return()
    }
    if (isTRUE(input$fit) && !isTRUE(input$offset > 0)) {
      problem("Enter a plastic deformation above 0 for the yield point.")
      return()
    }
    count <- length(records())
    result <- withProgress(message = "Evaluating", value = 0, {
      evaluate_records(records(), settings(), progress = function(i) {
        setProgress((i - 0.5) / count, detail = records()[[i]]$name)
      })
    })
    if (length(succeeded(result)) == 0) {
      problem(if (count == 1) {
        result[[1]]$error
      } else {
        paste("None of the test records can be evaluated.", result[[1]]$name, "-", result[[1]]$error)
      })
      return()
    }
    if (count == 1) shown(1)
    evaluations(result)
  })
  observeEvent(input$show_record, shown(input$show_record))
  observeEvent(input$show_overview, shown(NULL))

  # evaluation of the test record shown
  current <- reactive({
    req(evaluations(), shown())
    evaluation <- evaluations()[[shown()]]
    if (length(evaluations()) == 1) evaluation$specimen <- input$specimen
    evaluation
  })
  # evaluations to be saved
  selected <- reactive({
    if (is.null(shown())) req(evaluations()) else list(current())
  })

  # ---- show the results -----------------------------------------------------------------
  output$main <- renderUI({
    message <- if (!is.null(problem())) div(class = "message fail", role = "alert", problem())
    if (length(records()) == 0) {
      return(div(
        class = "start",
        h2("Choose test records to begin"),
        p(
          "The files need one column for x (strain or displacement) and one for y",
          "(stress or force). Column names, units, separator and decimal mark are detected."
        ),
        p("Several files are evaluated with the same columns and settings."),
        message,
        actionButton("example", "Try the example record", class = "btn-outline-primary")
      ))
    }
    if (length(readable()) == 0) return(message)

    if (is.null(evaluations())) {
      several <- length(records()) > 1
      return(tagList(
        message,
        h2(if (several) paste(length(records()), "test records") else records()[[1]]$name),
        if (!several) p(file_text(records()[[1]])),
        plotOutput("preview", height = "420px"),
        if (several) {
          tags$table(class = "values files", tags$tbody(lapply(records(), function(record) {
            tags$tr(
              tags$td(record$name),
              tags$td(class = if (!is.null(record$error)) "fail", file_text(record))
            )
          })))
        }
      ))
    }
    if (is.null(shown())) {
      return(tagList(
        overview(evaluations()), save_section(length(succeeded(evaluations())))
      ))
    }
    tagList(
      result_view(isolate(current()), if (length(evaluations()) > 1) {
        actionButton("show_overview", "Back to all test records",
          class = "btn-sm btn-outline-primary"
        )
      }),
      save_section(1)
    )
  })
  file_text <- function(record) {
    if (!is.null(record$error)) return(record$error)
    sprintf("%d points, %d lines of header skipped.", nrow(record$data), record$skipped)
  }

  output$preview <- renderPlot(
    {
      names <- names(readable()[[1]]$data)
      req(input$x %in% names, input$y %in% names)
      preview_plot(readable(), input$x, input$y)
    },
    res = 96
  )
  show_plot <- function(type) renderPlot(record_plot(current()$result, type), res = 96)
  output$plot_final <- show_plot("final.fit")
  output$plot_residuals <- show_plot("residuals")
  output$plot_tangency <- show_plot("tangency")
  output$plot_record <- show_plot("record")
  output$plot_fit <- show_plot("ramberg-osgood")

  # ---- save -----------------------------------------------------------------------------
  file_name <- function(extension) {
    several <- length(selected()) > 1
    paste0("sdar_", if (several) "results" else file_stem(selected()[[1]]$specimen), extension)
  }
  make_report <- function(include_data) {
    count <- length(selected())
    withProgress(message = "Creating the report", value = 0, {
      html_report(selected(), input$lab, include_data, progress = function(i) {
        setProgress((i - 0.5) / count, detail = selected()[[i]]$name)
      })
    })
  }
  output$report <- downloadHandler(
    filename = function() file_name(".html"),
    content = function(file) {
      writeLines(make_report(isTRUE(input$include_data)), file, useBytes = TRUE)
    }
  )
  output$values <- downloadHandler(
    filename = function() file_name(".csv"),
    content = function(file) write_values(selected(), file)
  )

  # the browser saves the report as PDF, a link to the data would not work there
  observeEvent(input$print, {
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
        verification_text(comparison)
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
