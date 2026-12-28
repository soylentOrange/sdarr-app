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
        p("This fit is an addition by sdarr and not part of ASTM E3076.", range_text(evaluation)),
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

#' Inputs for test records with other columns than the first one
#'
#' @param id function, gives the id of an input
#' @noRd
group_inputs <- function(records, id) {
  data <- records[[1]]$data
  names <- names(data)
  guess <- guess_columns(names)
  files <- vapply(records, `[[`, "", "name")
  if (length(files) > 4) files <- c(files[1:3], paste(length(files) - 3, "more"))
  tags$fieldset(
    class = "group",
    tags$legend(paste(files, collapse = ", ")),
    selectInput(id("x"), "x column", choices = names, selected = guess[1]),
    textInput(id("x_unit"), "Unit of x", unit_of(data, guess[1])),
    selectInput(id("y"), "y column", choices = names, selected = guess[2]),
    textInput(id("y_unit"), "Unit of y", unit_of(data, guess[2]))
  )
}

#' Plot of all test records before the evaluation
#' @noRd
preview_plot <- function(records, columns) {
  label <- function(name, unit) if (nzchar(unit)) paste0(name, " (", unit, ")") else name
  labels <- lapply(columns, function(used) {
    c(label(used$x, used$x_unit), label(used$y, used$y_unit))
  })
  curves <- do.call(rbind, lapply(seq_along(records), function(i) {
    data <- records[[i]]$data
    data.frame(
      "x" = as.numeric(data[[columns[[i]]$x]]), "y" = as.numeric(data[[columns[[i]]$y]]),
      "record" = records[[i]]$name, "group" = paste(rev(labels[[i]]), collapse = " over ")
    )
  }))
  curves$group <- factor(curves$group, levels = unique(curves$group))
  differ <- nlevels(curves$group) > 1
  curves$record <- factor(curves$record, levels = unique(curves$record))
  count <- nlevels(curves$record)
  colors <- if (count == 1) "red" else grDevices::hcl.colors(count, "viridis", rev = TRUE)
  ggplot2::ggplot(curves, ggplot2::aes(.data$x, .data$y, color = .data$record)) +
    ggplot2::geom_path(na.rm = TRUE) +
    # different columns or units can not share the axes
    (if (differ) ggplot2::facet_wrap("group", scales = "free")) +
    ggplot2::scale_color_manual(name = NULL, values = colors) +
    ggplot2::labs(
      x = if (!differ) labels[[1]][1], y = if (!differ) labels[[1]][2]
    ) +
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
  output$detail <- reactive(!is.null(shown()) && !is.null(evaluations()))
  outputOptions(output, "detail", suspendWhenHidden = FALSE)

  # ---- read the test records ------------------------------------------------------------
  observeEvent(input$file, {
    files(list("path" = input$file$datapath, "name" = input$file$name))
  })
  observeEvent(input$example, {
    files(list("path" = app_file("data", "verification_record.csv"), "name" = "example record"))
  })
  # number of files read, used for the ids of inputs to start with new values
  loaded <- reactiveVal(0)

  readable <- reactive(succeeded(records()))
  observeEvent(list(files(), input$separator, input$decimal), {
    req(files())
    evaluations(NULL)
    problem(NULL)
    shown(NULL)
    loaded(loaded() + 1)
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
  # the default depends on the unit, other values are kept
  observeEvent(input$x_unit, {
    default <- default_offset(trimws(input$x_unit))
    if (isTRUE(input$offset %in% c(0.2, 0.002)) && input$offset != default) {
      updateNumericInput(session, "offset", value = default)
    }
  })
  observeEvent(list(records(), input$y), {
    req(length(readable()) > 0, input$y)
    updateTextInput(session, "y_unit", value = first_unit(input$y))
  })

  # ---- test records with other columns or units -----------------------------------------
  groups <- reactive(group_records(records()))
  group_id <- function(group) function(name) paste(name, loaded(), group, sep = "_")
  output$groups <- renderUI({
    others <- setdiff(unique(groups()), c(1, NA))
    if (length(others) == 0) return(NULL)
    first <- vapply(records()[which(groups() == 1)], `[[`, "", "name")
    tags$section(
      class = "groups",
      h2("Other columns or units"),
      p(
        "The columns in the sidebar are used for",
        if (length(first) == 1) first else paste(first[1], "and", length(first) - 1, "more"),
        "only. Check the columns of the other test records:"
      ),
      lapply(others, function(group) {
        group_inputs(records()[which(groups() == group)], group_id(group))
      })
    )
  })
  lapply_groups <- function(names) lapply(unique(groups()), function(group) {
    lapply(names, function(name) input[[group_id(group)(name)]])
  })
  # keep the units in step with the selected columns
  observeEvent(lapply_groups(c("x", "y")), {
    for (group in setdiff(unique(groups()), c(1, NA))) {
      id <- group_id(group)
      data <- records()[[which(groups() == group)[1]]]$data
      for (axis in c("x", "y")) {
        column <- input[[id(axis)]]
        if (isTRUE(column %in% names(data))) {
          updateTextInput(session, id(paste0(axis, "_unit")), value = unit_of(data, column))
        }
      }
    }
  })

  # columns and units for each of the test records, NULL for files that can not be read
  columns <- reactive({
    lapply(seq_along(records()), function(i) {
      group <- groups()[i]
      if (is.na(group)) return(NULL)
      id <- if (group == 1) identity else group_id(group)
      data <- records()[[i]]$data
      guess <- guess_columns(names(data))
      # inputs are not available until they are shown
      value <- function(name, default) {
        value <- input[[id(name)]]
        if (is.null(value)) default else trimws(value)
      }
      x <- value("x", guess[1])
      y <- value("y", guess[2])
      list(
        "x" = x, "y" = y,
        "x_unit" = value("x_unit", if (x %in% names(data)) unit_of(data, x) else ""),
        "y_unit" = value("y_unit", if (y %in% names(data)) unit_of(data, y) else "")
      )
    })
  })

  # ---- strains that seem to be given in % -----------------------------------------------
  output$hints <- renderUI({
    found <- unique(groups()[!is.na(groups())])
    # only for the test record shown
    if (!is.null(shown()) && !is.null(evaluations())) found <- groups()[shown()]
    lapply(found, function(group) {
      members <- which(groups() == group)
      used <- columns()[[members[1]]]
      largest <- unlist(lapply(records()[members], function(record) {
        if (used$x %in% names(record$data)) range(as.numeric(record$data[[used$x]]), na.rm = TRUE)
      }))
      hint <- percent_hint(largest, used$x_unit)
      if (is.null(hint)) return(NULL)
      several <- length(unique(groups()[!is.na(groups())])) > 1
      div(
        class = "message hint", role = "status",
        if (several) strong(paste0(records()[[members[1]]]$name, if (length(members) > 1) " and others", ": ")),
        hint, "The slope is not affected, but its unit is, and the offset for the yield point.",
        tags$button(
          type = "button", class = "btn btn-sm btn-outline-primary",
          onclick = sprintf("Shiny.setInputValue('use_percent', %d, {priority: 'event'})", group),
          "Use % as unit"
        )
      )
    })
  })
  observeEvent(input$use_percent, {
    id <- if (input$use_percent == 1) identity else group_id(input$use_percent)
    updateTextInput(session, id("x_unit"), value = "%")
  })

  # ---- evaluate -------------------------------------------------------------------------
  # results are only shown for the current settings
  observeEvent(
    list(columns(), input$edition, input$fit, input$offset, input$whole_curve),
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
    if (isTRUE(input$fit) && !isTRUE(input$offset > 0)) {
      problem("Enter a plastic deformation above 0 for the yield point.")
      return()
    }
    count <- length(records())
    fit <- isTRUE(input$fit)
    # the offset is given in the unit of the first test record, others may use %
    first_default <- default_offset(trimws(input$x_unit))
    settings <- lapply(columns(), function(used) {
      if (is.null(used) || !fit) return(used)
      default <- default_offset(used$x_unit)
      offset <- input$offset * (if (default == first_default) 1 else default / first_default)
      c(used, list("offset" = offset))
    })
    result <- withProgress(message = "Evaluating", value = 0, {
      common <- list(
        "edition" = input$edition, "fit" = fit, "whole_curve" = fit && isTRUE(input$whole_curve)
      )
      evaluate_records(records(), common, settings,
        progress = function(i) setProgress((i - 0.5) / count, detail = records()[[i]]$name)
      )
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
        p("Several files are evaluated with the same settings."),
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
      used <- Filter(Negate(is.null), columns())
      # the inputs are updated after new files were read
      req(all(mapply(function(record, used) {
        all(c(used$x, used$y) %in% names(record$data))
      }, readable(), used)))
      preview_plot(readable(), used)
    },
    res = 96
  )
  show_plot <- function(type) renderPlot(record_plot(current()$result, type), res = 96)
  output$plot_final <- show_plot("final.fit")
  output$plot_residuals <- show_plot("residuals")
  output$plot_tangency <- show_plot("tangency")
  output$plot_record <- show_plot("record")
  output$plot_fit <- renderPlot(
    record_plot(current()$result, "ramberg-osgood", range = current()$range), res = 96
  )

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
