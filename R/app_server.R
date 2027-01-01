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
  tagList(
    back,
    if (!is.null(back)) h2(evaluation$name),
    verdict(evaluation, advice = TRUE),
    option_notice(evaluation),
    layout_columns(
      col_widths = breakpoints(sm = 12, xl = c(7, 5)),
      div(
        navset_underline(
          id = "plots",
          nav_panel("Final fit", imageOutput("plot_final", height = "420px")),
          nav_panel("Residuals", imageOutput("plot_residuals", height = "420px")),
          nav_panel("Truncation", imageOutput("plot_tangency", height = "420px")),
          nav_panel("Test record", imageOutput("plot_record", height = "420px"))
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
    if (isTRUE(evaluation$settings$add_yield)) {
      tags$section(
        class = "extra",
        h2("Additional evaluation: yield point"),
        yield_introduction(evaluation),
        if (length(evaluation$notes) > 0) tags$ul(lapply(evaluation$notes, tags$li)),
        if (!is.null(yield_values(evaluation))) {
          layout_columns(
            col_widths = breakpoints(sm = 12, xl = c(7, 5)),
            imageOutput("plot_yield", height = "420px"),
            div(
              yield_table(evaluation),
              p(yield_text(evaluation))
            )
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
  modified <- vapply(valid, is_modified, NA)
  warned <- sum(vapply(valid, function(evaluation) {
    !is.null(fit_range_warning(evaluation$result))
  }, NA))
  tagList(
    div(
      class = paste("verdict", if (!all_passed) "fail" else if (warned > 0) "warn" else "pass"),
      role = "status",
      if (all_passed) {
        paste("All quality metrics passed for all", passed, "test records")
      } else {
        paste("All quality metrics passed for", passed, "of", length(evaluations), "test records")
      },
      if (warned > 0) {
        tags$p(
          "The fit range is probably outside the linear region for",
          if (warned == 1) "1 test record." else paste(warned, "test records."),
          "Quality metrics can still pass in this case."
        )
      }
    ),
    if (any(modified)) {
      div(class = "message hint", paste0(
        "The fit range was searched with a modified procedure, not according to ",
        standard(valid[[1]]$settings$edition),
        if (!all(modified)) paste0(", for ", sum(modified), " of ", length(modified), " test records"), "."
      ))
    },
    p("Select a test record to see its plots and quality metrics."),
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
      actionButton("report", "Save report (html)",
        icon = icon("download"), class = "btn-outline-primary"
      ),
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
  x_unit <- unit_of(data, guess[1])
  y_unit <- unit_of(data, guess[2])
  tags$fieldset(
    class = "group",
    tags$legend(paste(files, collapse = ", ")),
    selectInput(id("x"), "x column", choices = names, selected = guess[1]),
    textInput(id("x_unit"), "Unit of x", x_unit),
    selectInput(id("y"), "y column", choices = names, selected = guess[2]),
    textInput(id("y_unit"), "Unit of y", y_unit),
    conditionalPanel(
      "input.yield",
      numericInput(id("offset"), offset_label(x_unit),
        value = default_offset(x_unit), min = 0, step = 0.001
      )
    ),
    tags$details(
      tags$summary("Search for the fit range (beyond the standard)"),
      input_pair(limit_input(id("lower_limit"), "Lower", y_unit), limit_input(id("upper_limit"), "Upper", y_unit))
    )
  )
}

#' Plot of all test records before the evaluation
#' @noRd
preview_plot <- function(records, columns) {
  label <- function(name, unit) {
    if (nzchar(unit)) paste0(axis_name(name, unit), " (", unit, ")") else name
  }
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

#' Run a function after the current calls have ended
#'
#' Shiny needs many nested calls for each of the outputs. Together with those of ggplot2,
#' they exceed the limit of Safari for the published app, so plots are drawn separately.
#' @noRd
deferred <- function(run) {
  promises::promise(function(resolve, reject) {
    later::later(function() tryCatch(resolve(run()), error = reject))
  })
}

app_server <- function(input, output, session) {
  local <- reactive(runs_locally(session$clientData$url_hostname))
  output$privacy <- renderText(privacy_notice(local()))

  files <- reactiveVal(NULL)
  records <- reactiveVal(list())
  problem <- reactiveVal(NULL)
  # problem with an input, until it is changed
  wrong_setting <- reactiveVal(NULL)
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
  # unit of y the limits were entered for
  limits_unit <- reactiveVal("")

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
      if (length(records()) > 1) problem("None of the files could be read.")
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
    # limits are kept for the next files, unless y has another meaning
    y_unit <- unit_of(first$data, columns[2])
    if (y_unit != limits_unit()) {
      limits_unit(y_unit)
      for (id in c("lower_limit", "upper_limit")) updateNumericInput(session, id, value = NA)
    }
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
    updateNumericInput(session, "offset", label = offset_label(trimws(input$x_unit)))
    default <- default_offset(trimws(input$x_unit))
    if (isTRUE(input$offset %in% default_offsets) && !identical(input$offset, default)) {
      updateNumericInput(session, "offset", value = default)
    }
  })
  observeEvent(list(records(), input$y), {
    req(length(readable()) > 0, input$y)
    updateTextInput(session, "y_unit", value = first_unit(input$y))
  })
  observeEvent(input$y_unit, {
    updateNumericInput(session, "lower_limit", label = limit_label("Lower", trimws(input$y_unit)))
    updateNumericInput(session, "upper_limit", label = limit_label("Upper", trimws(input$y_unit)))
  })
  # test records the limits of the sidebar apply to
  output$limits_scope <- renderText({
    units <- unlist(lapply(columns(), `[[`, "y_unit"))
    if (length(units) < 2) return("")
    unit <- trimws(input$y_unit)
    if (all(units == unit)) {
      "The limits are used for all test records."
    } else {
      paste0("The limits are used for all test records with y in ", if (nzchar(unit)) unit else "the same unit", ".")
    }
  })
  # options in use are visible when the section is closed
  output$options_used <- renderText({
    used <- isTRUE(input$smooth) || isTRUE(input$downsample) ||
      isTRUE(is.finite(input$lower_limit)) || isTRUE(is.finite(input$upper_limit))
    if (used) "(in use)" else ""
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
        "The columns in the sidebar only apply to",
        paste0(if (length(first) == 1) first else paste(first[1], "and", length(first) - 1, "more"), "."),
        "Check the columns of the other test records. Values in gray are taken from the sidebar."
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

  # labels and the default of the offset depend on the units
  observeEvent(list(lapply_groups(c("x_unit", "y_unit")), input$x_unit), {
    for (group in setdiff(unique(groups()), c(1, NA))) {
      id <- group_id(group)
      x_unit <- input[[id("x_unit")]]
      y_unit <- input[[id("y_unit")]]
      if (is.null(x_unit) || is.null(y_unit)) next
      updateNumericInput(session, id("offset"), label = offset_label(trimws(x_unit)))
      # the value of the sidebar is used for the same unit
      same <- trimws(x_unit) == trimws(input$x_unit)
      default <- if (same) NA_real_ else default_offset(trimws(x_unit))
      offset <- input[[id("offset")]]
      if (isTRUE(offset %in% default_offsets) && !identical(as.numeric(offset), default)) {
        updateNumericInput(session, id("offset"), value = default)
      }
      updateNumericInput(session, id("lower_limit"), label = limit_label("Lower", trimws(y_unit)))
      updateNumericInput(session, id("upper_limit"), label = limit_label("Upper", trimws(y_unit)))
    }
  })

  # values of the sidebar are shown in the empty fields of groups with the same unit
  observe({
    for (group in setdiff(unique(groups()), c(1, NA))) {
      id <- group_id(group)
      for (name in c("offset", "lower_limit", "upper_limit")) {
        unit <- if (name == "offset") "x_unit" else "y_unit"
        own <- input[[id(unit)]]
        if (is.null(own)) next
        value <- shared_value(NULL, trimws(own), input[[name]], trimws(input[[unit]]))
        session$sendCustomMessage("placeholder", list(
          "id" = id(name), "text" = if (is.na(value)) "" else exact_text(value)
        ))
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

  # offset and limits of each group, in its units
  group_options <- reactive({
    lapply(seq_along(records()), function(i) {
      group <- groups()[i]
      if (is.na(group)) return(NULL)
      id <- if (group == 1) identity else group_id(group)
      used <- columns()[[i]]
      value <- function(name, unit) {
        shared_value(input[[id(name)]], used[[unit]], input[[name]], trimws(input[[unit]]))
      }
      offset <- value("offset", "x_unit")
      # the inputs of a group are not available until they are shown
      if (is.null(input[[id("offset")]]) && is.na(offset)) offset <- default_offset(used$x_unit)
      list(
        "offset" = offset, "lower_limit" = value("lower_limit", "y_unit"),
        "upper_limit" = value("upper_limit", "y_unit")
      )
    })
  })

  # ---- many points ----------------------------------------------------------------------
  # the search range is determined once for the selected columns
  search_points <- reactive({
    lapply(seq_along(records()), function(i) {
      used <- columns()[[i]]
      if (!is.null(used)) many_search_points(records()[[i]]$data, used$x, used$y)
    })
  })
  output$many_points <- renderUI({
    if (isTRUE(input$downsample) || !is.null(evaluations()) || length(readable()) == 0) return(NULL)
    points <- unlist(lapply(search_points(), function(x) if (is.null(x)) NA else x))
    if (all(is.na(points))) return(NULL)
    largest <- which.max(points)
    count <- sum(!is.na(points))
    div(
      class = "message hint", role = "status",
      paste0(
        records()[[largest]]$name, " has about ", format(signif(points[largest], 2), big.mark = ",",
          scientific = FALSE), " points in the search range",
        if (count > 1) paste0(", and ", count - 1, " more test record", if (count > 2) "s have" else " has",
          " a large number as well"), "."
      ),
      "The standard requires that every possible fit range is evaluated, which takes long for this",
      "number of points. Downsampling is much faster, but it is not part of ASTM E3076.",
      tags$button(
        type = "button", class = "btn btn-sm btn-outline-primary",
        onclick = "Shiny.setInputValue('use_downsampling', true, {priority: 'event'})",
        "Use downsampling"
      )
    )
  })
  observeEvent(input$use_downsampling, updateCheckboxInput(session, "downsample", value = TRUE))

  # ---- values that are too large for a strain -------------------------------------------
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
      hint <- unit_hint(largest, used$x_unit, isTRUE(input$yield))
      if (is.null(hint)) return(NULL)
      several <- length(unique(groups()[!is.na(groups())])) > 1
      div(
        class = "message hint", role = "status",
        if (several) strong(paste0(records()[[members[1]]]$name, if (length(members) > 1) " and others", ": ")),
        hint, "This does not change the value of the slope, but its unit and the offset of the",
        "yield point.",
        lapply(c("%", "mm"), function(unit) {
          tags$button(
            type = "button", class = "btn btn-sm btn-outline-primary",
            onclick = sprintf(
              "Shiny.setInputValue('use_unit', {group: %d, unit: '%s'}, {priority: 'event'})",
              group, unit
            ),
            paste("The values are in", unit)
          )
        })
      )
    })
  })
  observeEvent(input$use_unit, {
    id <- if (input$use_unit$group == 1) identity else group_id(input$use_unit$group)
    updateTextInput(session, id("x_unit"), value = input$use_unit$unit)
  })

  # ---- evaluate -------------------------------------------------------------------------
  # results are only shown for the current settings
  observeEvent(
    list(columns(), group_options(), input$edition, input$yield, input$smooth, input$downsample),
    {
      evaluations(NULL)
      wrong_setting(NULL)
    }
  )
  observeEvent(input$evaluate, {
    problem(NULL)
    wrong_setting(NULL)
    evaluations(NULL)
    shown(NULL)
    if (length(readable()) == 0) {
      problem("There is no test record to evaluate.")
      return()
    }
    count <- length(records())
    yield <- isTRUE(input$yield)
    used <- group_options()
    # the first test record of each group
    first <- match(unique(groups()[!is.na(groups())]), groups())
    name <- function(i) if (length(first) > 1) paste0(" (", records()[[i]]$name, ")") else ""
    for (i in first) {
      limits <- used[[i]]
      if (yield && !isTRUE(limits$offset > 0)) {
        x_unit <- columns()[[i]]$x_unit
        wrong_setting(if (is.na(default_offset(x_unit)) && is.na(limits$offset)) {
          paste0("Enter an offset for the yield point", name(i), ": ", offset_text(x_unit))
        } else {
          paste0("Enter an offset above 0 for the yield point", name(i), ".")
        })
        return()
      }
      if (isTRUE(limits$lower_limit >= limits$upper_limit)) {
        wrong_setting(paste0("The lower limit of y has to be below the upper limit", name(i), "."))
        return()
      }
    }
    settings <- lapply(seq_along(records()), function(i) {
      if (is.null(used[[i]])) return(NULL)
      c(columns()[[i]], used[[i]][c("lower_limit", "upper_limit", if (yield) "offset")])
    })
    result <- withProgress(message = "Evaluating", value = 0, {
      common <- list(
        "edition" = input$edition, "add_yield" = yield,
        "smooth" = isTRUE(input$smooth), "downsample" = isTRUE(input$downsample)
      )
      evaluate_records(records(), common, settings,
        progress = function(i) setProgress((i - 0.5) / count, detail = records()[[i]]$name)
      )
    })
    if (length(succeeded(result)) == 0) {
      problem(if (count == 1) {
        result[[1]]$error
      } else {
        paste("None of the test records could be evaluated.", result[[1]]$name, "-", result[[1]]$error)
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
    text <- c(problem(), wrong_setting())
    message <- if (length(text) > 0) div(class = "message fail", role = "alert", text)
    if (length(records()) == 0) {
      return(div(
        class = "start",
        h2("Open your test records"),
        p(
          "Each file needs a column for x (strain or displacement) and a column for y",
          "(stress or force). Column names, units, separator and decimal mark are detected."
        ),
        p("If you open several files, they are evaluated with the same settings."),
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
        imageOutput("preview", height = "420px"),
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

  # plots are shown as image files, as renderPlot() does not work in Safari with shinylive
  show_image <- function(id, alt, draw) {
    size <- function(side) session$clientData[[paste("output", id, side, sep = "_")]]
    output[[id]] <- renderImage(
      {
        req(size("width") > 0, size("height") > 0)
        ratio <- session$clientData$pixelratio
        if (is.null(ratio)) ratio <- 1
        width <- size("width")
        height <- size("height")
        plot <- draw()
        deferred(function() {
          list(
            "src" = plot_file(plot, width * ratio, height * ratio, 96 * ratio),
            "contentType" = "image/png", "alt" = alt, "width" = width, "height" = height
          )
        })
      },
      deleteFile = TRUE
    )
  }
  show_image("preview", "Test records", function() {
    used <- Filter(Negate(is.null), columns())
    # the inputs are updated after new files were read
    req(all(mapply(function(record, used) {
      all(c(used$x, used$y) %in% names(record$data))
    }, readable(), used)))
    preview_plot(readable(), used)
  })
  show_plot <- function(id, type, alt) {
    show_image(id, alt, function() record_plot(current(), type))
  }
  show_plot("plot_final", "final.fit", "Final fit with the bounds of the fit range")
  show_plot("plot_residuals", "residuals", "Residuals of the final fit")
  show_plot("plot_tangency", "tangency", "Truncation of the test record")
  show_plot("plot_record", "record", "Test record with the final slope")
  show_plot("plot_yield", "yield", "Test record with the yield point by both methods and the shifted elastic line")

  # ---- save -----------------------------------------------------------------------------
  file_name <- function(extension) {
    several <- length(selected()) > 1
    paste0("sdar_", if (several) "results" else file_stem(selected()[[1]]$specimen), extension)
  }
  # calls the function `use` with the report
  make_report <- function(include_data, use) {
    evaluations <- selected()
    lab <- input$lab
    # inputs are not available later
    force(include_data)
    deferred(function() {
      progress <- Progress$new(session)
      on.exit(progress$close())
      progress$set(message = "Creating the report", value = 0)
      use(html_report(evaluations, lab, include_data, progress = function(i) {
        progress$set((i - 0.5) / length(evaluations), detail = evaluations[[i]]$name)
      }))
    })
  }
  # the published app can not wait for a report in downloadHandler(), so the browser saves it
  observeEvent(input$report, {
    name <- file_name(".html")
    make_report(isTRUE(input$include_data), function(html) {
      session$sendCustomMessage("save_report", list("html" = html, "name" = name))
    })
  })
  output$values <- downloadHandler(
    filename = function() file_name(".csv"),
    content = function(file) write_values(selected(), file)
  )

  # the browser saves the report as PDF, a link to the data would not work there
  observeEvent(input$print, {
    title <- file_name("")
    make_report(FALSE, function(html) {
      session$sendCustomMessage("print_report", list("html" = html, "title" = title))
    })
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
        p(
          nrow(comparison), "values are compared. The two test records use different values:",
          "pySDAR gives the percentages of the 2018 edition, but not the digital resolution of the",
          "2025 edition or the number of points in the search range."
        ),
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
        "Values agree if their relative deviation is 1e-6 or less."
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
