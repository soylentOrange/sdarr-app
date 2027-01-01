# Options for finding the fit range that are not part of ASTM E3076

#' Value for a group of test records
#'
#' @param own value of the group, NULL or NA when it is empty
#' @param common value of the sidebar, used for the same unit
#' @noRd
shared_value <- function(own, unit, common, common_unit) {
  if (isTRUE(is.finite(own))) return(own)
  if (identical(unit, common_unit) && isTRUE(is.finite(common))) common else NA_real_
}

#' Articles of sdarr on the options
#' @noRd
option_url <- function(section) {
  paste0("https://soylentorange.github.io/sdarr/articles/smoothing.html#", section)
}

#' Arguments for sdarr, without any for the procedure of the standard
#'
#' @param options list with `lower_limit` and `upper_limit` (limits in units of y, NULL or NA for none),
#'   and `smooth` and `downsample` (TRUE to use them)
#' @noRd
search_arguments <- function(options) {
  given <- function(value) if (isTRUE(is.finite(value))) value
  arguments <- list(
    "y.min" = given(options$lower_limit), "y.max" = given(options$upper_limit),
    "smooth" = if (isTRUE(options$smooth)) "auto"
  )
  Filter(Negate(is.null), arguments)
}

#' Options used for an evaluation, for the csv files and for the report
#'
#' @returns data.frame, without rows for the procedure of the standard
#' @noRd
option_values <- function(evaluation) {
  used <- evaluation$result$settings
  y_unit <- evaluation$settings$y_unit
  # smoothing is not used for few points, even when it was selected
  if (!isTRUE(used$smooth > 0)) used$smooth <- NULL
  row <- function(parameter, value, unit, name) {
    if (!is.null(value)) {
      data.frame(
        "section" = "Modified Procedure", "parameter" = parameter, "value" = value,
        "unit" = unit, "limit" = "", "check" = NA, "name" = name
      )
    }
  }
  rbind(
    row("Lower limit of y", used$y.min, y_unit, paste("a lower limit of", exact_text(used$y.min), "for y")),
    row("Upper limit of y", used$y.max, y_unit, paste("an upper limit of", exact_text(used$y.max), "for y")),
    row("Smoothing", used$smooth, "points", "smoothing"),
    row("Downsampling", used$n.grid, "grid points", "downsampling")
  )
}

#' The evaluation differs from the procedure given in the standard
#' @noRd
is_modified <- function(evaluation) !is.null(option_values(evaluation))

#' Notice on the options used, shown by the app
#' @noRd
option_notice <- function(evaluation) {
  remarks <- sdarr::sdar_report(evaluation$result)$remarks
  remarks <- grep("^Modified procedure", remarks, value = TRUE)
  if (length(remarks) == 0) return(NULL)
  lines <- sub("^Modified procedure, not according to [^:]*: ", "", remarks)
  htmltools::tags$div(
    class = "message hint",
    htmltools::tags$strong(
      paste0("Modified procedure, not according to ", standard(evaluation$settings$edition), ":")
    ),
    htmltools::tags$ul(lapply(paste0(toupper(substr(lines, 1, 1)), substring(lines, 2)), htmltools::tags$li))
  )
}

#' First line of the report
#' @noRd
procedure_text <- function(evaluations) {
  name <- standard(evaluations[[1]]$settings$edition)
  modified <- vapply(evaluations, is_modified, NA)
  if (!any(modified)) {
    paste("Report according to", name)
  } else if (length(evaluations) == 1) {
    paste0("Report based on ", name, " with a modified procedure, see the remarks")
  } else {
    paste0("Report based on ", name, " with a modified procedure for ",
      if (all(modified)) "all" else paste(sum(modified), "of", length(modified)),
      " test records, see the remarks on each of them")
  }
}

# more points in the search range take more than a few seconds
many_points <- 10000

#' Number of points in the search range, if there are many of them
#'
#' The processing time of [sdarr::sdar()] depends on it. It is found by downsampling, which
#' is fast for any number of points.
#'
#' @returns NULL for up to `many_points` points, or when it can not be determined
#' @noRd
many_search_points <- function(data, x, y, options = list()) {
  if (nrow(data) <= many_points || x == y || !all(c(x, y) %in% names(data))) return(NULL)
  result <- tryCatch(
    evaluate_record(data, x, y, options = utils::modifyList(options, list("downsample" = TRUE)))$result,
    error = function(e) NULL
  )
  points <- as.numeric(result$sdar$Num.Obs.normalized)
  if (isTRUE(points > many_points)) points
}

#' Help on the offset of the yield point, the same values are given in the README
#' @noRd
offset_help <- function() {
  tags <- htmltools::tags
  row <- function(...) tags$tr(lapply(list(...), tags$td))
  tags$details(
    class = "help",
    tags$summary("Which offset do I need?"),
    tags$table(
      class = "values",
      tags$thead(tags$tr(lapply(c("Test", "x", "Offset"), function(name) tags$th(scope = "col", name)))),
      tags$tbody(
        row("Tensile", "Strain", "0.002"),
        row("Tensile", "Extension", "0.002 \u00d7 gauge length"),
        row("Bending", "Strain", "0.002"),
        row("Bending", "Displacement", "0.002 \u00d7 center span")
      )
    ),
    tags$p(
      class = "note",
      "The offset is the plastic deformation at the yield point. It has the unit of x, so use 0.2 for",
      "strain in %. The value for bending is used for",
      "bone plates (ASTM F382)."
    )
  )
}
