# Meaning of the units given by the user or by the test record

#' Kind of a unit
#'
#' @returns "none", "ratio", "percent", "micro" (strains in um/m), "length", "force",
#'   "stress", or "other"
#' @noRd
unit_kind <- function(unit) {
  if (length(unit) != 1 || is.na(unit)) return("none")
  unit <- tolower(gsub("[][() ]", "", unit))
  unit <- gsub("\u00b5|\u03bc", "u", gsub("\u00b2", "2", gsub("^", "", unit, fixed = TRUE)))
  if (!nzchar(unit)) return("none")
  kinds <- list(
    "ratio" = c("-", "1", "mm/mm", "m/m", "in/in", "in./in.", "um/um"),
    "percent" = "%",
    "micro" = c("um/m", "ue", "ustrain", "microstrain"),
    "length" = c("um", "mm", "cm", "m", "in", "in.", "inch"),
    "force" = c("n", "kn", "mn", "kgf", "lbf", "lb", "klbf", "kip"),
    "stress" = c("pa", "kpa", "mpa", "gpa", "psi", "ksi", "msi", "n/mm2", "kn/mm2", "mn/m2")
  )
  found <- names(kinds)[vapply(kinds, function(units) unit %in% units, NA)]
  if (length(found) > 0) found[1] else "other"
}

#' Plastic deformation at the yield point, corresponds to a strain of 0.2 %
#'
#' @returns NA when it depends on the test, e.g. on the gauge length for an extension
#' @noRd
default_offset <- function(x_unit) {
  switch(unit_kind(x_unit), "none" = , "ratio" = 0.002, "percent" = 0.2, "micro" = 2000, NA_real_)
}
# all of the defaults, other values were entered by the user
default_offsets <- c(0.002, 0.2, 2000, NA)

#' Offset for an extension or a displacement
#' @noRd
length_offset <- paste(
  "use 0.002 times the gauge length for a tensile test, or 0.002 times the center span for",
  "four-point bending of a bone plate (ASTM F382)"
)

#' Label of the input for the offset
#' @noRd
offset_label <- function(x_unit) {
  paste0("Offset (plastic deformation", if (nzchar(x_unit)) paste(" in", x_unit), ")")
}

#' Text in case of a missing plastic deformation at the yield point
#' @noRd
offset_text <- function(x_unit) {
  paste0(
    "the plastic deformation at the yield point depends on the test for x in ", x_unit,
    if (unit_kind(x_unit) == "length") paste0(": ", length_offset), "."
  )
}

#' Hint in case of values that are too large for a strain, e.g. given in % or as extension
#'
#' @param yield the unit of x is needed for the yield point
#'
#' @returns text, NULL otherwise
#' @noRd
unit_hint <- function(x, unit, yield = FALSE) {
  kind <- unit_kind(unit)
  if (kind != "ratio" && !(kind == "none" && yield)) return(NULL)
  largest <- suppressWarnings(max(abs(as.numeric(x)), na.rm = TRUE))
  if (!is.finite(largest) || largest <= 1) return(NULL)
  paste0(
    "x reaches ", signif(largest, 3), ", but ",
    if (kind == "none") "has no unit" else paste("its unit is", unit),
    ". The values may be given in % or as extension, e.g. in mm."
  )
}

#' Use the unit of y for the slope when x has no dimension, e.g. MPa instead of MPa/mm/mm
#' @noRd
set_slope_unit <- function(result, settings) {
  if (unit_kind(settings$x_unit) != "ratio") return(result)
  unit <- if (nzchar(settings$y_unit)) settings$y_unit
  attr(result$sdar$finalSlope, "label") <- unit
  result
}

#' Name of a column for the plots
#'
#' A strain has no length and a stress is no force, but columns may be named like this.
#' @returns e.g. "Extension" for a column named "Strain" with the unit mm
#' @noRd
axis_name <- function(name, unit) {
  kind <- unit_kind(unit)
  if (kind == "length" && grepl("^(strain|dehnung)", name, ignore.case = TRUE)) return("Extension")
  if (kind == "force" && grepl("^(stress|spannung)", name, ignore.case = TRUE)) return("Force")
  name
}

#' Meaning of the yield point
#'
#' The test record does not show whether it is a tensile or a bending test.
#' @noRd
yield_text <- function(evaluation) {
  if (unit_kind(evaluation$settings$y_unit) == "force") {
    paste(
      "Tensile test: divide the force by the original cross-sectional area for the yield strength.",
      "Bending test: the yield point describes the specimen and not the material."
    )
  } else {
    paste(
      "Tensile test: yield strength of the material. Bending test: offset yield strength in",
      "bending, which is higher."
    )
  }
}
