# Confidence level of intervals that other packages compute ----

#' The default confidence level, set with `apa7_defaults(ci = )`
#'
#' Arguments named `ci` have `getOption("apa7.ci", .95)` as their default
#' instead, which users can read.
#' @keywords internal
#' @noRd
default_ci <- function() getOption("apa7.ci", .95)

#' parameters::model_parameters() with apa7's default confidence level
#'
#' Use it wherever a table shows the intervals of the parameters package, so
#' that `apa7_defaults(ci = )` sets their level. An explicit `ci` (including
#' `NULL`, for no intervals) is used as it is.
#' @keywords internal
#' @noRd
model_parameters <- function(fit, ...) {
  if (default_ci() == .95 || "ci" %in% names(list(...))) {
    return(parameters::model_parameters(fit, ...))
  }
  parameters::model_parameters(fit, ..., ci = default_ci())
}
