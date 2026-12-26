# Columns of summary statistics ----

#' Functions of the `summary_functions` argument
#' @param summary_functions names of functions in `the$summary_functions`, or
#'   a named list of functions
#' @returns named list of functions
#' @keywords internal
#' @noRd
resolve_summary_functions <- function(summary_functions, call = rlang::caller_env()) {
  if (is.character(summary_functions)) {
    unknown <- setdiff(summary_functions, names(the$summary_functions))
    if (length(unknown) > 0) {
      cli::cli_abort(
        c(
          "{.arg summary_functions} has no function named {.val {unknown}}.",
          i = "Choose from {.val {names(the$summary_functions)}}, or give a named list of functions."
        ),
        call = call
      )
    }
    summary_functions <- the$summary_functions[summary_functions]
  }
  summary_functions
}

#' Summarize a variable without its missing values, with a function that may
#' not have an `na.rm` argument
#' @keywords internal
#' @noRd
apply_summary <- function(fn, x) {
  purrr::possibly(\(x) fn(x, na.rm = TRUE))(x) %||% fn(x)
}

#' One cell of a summary column of apa_cor() or apa_descriptives(): a number, or, for functions
#' that return two (e.g., range()), an interval as text
#' @keywords internal
#' @noRd
summary_value <- function(x, digits, call = rlang::caller_env()) {
  if (length(x) == 1) {
    return(x)
  }
  if (length(x) != 2) {
    cli::cli_abort(
      "Each of the {.arg summary_functions} must return one number (or two, for a range), not {length(x)}.",
      call = call
    )
  }
  if (anyNA(x)) {
    return(NA_character_)
  }
  limits <- trimws(signs::signs(as.numeric(x), accuracy = .1^digits, big.mark = ","))
  # An en dash after a minus sign, or before one, is hard to read
  paste(limits, collapse = if (any(x < 0)) " to " else "\u2013")
}
