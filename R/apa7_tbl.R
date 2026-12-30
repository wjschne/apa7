#' Tables ready for `apa_flextable`
#'
#' The tibbles returned by [apa_anova()], [apa_chisq()], [apa_cor()], [apa_descriptives()], [apa_factor_cor()], [apa_htest()], [apa_pairwise()], [apa_loadings()], [apa_means()], [apa_contrasts()], [apa_slopes()], [apa_parameters()],
#' [apa_performance()], [apa_performance_comparison()], [apa_reliability()], [apa_agreement()], [apa_collinearity()], [apa_balance()], [apa_n_factors()], [apa_clusters()], [apa_publication_bias()], and [apa_subgroups()] have class
#' `apa7_tbl`. They are ordinary
#' tibbles for post-processing with dplyr, but in knitr and Quarto documents
#' they are rendered as an [apa_flextable()] automatically. In the console they
#' print as tibbles.
#'
#' The `apa7.print` option (also set with `apa7_defaults(print = )`)
#' controls this behavior:
#'
#' * `"auto"` (default): flextable in knitr/Quarto, tibble in the console.
#' * `"flextable"`: flextable everywhere.
#' * `"tibble"`: tibble everywhere.
#'
#' To render with non-default settings, pass the table to [apa_flextable()]
#' explicitly, which always returns a flextable.
#'
#' @param x an `apa7_tbl`
#' @param ... arguments passed to the next method
#' @name apa7_tbl
#' @return `x`, invisibly, for `print`. A knit_asis or flextable output for `knit_print`.
#' @examples
#' fit <- lm(mpg ~ cyl + wt, data = mtcars)
#' # Prints as a tibble in the console
#' apa_parameters(fit)
#'
#' # It is still a tibble, so it can be post-processed
#' apa_parameters(fit) |>
#'   dplyr::filter(Variable != "Constant") |>
#'   apa_flextable()
NULL

# Printing apa7_tbl tables ----

#' @rdname apa7_tbl
#' @export
print.apa7_tbl <- function(x, ...) {
  if (apa7_print_mode() == "flextable") {
    print(apa_flextable(x), ...) # nocov
    return(invisible(x)) # nocov
  }
  NextMethod()
}

#' @rdname apa7_tbl
#' @exportS3Method knitr::knit_print
knit_print.apa7_tbl <- function(x, ...) {
  if (apa7_print_mode() == "tibble") {
    class(x) <- setdiff(class(x), "apa7_tbl")
    return(knitr::knit_print(x, ...))
  }
  knitr::knit_print(apa_flextable(x), ...)
}

# The apa7_tbl class ----

#' Make an apa7 table from a data frame
#'
#' Marks a data frame as a finished table, so that it is rendered as an
#' [apa_flextable()] in knitr and Quarto documents, and records a note for
#' [apa_note()]. It is for tables that apa7 does not make, such as those of
#' packages that have [apa_parameters()] methods for their own models.
#'
#' The values are shown as they are, so format the numbers first (e.g., with
#' [apa_format_columns()] or [align_chr()]). Text can have markdown.
#'
#' In a package that suggests apa7, a method such as
#' `apa_parameters.my_model()` is registered with the roxygen2 tag
#' `@exportS3Method apa7::apa_parameters`. The method's first argument is
#' `fit`, and it can have arguments that apa7 does not have.
#'
#' @param x a data frame
#' @param note character vector of the sentences of the table's note (markdown
#'   is allowed). The names say what kind of sentence each is, so that
#'   `apa_note(exclude = )` can leave it out: `"n"`, `"abbreviations"`,
#'   `"probability"`, or `"methods"`. Sentences without a name are
#'   `"methods"`, except that those that start with a sample size (e.g.,
#'   "*N* = 32") are `"n"`. `NULL` (default) keeps the note that `x` has, if
#'   any.
#' @param no_format_columns names of columns whose values [apa_flextable()] must
#'   not format, because they are finished. `NULL` (default) keeps those that `x`
#'   has, if any.
#'
#' @returns `apa7_tbl` (tibble)
#' @export
#' @examples
#' tbl <- data.frame(
#'   Variable = c("Constant", "Age"),
#'   Population = c("10.00", "0.50")
#' ) |>
#'   as_apa7_tbl(
#'     note = c(
#'       "Values are those of the population model.",
#'       abbreviations = "*SD* = standard deviation."
#'     ),
#'     no_format_columns = "Population"
#'   )
#' tbl
#' apa_note(tbl)
#' apa_note(tbl, exclude = "abbreviations")
as_apa7_tbl <- function(x, note = NULL, no_format_columns = NULL) {
  if (!is.data.frame(x)) {
    cli::cli_abort("{.arg x} must be a data frame, not {.obj_type_friendly {x}}.")
  }
  if (identical(class(x), "data.frame")) {
    x <- tibble::as_tibble(x)
  }
  if (!is.null(note)) {
    attr(x, "apa_note") <- note_record("custom", sentences = custom_note_sentences(note))
  }
  if (!is.null(no_format_columns)) {
    unknown <- setdiff(no_format_columns, colnames(x))
    if (length(unknown) > 0) {
      cli::cli_abort("{.arg no_format_columns} has names that are not columns of {.arg x}: {.val {unknown}}.")
    }
    attr(x, "no_format_columns") <- no_format_columns
  }
  class(x) <- unique(c("apa7_tbl", class(x)))
  x
}

#' Check the sentences of a note, and mark their kinds
#' @param note the argument of `as_apa7_tbl()`
#' @returns character vector without names
#' @keywords internal
#' @noRd
custom_note_sentences <- function(note, call = rlang::caller_env()) {
  if (!is.character(note) || anyNA(note)) {
    cli::cli_abort("{.arg note} must be a character vector of sentences, without missing values.", call = call)
  }
  kinds <- names(note) %||% rep("", length(note))
  choices <- setdiff(note_exclude_choices, "citations")
  unknown <- setdiff(kinds[nzchar(kinds)], choices)
  if (length(unknown) > 0) {
    cli::cli_abort(c(
      "The names of {.arg note} must be kinds of sentences: {.or {.val {choices}}}.",
      x = "Not recognized: {.val {unknown}}."
    ), call = call)
  }
  note <- unname(note)
  marked <- nzchar(kinds)
  note[marked] <- mark_note_kind(kinds[marked], note[marked])
  note
}

#' @keywords internal
#' @noRd
apa7_print_mode <- function() {
  mode <- getOption("apa7.print", "auto")
  if (!(is.character(mode) && length(mode) == 1 && mode %in% c("auto", "flextable", "tibble"))) {
    mode <- "auto" # nocov
  }
  mode
}
