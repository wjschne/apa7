# Correlations between two sets of variables ----

#' Is `data` output of correlation::correlation(x, y)?
#' @keywords internal
#' @noRd
is_two_set_output <- function(data) {
  inherits(data, "easycorrelation") && !is.null(attr(data, "data2"))
}

#' Correlation table of two sets of variables, one in rows and one in columns
#'
#' @param data data frame, or output of correlation::correlation() for one set
#'   of variables (with `columns`) or two (without)
#' @param columns names of the variables in columns
#' @param show_ci show the confidence intervals?
#' @param ... other arguments of correlation::correlation()
#' @keywords internal
#' @noRd
cor_sets <- function(
  data,
  columns,
  show_ci,
  ci,
  method,
  p_adjust,
  partial,
  summary_functions,
  digits,
  column_formats,
  labels,
  format_variable_names,
  alpha,
  bold_significant,
  star_significant,
  significance_note,
  ...,
  call = rlang::caller_env()
) {
  if (is_two_set_output(data)) {
    x <- two_set_output(data, columns, call = call)
  } else {
    x <- two_set_correlations(
      data,
      columns,
      method = method,
      p_adjust = p_adjust,
      partial = partial,
      ci = ci,
      ...,
      call = call
    )
  }
  rows <- x$rows
  columns <- x$columns
  d <- x$d
  estimate <- x$estimate
  if (show_ci && !all(c("CI_low", "CI_high") %in% colnames(d))) {
    cli::cli_abort("These correlations have no confidence intervals for {.arg show_ci}.", call = call)
  }

  vars <- c(rows, columns)
  display <- display_names(
    vars,
    labels = resolve_labels(labels, column_formats, data = x$data, call = call),
    format = format_variable_names,
    formatter = column_formats$Variable@formatter
  )
  # (Underscores in the names would make spanners, TAB-1)
  headings <- gsub("_", " ", display[match(columns, vars)], fixed = TRUE)
  if (anyDuplicated(headings)) {
    cli::cli_abort("The variables in {.arg columns} need different names, but two are shown as {.val {headings[duplicated(headings)][1]}}.", call = call)
  }

  as_cells <- \(values) matrix(values, nrow = length(rows), dimnames = list(rows, columns))
  r <- as_cells(d[[estimate]])
  p <- as_cells(d$p)
  reached <- alpha_reached(p, alpha)
  starred <- star_significant && !bold_significant
  bounded <- \(x) signs::signs(x, accuracy = .1^digits, trim_leading_zeros = TRUE)
  cells <- as_cells(ifelse(is.na(r), "", bounded(c(r))))
  if (starred) {
    cells[reached > 0] <- paste0(cells[reached > 0], "^", strrep("\\*", reached[reached > 0]), "^")
  } else if (bold_significant) {
    bold <- !is.na(p) & p <= alpha[1]
    cells[bold] <- paste0("**", cells[bold], "**")
  }

  # Statistics of the variables in rows go in columns, and those of the
  # variables in columns go in rows
  row_summaries <- variable_summaries(x$data[rows], summary_functions, digits, column_formats, call = call)
  column_summaries <- variable_summaries(x$data[columns], summary_functions, digits, column_formats, call = call)
  k_summaries <- ncol(column_summaries)
  row_summaries <- lapply(row_summaries, \(v) c(as.character(v), rep("", k_summaries)))

  header_r <- if (is.null(column_formats[[estimate]])) "*r*" else column_formats[[estimate]]@header
  header_ci <- as.character(glue::glue(column_formats$CI@header, ci = x$ci))
  body <- list()
  for (j in seq_along(columns)) {
    values <- unlist(lapply(column_summaries, \(v) as.character(v[j])), use.names = FALSE)
    values <- trimws(values, whitespace = "[\u2002-\u200a]")
    values <- align_with_text(c(cells[, j], values))
    if (!show_ci) {
      body[[headings[j]]] <- values
      next
    }
    at <- (j - 1) * length(rows) + seq_along(rows)
    low <- d$CI_low[at]
    high <- d$CI_high[at]
    # (Each bound is padded first, so that the spaces go before the numbers)
    aligned <- \(x) align_chr(x, accuracy = .1^digits, trim_leading_zeros = TRUE, format_integers = TRUE)
    intervals <- ci_md(aligned(low), aligned(high), missing = is.na(low) | is.na(high))
    body[[paste0(headings[j], "_", header_r)]] <- values
    body[[paste0(headings[j], "_", header_ci)]] <- c(intervals, rep("", k_summaries))
  }
  out <- dplyr::bind_cols(
    tibble::tibble(Variable = c(display[match(rows, vars)], colnames(column_summaries))),
    tibble::new_tibble(row_summaries, nrow = length(rows) + k_summaries),
    tibble::as_tibble(body)
  )

  attr(out, "cortest") <- list(r = r, p = p)
  # The cells are already formatted
  attr(out, "no_format_columns") <- colnames(out)
  text <- correlation_text(x, vars, display, digits, column_formats)
  if (!is.null(text)) {
    text$n_rows <- nrow(out)
    attr(out, "apa7_text") <- text
  }
  attr(out, "apa_note") <- cor_note_record(
    sentences = c(
      x$sentences,
      tests_n_sentence(d$n_Obs),
      if (show_ci) mark_note_kind("abbreviations", "CI = confidence interval.")
    ),
    reached = reached,
    alpha = alpha,
    starred = starred,
    bolded = bold_significant,
    significance_note = significance_note
  )
  as_apa7_tbl(out)
}

#' Correlations of the variables in rows with those in columns
#'
#' They are computed with all of the variables, so that partial correlations
#' control for both sets, and the *p*-values are adjusted for the number of
#' correlations in the table.
#' @returns list with the `rows` and `columns`; `d`, a data frame with a row for
#'   each correlation (the first column of the table, then the second...); its
#'   column of correlations (`estimate`); the level of the intervals (`ci`);
#'   whether partial correlations have the wrong df (`uncorrected`); the
#'   `data`; and the `sentences` of the note
#' @keywords internal
#' @noRd
two_set_correlations <- function(data, columns, method, p_adjust, partial, ci, ..., call = rlang::caller_env()) {
  is_output <- inherits(data, "easycorrelation")
  all_names <- if (is_output) unique(c(data$Parameter1, data$Parameter2)) else colnames(data)
  if (!is.character(columns) || length(columns) == 0 || anyNA(columns)) {
    cli::cli_abort("{.arg columns} must be the names of variables in {.arg data}.", call = call)
  }
  columns <- unique(columns)
  unknown <- setdiff(columns, all_names)
  if (length(unknown) > 0) {
    cli::cli_abort(
      c(
        "{.arg data} has no variable{?s} named {.val {unknown}}, given in {.arg columns}.",
        i = "Its variables are {.val {all_names}}."
      ),
      call = call
    )
  }
  if (is_output) {
    x <- data
  } else {
    if ("adjust" %in% names(list(...))) {
      cli::cli_abort("Use {.arg p_adjust} instead of {.arg adjust}.", call = call)
    }
    if (!rlang::is_string(p_adjust) || !(p_adjust %in% stats::p.adjust.methods)) {
      cli::cli_abort("With {.arg columns}, {.arg p_adjust} must be one of {.or {.val {stats::p.adjust.methods}}}.", call = call)
    }
    x <- correlation_from_data(
      data,
      method = method,
      p_adjust = "none",
      partial = partial,
      ci = ci,
      ...,
      call = call
    )
  }
  estimate <- correlation_estimate(x, call = call)
  vars <- unique(c(x$Parameter1, x$Parameter2))
  not_numeric <- setdiff(columns, vars)
  if (length(not_numeric) > 0) {
    cli::cli_abort("{.val {not_numeric}} in {.arg columns} {?is/are} not numeric.", call = call)
  }
  # In the order of the data
  rows <- setdiff(intersect(c(all_names, vars), vars), columns)
  if (length(rows) == 0) {
    cli::cli_abort("{.arg columns} has every variable, so none are left for the rows.", call = call)
  }
  x <- partial_correlation_tests(x, vars, estimate, call = call)
  info <- attributes(x)
  d <- pairs_of_sets(as.data.frame(x), rows, columns, call = call)
  if (!is_output) {
    d$p <- stats::p.adjust(d$p, method = p_adjust)
    info$p_adjust <- p_adjust
  }
  two_set_list(d, rows, columns, estimate, info, data = tibble::as_tibble(info$data)[vars])
}

#' Read output of correlation::correlation(x, y)
#' @returns as `two_set_correlations()`
#' @keywords internal
#' @noRd
two_set_output <- function(x, columns, call = rlang::caller_env()) {
  if (!is.null(columns)) {
    cli::cli_abort(
      c(
        "{.arg columns} is not used with correlations between two sets of variables.",
        i = "The second set given to {.fn correlation::correlation} is in the columns."
      ),
      call = call
    )
  }
  estimate <- correlation_estimate(x, call = call)
  info <- attributes(x)
  if (isTRUE(info$partial)) {
    cli::cli_abort(
      c(
        "{.fn apa_cor} does not support partial correlations from {.code correlation(x, y)}.",
        i = "Give {.fn apa_cor} the data, with {.code partial = TRUE} and {.arg columns}."
      ),
      call = call
    )
  }
  rows <- unique(x$Parameter1)
  columns <- unique(x$Parameter2)
  # (correlation() renames a variable that is in both, e.g., to "wt.1")
  both <- union(intersect(rows, columns), intersect(colnames(info$data), colnames(info$data2)))
  if (length(both) > 0) {
    cli::cli_abort("A variable cannot be in both sets, but {.val {both}} {?is/are}.", call = call)
  }
  d <- pairs_of_sets(as.data.frame(x), rows, columns, call = call)
  data <- dplyr::bind_cols(
    tibble::as_tibble(info$data)[rows],
    tibble::as_tibble(info$data2)[columns]
  )
  two_set_list(d, rows, columns, estimate, info, data = data)
}

#' What cor_sets() needs, from the attributes of the correlations
#' @param info attributes of the output of correlation::correlation()
#' @keywords internal
#' @noRd
two_set_list <- function(d, rows, columns, estimate, info, data) {
  partial <- isTRUE(info$partial)
  list(
    rows = rows,
    columns = columns,
    d = d,
    estimate = estimate,
    ci = info$ci %||% 0.95,
    uncorrected = partial && !isTRUE(info$apa7_partial_df),
    data = data,
    sentences = correlation_note_sentences(
      method = info$method,
      method_label = unique(d$Method),
      partial = partial,
      p_adjust = info$p_adjust,
      alternative = info$additional_arguments$alternative
    )
  )
}

#' Rows of correlation output for each pair of a row and a column variable
#' @keywords internal
#' @noRd
pairs_of_sets <- function(d, rows, columns, call = rlang::caller_env()) {
  pairs <- expand.grid(row = rows, column = columns, stringsAsFactors = FALSE)
  at <- vapply(
    seq_len(nrow(pairs)),
    \(k) {
      i <- pairs$row[k]
      j <- pairs$column[k]
      which(d$Parameter1 == i & d$Parameter2 == j | d$Parameter1 == j & d$Parameter2 == i)[1]
    },
    integer(1)
  )
  if (anyNA(at)) {
    missing <- pairs[which(is.na(at))[1], ]
    cli::cli_abort("{.arg data} has no correlation of {.val {missing$row}} and {.val {missing$column}}.", call = call)
  }
  out <- d[at, , drop = FALSE]
  out$Parameter1 <- pairs$row
  out$Parameter2 <- pairs$column
  rownames(out) <- NULL
  out
}

#' Sample size of the correlations (or of other tests), or its range
#' @param what what each sample size is for
#' @keywords internal
#' @noRd
tests_n_sentence <- function(n, what = "correlation") {
  if (length(n) == 0) {
    return(NULL)
  }
  sentence <- if (length(unique(n)) == 1) {
    n_sentence(n[1])
  } else {
    paste0("*n* = ", sample_n(list(n = n)), " for each ", what, ".")
  }
  mark_note_kind("n", sentence)
}

#' Align a column of numbers that may also have text (e.g., a range)
#' @keywords internal
#' @noRd
align_with_text <- function(x) {
  is_number <- grepl("^(\\*\\*)?[-\u2212]?[0-9,]*[.]?[0-9]+(\\*\\*|\\^.*\\^)?$", x)
  if (any(is_number)) {
    x[is_number] <- realign_values(x[is_number])
  }
  x
}
