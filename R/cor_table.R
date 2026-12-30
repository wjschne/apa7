# Steps shared by the kinds of apa_cor() tables ----
#
# apa_cor() makes a table of one sample, cor_samples() of two samples (or more,
# with stack_samples()), and cor_levels() of two levels. Each reads its correlations with
# correlation_source() and gives a matrix of them, which may differ above and
# below the diagonal, to correlation_table().

#' Correlations of one sample, with what the table and its note need
#'
#' @param data data frame, or output of correlation::correlation()
#' @param ... other arguments of correlation::correlation()
#' @returns list with the matrices `r` and `p`, the `data` that the
#'   correlations are from (`NULL` if not known), the `names` of the variables
#'   and how they are shown (`display`), the summary columns (`summaries`, a
#'   tibble with no columns if there are none), the `sentences` of the note,
#'   and the record for apa_text() (`text`)
#' @keywords internal
#' @noRd
correlation_source <- function(
  data,
  method,
  p_adjust,
  partial,
  summary_functions,
  digits,
  column_formats,
  labels,
  format_variable_names,
  ...,
  call = rlang::caller_env()
) {
  # Correlations are computed by correlation::correlation(), here or by the
  # user beforehand
  if (!inherits(data, "easycorrelation")) {
    data <- correlation_from_data(
      data,
      method = method,
      p_adjust = p_adjust,
      partial = partial,
      ..., call = call
    )
  }
  parts <- correlation_parts(data, call = call)
  # Names shown in the table: labels (FMT-9), or code-like names
  # reformatted (FMT-8)
  display <- correlation_display_names(
    data,
    parts$vars,
    labels = resolve_labels(labels, column_formats, data = parts$data, call = call),
    format = format_variable_names,
    formatter = column_formats$Variable@formatter
  )
  list(
    r = parts$ct$r,
    p = parts$ct$p,
    data = parts$data,
    names = parts$vars,
    display = display,
    # (Without the data, there is nothing to summarize)
    summaries = if (is.null(parts$data)) {
      tibble::new_tibble(list(), nrow = length(display))
    } else {
      variable_summaries(parts$data, summary_functions, digits, column_formats, call = call)
    },
    sentences = parts$sentences,
    n = parts$n,
    text = correlation_text(parts$pairs, parts$vars, display, digits, column_formats)
  )
}

#' Summary columns of the variables, formatted
#' @param data data frame, or list of variables
#' @returns tibble with a row for each variable, and no columns if there are no
#'   `summary_functions`
#' @keywords internal
#' @noRd
variable_summaries <- function(data, summary_functions, digits, column_formats, call = rlang::caller_env()) {
  if (length(summary_functions) == 0 || all(is.na(summary_functions))) {
    return(tibble::new_tibble(list(), nrow = length(data)))
  }
  summary_functions <- resolve_summary_functions(summary_functions, call = call)
  # (Not purrr::map(), which wraps errors, CODE-2)
  columns <- lapply(summary_functions, \(fn) {
    values <- lapply(data, \(x) summary_value(apply_summary(fn, x), digits, call = call))
    values <- unlist(values, use.names = FALSE)
    # Padded to line up on the decimal point
    if (is.double(values)) align_chr(values, accuracy = .1^digits, format_integers = TRUE) else values
  })
  # Headers (e.g., *M*) and the formats of whole numbers
  out <- apa_format_columns(tibble::as_tibble(columns), column_formats = column_formats)
  tibble::new_tibble(as.list(out), nrow = length(data))
}

#' Put the correlations of two sources in one matrix
#' @param sources list of two outputs of correlation_source(), of the same
#'   variables, maybe in a different order
#' @returns list of matrices `r` and `p`, with the first source below the
#'   diagonal and the second above it
#' @keywords internal
#' @noRd
combine_triangles <- function(sources) {
  vars <- sources[[1]]$names
  above <- upper.tri(sources[[1]]$r)
  lapply(c(r = "r", p = "p"), \(k) {
    out <- sources[[1]][[k]]
    out[above] <- sources[[2]][[k]][vars, vars][above]
    out
  })
}

#' Correlation table from a matrix of correlations
#'
#' @param r,p matrices of correlations and *p*-values. Correlations that
#'   cannot be computed are `NA`, and are blank in the table.
#' @param display names of the variables, as shown
#' @param summaries tibble of formatted columns to show before the correlations
#' @param star_names names of the columns of stars
#' @param cortest,text attributes of the table
#' @param sentences first sentences of the note
#' @param both_triangles show the correlations above the diagonal?
#' @param reliability numbers to show on the diagonal (`NA` for a dash)
#' @param pad without star columns, line up the correlations on the decimal?
#' @keywords internal
#' @noRd
correlation_table <- function(
  r,
  p,
  display,
  summaries,
  star_names,
  cortest,
  text,
  sentences,
  alpha,
  digits,
  bold_significant,
  star_significant,
  significance_note,
  keep_empty_star_columns,
  both_triangles = TRUE,
  reliability = rep(NA_real_, length(display)),
  pad = TRUE
) {
  k <- length(display)
  numbers <- as.character(seq_len(k))
  starred <- star_significant && !bold_significant
  # How many of the levels of alpha each correlation reaches
  reached <- alpha_reached(p, alpha)
  diag(reached) <- 0
  if (!both_triangles) {
    reached[upper.tri(reached)] <- 0
  }

  bold <- if (bold_significant) ifelse(!is.na(p) & p <= alpha[1], "**", "") else ""
  cells <- signs::signs(c(r), accuracy = .1^digits, trim_leading_zeros = TRUE)
  cells <- matrix(paste0(bold, cells, bold), nrow = k, dimnames = list(NULL, numbers))
  cells[is.na(r)] <- ""
  if (!both_triangles) {
    cells[upper.tri(cells)] <- NA
  }
  # The closing parenthesis goes in the star column (if there is one), so that
  # reliabilities line up with the correlations below them
  has_reliability <- !is.na(reliability)
  diag(cells) <- ifelse(
    has_reliability,
    paste0(
      "(",
      signs::signs(reliability, accuracy = .1^digits, trim_leading_zeros = TRUE),
      if (!starred) ")"
    ),
    "\u2014"
  )

  if (starred) {
    stars <- ifelse(reached > 0, paste0("^", strrep("\\*", reached), "^"), "")
    stars <- matrix(stars, nrow = k, dimnames = list(NULL, star_names))
    diag(stars)[has_reliability] <- ")"
    # Each column of correlations is followed by its stars
    columns <- cbind(cells, stars)[, c(rbind(seq_len(k), k + seq_len(k))), drop = FALSE]
    if (!keep_empty_star_columns) {
      columns <- columns[, !(colnames(columns) %in% star_names[colSums(stars != "") == 0]), drop = FALSE]
    }
  } else {
    # Without star columns, the values are padded to line up on the decimal
    columns <- if (pad) pad_correlations(cells) else cells
  }

  out <- dplyr::bind_cols(
    tibble::tibble(apa7listcolumn = paste0(seq_len(k), ".\u2009"), Variable = display),
    summaries,
    tibble::as_tibble(columns)
  )
  attr(out, "cortest") <- cortest
  # The cells are already formatted
  attr(out, "no_format_columns") <- if (both_triangles) colnames(out) else "Variable"
  # apa_flextable() lays out the table with cor_layout()
  attr(out, "apa7_cor_layout") <- list(starred = starred, number_chars = max(nchar(out$apa7listcolumn)))
  attr(out, "apa_note") <- cor_note_record(
    sentences = sentences,
    reached = reached,
    alpha = alpha,
    starred = starred,
    bolded = bold_significant,
    significance_note = significance_note
  )
  attr(out, "apa7_text") <- text
  as_apa7_tbl(out)
}

#' How many of the levels of alpha each *p*-value reaches
#' @param p matrix of *p*-values (`NA` reaches none)
#' @keywords internal
#' @noRd
alpha_reached <- function(p, alpha) {
  p[is.na(p)] <- 1
  matrix(rowSums(outer(c(p), alpha, "<=")), nrow = nrow(p))
}

#' Note record of an apa_cor() table
#' @param reached output of alpha_reached(), for the correlations shown
#' @param starred,bolded are significant correlations starred or bolded?
#' @keywords internal
#' @noRd
cor_note_record <- function(sentences, reached, alpha, starred, bolded, significance_note) {
  any_significant <- any(reached > 0)
  note_record(
    "cor",
    sentences = sentences,
    show_significance = significance_note && (bolded || starred) && any_significant,
    bolded = bolded,
    cutoff = sub("^0", "", formatC(alpha[1], digits = 2, format = "fg")),
    star_note = if (starred && any_significant) {
      paste0(cor_star_notes(alpha)[sort(unique(reached[reached > 0]))], collapse = ". ")
    }
  )
}
