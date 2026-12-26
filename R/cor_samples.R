# Correlations of two samples, one in each triangle ----

#' Is `data` a list of samples (and not a data frame, or a list of variables)?
#' @keywords internal
#' @noRd
is_sample_list <- function(data) {
  is.list(data) && !is.object(data) && length(data) > 0 &&
    any(vapply(data, \(d) is.data.frame(d) || is.matrix(d), logical(1)))
}

#' Correlation table of two samples
#'
#' The first is below the diagonal, and the second above it, with the summary
#' columns of each under its name.
#' @param samples named list of two data frames, or outputs of
#'   correlation::correlation()
#' @param ... arguments of correlation_source()
#' @keywords internal
#' @noRd
cor_samples <- function(
  samples,
  alpha,
  digits,
  bold_significant,
  star_significant,
  significance_note,
  keep_empty_star_columns,
  ...,
  call = rlang::caller_env()
) {
  if (length(samples) != 2 || !all(vapply(samples, \(d) is.data.frame(d) || is.matrix(d), logical(1)))) {
    cli::cli_abort(
      c(
        "A list given to {.fn apa_cor} must have two data frames (or outputs of {.fn correlation::correlation}).",
        i = "The first is shown below the diagonal, and the second above it."
      ),
      call = call
    )
  }
  labels <- names(samples) %||% c("", "")
  unnamed <- is.na(labels) | labels == ""
  labels[unnamed] <- paste("Sample", 1:2)[unnamed]
  if (labels[1] == labels[2]) {
    cli::cli_abort("The two samples need different names.", call = call)
  }

  stop_different_variables(lapply(samples, sample_variables), labels, call = call)
  # (Not purrr::map(), which wraps errors, CODE-2)
  sources <- lapply(unname(samples), correlation_source, digits = digits, ..., call = call)
  # (Again, because correlation() leaves out variables that are not numeric)
  stop_different_variables(lapply(sources, \(x) x$names), labels, call = call)
  position <- match(sources[[1]]$names, sources[[2]]$names)
  summaries <- list(sources[[1]]$summaries, sources[[2]]$summaries[position, ])
  summaries <- purrr::map2(summaries, labels, \(d, label) {
    # (Underscores in the name would make more spanners, TAB-1)
    stats::setNames(d, if (ncol(d) > 0) paste0(gsub("_", " ", label, fixed = TRUE), "_", colnames(d)))
  })
  combined <- combine_triangles(sources)
  correlation_table(
    combined$r,
    combined$p,
    display = sources[[1]]$display,
    summaries = dplyr::bind_cols(summaries),
    # (Named by number, because the names of variables can have underscores,
    # TAB-1)
    star_names = paste0(seq_along(position), "apa7starcolumn"),
    cortest = stats::setNames(lapply(sources, \(x) x[c("r", "p")]), labels),
    text = text_parts(labels, lapply(sources, \(x) x$text), length(position)),
    sentences = cor_samples_sentences(sources, labels),
    alpha = alpha,
    digits = digits,
    bold_significant = bold_significant,
    star_significant = star_significant,
    significance_note = significance_note,
    keep_empty_star_columns = keep_empty_star_columns
  )
}

#' Names of the variables of a sample
#' @keywords internal
#' @noRd
sample_variables <- function(d) {
  if (inherits(d, "easycorrelation")) unique(c(d$Parameter1, d$Parameter2)) else colnames(d)
}

#' Stop unless two samples have the same variables
#' @keywords internal
#' @noRd
stop_different_variables <- function(variables, labels, call = rlang::caller_env()) {
  only <- list(setdiff(variables[[1]], variables[[2]]), setdiff(variables[[2]], variables[[1]]))
  if (all(lengths(only) == 0)) {
    return(invisible(NULL))
  }
  has <- lengths(only) > 0
  cli::cli_abort(
    c(
      "The two samples must have the same variables.",
      if (has[1]) c(x = "Only {.val {labels[1]}} has {.val {only[[1]]}}."),
      if (has[2]) c(x = "Only {.val {labels[2]}} has {.val {only[[2]]}}.")
    ),
    call = call
  )
}

#' Sample size of the correlations of a sample, or its range
#' @param text its record for apa_text()
#' @keywords internal
#' @noRd
sample_n <- function(text) {
  if (is.null(text$n)) {
    return("")
  }
  n <- range(text$n)
  paste(format(unique(n), big.mark = ",", trim = TRUE), collapse = "\u2013")
}

#' First sentences of the note of a table of two samples
#' @param sources list of two outputs of correlation_source()
#' @keywords internal
#' @noRd
cor_samples_sentences <- function(sources, labels) {
  n <- vapply(sources, \(x) sample_n(x$text), character(1))
  sizes <- ifelse(n == "", "", paste0(" (*n* = ", n, ")"))
  # What kind of correlations: once, if it is true of both
  sentences <- lapply(sources, \(x) x$sentences)
  same_kind <- identical(sentences[[1]], sentences[[2]])
  # ("Correlations for Men", but "Partial correlations")
  who <- if (same_kind) c("Correlations for ", "correlations for ") else c("", "")
  what <- if (same_kind) "" else " correlations"
  c(
    paste0(
      who[1], labels[1], what, sizes[1], " are below the diagonal, and ",
      who[2], labels[2], what, sizes[2], " are above it."
    ),
    if (same_kind) {
      sentences[[1]]
    } else {
      unlist(purrr::map2(sentences, labels, \(s, label) if (length(s) > 0) paste0(label, ": ", s)))
    }
  )
}
