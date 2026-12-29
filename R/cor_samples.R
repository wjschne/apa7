# Correlations of two samples, one in each triangle, or of more ----

#' Is `data` a list of samples (and not a data frame, or a list of variables)?
#' @keywords internal
#' @noRd
is_sample_list <- function(data) {
  is.list(data) && !is.object(data) && length(data) > 0 &&
    any(vapply(data, \(d) is.data.frame(d) || is.matrix(d), logical(1)))
}

#' Correlation table of two or more samples
#'
#' Of two samples, the first is below the diagonal, and the second above it,
#' with the summary columns of each under its name. More than two each have a
#' matrix of their own (`stack_samples()`).
#' @param samples named list of data frames, or outputs of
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
  if (length(samples) < 2 || !all(vapply(samples, \(d) is.data.frame(d) || is.matrix(d), logical(1)))) {
    cli::cli_abort(
      c(
        "A list given to {.fn apa_cor} must have two or more data frames (or outputs of {.fn correlation::correlation}).",
        i = "Of two, the first is below the diagonal, and the second above it. More than two each have a matrix of their own."
      ),
      call = call
    )
  }
  labels <- study_labels(samples, what = "Sample", call = call)

  stop_different_variables(lapply(samples, sample_variables), labels, call = call)
  # (Not purrr::map(), which wraps errors, CODE-2)
  sources <- lapply(unname(samples), correlation_source, digits = digits, ..., call = call)
  # (Again, because correlation() leaves out variables that are not numeric)
  stop_different_variables(lapply(sources, \(x) x$names), labels, call = call)
  if (length(sources) > 2) {
    return(stack_samples(
      sources,
      labels,
      alpha = alpha,
      digits = digits,
      bold_significant = bold_significant,
      star_significant = star_significant,
      significance_note = significance_note,
      keep_empty_star_columns = keep_empty_star_columns,
      ...,
      call = call
    ))
  }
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

#' Correlation table of three or more samples, each with a matrix of its own
#' under a heading with its name and sample size
#' @param sources list of outputs of correlation_source()
#' @param samples names of the samples
#' @param summary_functions,column_formats arguments of variable_summaries()
#' @param ... other arguments of correlation_source(), which are not needed here
#' @keywords internal
#' @noRd
stack_samples <- function(
  sources,
  samples,
  alpha,
  digits,
  bold_significant,
  star_significant,
  significance_note,
  keep_empty_star_columns,
  summary_functions,
  column_formats,
  ...,
  call = rlang::caller_env()
) {
  vars <- sources[[1]]$names
  k <- length(vars)
  # The variables have the order of the first sample
  positions <- lapply(sources, \(x) match(vars, x$names))
  star_names <- paste0(seq_len(k), "apa7starcolumn")
  tables <- purrr::map2(sources, positions, \(x, i) {
    correlation_table(
      x$r[i, i, drop = FALSE],
      x$p[i, i, drop = FALSE],
      display = sources[[1]]$display,
      summaries = NULL,
      star_names = star_names,
      cortest = NULL,
      text = NULL,
      sentences = NULL,
      alpha = alpha,
      digits = digits,
      bold_significant = bold_significant,
      star_significant = star_significant,
      significance_note = significance_note,
      keep_empty_star_columns = TRUE,
      both_triangles = FALSE,
      pad = FALSE
    )
  })
  out <- dplyr::bind_rows(lapply(tables, \(x) tibble::new_tibble(as.list(x), nrow = k)))
  starred <- star_significant && !bold_significant
  if (starred && !keep_empty_star_columns) {
    empty <- vapply(out[star_names], \(x) all(is.na(x) | x == ""), logical(1))
    out <- out[setdiff(colnames(out), star_names[empty])]
  }
  if (!starred) {
    numbers <- as.character(seq_len(k))
    out[numbers] <- tibble::as_tibble(pad_correlations(as.matrix(out[numbers])))
  }

  # The summaries of every sample are formatted together, so that they line up.
  # (Without the data of a sample, there is nothing to summarize)
  known <- !vapply(sources, \(x) is.null(x$data), logical(1))
  if (any(known)) {
    data <- purrr::map2(sources[known], positions[known], \(x, i) as.list(x$data)[i])
    summaries <- variable_summaries(
      unlist(data, recursive = FALSE), summary_functions, digits, column_formats, call = call
    )
    row <- match(seq_len(nrow(out)), which(rep(known, each = k)))
    out <- dplyr::bind_cols(out[1:2], summaries[row, ], out[-(1:2)])
  }

  # A heading above each matrix
  n <- vapply(sources, \(x) sample_n(x$text), character(1))
  headings <- paste0("**", samples, "**", ifelse(n == "", "", paste0(" (*n* = ", n, ")")))
  heading_rows <- (seq_along(sources) - 1) * (k + 1) + 1
  out <- out[unlist(lapply(seq_along(sources), \(i) c(NA, (i - 1) * k + seq_len(k)))), ]
  out$apa7listcolumn[heading_rows] <- headings
  out$Variable[heading_rows] <- ""

  # What kind of correlations: once, if it is true of every sample
  sentences <- lapply(sources, \(x) x$sentences)
  same_kind <- all(vapply(sentences, identical, logical(1), sentences[[1]]))
  reached <- lapply(sources, \(x) {
    each <- alpha_reached(x$p, alpha)
    diag(each) <- 0
    each
  })
  attr(out, "cortest") <- stats::setNames(lapply(sources, \(x) x[c("r", "p")]), samples)
  attr(out, "no_format_columns") <- colnames(out)
  attr(out, "apa7_cor_layout") <- list(
    starred = starred,
    number_chars = nchar(paste0(k, ".\u2009")),
    heading_rows = heading_rows,
    headings = headings
  )
  attr(out, "apa_note") <- cor_note_record(
    sentences = if (same_kind) sentences[[1]] else sentences_by_sample(sentences, samples),
    reached = do.call(rbind, reached),
    alpha = alpha,
    starred = starred,
    bolded = bold_significant,
    significance_note = significance_note
  )
  attr(out, "apa7_text") <- text_parts(samples, lapply(sources, \(x) x$text), nrow(out))
  as_apa7_tbl(out)
}

#' Sentences about each sample, after its name
#' @param sentences list with the sentences of each sample
#' @keywords internal
#' @noRd
sentences_by_sample <- function(sentences, labels) {
  unlist(purrr::map2(sentences, labels, \(s, label) if (length(s) > 0) paste0(label, ": ", s)))
}

#' Names of the variables of a sample
#' @keywords internal
#' @noRd
sample_variables <- function(d) {
  if (inherits(d, "easycorrelation")) unique(c(d$Parameter1, d$Parameter2)) else colnames(d)
}

#' Stop unless the samples have the same variables
#' @keywords internal
#' @noRd
stop_different_variables <- function(variables, labels, call = rlang::caller_env()) {
  same <- vapply(variables, setequal, logical(1), variables[[1]])
  if (all(same)) {
    return(invisible(NULL))
  }
  # The first sample, and the first that differs from it
  two <- c(1, which(!same)[1])
  only <- list(setdiff(variables[[1]], variables[[two[2]]]), setdiff(variables[[two[2]]], variables[[1]]))
  has <- lengths(only) > 0
  sentences <- vapply(1:2, \(i) {
    label <- labels[two[i]]
    other <- labels[two[3 - i]]
    if (length(variables) == 2) {
      cli::format_inline("Only {.val {label}} has {.val {only[[i]]}}.")
    } else {
      cli::format_inline("{.val {label}} has {.val {only[[i]]}}, and {.val {other}} does not.")
    }
  }, character(1))[has]
  cli::cli_abort(
    c(
      "The samples must have the same variables.",
      stats::setNames(gsub("([{}])", "\\1\\1", sentences), rep("x", length(sentences)))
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
      sentences_by_sample(sentences, labels)
    }
  )
}
