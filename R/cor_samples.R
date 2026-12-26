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
#' Each sample has its own `apa_cor()` table. The cells of the second one's
#' lower triangle, already formatted, are mirrored above the diagonal of the
#' first.
#' @param samples named list of two data frames, or outputs of
#'   correlation::correlation()
#' @param ... arguments of apa_cor()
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
  tables <- lapply(samples, \(d) {
    apa_cor(
      d,
      alpha = alpha,
      digits = digits,
      bold_significant = bold_significant,
      star_significant = star_significant,
      significance_note = significance_note,
      keep_empty_star_columns = TRUE,
      ...
    )
  })
  tests <- lapply(tables, attr, which = "cortest", exact = TRUE)
  variables <- lapply(tests, \(x) colnames(x$r))
  # (Again, because correlation() leaves out variables that are not numeric)
  stop_different_variables(variables, labels, call = call)
  k <- length(variables[[1]])
  numbers <- as.character(seq_len(k))

  # Cells and stars, with the second sample above the diagonal
  starred <- star_significant && !bold_significant
  position <- match(variables[[1]], variables[[2]])
  mirrored <- function(cells) {
    cells <- lapply(cells, \(x) unname(as.matrix(x)))
    out <- cells[[1]]
    for (i in seq_len(k - 1)) {
      for (j in (i + 1):k) {
        at <- position[c(i, j)]
        out[i, j] <- cells[[2]][max(at), min(at)]
      }
    }
    out
  }
  R <- mirrored(lapply(tables, \(d) d[numbers]))
  if (!starred) {
    # Padded again, because the cells changed columns
    R[] <- gsub("[\u2002-\u200a]|&numsp;", "", R)
    R <- pad_correlations(R)
  }
  colnames(R) <- numbers
  d_R <- tibble::as_tibble(R)
  stars <- character(0)
  if (starred) {
    star_columns <- \(d) d[endsWith(colnames(d), "apa7starcolumn")]
    S <- mirrored(lapply(tables, star_columns))
    # (Named by number, because the names of variables can have underscores,
    # TAB-1)
    colnames(S) <- paste0(numbers, "apa7starcolumn")
    stars <- c(S)
    keep <- keep_empty_star_columns | colSums(S != "") > 0
    d_R <- dplyr::bind_cols(d_R, tibble::as_tibble(S))
    d_R <- d_R[c(rbind(numbers, colnames(S)))]
    d_R <- d_R[!(colnames(d_R) %in% colnames(S)[!keep])]
  }

  # The summary columns of each sample, under its name
  summaries <- purrr::map2(tables, labels, \(d, label) {
    columns <- setdiff(
      colnames(d),
      c("apa7listcolumn", "Variable", numbers, colnames(d)[endsWith(colnames(d), "apa7starcolumn")])
    )
    out <- tibble::as_tibble(d)[columns]
    # (Underscores in the name would make more spanners, TAB-1)
    if (length(columns) > 0) {
      colnames(out) <- paste0(gsub("_", " ", label, fixed = TRUE), "_", columns)
    }
    out
  })
  summaries[[2]] <- summaries[[2]][position, ]
  out <- dplyr::bind_cols(
    tibble::as_tibble(tables[[1]])[c("apa7listcolumn", "Variable")],
    summaries[[1]],
    summaries[[2]],
    d_R
  )

  attr(out, "cortest") <- stats::setNames(tests, labels)
  attr(out, "no_format_columns") <- colnames(out)
  attr(out, "apa7_cor_layout") <- attr(tables[[1]], "apa7_cor_layout", exact = TRUE)
  attr(out, "apa_note") <- cor_samples_note_record(
    lapply(tables, attr, which = "apa_note", exact = TRUE),
    labels,
    n = vapply(tables, \(d) sample_n(attr(d, "apa7_text", exact = TRUE)), character(1)),
    star_notes = cor_star_notes(alpha)[sort(unique(stringr::str_count(stars, "\\*")))]
  )
  text <- text_parts(labels, lapply(tables, attr, which = "apa7_text", exact = TRUE), nrow(out))
  attr(out, "apa7_text") <- text
  as_apa7_tbl(out)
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

#' Note record of a table of two samples
#' @param records note records of the two tables
#' @param n sample size of each, as text (`""` if not known)
#' @param star_notes what the stars in the table mean
#' @keywords internal
#' @noRd
cor_samples_note_record <- function(records, labels, n, star_notes) {
  sizes <- ifelse(n == "", "", paste0(" (*n* = ", n, ")"))
  # What kind of correlations: once, if it is true of both
  sentences <- lapply(records, \(r) r$sentences)
  same_kind <- identical(sentences[[1]], sentences[[2]])
  # ("Correlations for Men", but "Partial correlations")
  who <- if (same_kind) c("Correlations for ", "correlations for ") else c("", "")
  what <- if (same_kind) "" else " correlations"
  sentences <- if (same_kind) {
    sentences[[1]]
  } else {
    unlist(purrr::map2(sentences, labels, \(s, label) if (length(s) > 0) paste0(label, ": ", s)))
  }
  bolded <- isTRUE(records[[1]]$bolded)
  shown <- any(vapply(records, \(r) isTRUE(r$show_significance), logical(1)))
  note_record(
    "cor",
    sentences = c(
      paste0(
        who[1], labels[1], what, sizes[1], " are below the diagonal, and ",
        who[2], labels[2], what, sizes[2], " are above it."
      ),
      sentences
    ),
    show_significance = shown,
    bolded = bolded,
    cutoff = records[[1]]$cutoff,
    star_note = if (!bolded && length(star_notes) > 0) paste0(star_notes, collapse = ". ")
  )
}
