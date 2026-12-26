# Correlations within and between groups ----

#' Correlation table of two levels: within groups below the diagonal, and
#' between groups above it
#'
#' Each level is given to `cor_samples()` as output of
#' correlation::correlation() would be, and the summary columns and the first
#' sentence of the note are added here.
#' @param by name of the grouping variable
#' @param ... other arguments of apa_cor()
#' @keywords internal
#' @noRd
cor_levels <- function(
  data,
  by,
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
  keep_empty_star_columns,
  ci = 0.95,
  ...,
  call = rlang::caller_env()
) {
  if (is_sample_list(data) || inherits(data, "easycorrelation")) {
    cli::cli_abort("With {.arg by}, {.arg data} must be one data frame.", call = call)
  }
  if (!identical(tolower(method), "pearson") || !isFALSE(partial)) {
    cli::cli_abort("With {.arg by}, only Pearson correlations are available, without {.arg partial}.", call = call)
  }
  if (...length() > 0) {
    extra <- names(list(...)) %||% "..."
    cli::cli_abort("With {.arg by}, {.fn apa_cor} does not use {.arg {extra}}.", call = call)
  }
  data <- as.data.frame(dplyr::ungroup(tibble::as_tibble(data)))
  if (!rlang::is_string(by) || !(by %in% colnames(data))) {
    cli::cli_abort("{.arg by} must be the name of a variable in {.arg data}.", call = call)
  }
  group <- data[[by]]
  resolved <- resolve_labels(labels, column_formats, data = data)
  data <- data[setdiff(colnames(data), by)]
  is_logical <- vapply(data, is.logical, logical(1))
  data[is_logical] <- lapply(data[is_logical], as.numeric)
  data <- data[vapply(data, is.numeric, logical(1))]
  if (ncol(data) < 2) {
    cli::cli_abort("{.arg data} needs at least two numeric variables to correlate, besides {.arg by}.", call = call)
  }
  if (anyNA(group)) {
    cli::cli_warn("{sum(is.na(group))} row{?s} without a value of {.val {by}} {?was/were} left out.", call = call)
    data <- data[!is.na(group), , drop = FALSE]
    group <- group[!is.na(group)]
  }
  group <- factor(as.character(group))
  if (nlevels(group) < 3) {
    cli::cli_abort("Correlations between groups need at least three groups, but {.val {by}} has {nlevels(group)}.", call = call)
  }
  if (nlevels(group) == length(group)) {
    cli::cli_abort("Correlations within groups need groups of more than one case, but every value of {.val {by}} is different.", call = call)
  }

  means <- as.data.frame(lapply(data, group_means, group = group), optional = TRUE)
  levels <- lapply(c(Within = TRUE, Between = FALSE), \(within) {
    level_correlations(data, group, means, within = within, p_adjust = p_adjust, ci = ci)
  })
  out <- cor_samples(
    levels,
    alpha = alpha,
    digits = digits,
    bold_significant = bold_significant,
    star_significant = star_significant,
    significance_note = significance_note,
    keep_empty_star_columns = keep_empty_star_columns,
    summary_functions = NULL,
    column_formats = column_formats,
    labels = labels,
    format_variable_names = format_variable_names,
    call = call
  )

  summaries <- level_summaries(data, group, means, summary_functions, digits, column_formats, call = call)
  if (length(summaries) > 0) {
    kept <- attributes(out)
    at <- match("Variable", colnames(out))
    out <- dplyr::bind_cols(tibble::as_tibble(out)[seq_len(at)], summaries, tibble::as_tibble(out)[-seq_len(at)])
    for (name in setdiff(names(kept), c("names", "row.names", "class"))) {
      attr(out, name) <- kept[[name]]
    }
    attr(out, "no_format_columns") <- colnames(out)
    out <- as_apa7_tbl(out)
  }

  # The note
  n <- vapply(attr(out, "apa7_text", exact = TRUE)$parts, sample_n, character(1))
  record <- attr(out, "apa_note", exact = TRUE)
  blank <- vapply(levels, \(x) anyNA(x$r), logical(1))
  record$sentences <- c(
    paste0(
      "Correlations within groups (*n* = ", n[1], ") are below the diagonal, and correlations between groups (of the group means, *n* = ",
      n[2], " groups) are above it. Groups are defined by ",
      display_names(by, resolved, format = format_variable_names, formatter = column_formats$Variable@formatter), "."
    ),
    if (any(blank)) {
      paste0("Correlations are blank for variables that do not vary ", or_list(c("within", "between")[blank]), " groups.")
    },
    # (Without the first sentence of cor_samples(), of the samples)
    record$sentences[-1],
    if (length(summaries) > 0) paste0(icc_header(column_formats), " = intraclass correlation.")
  )
  attr(out, "apa_note") <- record
  out
}

#' Mean of each group (NA if all of its values are missing)
#' @keywords internal
#' @noRd
group_means <- function(x, group) {
  out <- as.vector(tapply(x, group, mean, na.rm = TRUE))
  ifelse(is.nan(out), NA_real_, out)
}

#' Does a variable vary, apart from rounding error?
#' @param scale size of the values
#' @keywords internal
#' @noRd
varies <- function(x, scale) {
  s <- stats::sd(x, na.rm = TRUE)
  !is.na(s) && s > 1e-10 * max(scale, .Machine$double.xmin)
}

#' Correlations of one level, like the output of correlation::correlation()
#'
#' Each pair uses the cases that have both variables. Within groups, their
#' deviations are from the group means of these cases, and each group costs a
#' degree of freedom.
#' @param within within groups, or between them (of the group means)?
#' @keywords internal
#' @noRd
level_correlations <- function(data, group, means, within, p_adjust, ci) {
  pairs <- utils::combn(colnames(data), 2)
  rows <- lapply(seq_len(ncol(pairs)), \(k) {
    v <- pairs[, k]
    d <- if (within) data[v] else means[v]
    complete <- stats::complete.cases(d)
    d <- d[complete, , drop = FALSE]
    # (Of the cases, because the means of a centered variable are only
    # rounding error)
    scale <- vapply(data[v], \(x) max(abs(x), 0, na.rm = TRUE), numeric(1))
    n <- nrow(d)
    if (within) {
      g <- droplevels(group[complete])
      d[] <- lapply(d, \(x) x - stats::ave(x, g))
      df <- n - nlevels(g) - 1
    } else {
      df <- n - 2
    }
    r <- if (df > 0 && varies(d[[1]], scale[1]) && varies(d[[2]], scale[2])) stats::cor(d[[1]], d[[2]]) else NA_real_
    t <- r * sqrt(df / (1 - r^2))
    margin <- if (df > 1) stats::qnorm((1 + ci) / 2) / sqrt(df - 1) else NA_real_
    data.frame(
      Parameter1 = v[1], Parameter2 = v[2], r = r, CI = ci,
      CI_low = tanh(atanh(r) - margin), CI_high = tanh(atanh(r) + margin),
      t = t, df_error = df, p = 2 * stats::pt(-abs(t), df),
      Method = "Pearson correlation", n_Obs = n
    )
  })
  out <- do.call(rbind, rows)
  out$p <- stats::p.adjust(out$p, method = p_adjust)
  # (Only for the labels of the variables)
  attr(out, "data") <- data
  attr(out, "coefficient_name") <- "r"
  attr(out, "ci") <- ci
  attr(out, "method") <- "pearson"
  attr(out, "partial") <- FALSE
  attr(out, "p_adjust") <- p_adjust
  class(out) <- c("easycorrelation", "data.frame")
  out
}

#' Summary columns of a table of two levels
#' @returns tibble of formatted columns, or `NULL`
#' @keywords internal
#' @noRd
level_summaries <- function(data, group, means, summary_functions, digits, column_formats, call = rlang::caller_env()) {
  if (length(summary_functions) == 0 || all(is.na(summary_functions))) {
    return(NULL)
  }
  summary_functions <- resolve_summary_functions(summary_functions, call = call)
  format_values <- \(x) if (is.numeric(x)) align_chr(x, accuracy = .1^digits, format_integers = TRUE) else x
  out <- list()
  for (name in names(summary_functions)) {
    if (name == "SD") {
      out[["*SD*~within~"]] <- format_values(vapply(data, sd_within, numeric(1), group = group))
      out[["*SD*~between~"]] <- format_values(vapply(means, stats::sd, numeric(1), na.rm = TRUE))
      next
    }
    values <- lapply(data, \(x) summary_value(apply_summary(summary_functions[[name]], x), digits, call = call))
    header <- if (is.null(column_formats[[name]])) name else column_formats[[name]]@header
    values <- unlist(values, use.names = FALSE)
    out[[header]] <- if (is.integer(values)) format(values, big.mark = ",") else format_values(values)
  }
  out[[icc_header(column_formats)]] <- align_chr(
    vapply(data, intercept_icc, numeric(1), group = group, call = call),
    accuracy = .1^digits, trim_leading_zeros = TRUE, format_integers = TRUE
  )
  tibble::as_tibble(lapply(out, unname))
}

#' Header of the intraclass correlations
#' @keywords internal
#' @noRd
icc_header <- function(column_formats) {
  if (is.null(column_formats$ICC)) "ICC" else column_formats$ICC@header
}

#' Pooled standard deviation within groups
#' @keywords internal
#' @noRd
sd_within <- function(x, group) {
  keep <- !is.na(x)
  g <- droplevels(group[keep])
  x <- x[keep] - stats::ave(x[keep], g)
  sqrt(sum(x^2) / (length(x) - nlevels(g)))
}

#' Intraclass correlation from a model with random intercepts
#' @keywords internal
#' @noRd
intercept_icc <- function(x, group, call = rlang::caller_env()) {
  rlang::check_installed("lme4", reason = "for intraclass correlations.", call = call)
  scale <- max(abs(x), na.rm = TRUE)
  if (!varies(x - stats::ave(x, group, FUN = \(v) mean(v, na.rm = TRUE)), scale)) {
    return(1)
  }
  if (!varies(group_means(x, group), scale)) {
    return(0)
  }
  # (Standardized, so that the scale of the variable does not affect whether
  # the model converges; a singular fit is an ICC of 0)
  d <- data.frame(x = as.vector(base::scale(x)), group = group)
  fit <- suppressWarnings(suppressMessages(lme4::lmer(x ~ 1 + (1 | group), data = d)))
  between <- as.numeric(lme4::VarCorr(fit)$group)
  between / (between + stats::sigma(fit)^2)
}
