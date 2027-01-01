# Correlations from the correlation package ----

#' Name of the column of correlations, after checking that apa_cor() can use them
#' @param x output of correlation::correlation()
#' @keywords internal
#' @noRd
correlation_estimate <- function(x, call = rlang::caller_env()) {
  if ("Group" %in% colnames(x)) {
    cli::cli_abort(c(
      "{.fn apa_cor} does not yet support correlations computed by group.",
      i = "Make one table for each group, e.g., with {.fn correlation::correlation} on each group's data."
    ), call = call)
  }
  if (!("p" %in% colnames(x))) {
    cli::cli_abort(
      "{.fn apa_cor} needs correlations with {.emph p}-values. Bayesian correlations are not yet supported.",
      call = call
    )
  }
  estimate <- attr(x, "coefficient_name")
  if (is.null(estimate) || !(estimate %in% colnames(x))) {
    estimate <- intersect(c("r", "rho", "tau"), colnames(x))[1]
  }
  if (is.na(estimate)) {
    cli::cli_abort("Cannot find the correlations in {.arg data}.", call = call) # nocov
  }
  estimate
}

#' What apa_cor() needs from correlation::correlation() output
#'
#' @param x an `easycorrelation` object
#' @returns list with `ct` (`r` and `p` matrices, like [psych::corTest()]),
#'   `vars` (variable names in table order), `data` (the data the
#'   correlations were computed from, for the summary columns, or NULL), and
#'   `sentences` (general note sentences: the kind of correlation and the
#'   *p*-value adjustment)
#' @keywords internal
#' @noRd
correlation_parts <- function(x, call = rlang::caller_env()) {
  estimate <- correlation_estimate(x, call = call)

  vars <- unique(c(x$Parameter1, x$Parameter2))
  k <- length(vars)
  if (nrow(x) != k * (k - 1) / 2) {
    cli::cli_abort(c(
      "{.fn apa_cor} needs the correlations among every pair of variables.",
      i = "For correlations between two sets of variables, use {.arg columns}."
    ), call = call)
  }
  x <- partial_correlation_tests(x, vars, estimate, call = call)
  i <- match(x$Parameter1, vars)
  j <- match(x$Parameter2, vars)
  fill <- function(values, diagonal) {
    m <- matrix(NA_real_, k, k, dimnames = list(vars, vars))
    m[cbind(i, j)] <- values
    m[cbind(j, i)] <- values
    diag(m) <- diagonal
    m
  }
  ct <- list(r = fill(x[[estimate]], 1), p = fill(x$p, 0))

  data <- attr(x, "data")
  if (!is.null(data) && all(vars %in% colnames(data))) {
    data <- tibble::as_tibble(data)[vars]
  } else {
    data <- NULL
  }

  list(
    ct = ct,
    vars = vars,
    data = data,
    # One row per pair, for apa_text()
    pairs = list(
      estimate = estimate,
      # Partial correlations whose df ignore the control variables
      uncorrected = isTRUE(attr(x, "partial")) && !isTRUE(attr(x, "apa7_partial_df")),
      ci = attr(x, "ci"),
      d = as.data.frame(x)
    ),
    sentences = correlation_note_sentences(
      method = attr(x, "method"),
      method_label = unique(x$Method),
      partial = isTRUE(attr(x, "partial")),
      p_adjust = attr(x, "p_adjust"),
      alternative = attr(x, "additional_arguments")$alternative
    ),
    n = x$n_Obs
  )
}

# Tests of partial correlations ----

#' Test partial correlations with the degrees of freedom that remain after
#' the control variables
#'
#' correlation::correlation() correlates residuals, and tests them as if they
#' were data, with *N* - 2 degrees of freedom. Each control variable takes one
#' more, so *t*, *p*, and the interval are computed again with *N* - 2 - *k*,
#' which gives a Pearson partial correlation the *p*-value of the regression
#' coefficient. Only *t* tests with *N* - 2 degrees of freedom are corrected:
#' not rank correlations, which have other tests, nor multilevel ones, whose
#' controls include random effects.
#' @param x an `easycorrelation` object
#' @param vars variables of the table
#' @param estimate column of the correlations
#' @returns `x`, with the attribute `apa7_partial_df` if it was corrected
#' @keywords internal
#' @noRd
partial_correlation_tests <- function(x, vars, estimate, call = rlang::caller_env()) {
  p_adjust <- attr(x, "p_adjust") %||% "none"
  too_few <- function(k) {
    cli::cli_abort(
      c(
        "There are too few cases to test the partial correlations.",
        i = "With {max(k)} control variable{?s}, at least {max(k) + 3} complete cases are needed, and there are {min(x$n_Obs)}."
      ),
      call = call
    )
  }
  if (
    !isTRUE(attr(x, "partial")) ||
      isTRUE(attr(x, "multilevel")) ||
      !all(c("t", "df_error", "n_Obs") %in% colnames(x))
  ) {
    return(x)
  }
  # Versions of correlation after 0.8.8 count the control variables
  if (isTRUE(all(x$df_error < x$n_Obs - 2))) {
    if (any(x$df_error < 1)) {
      too_few(x$n_Obs - 2 - x$df_error)
    }
    attr(x, "apa7_partial_df") <- TRUE
    return(x)
  }
  if (
    !isTRUE(all(x$df_error == x$n_Obs - 2)) ||
      !(p_adjust %in% stats::p.adjust.methods)
  ) {
    return(x)
  }
  data <- attr(x, "data")
  k <- vapply(
    seq_len(nrow(x)),
    \(i) partial_control_df(data, vars, c(x$Parameter1[i], x$Parameter2[i])),
    numeric(1)
  )
  df <- x$n_Obs - 2 - k
  if (any(df < 1)) {
    too_few(k)
  }
  # A bound of a one-sided interval is -1 or 1, which tells the direction of
  # the test (e.g., alternative = "greater")
  bounds <- all(c("CI_low", "CI_high") %in% colnames(x))
  less <- bounds && isTRUE(all(x$CI_low == -1))
  greater <- bounds && !less && isTRUE(all(x$CI_high == 1))
  r <- x[[estimate]]
  x$t <- r * sqrt(df / pmax(1 - r^2, 0))
  x$df_error <- df
  p <- if (less) {
    stats::pt(x$t, df)
  } else if (greater) {
    stats::pt(x$t, df, lower.tail = FALSE)
  } else {
    2 * stats::pt(-abs(x$t), df)
  }
  x$p <- stats::p.adjust(p, method = p_adjust)
  if (bounds) {
    # Fisher's z, whose variance also loses a case for each control variable
    level <- attr(x, "ci") %||% 0.95
    margin <- ifelse(df > 1, stats::qnorm(if (less || greater) level else 1 - (1 - level) / 2) / sqrt(pmax(df - 1, 1)), NA)
    x$CI_low <- if (less) -1 else tanh(atanh(r) - margin)
    x$CI_high <- if (greater) 1 else tanh(atanh(r) + margin)
  }
  attr(x, "apa7_partial_df") <- TRUE
  x
}

#' Degrees of freedom of the control variables of one partial correlation
#'
#' The rank of the controls, so that a redundant variable (e.g., the last
#' indicator of a factor) is not counted.
#' @param data data that the correlations were computed from, or NULL
#' @param pair names of the two variables correlated
#' @keywords internal
#' @noRd
partial_control_df <- function(data, vars, pair) {
  controls <- setdiff(vars, pair)
  if (length(controls) == 0) {
    return(0)
  }
  if (!is.null(data)) {
    # Factors are controls only with include_factors = TRUE, as indicators
    # named "factor.level"
    is_number <- vapply(data, is.numeric, logical(1))
    indicators <- lapply(names(data)[!is_number], \(v) {
      levels <- unique(as.character(stats::na.omit(data[[v]])))
      stats::setNames(lapply(levels, \(l) as.numeric(data[[v]] == l)), paste0(v, ".", levels))
    })
    data <- c(as.list(data)[is_number], unlist(indicators, recursive = FALSE))
  }
  if (!all(vars %in% names(data))) {
    return(length(controls))
  }
  values <- stats::na.omit(do.call(cbind, data[vars]))
  qr(cbind(1, values[, controls, drop = FALSE]))$rank - 1
}

# Note sentences ----

#' General note sentences for correlation::correlation() output
#' @param alternative direction of one-sided tests, or `NULL`
#' @keywords internal
#' @noRd
correlation_note_sentences <- function(
  method = "pearson",
  method_label = NULL,
  partial = FALSE,
  p_adjust = "none",
  alternative = NULL
) {
  sentences <- character(0)
  is_pearson <- identical(tolower(method), "pearson")
  if (partial || !is_pearson) {
    label <- if (length(method_label) == 1) method_label else "correlation"
    sentences <- c(
      sentences,
      paste0(
        "Values are ",
        if (partial) "partial ",
        label,
        "s",
        if (partial) ", each controlling for all other variables in the table",
        "."
      )
    )
  }
  if (length(p_adjust) == 1 && !is.na(p_adjust) && !(p_adjust %in% c("none", ""))) {
    adjustment <- switch(
      p_adjust,
      holm = paste0("Holm's method ", cite("holmSimpleSequentiallyRejective1979")),
      hochberg = "Hochberg's method",
      hommel = "Hommel's method",
      bonferroni = "the Bonferroni correction",
      BH = ,
      fdr = paste0("the Benjamini", intToUtf8(8211), "Hochberg false discovery rate method ", cite("benjaminiControllingFalseDiscovery1995")),
      BY = paste0("the Benjamini", intToUtf8(8211), "Yekutieli method"),
      p_adjust
    )
    sentences <- c(
      sentences,
      paste0("*p*-values are adjusted for multiple comparisons with ", adjustment, ".")
    )
  }
  # (It can be abbreviated, as in cor.test())
  alternative <- c("two.sided", "less", "greater")[pmatch(alternative %||% "two.sided", c("two.sided", "less", "greater"))]
  if (isTRUE(alternative != "two.sided")) {
    sentences <- c(sentences, paste0("*p*-values are one-sided (alternative: ", alternative, ")."))
  }
  sentences
}

# Computing correlations from data ----

#' Correlations of a data frame, computed by correlation::correlation()
#'
#' The columns get internal names while the correlations are computed, so
#' variable names with spaces or symbols work for every kind of correlation
#' (partial and multilevel correlations fit models with formulas, which
#' cannot use such names). The original names are restored in the result.
#' @param data data frame
#' @param method,p_adjust,partial passed to [correlation::correlation()]
#' @param ... passed to [correlation::correlation()]
#' @returns an `easycorrelation` object with the original variable names
#' @keywords internal
#' @noRd
correlation_from_data <- function(
  data,
  method = "pearson",
  p_adjust = "none",
  partial = FALSE,
  ...,
  call = rlang::caller_env()
) {
  dots <- list(...)
  # Arguments of psych::corTest(), which apa_cor() used in apa7 0.2.0
  if ("adjust" %in% names(dots)) {
    cli::cli_warn(c(
      "{.arg adjust} is deprecated in {.fn apa_cor}; use {.arg p_adjust} instead.",
      i = "{.fn apa_cor} now computes correlations with {.fn correlation::correlation}."
    ), call = call)
    p_adjust <- dots$adjust
    dots$adjust <- NULL
  }
  if ("use" %in% names(dots)) {
    use <- dots$use
    dots$use <- NULL
    if (is.character(use) && grepl("^complete", use)) {
      data <- stats::na.omit(data)
    }
    cli::cli_warn(c(
      "{.arg use} is deprecated in {.fn apa_cor}.",
      i = "Correlations use all pairwise complete observations. For listwise deletion, remove incomplete rows first (e.g., with {.fn stats::na.omit})."
    ), call = call)
  }
  if ("y" %in% names(dots)) {
    cli::cli_abort(
      c(
        "{.fn apa_cor} has no argument {.arg y}.",
        i = "For correlations between two sets of variables, name the variables of one set in {.arg columns}."
      ),
      call = call
    )
  }

  data <- as.data.frame(dplyr::ungroup(tibble::as_tibble(data)))
  if (ncol(data) < 2) {
    cli::cli_abort("{.arg data} needs at least two variables to correlate.", call = call)
  }
  logical_columns <- vapply(data, is.logical, logical(1))
  data[logical_columns] <- lapply(data[logical_columns], as.numeric)

  is_factor <- !vapply(data, is.numeric, logical(1))
  include_factors <- isTRUE(dots$include_factors)
  if (any(is_factor) && include_factors) {
    # A level without cases would be a variable that does not vary
    data[is_factor] <- lapply(data[is_factor], \(v) if (is.factor(v)) droplevels(v) else v)
  } else if (any(is_factor) && !isTRUE(dots$multilevel)) {
    left_out <- colnames(data)[is_factor]
    cli::cli_inform(c(
      i = "{.val {left_out}} {?is/are} not numeric, so {?it is/they are} not in the table of correlations."
    ))
  }

  original <- colnames(data)
  internal <- paste0("apa7var", seq_along(original))
  colnames(data) <- internal
  lookup <- stats::setNames(original, internal)
  rename <- function(x) {
    # Indicators of factors (include_factors = TRUE) are named "factor.level"
    variable <- sub("[.].*$", "", x)
    unname(ifelse(variable %in% internal, paste0(lookup[variable], substring(x, nchar(variable) + 1)), x))
  }

  x <- do.call(
    correlation::correlation,
    c(list(data, method = method, p_adjust = p_adjust, partial = partial), dots)
  )
  x$Parameter1 <- rename(x$Parameter1)
  x$Parameter2 <- rename(x$Parameter2)
  d <- attr(x, "data")
  if (!is.null(d)) {
    colnames(d) <- rename(colnames(d))
    attr(x, "data") <- d
  }
  if (include_factors) {
    levels_of <- lapply(data[is_factor], \(v) unique(as.character(v[!is.na(v)])))
    variable <- rep(original[is_factor], lengths(levels_of))
    level <- unlist(levels_of, use.names = FALSE)
    attr(x, "apa7_indicators") <- data.frame(name = paste0(variable, ".", level), variable = variable, level = level)
  }
  x
}

#' Names shown for correlated variables (FMT-8, FMT-9)
#'
#' Indicators of factors are named by the variable and the level as it is
#' (e.g., "Group 10%").
#' @param x output of [correlation::correlation()]
#' @param vars names of the variables
#' @param labels labels, already merged with `resolve_labels()`
#' @keywords internal
#' @noRd
correlation_display_names <- function(x, vars, labels, format, formatter) {
  display <- display_names(vars, labels, format = format, formatter = formatter)
  indicators <- attr(x, "apa7_indicators", exact = TRUE)
  i <- match(vars, indicators$name)
  hit <- !is.na(i) & !(vars %in% names(labels))
  display[hit] <- paste(
    display_names(indicators$variable[i[hit]], labels, format = format, formatter = formatter),
    indicators$level[i[hit]]
  )
  display
}

# Aligning correlations ----

#' Pad correlations so that they line up on the decimal point
#'
#' Without star columns, each correlation column is one column of text. Its
#' values are padded on the left (as [align_chr()] does) so that the decimal
#' points share one position, and then on the right so that every cell has
#' the same width, so that the column can be centered (as the summary columns
#' are). Markdown bold markers are added after the left padding, and the
#' diagonal's dash starts where the decimal points are.
#' @param R character matrix of formatted correlations, with `NA` above the
#'   diagonal and a dash on it
#' @keywords internal
#' @noRd
pad_correlations <- function(R) {
  font <- if (isTRUE(the$width_aware_padding)) the$font_family else NA
  for (j in seq_len(ncol(R))) {
    # (The diagonal is a dash, or a reliability that lines up with the rest)
    is_dash <- !is.na(R[, j]) & R[, j] == "\u2014"
    i <- which(!is.na(R[, j]) & R[, j] != "" & !is_dash)
    if (length(i) == 0) {
      next
    }
    plain <- c(gsub("**", "", R[i, j], fixed = TRUE), ".")
    padded <- align_chr(plain, side = "left")
    prefix <- substr(padded, 1, nchar(padded) - nchar(plain))
    cells <- paste0(prefix, c(R[i, j], if (any(is_dash)) "\u2014"))
    cells <- num_pad(cells, pad_left = FALSE, padding_character = "\u2007", font_family = font)
    R[i, j] <- cells[seq_along(i)]
    if (any(is_dash)) {
      R[is_dash, j] <- cells[length(cells)]
    }
  }
  R
}
