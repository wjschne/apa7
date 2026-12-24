# Equivalence tests ----

#' Check the equivalence arguments of apa_htest()
#'
#' @param kind `"t"` or `"cor"` for the tests that have equivalence tests, or
#'   the name of another test
#' @param method correlation coefficient
#' @param effect_size as the user gave it
#' @param alternative alternative hypothesis of the usual tests
#' @keywords internal
#' @noRd
check_equivalence_test <- function(
  kind,
  units = "raw",
  method = "pearson",
  effect_size = NULL,
  alternative = "two.sided",
  call = rlang::caller_env()
) {
  if (!(kind %in% c("t", "cor")) || (kind == "cor" && method != "pearson")) {
    cli::cli_abort(c(
      "{.arg equivalence} works only with {.emph t} tests and Pearson correlations.",
      i = "Leave out {.arg equivalence} for this table."
    ), call = call)
  }
  if (kind == "cor" && units == "sd") {
    cli::cli_abort(
      "{.code equivalence_units = \"sd\"} is for {.emph t} tests. For correlations, {.arg equivalence} is a correlation (e.g., {.code equivalence = .1}).",
      call = call
    )
  }
  if (units == "sd" && isTRUE(effect_size %in% c("none", "hedges_g", "g_av", "g_z", "g_rm"))) {
    cli::cli_abort(c(
      "With {.code equivalence_units = \"sd\"}, the table shows Cohen's {.emph d}, so {.arg effect_size} cannot be {.val {effect_size}}.",
      i = "Use {.code effect_size = NULL}, or, for paired tests, {.val d_av}, {.val d_z}, or {.val d_rm}."
    ), call = call)
  }
  if (any(alternative != "two.sided")) {
    cli::cli_abort(c(
      "{.arg equivalence} cannot be combined with one-sided tests.",
      i = "Use the default {.code alternative = \"two.sided\"}."
    ), call = call)
  }
  invisible(NULL)
}

#' Tables of several kinds of tests have no equivalence tests
#' @keywords internal
#' @noRd
check_equivalence_one_kind <- function(equivalence, call = rlang::caller_env()) {
  if (!is.null(equivalence)) {
    cli::cli_abort(c(
      "{.arg equivalence} does not work in tables of different kinds of tests.",
      i = "Make a table for each kind of test."
    ), call = call)
  }
  invisible(NULL)
}

#' Define the mean difference of one-sample tests
#' @param mu hypothesized value of each test
#' @keywords internal
#' @noRd
one_sample_difference <- function(column_formats, mu) {
  mu <- unique(mu)
  if (!is.null(column_formats$Difference)) {
    column_formats$Difference@abbreviation <- paste(
      "difference between the mean and",
      if (length(mu) == 1) sub("-", "\u2212", format(mu), fixed = TRUE) else "the hypothesized mean"
    )
  }
  column_formats
}

#' Lower and upper equivalence bounds of each test
#'
#' @param equivalence a number *x* (for -*x* and *x*), two numbers, or a list
#'   (or named vector) of these, named by test
#' @param names names of the tests
#' @returns list of numeric vectors of length 2, in the order of `names`
#' @keywords internal
#' @noRd
equivalence_bounds <- function(equivalence, names, correlation = FALSE, call = rlang::caller_env()) {
  by_test <- is.list(equivalence) || !is.null(names(equivalence))
  if (by_test) {
    equivalence <- as.list(equivalence)
    given <- names(equivalence) %||% rep("", length(equivalence))
    if (any(is.na(given) | given == "") || anyDuplicated(given) > 0) {
      cli::cli_abort(c(
        "When {.arg equivalence} is a list, each element needs the name of one test.",
        i = "The table's tests are {.val {names}}."
      ), call = call)
    }
    unknown <- setdiff(given, names)
    if (length(unknown) > 0) {
      cli::cli_abort(c(
        "{.arg equivalence} has bounds for {.val {unknown}}, which {?is/are} not in the table.",
        i = "The table's tests are {.val {names}}."
      ), call = call)
    }
    absent <- setdiff(names, given)
    if (length(absent) > 0) {
      cli::cli_abort("{.arg equivalence} has no bounds for {.val {absent}}.", call = call)
    }
    bounds <- unname(equivalence[names])
  } else {
    bounds <- rep(list(equivalence), length(names))
  }
  lapply(bounds, \(b) {
    if (!is.numeric(b) || !(length(b) %in% 1:2) || !all(is.finite(b))) {
      cli::cli_abort(c(
        "{.arg equivalence} must have one or two numbers for each test.",
        i = "For example, {.code equivalence = 2} (for bounds of -2 and 2) or {.code equivalence = c(-1, 3)}."
      ), call = call)
    }
    b <- unname(as.numeric(b))
    if (length(b) == 1) {
      if (b <= 0) {
        cli::cli_abort("A single {.arg equivalence} bound must be greater than 0, not {b}.", call = call)
      }
      b <- c(-b, b)
    }
    if (b[1] >= b[2]) {
      cli::cli_abort(
        "The lower {.arg equivalence} bound ({b[1]}) must be less than the upper bound ({b[2]}).",
        call = call
      )
    }
    if (correlation && (b[1] <= -1 || b[2] >= 1)) {
      cli::cli_abort("{.arg equivalence} bounds of correlations must be between -1 and 1.", call = call)
    }
    b
  })
}

#' *p*-value of an equivalence test: the larger of those of two one-sided
#' tests
#'
#' (`parameters::equivalence_test()`, 0.32.0, adds the two *p*-values, and
#' reverses the sign of the estimate, which matters when the bounds are not
#' symmetric around 0.)
#' @param estimate,se estimate and its standard error
#' @param bounds lower and upper bounds
#' @param df degrees of freedom (`Inf` for *z* tests)
#' @keywords internal
#' @noRd
equivalence_p <- function(estimate, se, bounds, df = Inf) {
  max(
    stats::pt((estimate - bounds[1]) / se, df, lower.tail = FALSE),
    stats::pt((estimate - bounds[2]) / se, df)
  )
}

#' Add an equivalence test to the row of a *t* test or correlation
#'
#' The interval of the difference (or of the correlation) replaces that of
#' the effect size. It has the standard error and degrees of freedom of the
#' test, so it is within the bounds exactly when the equivalence test is
#' significant at (1 - `ci`) / 2.
#' @param row one-row tibble of the table
#' @param test the test result (`htest`)
#' @param bounds lower and upper bounds
#' @param sd standard deviation by which the bounds, the difference, and its
#'   interval are divided, or NULL for the units of the outcome
#' @param ci confidence level
#' @keywords internal
#' @noRd
add_equivalence <- function(row, test, bounds, sd = NULL, ci = 0.9) {
  if ("r" %in% colnames(row)) {
    n <- unname(test$parameter) + 2
    # Fisher's z, like the interval that cor.test() gives
    z <- atanh(row$r)
    se <- 1 / sqrt(n - 3)
    if (n > 3) {
      limits <- tanh(z + c(-1, 1) * stats::qnorm((1 + ci) / 2) * se)
      row$CI_low <- limits[1]
      row$CI_high <- limits[2]
      row$p_equivalence <- equivalence_p(z, se, atanh(bounds))
    } else {
      row$p_equivalence <- NA_real_
    }
    return(row)
  }
  estimate <- unname(test$estimate)
  difference <- if (length(estimate) == 2) estimate[1] - estimate[2] else estimate
  difference <- difference - unname(test$null.value)
  se <- test$stderr
  df <- unname(test$parameter)
  scale <- sd %||% 1
  es_col <- intersect(htest_es_columns, colnames(row))[1]
  if (is.null(sd)) {
    es_col <- "Difference"
  }
  row[[es_col]] <- difference / scale
  limits <- (difference + c(-1, 1) * stats::qt((1 + ci) / 2, df) * se) / scale
  row$CI_low <- limits[1]
  row$CI_high <- limits[2]
  row$p_equivalence <- equivalence_p(difference / scale, se / scale, bounds, df)
  row
}

#' The standard deviation that divides the mean difference in Cohen's *d*
#'
#' As effectsize computes it for each kind of *d*
#' @param values list with the values of one sample, two groups, or two
#'   paired variables
#' @keywords internal
#' @noRd
equivalence_sd <- function(values, effect_size, var_equal = FALSE) {
  if (length(values) == 1) {
    return(stats::sd(values[[1]], na.rm = TRUE))
  }
  v <- vapply(values, stats::var, numeric(1))
  n <- lengths(values)
  switch(
    effect_size,
    cohens_d = if (isTRUE(var_equal)) sqrt(sum((n - 1) * v) / (sum(n) - 2)) else sqrt(mean(v)),
    d_av = sqrt(mean(v)),
    d_z = stats::sd(values[[1]] - values[[2]]),
    d_rm = stats::sd(values[[1]] - values[[2]]) /
      sqrt(2 * (1 - stats::cor(values[[1]], values[[2]])))
  )
}

#' Two-group and paired tests have no hypothesized difference besides the
#' bounds
#' @keywords internal
#' @noRd
check_equivalence_mu <- function(mu, one_sample, call = rlang::caller_env()) {
  if (!one_sample && any(mu != 0)) {
    cli::cli_abort(c(
      "{.arg equivalence} cannot be combined with a hypothesized difference ({.arg mu}) between two means.",
      i = "Give both bounds instead (e.g., {.code equivalence = c(1, 5)} for a difference between 1 and 5)."
    ), call = call)
  }
  invisible(NULL)
}

#' What the note says about equivalence tests
#'
#' @param bounds list of bounds, in the order of the rows
#' @param names names of the rows, as shown
#' @param units `"raw"`, `"sd"`, or `"r"` (correlations)
#' @param header header of the *p*-values
#' @keywords internal
#' @noRd
equivalence_sentences <- function(equivalence, one) {
  bounds <- equivalence$bounds
  number <- function(x) {
    # (15 digits without trailing zeros, as the bounds were written)
    x <- vapply(x, \(v) format(v, digits = 15, trim = TRUE, scientific = FALSE), character(1))
    if (equivalence$units == "r") {
      x <- sub("^(-?)0\\.", "\\1.", x)
    }
    sub("-", "\u2212", x, fixed = TRUE)
  }
  pair <- function(b, sep = " and ") paste(number(b), collapse = sep)
  what <- if (equivalence$units == "r") "correlation" else "difference"
  what <- paste(if (one) "the" else "each", what)
  sds <- if (equivalence$units == "sd") " standard deviations"
  same <- length(unique(bounds)) == 1
  where <- if (same) {
    paste0(what, " is between ", pair(bounds[[1]]), sds)
  } else {
    paste0(what, " is within its equivalence bounds")
  }
  c(
    paste0(
      equivalence$header,
      " is the larger *p*-value of two one-sided tests of whether ",
      where,
      " ",
      cite(c("lakensEquivalenceTestsPractical2017", "schuirmannComparisonTwoOnesided1987")),
      ", so a small value supports equivalence."
    ),
    if (!same) {
      paste0(
        "The bounds are ",
        and_list(paste0(vapply(bounds, pair, character(1), sep = " to "), sds, " for ", equivalence$names)),
        "."
      )
    },
    if (equivalence$units == "sd") {
      paste0(
        if (one) "This test is" else "These tests are",
        " approximate, because ",
        if (one) "the standard deviation is" else "the standard deviations are",
        " estimated from the data."
      )
    }
  )
}
