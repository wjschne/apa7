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
  if (!is.null(column_formats$Mean_difference)) {
    column_formats$Mean_difference@abbreviation <- paste(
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
equivalence_bounds <- function(
  equivalence,
  names,
  correlation = FALSE,
  ratio = FALSE,
  probability = FALSE,
  call = rlang::caller_env()
) {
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
    if (ratio) {
      return(ratio_bounds(b, call = call))
    }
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
    if ((correlation || probability) && (b[1] <= -1 || b[2] >= 1)) {
      cli::cli_abort(
        "{.arg equivalence} bounds of {if (correlation) 'correlations' else 'differences in probabilities'} must be between -1 and 1.",
        call = call
      )
    }
    b
  })
}

#' Bounds of ratios (e.g., odds ratios): one number *x* gives 1/*x* and *x*
#' @keywords internal
#' @noRd
ratio_bounds <- function(b, call = rlang::caller_env()) {
  if (any(b <= 0) || (length(b) == 1 && b == 1)) {
    cli::cli_abort(c(
      "{.arg equivalence} bounds of ratios (e.g., odds ratios) must be greater than 0, and a single bound cannot be 1.",
      i = "For example, {.code 1.25} means ratios between 0.8 and 1.25."
    ), call = call)
  }
  if (length(b) == 1) {
    b <- sort(c(1 / b, b))
  }
  if (b[1] >= b[2]) {
    cli::cli_abort(
      "The lower {.arg equivalence} bound ({b[1]}) must be less than the upper bound ({b[2]}).",
      call = call
    )
  }
  b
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
    es_col <- "Mean_difference"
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

#' Equivalence tests of estimates with a standard error
#'
#' @param estimate,se,df vectors (`df` is `Inf` for *z* tests)
#' @param bounds list with the bounds of each estimate, or `NULL` for
#'   estimates that are not tested
#' @returns tibble with `CI_low`, `CI_high`, and `p_equivalence`
#' @keywords internal
#' @noRd
equivalence_tests <- function(estimate, se, df, bounds, ci = 0.9) {
  df <- rep_len(df, length(estimate))
  width <- stats::qt((1 + ci) / 2, df) * se
  p <- purrr::pmap_dbl(list(estimate, se, df, bounds), \(e, s, k, b) {
    if (is.null(b) || anyNA(c(e, s, k))) NA_real_ else equivalence_p(e, s, b, k)
  })
  tibble::tibble(CI_low = estimate - width, CI_high = estimate + width, p_equivalence = p)
}

# Coefficients ----

#' Stop when apa_parameters() has no equivalence tests for a model
#' @keywords internal
#' @noRd
check_equivalence_model <- function(fit, call = rlang::caller_env()) {
  supported <- c("lm", "glm", "negbin", "lmerMod", "lmerModLmerTest", "glmerMod")
  if (is.list(fit) && !is.object(fit)) {
    cli::cli_abort(c(
      "{.arg equivalence} does not work with lists of models.",
      i = "Make a table for each model."
    ), call = call)
  }
  if (!(class(fit)[1] %in% supported)) {
    cli::cli_abort(
      "{.arg equivalence} works only with models from {.fn lm}, {.fn glm}, {.fn MASS::glm.nb}, {.fn lme4::lmer}, and {.fn lme4::glmer}, not with {.cls {class(fit)[1]}} objects.",
      call = call
    )
  }
  invisible(NULL)
}

#' The term of the model's formula that each coefficient belongs to
#' @param coefficients names of the coefficients
#' @returns character vector (`NA` for the intercept)
#' @keywords internal
#' @noRd
coefficient_terms <- function(fit, coefficients) {
  x <- stats::model.matrix(fit)
  assign <- attr(x, "assign")
  labels <- attr(stats::terms(fit), "term.labels")
  assign[assign == 0] <- NA
  labels[assign][match(coefficients, colnames(x))]
}

#' Bounds of each coefficient
#'
#' @param equivalence as the user gave it
#' @param coefficients names of the coefficients
#' @param shown the coefficients as the table shows them
#' @param ratio whether the bounds are ratios
#' @returns list with `bounds` (of each coefficient, or `NULL`), and `given`
#'   and `names`, the bounds and what they are of, for the note
#' @keywords internal
#' @noRd
coefficient_bounds <- function(equivalence, fit, coefficients, shown, ratio = FALSE, call = rlang::caller_env()) {
  terms <- coefficient_terms(fit, coefficients)
  known <- unique(terms[!is.na(terms)])
  if (!is.list(equivalence) && is.null(names(equivalence))) {
    if (length(known) != 1) {
      cli::cli_abort(c(
        "{.arg equivalence} must name the predictors, because coefficients can be in different units.",
        i = "For example, {.code equivalence = list({known[1] %||% 'x'} = {if (ratio) 1.25 else 0.5})}.",
        i = "The model's terms are {.val {known}}."
      ), call = call)
    }
    equivalence <- stats::setNames(list(equivalence), known)
  }
  equivalence <- as.list(equivalence)
  if (any((names(equivalence) %||% "") %in% c(NA, ""))) {
    cli::cli_abort(c(
      "Each element of {.arg equivalence} needs the name of a predictor.",
      i = "The model's terms are {.val {known}}."
    ), call = call)
  }
  plain <- \(x) gsub("[` ]", "", x)
  # Interactions in either order
  key <- \(x) vapply(strsplit(plain(x), ":", fixed = TRUE), \(p) paste(sort(p), collapse = ":"), character(1))
  # A variable stands for the only term it is in (e.g., factor(cyl))
  variables <- vapply(known, \(t) {
    v <- all.vars(str2lang(t))
    if (length(v) == 1) v else NA_character_
  }, character(1))
  variables[variables %in% variables[duplicated(variables)]] <- NA
  rows <- lapply(names(equivalence), \(name) {
    in_term <- which(!is.na(terms) & key(ifelse(is.na(terms), "", terms)) == key(name))
    if (length(in_term) > 0) {
      return(in_term)
    }
    one <- which(plain(coefficients) == plain(name))
    if (length(one) > 0) {
      return(one)
    }
    which(terms %in% known[plain(variables) %in% plain(name)])
  })
  unknown <- names(equivalence)[lengths(rows) == 0]
  if (length(unknown) > 0) {
    cli::cli_abort(c(
      "{.arg equivalence} has bounds for {.val {unknown}}, which {?is/are} not in the model.",
      i = "The model's terms are {.val {known}}, and its coefficients are {.val {coefficients}}."
    ), call = call)
  }
  given <- equivalence_bounds(equivalence, names(equivalence), ratio = ratio, call = call)
  bounds <- vector("list", length(coefficients))
  # The bounds of one coefficient replace those of its term
  for (i in order(-lengths(rows))) {
    bounds[rows[[i]]] <- given[i]
  }
  label <- the$column_formats$Parameter@formatter
  names <- vapply(seq_along(rows), \(i) {
    if (length(rows[[i]]) == 1) {
      return(shown[rows[[i]]])
    }
    parts <- all.vars(str2lang(terms[rows[[i]][1]]))
    paste(label(parts), collapse = " \u00d7 ")
  }, character(1))
  list(bounds = bounds, given = given, names = names, several = length(unique(unlist(rows))) > 1)
}

#' Add equivalence tests to a table of coefficients
#'
#' @param d_b unformatted parameters, one row per coefficient
#' @param coefficients their names in the model
#' @param df degrees of freedom (`Inf` for *z* tests)
#' @param ratio header of the exponentiated coefficients when the bounds are
#'   ratios, or `NULL`
#' @returns list with `d_b`, `predictor_parameters` (with the added columns),
#'   and `note`
#' @keywords internal
#' @noRd
add_coefficient_equivalence <- function(
  d_b,
  fit,
  coefficients,
  equivalence,
  predictor_parameters,
  column_formats,
  df,
  ci = NULL,
  ratio = NULL,
  wald = FALSE,
  call = rlang::caller_env()
) {
  ci <- equivalence_ci(ci, call = call)
  shown <- column_formats$Parameter@formatter(d_b$Parameter)
  b <- coefficient_bounds(equivalence, fit, coefficients, shown, ratio = !is.null(ratio), call = call)
  tested <- if (is.null(ratio)) b$bounds else lapply(b$bounds, \(x) if (!is.null(x)) log(x))
  results <- equivalence_tests(d_b$Coefficient, d_b$SE, df, tested, ci = ci)
  d_b$CI <- ci
  d_b[colnames(results)] <- results
  # The interval follows the estimates that it is of
  if (is.null(ratio)) {
    estimate <- "Coefficient"
    interval <- "CI"
  } else {
    estimate <- "Exp_Coefficient"
    interval <- "Exp_CI"
  }
  # (Unless the estimates are shown with it in one cell)
  if (!(interval %in% predictor_parameters) && !(interval == "CI" && shows_ci(predictor_parameters))) {
    after <- match(estimate, predictor_parameters, nomatch = length(predictor_parameters))
    predictor_parameters <- append(predictor_parameters, interval, after = after)
  }
  predictor_parameters <- union(predictor_parameters, "p_equivalence")
  what <- if (is.null(ratio)) "coefficient" else ratio
  list(
    d_b = d_b,
    predictor_parameters = predictor_parameters,
    note = list(
      bounds = b$given,
      names = b$names,
      units = "raw",
      header = column_formats$p_equivalence@header,
      what = what,
      of = TRUE,
      several = b$several,
      wald = wald
    )
  )
}

#' Confidence level of the intervals of equivalence tests
#' @keywords internal
#' @noRd
equivalence_ci <- function(ci, call = rlang::caller_env()) {
  if (is.null(ci)) {
    return(0.9)
  }
  if (!is.numeric(ci) || length(ci) != 1 || is.na(ci) || ci <= 0 || ci >= 1) {
    cli::cli_abort("{.arg ci} must be a single number between 0 and 1.", call = call)
  }
  ci
}

#' Name of the ratio that exponentiated coefficients are, for the note
#' @keywords internal
#' @noRd
ratio_name <- function(fit) {
  label <- exp_coefficient_label(fit)
  if ("abbreviation" %in% names(label)) label[["abbreviation"]] else "exponentiated coefficient"
}

# Contrasts ----

#' Standard errors of the logarithms of ratios
#'
#' @param d data frame of contrasts, as `modelbased_table()` reads it
#' @param estimate the ratios
#' @param me what only marginaleffects output has, or `NULL`
#' @keywords internal
#' @noRd
log_ratio_se <- function(d, estimate, ci, me = NULL, call = rlang::caller_env()) {
  df <- if ("df" %in% colnames(d)) d$df else rep(Inf, nrow(d))
  stat <- d[[c(intersect(c("t", "z"), colnames(d)), "t")[1]]]
  # As in emmeans, whose standard errors are of the ratios (delta method)
  if (!is.null(d$SE) && !is.null(stat)) {
    se <- d$SE / estimate
    if (isTRUE(all.equal(log(estimate) / se, stat, tolerance = 1e-4))) {
      return(se)
    }
  }
  # Back-transformed output of modelbased, tested on the log scale
  if (is.null(me) && is.null(d$SE) && !is.null(stat) && all(stat != 0)) {
    return(abs(log(estimate) / stat))
  }
  # marginaleffects gives only the interval, unless it was adjusted
  if (isTRUE(me$ratio$log) && is.null(me$ci_adjust) && !is.null(d$CI_high)) {
    return((log(d$CI_high) - log(d$CI_low)) / (2 * stats::qt((1 + ci) / 2, df)))
  }
  cli::cli_abort(c(
    "The standard errors that equivalence tests of these ratios need are not in {.arg fit}.",
    i = "They work with ratios that were tested on the log scale, without adjusted confidence intervals (e.g., {.code comparison = \"lnoravg\", transform = \"exp\"} in {.pkg marginaleffects})."
  ), call = call)
}

#' Equivalence tests of contrasts
#'
#' @param d data frame of contrasts, as `modelbased_table()` reads it
#' @param d_b the table's unformatted columns
#' @param ci confidence level of the table's intervals
#' @param read_ci confidence level of the intervals in `d`
#' @param scale standard deviation by which the bounds are multiplied, or
#'   `NULL`
#' @returns list with `d_b` and `note`
#' @keywords internal
#' @noRd
add_contrast_equivalence <- function(
  d_b,
  d,
  equivalence,
  units,
  coef_name,
  probability,
  ci,
  read_ci,
  me = NULL,
  scale = NULL,
  adjusted = FALSE,
  header,
  call = rlang::caller_env()
) {
  if (is.list(equivalence) || !is.null(names(equivalence))) {
    cli::cli_abort(c(
      "In {.fn apa_contrasts}, {.arg equivalence} is one or two numbers, which apply to every contrast.",
      i = "For example, {.code equivalence = 2} or {.code equivalence = c(-1, 3)}."
    ), call = call)
  }
  other <- !is.null(me$rows) && !isTRUE(me$rows$pairs)
  if (length(unique(me$contrasts$terms)) > 1 || other) {
    cli::cli_abort(c(
      if (other) {
        "{.arg equivalence} works with differences and ratios, not with other hypotheses."
      } else {
        "{.arg equivalence} needs contrasts of one variable, because contrasts of different variables are not in the same units."
      },
      i = "Make a table for each variable (e.g., with {.arg variables} in {.fn marginaleffects::avg_comparisons})."
    ), call = call)
  }
  ratio <- coef_name %in% c("Odds ratio", "Ratio") || !is.null(me$ratio)
  bounds <- equivalence_bounds(equivalence, "x", ratio = ratio, probability = probability, call = call)[[1]]
  df <- if ("df" %in% colnames(d)) d$df else Inf
  estimate <- d_b$Estimate
  if (ratio) {
    se <- log_ratio_se(d, estimate, read_ci, me, call = call)
    results <- equivalence_tests(log(estimate), se, df, rep(list(log(bounds)), nrow(d_b)), ci = ci)
    results[c("CI_low", "CI_high")] <- exp(results[c("CI_low", "CI_high")])
  } else {
    if (is.null(d$SE) || all(is.na(d$SE))) {
      cli::cli_abort("Equivalence tests need standard errors, which {.arg fit} does not have.", call = call)
    }
    results <- equivalence_tests(estimate, d$SE, df, rep(list(bounds * (scale %||% 1)), nrow(d_b)), ci = ci)
  }
  d_b$CI <- ci
  d_b[colnames(results)] <- results
  list(
    d_b = d_b,
    note = list(
      bounds = list(bounds),
      units = if (units == "sd") "sd" else if (probability && !ratio) "r" else "raw",
      header = header,
      what = if (ratio) {
        if (coef_name == "Odds ratio") "odds ratio" else "ratio"
      } else if (coef_name == "Difference") {
        "difference"
      } else {
        "estimate"
      },
      several = nrow(d_b) > 1,
      one_sd = TRUE,
      adjusted = adjusted
    )
  )
}

# Two-group and paired tests ----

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
    # Computed bounds (e.g., 1 / 1.5) are rounded
    x <- vapply(x, \(v) {
      written <- format(v, digits = 15, trim = TRUE, scientific = FALSE)
      if (nchar(written) > 10) format(signif(v, 3), trim = TRUE, scientific = FALSE) else written
    }, character(1))
    if (equivalence$units == "r") {
      x <- sub("^(-?)0\\.", "\\1.", x)
    }
    sub("-", "\u2212", x, fixed = TRUE)
  }
  pair <- function(b, sep = " and ") paste(number(b), collapse = sep)
  what <- equivalence$what %||% if (equivalence$units == "r") "correlation" else "difference"
  what <- paste(if (one) "the" else "each", what)
  # Not all coefficients are tested, so the note says which are
  if (isTRUE(equivalence$of) && length(bounds) == 1) {
    what <- paste(what, "of", equivalence$names)
  }
  sds <- if (equivalence$units == "sd") " standard deviations"
  same <- if (isTRUE(equivalence$of)) length(bounds) == 1 else length(unique(bounds)) == 1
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
    if (equivalence$units == "sd" && !isFALSE(equivalence$estimated_sd)) {
      paste0(
        if (one) "This test is" else "These tests are",
        " approximate, because ",
        if (one || isTRUE(equivalence$one_sd)) "the standard deviation is" else "the standard deviations are",
        " estimated from the data."
      )
    },
    if (isTRUE(equivalence$adjusted)) {
      "The equivalence tests are not adjusted for multiple comparisons."
    },
    if (isTRUE(equivalence$wald)) {
      "Confidence intervals are Wald intervals, which match the tests."
    }
  )
}
