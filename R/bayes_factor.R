# Bayes factor tests (BayesFactor package) ----

#' Whether x is a BayesFactor result, or a list of them
#' @keywords internal
#' @noRd
is_bayes_factor_input <- function(x) {
  inherits(x, "BFBayesFactor") ||
    (is.list(x) && !is.data.frame(x) && length(x) > 0 &&
      all(purrr::map_lgl(x, \(b) inherits(b, "BFBayesFactor"))))
}

#' The kind of test a BayesFactor result holds
#' @returns `"t"`, `"cor"`, `"proportion"`, or `"contingency"`
#' @keywords internal
#' @noRd
bayes_factor_kind <- function(x, call = rlang::caller_env()) {
  if (length(x) != 1) {
    cli::cli_abort(c(
      "{.fn apa_htest} needs a BayesFactor result with one alternative model, not {length(x)}.",
      i = "Results of {.fn BayesFactor::anovaBF}, {.fn BayesFactor::regressionBF}, or {.fn BayesFactor::generalTestBF} compare several models.",
      i = "For Bayesian regression or ANOVA tables, fit the model with rstanarm or brms and use {.fn apa_parameters}."
    ), call = call)
  }
  numerator <- class(x@numerator[[1]])[1]
  kind <- switch(
    numerator,
    BFindepSample = "t",
    BFoneSample = "t",
    BFcorrelation = "cor",
    BFproportion = "proportion",
    BFcontingencyTable = "contingency",
    NA_character_
  )
  if (is.na(kind)) {
    cli::cli_abort(c(
      "{.fn apa_htest} does not support BayesFactor results of class {.cls {numerator}}.",
      i = "It supports {.fn BayesFactor::ttestBF}, {.fn BayesFactor::correlationBF}, {.fn BayesFactor::proportionBF}, and {.fn BayesFactor::contingencyTableBF}.",
      i = "For Bayesian regression or ANOVA tables, fit the model with rstanarm or brms and use {.fn apa_parameters}."
    ), call = call)
  }
  kind
}

#' A table of BayesFactor tests: the posterior median of the effect, its
#' credible interval, and the Bayes factor
#' @param data a BFBayesFactor object or a list of them
#' @param data_label label of a single object (its expression)
#' @keywords internal
#' @noRd
bayes_factor_table <- function(data, data_label, ci = 0.95, starred = NA, bolded = NA, column_formats = NULL, call = rlang::caller_env()) {
  rlang::check_installed("BayesFactor", reason = "for tables of Bayes factor tests.")
  stop_without_p_values(starred, bolded, "Bayes factors")
  if (is.null(column_formats)) {
    column_formats <- the$column_formats
  }
  tests <- if (inherits(data, "BFBayesFactor")) list(data) else data
  # One-sided (interval) tests hold the interval's model and its complement,
  # and the first is the hypothesis tested
  tests <- purrr::map(tests, \(x) {
    if (length(x) == 2 && !is.null(x@numerator[[1]]@identifier$nullInterval)) x[1] else x
  })
  # Inverted results (e.g., 1 / ttestBF(...)) are evidence for the null
  # hypothesis (BF01). They are inverted back, because the null model has no
  # posterior distribution of the effect.
  inverted <- purrr::map_lgl(tests, \(x) length(x) == 1 && bayes_factor_is_null(x@numerator[[1]]))
  if (any(inverted) && !all(inverted)) {
    cli::cli_abort(c(
      "The Bayes factors compare hypotheses in different directions.",
      i = "Some compare the null hypothesis with the alternative (e.g., {.code 1 / ttestBF(...)}), and others the alternative with the null."
    ), call = call)
  }
  inverted <- all(inverted)
  if (inverted) {
    tests <- purrr::map(tests, \(x) 1 / x)
  }
  kinds <- vapply(tests, bayes_factor_kind, character(1), call = call)
  no_null <- purrr::map_lgl(tests, \(x) length(x) == 1 && !bayes_factor_is_null(x@denominator))
  if (any(no_null)) {
    cli::cli_abort(c(
      "{.fn apa_htest} needs Bayes factors that compare a hypothesis with the null hypothesis.",
      x = "A result compares two alternative hypotheses (e.g., an interval with its complement)."
    ), call = call)
  }
  if (length(unique(kinds)) > 1) {
    cli::cli_abort(c(
      "{.fn apa_htest} needs BayesFactor results of one kind, not {.val {unique(kinds)}}.",
      i = "Make a table for each kind of test."
    ), call = call)
  }
  kind <- kinds[1]
  labels <- if (inherits(data, "BFBayesFactor")) {
    data_label %||% "Test 1"
  } else if (!is.null(names(tests)) && all(nzchar(names(tests)))) {
    names(tests)
  } else {
    paste("Test", seq_along(tests))
  }

  rows <- lapply(tests, \(x) bayes_factor_row(x, kind, ci, call = call))
  d_b <- dplyr::bind_rows(rows)
  if (inverted) {
    d_b$BF <- 1 / d_b$BF
    column_formats$BF@header <- "BF~01~"
    column_formats$BF@latex <- "$BF_{01}$"
  }
  d_b$Parameter <- labels
  d_b$CI <- ci

  # The effect's symbol heads its column
  column_formats$Parameter@formatter <- \(x, ...) x
  column_formats$CI@header <- "{round(ci * 100, 2)}% CrI"
  column_formats$CI@latex <- "{round(ci * 100, 2)}\\% CrI"
  column_formats$CI@abbreviation <- c(CrI = "credible interval")
  effect <- bayes_factor_effect(kind)
  if (!is.null(effect)) {
    column_formats$Median@header <- effect[["header"]]
    column_formats$Median@latex <- effect[["latex"]]
    if (!is.na(effect[["abbreviation"]])) {
      column_formats$Median@abbreviation <- effect[["abbreviation"]]
    } else {
      column_formats$Median@abbreviation <- character(0)
    }
    if (kind %in% c("cor", "proportion")) {
      column_formats$Median@formatter <- the$trim_leading_zero
    }
  }
  predictor_parameters <- if (kind == "contingency") {
    c("Parameter", "BF")
  } else {
    c("Parameter", "Median", "CI", "BF")
  }
  out <- format_apa_parameters(
    d_b,
    predictor_parameters = predictor_parameters,
    starred = starred,
    bolded = bolded,
    column_formats = column_formats,
    note = list(model_sentences = bayes_factor_note_sentences(tests, kind, inverted))
  )
  # Correlations and proportions have no leading zero, in their intervals too
  ci_header <- as.character(glue::glue(column_formats$CI@header, ci = ci))
  if (kind %in% c("cor", "proportion") && ci_header %in% colnames(out)) {
    trim <- \(x) signs::signs(x, accuracy = the$accuracy, trim_leading_zeros = TRUE)
    out[[ci_header]] <- ci_md(trim(d_b$CI_low), trim(d_b$CI_high), missing = is.na(d_b$CI_low))
  }
  out
}

#' The column of the effect of each kind of test
#' @keywords internal
#' @noRd
bayes_factor_effect <- function(kind) {
  switch(
    kind,
    t = c(header = "*&delta;*", latex = "$\\delta$", abbreviation = "standardized effect size (posterior median)"),
    cor = c(header = "*&rho;*", latex = "$\\rho$", abbreviation = "correlation (posterior median)"),
    proportion = c(header = "Proportion", latex = "Proportion", abbreviation = NA_character_),
    NULL
  )
}

#' The posterior median and credible interval of one test's effect, and its
#' Bayes factor
#' @keywords internal
#' @noRd
bayes_factor_row <- function(x, kind, ci, call = rlang::caller_env()) {
  bf <- BayesFactor::extractBF(x)$bf[1]
  if (kind == "contingency") {
    return(tibble::tibble(BF = bf))
  }
  # Draws of the standardized effect (delta), the correlation (rho), or the
  # proportion (p)
  draws <- suppressMessages(BayesFactor::posterior(bayes_factor_centered(x), iterations = 10000, progress = FALSE))
  draws <- as.matrix(draws)
  column <- switch(kind, t = "delta", cor = "rho", proportion = "p")
  if (!(column %in% colnames(draws))) {
    cli::cli_abort("The posterior of the BayesFactor result has no {.var {column}}.", call = call) # nocov
  }
  values <- as.numeric(draws[, column])
  interval <- bayestestR::eti(values, ci = ci)
  tibble::tibble(
    Median = stats::median(values),
    CI_low = interval$CI_low,
    CI_high = interval$CI_high,
    BF = bf
  )
}

#' Note sentences of a table of BayesFactor tests
#' @keywords internal
#' @noRd
bayes_factor_note_sentences <- function(tests, kind, inverted = FALSE) {
  num <- \(x) trimws(signs::signs(x, accuracy = the$accuracy))
  values <- \(x) and_list(unique(num(x)))
  # The prior's settings, and the interval of a one-sided test
  prior_settings <- purrr::map(tests, \(x) x@numerator[[1]]@prior)
  identifier <- purrr::map(tests, \(x) x@numerator[[1]]@identifier)
  setting <- \(name) purrr::map_dbl(prior_settings, \(p) as.numeric(p[[name]] %||% NA_real_))
  scales <- setting("rscale")
  package <- cite("moreyBayesFactorComputationBayes2026")
  prior <- switch(
    kind,
    t = paste0(
      "a Cauchy prior on the standardized effect size *&delta;* with scale ",
      values(scales), " ", cite("rouderBayesianTestsAccepting2009")
    ),
    cor = paste0(
      "a stretched beta prior on *&rho;* with scale ", values(scales), " ",
      cite("lyHaroldJeffreyssDefault2016")
    ),
    proportion = paste0(
      "a logistic prior on the log odds of the proportion, centered on the null value ",
      values(setting("p0")),
      ", with scale ", values(scales)
    ),
    contingency = paste0(
      "independent Dirichlet priors with concentration ",
      values(setting("a"))
    )
  )
  null <- switch(
    kind,
    t = "*&delta;* = 0",
    cor = "*&rho;* = 0",
    proportion = "the null value",
    contingency = "independence"
  )
  sentences <- paste0(
    if (inverted) {
      "Bayes factors (BF~01~) compare the null hypothesis ("
    } else {
      "Bayes factors (BF~10~) compare the alternative hypothesis with the null hypothesis ("
    },
    null, if (inverted) ") with the alternative hypothesis" else ")",
    ", computed with the BayesFactor package ", package, ", with ", prior, "."
  )
  # The mean that delta is measured from, unless it is 0
  if (kind == "t") {
    mu <- purrr::map_dbl(tests, \(x) bayes_factor_null_mean(x) %||% 0)
    if (any(mu != 0)) {
      sentences <- c(sentences, paste0(
        "*&delta;* is the standardized difference from the mean under the null hypothesis (",
        and_list(unique(sub("^-", "\u2212", format_each(mu)))), ")."
      ))
    }
  }
  # One-sided or interval alternatives
  intervals <- purrr::map(identifier, \(i) i$nullInterval)
  intervals <- intervals[!purrr::map_lgl(intervals, is.null)]
  if (length(intervals) > 0) {
    symbol <- switch(kind, t = "*&delta;*", cor = "*&rho;*", proportion = "the proportion", "the effect")
    restriction <- \(r) {
      if (is.infinite(r[1])) {
        paste0(symbol, " < ", num(r[2]))
      } else if (is.infinite(r[2])) {
        paste0(symbol, " > ", num(r[1]))
      } else {
        paste0(num(r[1]), " < ", symbol, " < ", num(r[2]))
      }
    }
    sentences <- c(sentences, paste0(
      "The alternative hypothesis is one-sided (",
      and_list(unique(purrr::map_chr(intervals, restriction))),
      ")."
    ))
  }
  if (kind != "contingency") {
    sentences <- c(sentences, "Estimates are posterior medians with equal-tailed credible intervals.")
  }
  sentences
}

#' Is a BayesFactor model the null hypothesis?
#' @keywords internal
#' @noRd
bayes_factor_is_null <- function(model) {
  startsWith(model@longName, "Null")
}

#' The mean under the null hypothesis of a one-sample (or paired) t test, or
#' NULL for other tests
#' @keywords internal
#' @noRd
bayes_factor_null_mean <- function(x) {
  model <- x@numerator[[1]]
  if (inherits(model, "BFoneSample")) model@prior$mu %||% 0 else NULL
}

#' A one-sample t test with its data centered on the mean under the null
#' hypothesis
#'
#' BayesFactor::posterior() (0.9.12-4.8) gives delta as the standardized
#' distance of the mean from 0, with its prior centered there, whatever mean
#' was tested. With centered data, the null mean is 0.
#' @keywords internal
#' @noRd
bayes_factor_centered <- function(x) {
  mu <- bayes_factor_null_mean(x)
  if (is.null(mu) || mu == 0) {
    return(x)
  }
  model <- x@numerator[[1]]
  tests <- BayesFactor::ttestBF(
    x@data$y - mu,
    mu = 0,
    rscale = model@prior$rscale,
    nullInterval = model@identifier$nullInterval
  )
  tests[1]
}
