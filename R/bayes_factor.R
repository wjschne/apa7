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
bayes_factor_table <- function(data, data_label, ci = getOption("apa7.ci", .95), starred = NA, bolded = NA, column_formats = NULL, call = rlang::caller_env()) {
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
  labels <- if (inherits(data, "BFBayesFactor")) data_label else names(tests)
  labels <- labels %||% rep("", length(tests))
  # Tests without a name are named by their position
  unnamed <- is.na(labels) | !nzchar(labels)
  labels[unnamed] <- paste("Test", seq_along(tests))[unnamed]
  names_in_note <- display_names(labels, active_labels())
  labels <- display_names(labels, active_labels(), format = FALSE)

  rows <- lapply(tests, \(x) bayes_factor_row(x, kind, ci, call = call))
  d_b <- dplyr::bind_rows(rows)
  if (anyNA(d_b$log_BF)) {
    cli::cli_warn(
      c(
        "The Bayes factor of {.val {labels[is.na(d_b$log_BF)]}} could not be computed, so its cell is blank.",
        i = "BayesFactor cannot compute it when the evidence is extreme (e.g., a correlation near 1)."
      ),
      call = call
    )
  }
  if (inverted) {
    d_b$log_BF <- -d_b$log_BF
    column_formats$BF@header <- "BF~01~"
    column_formats$BF@latex <- "$BF_{01}$"
  }
  d_b$BF <- exp(d_b$log_BF)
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
    note = list(model_sentences = bayes_factor_note_sentences(tests, kind, inverted, names_in_note))
  )
  # Bayes factors that are too large or small for R's numbers
  extreme <- which(abs(d_b$log_BF) > 700)
  bf_header <- as.character(column_formats$BF@header)
  if (length(extreme) > 0 && bf_header %in% colnames(out)) {
    cells <- out[[bf_header]]
    cells[extreme] <- sci_from_log(d_b$log_BF[extreme])
    cells[!is.na(cells)] <- align_chr(trimws(cells[!is.na(cells)], whitespace = "[\\h\\v]"))
    out[[bf_header]] <- cells
  }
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
  # (On the log scale, because very strong evidence is infinite in R's numbers)
  log_bf <- BayesFactor::extractBF(x, logbf = TRUE)$bf[1]
  if (kind == "contingency") {
    return(tibble::tibble(log_BF = log_bf))
  }
  # Draws of the standardized effect (delta), the correlation (rho), or the
  # proportion (p)
  draws <- with_fixed_seed(suppressMessages(
    BayesFactor::posterior(bayes_factor_centered(x), iterations = 1e5, progress = FALSE)
  ))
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
    log_BF = log_bf
  )
}

#' Evaluate an expression with the same random numbers each time, without a
#' change in the random numbers of the code that follows
#' @keywords internal
#' @noRd
with_fixed_seed <- function(expr) {
  env <- globalenv()
  kind <- RNGkind()
  old <- env[[".Random.seed"]]
  on.exit({
    if (is.null(old)) {
      RNGkind(kind[1], kind[2], kind[3])
      rm(list = ".Random.seed", envir = env)
    } else {
      assign(".Random.seed", old, envir = env)
    }
  })
  set.seed(1, kind = "default", normal.kind = "default", sample.kind = "default")
  force(expr)
}

#' Scientific notation of numbers given by their natural logarithms (e.g.,
#' 7.18 times 10^312^)
#' @keywords internal
#' @noRd
sci_from_log <- function(x, digits = 2) {
  x <- x / log(10)
  power <- floor(x)
  mantissa <- round(10^(x - power), digits)
  power <- power + (mantissa >= 10)
  mantissa <- ifelse(mantissa >= 10, mantissa / 10, mantissa)
  paste0(formatC(mantissa, digits = digits, format = "f"), "\u00D710^", signs::signs(power), "^")
}

#' What the tests of a table have, as text that names the tests if they differ
#' (e.g., "0.71 (Memory) and 1.41 (Speed)")
#' @param x text for each test
#' @param labels names of the tests
#' @keywords internal
#' @noRd
values_by_test <- function(x, labels) {
  values <- unique(x)
  if (length(values) == 1) {
    return(values)
  }
  and_list(purrr::map_chr(values, \(v) paste0(v, " (", and_list(labels[x == v]), ")")))
}

#' Note sentences of a table of BayesFactor tests
#' @keywords internal
#' @noRd
bayes_factor_note_sentences <- function(tests, kind, inverted = FALSE, labels = paste("Test", seq_along(tests))) {
  num <- \(x) trimws(signs::signs(x, accuracy = the$accuracy))
  values <- \(x) values_by_test(num(x), labels)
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
      "a prior concentration of ", values(setting("a")), " and ",
      values_by_test(purrr::map_chr(tests, sampling_plan), labels)
    )
  )
  null <- switch(
    kind,
    t = "*&delta;* = 0",
    cor = "*&rho;* = 0",
    proportion = "the proportion equals the null value",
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
        if (length(unique(mu)) == 1) {
          sub("^-", "\u2212", format_each(mu[1]))
        } else {
          values <- sub("^-", "\u2212", format_each(mu))
          paste(paste0(values, " for ", labels), collapse = "; ")
        },
        ")."
      ))
    }
  }
  # One-sided or interval alternatives
  symbol <- switch(kind, t = "*&delta;*", cor = "*&rho;*", proportion = "the proportion", "the effect")
  limits <- switch(kind, cor = c(-1, 1), proportion = c(0, 1), c(-Inf, Inf))
  alternatives <- purrr::map(identifier, \(i) alternative_interval(i$nullInterval, symbol, limits, num))
  for (type in c("one-sided", "an interval", "outside an interval")) {
    is_type <- purrr::map_lgl(alternatives, \(a) identical(a$type, type))
    if (any(is_type)) {
      sentences <- c(sentences, paste0(
        "The alternative hypothesis",
        if (!all(is_type)) paste0(" of ", and_list(labels[is_type])),
        " is ", type, " (",
        values_by_test(purrr::map_chr(alternatives[is_type], "text"), labels[is_type]),
        ")."
      ))
    }
  }
  if (kind != "contingency") {
    sentences <- c(sentences, "Estimates are posterior medians with equal-tailed credible intervals.")
  }
  sentences
}

#' The interval of an alternative hypothesis, for the note
#' @param interval `nullInterval` of a BayesFactor result. It has the attribute
#'   "complement" if the hypothesis is everything outside the interval.
#' @param symbol what the interval is of
#' @param limits the smallest and largest possible values
#' @param num function that formats numbers
#' @returns list with `type` and `text`, or `NULL` if every value is possible
#' @keywords internal
#' @noRd
alternative_interval <- function(interval, symbol, limits, num) {
  if (is.null(interval)) {
    return(NULL)
  }
  has_low <- interval[1] > limits[1]
  has_high <- interval[2] < limits[2]
  outside <- isTRUE(attr(interval, "complement"))
  below <- \(x) paste0(symbol, " < ", num(x))
  above <- \(x) paste0(symbol, " > ", num(x))
  if (has_low && has_high) {
    if (outside) {
      list(type = "outside an interval", text = paste(below(interval[1]), "or", above(interval[2])))
    } else {
      list(type = "an interval", text = paste0(num(interval[1]), " < ", symbol, " < ", num(interval[2])))
    }
  } else if (has_low) {
    list(type = "one-sided", text = if (outside) below(interval[1]) else above(interval[1]))
  } else if (has_high) {
    list(type = "one-sided", text = if (outside) above(interval[2]) else below(interval[2]))
  }
}

#' The sampling plan of a Bayes factor of a contingency table, for the note
#' @keywords internal
#' @noRd
sampling_plan <- function(x) {
  model <- x@numerator[[1]]
  switch(
    model@type,
    poisson = "a Poisson sampling plan, with no totals fixed",
    "joint multinomial" = "a joint multinomial sampling plan, with the overall total fixed",
    "independent multinomial" = paste0(
      "an independent multinomial sampling plan, with the ",
      if (identical(model@prior$fixedMargin, "rows")) "row" else "column", " totals fixed"
    ),
    hypergeometric = "a hypergeometric sampling plan, with the row and column totals fixed",
    paste("a sampling plan of type", model@type)
  )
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
  # (An interval has two results: that it holds delta, and its complement)
  tests[if (isTRUE(attr(model@identifier$nullInterval, "complement"))) 2 else 1]
}
