# Bayesian regression tables (rstanarm and brms) ----

#' @details
#' For Bayesian regression models fit with `rstanarm` (`stanreg`) or `brms`
#' (`brmsfit`), the table shows each coefficient's posterior median (*Mdn*),
#' its 95% equal-tailed credible interval (CrI), and its probability of
#' direction (*pd*, the proportion of the posterior with the median's sign;
#' Makowski et al., 2019), computed by the parameters and bayestestR
#' packages. Add `"ROPE_Percentage"` (the percentage of the posterior in the
#' region of practical equivalence), `"Rhat"`, `"ESS_tail"`, or `"ESS_bulk"`
#' to `predictor_parameters` to show them. [apa_note()] names the model and
#' package, the chains, iterations, and warmup, and the prior of each
#' coefficient, says whether the chains converged (all \eqn{\hat{R}}{R-hat}
#' \eqn{\le}{<=} 1.01 and tail effective sample sizes \eqn{\ge}{>=} 400; a
#' warning is given when they did not), and gives *N*. Coefficients of models
#' with a link function (e.g., logistic regression) are on the link scale.
#' With a logit or log link, their exponentiated posterior medians are shown
#' too (`exponentiate`), labeled as for `glm` models (e.g., *OR*); add
#' `"Exp_CI"` for their credible intervals. Since exponentiating is monotonic,
#' these are the medians and limits of the exponentiated posterior.
#'
#' Ordinal models (`rstanarm::stan_polr()` and `brms::cumulative()`) show their
#' thresholds after the predictors, without *pd* or odds ratios. If a `brms`
#' model has predictors of other parameters (e.g., of `sigma`), the note says
#' that their coefficients are not shown. It also says so of smooth terms, of
#' which `brms` tables show only the linear part. In `brms` models with several
#' outcomes, each coefficient's name begins with its outcome. Models fit with
#' `algorithm = "optimizing"` have no table.
#'
#' For Bayesian mixed models (e.g., `rstanarm::stan_lmer()`, or `brms` models
#' with group-level terms), the random effects are shown below the fixed
#' effects as for `lme4` models (`random`, `effect_headings`, and
#' `random_scale`), with the posterior median and credible interval of each
#' standard deviation and correlation (and of the residual standard deviation
#' of linear models), or, with `random_scale = "variance"`, of each variance
#' and covariance. The convergence
#' check covers the random effects too, and *N* gives the number of clusters.
#' @references
#' Bürkner, P.-C. (2017). brms: An R package for Bayesian multilevel models
#' using Stan. *Journal of Statistical Software, 80*(1).
#' \doi{10.18637/jss.v080.i01}
#'
#' Makowski, D., Ben-Shachar, M. S., Chen, S. H. A., & Lüdecke, D. (2019).
#' Indices of effect existence and significance in the Bayesian framework.
#' *Frontiers in Psychology, 10*, 2767. \doi{10.3389/fpsyg.2019.02767}
#'
#' Goodrich, B., Gabry, J., Ali, I., & Brilleman, S. (2025). *rstanarm:
#' Bayesian applied regression modeling via Stan* (Version 2.32.2)
#' \[Computer software\]. <https://mc-stan.org/rstanarm/>
#' @export
#' @rdname apa_parameters
#' @examples
#' \donttest{
#' if (requireNamespace("rstanarm", quietly = TRUE)) {
#'   fit_bayes <- rstanarm::stan_glm(
#'     mpg ~ wt + hp,
#'     data = mtcars,
#'     chains = 2,
#'     iter = 1000,
#'     refresh = 0,
#'     seed = 1
#'   )
#'   apa_parameters(fit_bayes)
#' }
#' }
apa_parameters.stanreg <- function(
  fit,
  predictor_parameters = c("Parameter", "Median", "Exp_Coefficient", "CI", "pd"),
  starred = NA,
  bolded = NA,
  column_formats = NULL,
  t_with_df = TRUE,
  exponentiate = NULL,
  random = TRUE,
  effect_headings = TRUE,
  random_scale = c("sd", "variance"),
  ...,
  labels = NULL
) {
  local_call_labels(labels, column_formats, fit)
  stop_bayes_unsupported(fit)
  check_model_class(fit, "apa_parameters", "stanreg")
  bayes_parameters(
    fit,
    predictor_parameters = predictor_parameters,
    starred = starred,
    bolded = bolded,
    column_formats = column_formats,
    t_with_df = t_with_df,
    exponentiate = exponentiate,
    random = random,
    effect_headings = effect_headings,
    random_scale = match.arg(random_scale),
    ...
  )
}

#' @export
#' @rdname apa_parameters
apa_parameters.brmsfit <- function(
  fit,
  predictor_parameters = c("Parameter", "Median", "Exp_Coefficient", "CI", "pd"),
  starred = NA,
  bolded = NA,
  column_formats = NULL,
  t_with_df = TRUE,
  exponentiate = NULL,
  random = TRUE,
  effect_headings = TRUE,
  random_scale = c("sd", "variance"),
  ...,
  labels = NULL
) {
  local_call_labels(labels, column_formats, fit)
  check_model_class(fit, "apa_parameters", "brmsfit")
  bayes_parameters(
    fit,
    predictor_parameters = predictor_parameters,
    starred = starred,
    bolded = bolded,
    column_formats = column_formats,
    t_with_df = t_with_df,
    exponentiate = exponentiate,
    random = random,
    effect_headings = effect_headings,
    random_scale = match.arg(random_scale),
    ...
  )
}

# Fit statistics ----

#' @details
#' For Bayesian regression models (`rstanarm` and `brms`), the default
#' metrics are the Bayesian *R*^2^, the expected log pointwise predictive
#' density (`ELPD`), and the leave-one-out information criterion (`LOOIC`),
#' from [performance::model_performance()]. [apa_performance_comparison()]
#' compares these models without tests, by the Bayesian *R*^2^, ELPD, and
#' each model's difference in ELPD from the best model (`ELPD_diff`, 0 for
#' the best model) with its standard error (`ELPD_diff_SE`), from
#' [loo::loo_compare()]. A warning is given when some observations have
#' Pareto *k* > 0.7, which makes the leave-one-out estimates unreliable.
#' @export
#' @rdname apa_performance
apa_performance.stanreg <- function(
  fit,
  metrics = c("R2", "ELPD", "LOOIC"),
  column_formats = NULL,
  labels = NULL
) {
  local_call_labels(labels, column_formats, fit)
  stop_bayes_unsupported(fit)
  stop_bayes_approximate(fit)
  check_model_class(fit, "apa_performance", "stanreg")
  muffle_backtick_warning(suppressMessages(
    performance_table(fit, metrics = metrics, column_formats = column_formats, text = TRUE)
  ))
}

#' @export
#' @rdname apa_performance
apa_performance.brmsfit <- function(
  fit,
  metrics = c("R2", "ELPD", "LOOIC"),
  column_formats = NULL,
  labels = NULL
) {
  local_call_labels(labels, column_formats, fit)
  check_model_class(fit, "apa_performance", "brmsfit")
  stop_bayes_approximate(fit)
  if (bayes_is_multivariate(fit)) {
    return(bayes_multivariate_performance(fit, metrics, column_formats))
  }
  muffle_backtick_warning(suppressMessages(
    performance_table(fit, metrics = metrics, column_formats = column_formats, text = TRUE)
  ))
}

# Coefficients of Bayesian models ----

#' The table of a Bayesian regression model (stanreg or brmsfit)
#' @keywords internal
#' @noRd
bayes_parameters <- function(
  fit,
  predictor_parameters,
  starred,
  bolded,
  column_formats,
  t_with_df,
  exponentiate = NULL,
  random = TRUE,
  effect_headings = TRUE,
  random_scale = "sd",
  ...,
  call = rlang::caller_env()
) {
  stop_without_p_values(starred, bolded, "Bayesian models")
  dots <- bayes_other_arguments(list(...), call = call)
  if (is.null(column_formats)) {
    column_formats <- the$column_formats
  }
  is_multivariate <- bayes_is_multivariate(fit)
  if (is_multivariate) {
    # The outcome and the predictor are formatted separately
    column_formats$Parameter@formatter <- bayes_name_formatter(column_formats$Parameter@formatter)
  }
  names(predictor_parameters) <- NULL
  tests <- c("pd", if ("ROPE_Percentage" %in% predictor_parameters) "rope")
  # parameters stops with an error for the priors of negative binomial models,
  # and gives a prior on R2 as if it were a coefficient
  own_priors <- inherits(fit, "stanreg") && bayes_needs_own_priors(fit)
  d_b <- muffle_bayes_warnings(suppressMessages(rlang::inject(model_parameters(
    fit,
    priors = inherits(fit, "stanreg") && !own_priors,
    centrality = "median",
    ci_method = "eti",
    test = tests,
    diagnostic = c("Rhat", "ESS"),
    effects = "fixed",
    component = "conditional",
    !!!dots
  )))) |>
    tibble::as_tibble()
  d_b <- d_b[!bayes_is_auxiliary(fit, d_b$Parameter), , drop = FALSE]
  if (own_priors) {
    d_b <- bayes_stanreg_priors(fit, d_b)
  }
  # parameters gives the priors of rstanarm models but not of brms models
  if (inherits(fit, "brmsfit") && !"Prior_Distribution" %in% colnames(d_b)) {
    d_b <- bayes_brms_priors(fit, d_b)
  } else if (inherits(fit, "stanreg")) {
    d_b$Prior_centered <- d_b$Parameter == "(Intercept)"
  }
  is_threshold <- bayes_is_threshold(fit, d_b$Parameter)
  # (brms names coefficients "b_wt")
  raw_names <- sub("^b_", "", d_b$Parameter)[order(is_threshold)]
  d_b$Parameter <- bayes_parameter_names(fit, d_b$Parameter)
  # Predictors first, then thresholds, whose signs are not of interest
  d_b$pd[is_threshold] <- NA
  if ("ROPE_Percentage" %in% colnames(d_b)) {
    d_b$ROPE_Percentage[is_threshold] <- NA
  }
  d_b <- d_b[order(is_threshold), , drop = FALSE]
  is_threshold <- sort(is_threshold)
  ci <- if ("CI" %in% colnames(d_b)) d_b$CI[1] else 0.95

  # Intervals are credible intervals
  column_formats$CI@header <- "{round(ci * 100, 2)}% CrI"
  column_formats$CI@latex <- "{round(ci * 100, 2)}\\% CrI"
  column_formats$CI@abbreviation <- c(CrI = "credible interval")

  # Exponentiated medians and interval limits are the medians and limits of
  # the exponentiated posterior, because exp() is monotonic
  link <- bayes_family(fit)$link
  if (is.null(exponentiate)) {
    exponentiate <- length(link) == 1 && link %in% c("logit", "log")
  }
  if (isTRUE(exponentiate)) {
    d_b <- bayes_exp_columns(d_b, predictor_parameters)
    exp_columns <- intersect(c("Exp_Coefficient", "Exp_CI_low", "Exp_CI_high"), colnames(d_b))
    d_b[is_threshold, exp_columns] <- NA
    exp_label <- if (any(is_threshold) && identical(link, "logit")) {
      c(header = "*OR*", latex = "$OR$", abbreviation = "cumulative odds ratio")
    } else {
      # (Models with several outcomes have several families)
      family <- bayes_family(fit)
      exp_coefficient_label(fit, list(family = family$family %||% "", link = family$link %||% ""))
    }
    column_formats <- label_exp_columns(column_formats, exp_label)
    column_formats$Exp_CI@header <- sub("% CI for", "% CrI for", column_formats$Exp_CI@header, fixed = TRUE)
    column_formats$Exp_CI@latex <- sub("% CI for", "% CrI for", column_formats$Exp_CI@latex, fixed = TRUE)
    column_formats$Exp_CI@abbreviation <- c(CrI = "credible interval")
  }

  # For apa_text(), before the names and numbers are formatted
  text <- text_record(
    d_b,
    column_formats,
    list(kind = "coefficients", names = raw_names, default = c("Median", "CI", "pd"), interval = "CrI"),
    labels = column_formats$Parameter@formatter(d_b$Parameter)
  )

  # Convergence of the fixed effects and, if shown, the random effects
  convergence <- d_b

  # Random-effect SDs and correlations from the posterior draws
  is_mixed <- isTRUE(insight::is_mixed_model(fit))
  random_abbreviations <- NULL
  correlation_rows <- integer(0)
  name_formatter <- column_formats$Parameter@formatter
  if (is_mixed && random) {
    d_r <- bayes_random_effects(fit, ci)
    convergence <- dplyr::bind_rows(convergence, bayes_random_diagnostics(fit, d_r))
    # Names are formatted here, because random-effect labels are built below
    d_b$Parameter <- name_formatter(d_b$Parameter)
    random_rows <- random_effect_rows(
      d_r,
      name_formatter,
      column_accuracy(column_formats, "Median"),
      scale = random_scale,
      symbols_in_labels = !effect_headings
    )
    kinds <- attr(random_rows, "kinds")
    text$random <- bayes_random_text(random_rows, column_formats, ci)
    random_abbreviations <- random_effect_abbreviations(random_scale, kinds)
    random_rows <- dplyr::rename(random_rows, Median = "Coefficient")
    d_b$Median <- signs::signs(d_b$Median, accuracy = column_accuracy(column_formats, "Median"))
    d_b <- mixed_effect_sections(
      d_b,
      random_rows,
      headings = effect_headings,
      random_heading = random_effects_heading(random_scale, kinds)
    )
    # Correlations have no leading zero, in their intervals too
    if (random_scale == "sd") {
      symbol <- random_effect_symbols("sd")[["association"]]
      correlation_rows <- which(grepl(symbol, d_b$Parameter, fixed = TRUE))
    }
    column_formats$Parameter@formatter <- \(x, ...) x
  }

  out <- format_apa_parameters(
    d_b,
    predictor_parameters = predictor_parameters,
    starred = starred,
    bolded = bolded,
    column_formats = column_formats,
    t_with_df = t_with_df,
    note = list(
      model_sentences = bayes_note_sentences(
        fit,
        d_b = convergence,
        exponentiated = isTRUE(exponentiate) && "Exp_Coefficient" %in% predictor_parameters,
        random_shown = is_mixed && random,
        shown = c(
          CI = shows_ci(predictor_parameters, exponentiated = TRUE),
          pd = "pd" %in% predictor_parameters
        ),
        name_formatter = if (is_mixed && random) name_formatter else column_formats$Parameter@formatter,
        call = call
      ),
      thresholds = if (any(is_threshold)) link,
      random_abbreviations = random_abbreviations
    )
  )
  ci_header <- as.character(glue::glue(column_formats$CI@header, ci = ci))
  if (length(correlation_rows) > 0 && ci_header %in% colnames(out)) {
    trim <- \(x) signs::signs(x, accuracy = column_accuracy(column_formats, "CI"), trim_leading_zeros = TRUE)
    out[[ci_header]][correlation_rows] <- ci_md(
      trim(d_b$CI_low[correlation_rows]),
      trim(d_b$CI_high[correlation_rows]),
      missing = is.na(d_b$CI_low[correlation_rows])
    )
  }
  out <- set_text(out, text)
  if ((is_mixed && random) || is_multivariate) labels_formatted(out) else out
}

#' Stop for Bayesian models that apa7 has no table for
#' @keywords internal
#' @noRd
stop_bayes_unsupported <- function(fit, call = rlang::caller_env()) {
  if (inherits(fit, "stanmvreg")) {
    cli::cli_abort(
      c(
        "apa7 has no tables of {.fn rstanarm::stan_mvmer} and {.fn rstanarm::stan_jm} models.",
        i = "It has tables of brms models with several outcomes."
      ),
      call = call
    )
  }
  if (inherits(fit, "nlmerMod")) {
    cli::cli_abort(
      c(
        "apa7 has no tables of {.fn rstanarm::stan_nlmer} models.",
        i = "It has tables of nonlinear brms models."
      ),
      call = call
    )
  }
  if (identical(fit$algorithm, "optimizing")) {
    cli::cli_abort(
      c(
        "apa7 has no tables of models fit with {.code algorithm = \"optimizing\"}.",
        i = "Fit the model with {.code algorithm = \"sampling\"} (the default)."
      ),
      call = call
    )
  }
  invisible(fit)
}

#' Is the posterior distribution of a Bayesian model approximated, not sampled?
#' @keywords internal
#' @noRd
bayes_is_approximate <- function(fit) {
  inherits(fit, c("stanreg", "brmsfit")) && length(fit$algorithm) == 1 &&
    !fit$algorithm %in% c("sampling", "fixed_param")
}

#' Stop for fit statistics of a model whose posterior was not sampled
#' @keywords internal
#' @noRd
stop_bayes_approximate <- function(fit, call = rlang::caller_env()) {
  if (bayes_is_approximate(fit)) {
    cli::cli_abort(
      c(
        "Models fit with {.code algorithm = \"{fit$algorithm}\"} have no fit statistics.",
        i = "Fit the model with {.code algorithm = \"sampling\"} (the default)."
      ),
      call = call
    )
  }
  invisible(fit)
}

#' Arguments in `...` for parameters::model_parameters(), without those that
#' are always the same in tables of Bayesian models
#' @keywords internal
#' @noRd
bayes_other_arguments <- function(dots, call = rlang::caller_env()) {
  fixed <- c("centrality", "ci_method", "test", "diagnostic", "effects", "component", "priors")
  given <- intersect(fixed, names(purrr::compact(dots)))
  if (length(given) > 0) {
    cli::cli_warn(
      c(
        "{.arg {given}} {?is/are} ignored for Bayesian models.",
        i = "Their tables have posterior medians and equal-tailed credible intervals."
      ),
      call = call
    )
  }
  # (apa_parameters() has a warning about vcov)
  dots[setdiff(names(dots), c(fixed, "vcov", "vcov_args"))]
}

#' Evaluate an expression without warnings that do not apply to the table
#'
#' bayestestR mentions tests that the table does not have.
#' @keywords internal
#' @noRd
muffle_bayes_warnings <- function(expr) {
  withCallingHandlers(
    muffle_backtick_warning(expr),
    warning = function(w) {
      if (grepl("Multivariate response models are not yet supported", conditionMessage(w), fixed = TRUE)) {
        invokeRestart("muffleWarning")
      }
    }
  )
}

#' Values of the random effects for `apa_text()`, with their credible
#' intervals, formatted as in the table
#' @param random_rows output of `random_effect_rows()`
#' @keywords internal
#' @noRd
bayes_random_text <- function(random_rows, column_formats, ci) {
  text <- attr(random_rows, "text", exact = TRUE)
  limits <- attr(random_rows, "limits", exact = TRUE)
  missing <- is.na(limits$low) | is.na(limits$high)
  # Correlations have no leading zero
  trim <- \(x) signs::signs(x, accuracy = column_accuracy(column_formats, "CI"), trim_leading_zeros = TRUE)
  text$values$CI <- text_clean(
    ifelse(
      limits$is_correlation,
      ci_md(trim(limits$low), trim(limits$high), missing = missing),
      column_formats$CI@formatter(limits$low, limits$high)
    ),
    missing = missing
  )
  text$headers[["CI"]] <- text_ci_header(ci, "CrI")
  text$default <- c(text$default, "CI")
  text
}

#' Names of the coefficients in the form parameters::format_parameters()
#' gives for frequentist models (e.g., `cyl [6]` for a factor level)
#'
#' brms names coefficients "b_Intercept" and "b_cyl6".
#' @keywords internal
#' @noRd
bayes_parameter_names <- function(fit, raw) {
  if (!inherits(fit, "brmsfit")) {
    formatted <- tryCatch(format_model_terms(fit), error = function(e) NULL)
    out <- unname(formatted[raw])
    return(ifelse(is.na(out), raw, out))
  }
  out <- sub("^b_", "", raw)
  # Coefficients of models with several outcomes begin with the outcome
  outcome <- bayes_outcome_of(fit, out)
  out <- outcome$rest
  # Thresholds of ordinal models (e.g., "Intercept[1]") are named by the
  # levels they separate, as in the tables of other ordinal models
  k <- as.integer(stringr::str_match(out, "^Intercept\\[(\\d+)\\]$")[, 2])
  if (any(!is.na(k))) {
    y <- tryCatch(insight::get_response(fit, verbose = FALSE), error = function(e) NULL)
    levels <- if (is.factor(y)) levels(y) else as.character(seq_len(max(k, na.rm = TRUE) + 1))
    out <- ifelse(is.na(k) | k >= length(levels), out, paste0(levels[k], "|", levels[k + 1]))
  }
  out[out == "Intercept"] <- "(Intercept)"
  known <- bayes_brms_terms(fit)
  is_term <- is.na(k) & out != "(Intercept)"
  # Linear parts of smooth terms (e.g., "bs_sx_1")
  smooth <- stringr::str_match(out, "^bs_(.+)_(\\d+)$")
  is_smooth <- !is.na(smooth[, 1])
  # The terms of an interaction are named separately, and joined as
  # parameters joins them
  out[is_term & !is_smooth] <- purrr::map_chr(
    sub("^bsp_", "", out[is_term & !is_smooth]),
    \(x) {
      parts <- term_parts(x, known)
      paste(dplyr::coalesce(parts$known, parts$raw), collapse = " \u00D7 ")
    }
  )
  out[is_smooth] <- purrr::map2_chr(smooth[is_smooth, 2], smooth[is_smooth, 3], \(term, i) {
    several <- sum(smooth[, 2] %in% term) > 1
    paste0(
      dplyr::coalesce(unname(known[paste0("smooth ", term)]), term),
      " (linear", if (several) paste0(" ", i), ")"
    )
  })
  has_outcome <- !is.na(outcome$name)
  out[has_outcome] <- paste0(outcome$name[has_outcome], outcome_mark, out[has_outcome])
  out
}

#' Stands between the outcome and the predictor in the names of coefficients
#' of models with several outcomes, until the names are formatted
#' @keywords internal
#' @noRd
outcome_mark <- "\uF8FF"

#' Format names of coefficients that begin with an outcome ("Y: Constant")
#' @param formatter function that formats the names of variables
#' @keywords internal
#' @noRd
bayes_name_formatter <- function(formatter) {
  force(formatter)
  function(x, ...) {
    has_outcome <- grepl(outcome_mark, x, fixed = TRUE)
    out <- formatter(sub(paste0("^.*", outcome_mark), "", x), ...)
    outcome <- formatter(sub(paste0(outcome_mark, ".*$"), "", x[has_outcome]), ...)
    out[has_outcome] <- paste0(outcome, ": ", out[has_outcome])
    out
  }
}

#' The outcome that each coefficient of a brms model belongs to
#' @param raw names of coefficients, without "b_"
#' @returns list with `response` (the outcome as brms names it) and `name`
#'   (as it is in the data), both `NA` for models with one outcome, and
#'   `rest` (the name of the coefficient without its outcome)
#' @keywords internal
#' @noRd
bayes_outcome_of <- function(fit, raw) {
  out <- list(response = rep(NA_character_, length(raw)), name = rep(NA_character_, length(raw)), rest = raw)
  if (!bayes_is_multivariate(fit)) {
    return(out)
  }
  forms <- fit$formula$forms
  # (Longer names first, because one name can begin with another)
  for (response in names(forms)[order(-nchar(names(forms)))]) {
    prefix <- paste0("^((bsp_|bs_)?)", response, "_")
    is_response <- is.na(out$response) & grepl(prefix, raw)
    out$response[is_response] <- response
    out$rest[is_response] <- sub(prefix, "\\1", raw[is_response])
    left <- forms[[response]]$formula[[2]]
    # (e.g., y | mi())
    while (is.call(left) && identical(left[[1]], quote(`|`))) left <- left[[2]]
    out$name[is_response] <- gsub("`", "", paste(deparse(left), collapse = " "), fixed = TRUE)
  }
  out
}

#' Names as brms writes them in coefficients, without the characters that the
#' names of its parameters cannot have
#' @keywords internal
#' @noRd
brms_coefficient_name <- function(x) {
  x <- gsub("[][ (),\"'?`]", "", x)
  signs <- c("+" = "P", "-" = "M", "*" = "MU", "/" = "D", "^" = "E", "=" = "EQ", "$" = "USD")
  for (s in names(signs)) x <- gsub(s, signs[[s]], x, fixed = TRUE)
  x
}

#' The formulas of a brms model, one for each outcome
#' @keywords internal
#' @noRd
bayes_formulas <- function(fit) {
  if (bayes_is_multivariate(fit)) fit$formula$forms else list(fit$formula)
}

#' The terms of a Bayesian model's formulas, without interactions
#' @keywords internal
#' @noRd
bayes_formula_terms <- function(fit) {
  formulas <- if (inherits(fit, "brmsfit")) lapply(bayes_formulas(fit), \(f) c(list(f$formula), f$pforms)) else list(list(fit$formula))
  terms <- lapply(unlist(formulas, recursive = FALSE), \(f) {
    labels <- tryCatch(attr(stats::terms(f), "term.labels"), error = function(e) character(0))
    unlist(lapply(labels, \(x) {
      parts <- tryCatch(str2lang(x), error = function(e) NULL)
      out <- character(0)
      while (is.call(parts) && identical(parts[[1]], quote(`:`))) {
        out <- c(paste(deparse(parts[[3]]), collapse = " "), out)
        parts <- parts[[2]]
      }
      c(paste(deparse(parts), collapse = " "), out)
    }))
  })
  unique(unlist(terms))
}

#' The variables of terms such as `s(x, z, k = 4)` and `mo(x)`
#' @keywords internal
#' @noRd
term_variables <- function(term) {
  arguments <- as.list(str2lang(term))[-1]
  names <- names(arguments) %||% rep("", length(arguments))
  unlist(lapply(arguments[names == ""], all.vars))
}

#' How the terms of a brms model's coefficients are written in tables
#' @returns character vector (e.g., `"g [No: other]"`), named by the terms as
#'   brms writes them (e.g., `"gNo:other"`). The names of smooth terms begin
#'   with `"smooth "`.
#' @keywords internal
#' @noRd
bayes_brms_terms <- function(fit) {
  data <- tryCatch(
    muffle_backtick_warning(insight::get_data(fit, verbose = FALSE)),
    error = function(e) NULL
  ) %||% fit$data
  terms <- gsub("`", "", bayes_formula_terms(fit), fixed = TRUE)
  level_names <- function(term, variable) {
    x <- data[[variable]]
    levels <- if (is.factor(x)) levels(x) else unique(as.character(x[!is.na(x)]))
    stats::setNames(paste0(variable, " [", levels, "]"), brms_coefficient_name(paste0(term, levels)))
  }
  is_group <- purrr::map_lgl(as.list(data), \(x) is.factor(x) || is.character(x))
  known <- lapply(names(is_group)[is_group], \(v) level_names(v, v))
  # Variables and computed terms (e.g., I(x^2)), and factors made in the formula
  known <- c(known, list(stats::setNames(colnames(data), brms_coefficient_name(colnames(data)))))
  known <- c(known, lapply(terms, \(term) {
    in_factor <- stringr::str_match(term, "^(?:as[.])?(?:factor|ordered)\\(([^(),]+)\\)$")[, 2]
    variables <- if (grepl("^(mo|s|t2)\\(", term)) tryCatch(term_variables(term), error = function(e) NULL)
    if (in_factor %in% colnames(data)) {
      level_names(term, in_factor)
    } else if (length(variables) > 0 && startsWith(term, "mo(")) {
      stats::setNames(paste0(variables[1], " (monotonic)"), brms_coefficient_name(term))
    } else if (length(variables) > 0) {
      # (brms names smooth terms by their variables)
      stats::setNames(
        paste(variables, collapse = " \u00D7 "),
        paste0("smooth ", sub("\\(.*$", "", term), paste(brms_coefficient_name(variables), collapse = ""))
      )
    } else {
      stats::setNames(term, brms_coefficient_name(term))
    }
  }))
  known <- unlist(known)
  known <- known[!duplicated(names(known)) & nzchar(names(known))]
  known[order(-nchar(names(known)))]
}

#' Exponentiated posterior medians and credible limits
#' @keywords internal
#' @noRd
bayes_exp_columns <- function(d_b, predictor_parameters) {
  if ("Exp_Coefficient" %in% predictor_parameters) {
    d_b$Exp_Coefficient <- exp(d_b$Median)
  }
  if ("Exp_CI" %in% predictor_parameters && all(c("CI_low", "CI_high") %in% colnames(d_b))) {
    d_b$Exp_CI_low <- exp(d_b$CI_low)
    d_b$Exp_CI_high <- exp(d_b$CI_high)
  }
  d_b
}

# Stars and bold need p-values, which Bayesian tables do not have
stop_without_p_values <- function(starred, bolded, tables, call = rlang::caller_env(2)) {
  used <- c(
    starred = !all(is.na(starred)),
    bolded = !all(is.na(bolded))
  )
  if (any(used)) {
    arguments <- names(used)[used]
    cli::cli_abort(
      c(
        "{.arg {arguments}} {cli::qty(length(arguments))}do{?es/} not apply to tables of {tables}.",
        i = "Stars and bold mark {.emph p}-values, and these tables have none."
      ),
      call = call
    )
  }
  invisible(NULL)
}

# Random effects ----

#' Clusters (grouping factors) and terms of the random effects
#'
#' @returns list with, for each cluster (named as in the posterior draws),
#'   `terms` (as in the draws) and `label` (the cluster's name in the lme4
#'   form, "inner:outer")
#' @keywords internal
#' @noRd
bayes_clusters <- function(fit) {
  if (inherits(fit, "brmsfit")) {
    re <- fit$ranef
    groups <- unique(re$group)
    stats::setNames(lapply(groups, \(g) list(
      terms = re$coef[re$group == g],
      # brms names nested clusters "outer:inner"
      label = paste(rev(strsplit(g, ":", fixed = TRUE)[[1]]), collapse = ":")
    )), groups)
  } else {
    cnms <- fit$glmod$reTrms$cnms
    stats::setNames(lapply(names(cnms), \(g) list(terms = cnms[[g]], label = g)), names(cnms))
  }
}

#' Posterior draws of random-effect SDs and correlations, and the residual SD
#'
#' @returns list of numeric vectors, each with attributes `label` (the
#'   cluster, or "Residual"), `type` ("SD" or "Cor"), `terms`, and `variable`
#'   (the name of the draws' column)
#' @keywords internal
#' @noRd
bayes_random_draws <- function(fit) {
  draws <- as.data.frame(fit)
  is_brms <- inherits(fit, "brmsfit")
  intercept <- \(x) ifelse(x %in% c("(Intercept)", "Intercept"), "Intercept", x)
  entry <- function(x, label, type, terms, variable, covariance = NULL) {
    structure(x, label = label, type = type, terms = terms, variable = variable, covariance = covariance)
  }
  clusters <- bayes_clusters(fit)
  out <- list()
  for (g in names(clusters)) {
    terms <- clusters[[g]]$terms
    label <- clusters[[g]]$label
    pairs <- if (length(terms) > 1) utils::combn(seq_along(terms), 2, simplify = FALSE) else list()
    if (is_brms) {
      for (t in terms) {
        v <- paste0("sd_", g, "__", t)
        if (v %in% colnames(draws)) {
          out[[length(out) + 1]] <- entry(draws[[v]], label, "SD", intercept(t), v)
        }
      }
      for (ij in pairs) {
        v <- paste0("cor_", g, "__", terms[ij[1]], "__", terms[ij[2]])
        if (v %in% colnames(draws)) {
          covariance <- draws[[v]] *
            draws[[paste0("sd_", g, "__", terms[ij[1]])]] *
            draws[[paste0("sd_", g, "__", terms[ij[2]])]]
          out[[length(out) + 1]] <- entry(draws[[v]], label, "Cor", intercept(terms[ij]), v, covariance)
        }
      }
    } else {
      # rstanarm keeps the covariance matrix of each cluster
      sigma <- function(a, b) {
        v <- c(paste0("Sigma[", g, ":", a, ",", b, "]"), paste0("Sigma[", g, ":", b, ",", a, "]"))
        v <- v[v %in% colnames(draws)]
        if (length(v) == 0) NULL else list(x = draws[[v[1]]], variable = v[1])
      }
      sds <- list()
      for (t in terms) {
        s <- sigma(t, t)
        if (!is.null(s)) {
          sds[[t]] <- sqrt(s$x)
          out[[length(out) + 1]] <- entry(sds[[t]], label, "SD", intercept(t), s$variable)
        }
      }
      for (ij in pairs) {
        a <- terms[ij[1]]
        b <- terms[ij[2]]
        s <- sigma(b, a)
        if (!is.null(s) && !is.null(sds[[a]]) && !is.null(sds[[b]])) {
          out[[length(out) + 1]] <- entry(s$x / (sds[[a]] * sds[[b]]), label, "Cor", intercept(terms[ij]), s$variable, s$x)
        }
      }
    }
  }
  # The residual SD of linear models
  if (isTRUE(insight::model_info(fit, verbose = FALSE)$is_linear) && "sigma" %in% colnames(draws)) {
    out[[length(out) + 1]] <- entry(draws[["sigma"]], "Residual", "SD", "Observations", "sigma")
  }
  out
}

#' Random-effect SDs and correlations in the form that
#' parameters::model_parameters() gives them for lme4 models, with posterior
#' medians and equal-tailed intervals
#' @keywords internal
#' @noRd
bayes_random_effects <- function(fit, ci = getOption("apa7.ci", .95)) {
  rows <- lapply(bayes_random_draws(fit), \(x) {
    terms <- attr(x, "terms")
    interval <- bayestestR::eti(as.numeric(x), ci = ci)
    tibble::tibble(
      Parameter = if (attr(x, "type") == "SD") {
        paste0("SD (", terms, ")")
      } else {
        paste0("Cor (", paste(terms, collapse = "~"), ")")
      },
      Group = attr(x, "label"),
      # Covariances, for tables of variances
      covariance = list(attr(x, "covariance")),
      Coefficient = stats::median(as.numeric(x)),
      CI_low = interval$CI_low,
      CI_high = interval$CI_high,
      .variable = attr(x, "variable")
    )
  })
  d_r <- dplyr::bind_rows(rows)
  if (nrow(d_r) > 0) {
    # Medians and intervals of the draws, because they are not the products of
    # those of the correlations and SDs
    summarize <- \(f) purrr::map_dbl(d_r$covariance, \(x) if (is.null(x)) NA_real_ else f(x))
    d_r$Covariance <- summarize(stats::median)
    d_r$Covariance_low <- summarize(\(x) bayestestR::eti(x, ci = ci)$CI_low)
    d_r$Covariance_high <- summarize(\(x) bayestestR::eti(x, ci = ci)$CI_high)
    d_r$covariance <- NULL
  }
  d_r
}

#' R-hat and tail ESS of the random-effect parameters, named by cluster
#' @keywords internal
#' @noRd
bayes_random_diagnostics <- function(fit, d_r) {
  diagnostics <- tryCatch(
    tibble::as_tibble(suppressWarnings(bayestestR::diagnostic_posterior(fit, effects = "all", component = "all"))),
    error = function(e) NULL
  )
  if (is.null(diagnostics) || !all(c("Parameter", "Rhat") %in% colnames(diagnostics))) {
    return(NULL) # nocov
  }
  k <- match(d_r$.variable, diagnostics$Parameter)
  keep <- !is.na(k)
  if (!any(keep)) {
    return(NULL) # nocov
  }
  cluster <- purrr::map_chr(d_r$Group[keep], \(g) cluster_label(g, the$column_formats$Parameter@formatter))
  tibble::tibble(
    Parameter = ifelse(d_r$Group[keep] == "Residual", "the residual", paste0("the random effects of ", cluster)),
    Rhat = diagnostics$Rhat[k[keep]],
    ESS_tail = if ("ESS_tail" %in% colnames(diagnostics)) diagnostics$ESS_tail[k[keep]] else NA_real_,
    .formatted = TRUE
  )
}

# Note sentences ----

#' The package that fit a Bayesian model, and the key of its citation
#' @keywords internal
#' @noRd
bayes_package <- function(fit) {
  if (inherits(fit, "brmsfit")) {
    list(name = "brms", cite = cite("burknerBrmsPackageBayesian2017"))
  } else {
    list(name = "rstanarm", cite = cite("goodrichRstanarmBayesianApplied2025"))
  }
}

#' The kind of Bayesian regression, from its family
#' @keywords internal
#' @noRd
bayes_model_kind <- function(fit) {
  if (bayes_is_multivariate(fit)) {
    return("multivariate regression")
  }
  info <- tryCatch(insight::model_info(fit, verbose = FALSE), error = function(e) NULL)
  family <- bayes_family(fit)$family
  link <- bayes_family(fit)$link
  kind <- if (isTRUE(info$is_linear) && !identical(family, "student")) {
    "linear regression"
  } else if (isTRUE(info$is_beta)) {
    "beta regression"
  } else if (isTRUE(info$is_binomial) || isTRUE(info$is_ordinal)) {
    ordinal <- isTRUE(info$is_ordinal)
    if (length(link) != 1 || link == "logit") {
      paste0(if (ordinal) "ordinal ", "logistic regression")
    } else if (link == "probit") {
      paste0(if (ordinal) "ordinal ", "probit regression")
    } else {
      paste0(if (ordinal) "ordinal" else "binomial", " regression with ", with_article(link_name(link)), " link")
    }
  } else if (isTRUE(info$is_negbin) || (length(family) == 1 && grepl("neg_?binom", family))) {
    "negative binomial regression"
  } else if (isTRUE(info$is_poisson)) {
    "Poisson regression"
  } else if (identical(family, "student")) {
    "regression with a Student *t* distribution"
  } else if (length(family) == 1) {
    name <- gsub("_", " ", sub("^(zero_inflated|zero_one_inflated|hurdle)_", "", family), fixed = TRUE)
    paste0("regression with ", with_article(name), " family")
  } else {
    "regression"
  }
  extra <- if (length(family) == 1) stringr::str_match(family, "^(zero_inflated|zero_one_inflated|hurdle)_")[, 2] else NA
  if (is.na(extra)) kind else paste(gsub("_", "-", extra, fixed = TRUE), kind)
}

#' How the posterior distribution was approximated or sampled, for the note
#' @keywords internal
#' @noRd
bayes_sampling_text <- function(fit) {
  approximation <- c(
    meanfield = "a mean-field variational approximation of the posterior distribution",
    fullrank = "a full-rank variational approximation of the posterior distribution",
    pathfinder = "a Pathfinder approximation of the posterior distribution",
    laplace = "a Laplace approximation of the posterior distribution"
  )
  method <- fit$algorithm
  if (length(method) == 1 && method %in% names(approximation)) {
    return(paste0(", with ", approximation[[method]]))
  }
  algorithm <- tryCatch(insight::find_algorithm(fit), error = function(e) list())
  if (length(algorithm$chains) != 1 || length(algorithm$iterations) != 1) {
    return("")
  }
  paste0(
    ", with ", algorithm$chains, " chain", if (algorithm$chains != 1) "s", " of ",
    format(algorithm$iterations, big.mark = ","), " iterations (",
    format(algorithm$warmup %||% 0, big.mark = ","), " of them warmup)"
  )
}

#' Note sentences of a Bayesian regression table, written when the table is
#' made (FMT-9)
#' @param d_b the table's parameters, with Rhat, ESS, and priors, and the
#'   diagnostics of the random effects (marked `.formatted`)
#' @param exponentiated whether exponentiated medians are shown
#' @param random_shown whether the random effects are shown
#' @param shown whether the table has credible intervals and *pd*
#' @param name_formatter function that formats the names of the coefficients
#' @keywords internal
#' @noRd
bayes_note_sentences <- function(
  fit,
  d_b,
  exponentiated = FALSE,
  random_shown = FALSE,
  shown = c(CI = TRUE, pd = TRUE),
  name_formatter = the$column_formats$Parameter@formatter,
  call = rlang::caller_env()
) {
  pkg <- bayes_package(fit)
  sentences <- paste0(
    "Estimates are posterior medians from a Bayesian ", bayes_model_kind(fit),
    " fit with ", pkg$name,
    if (!is.null(pkg$cite)) paste0(" ", pkg$cite),
    bayes_sampling_text(fit), "."
  )

  # Priors of the coefficients (not of the random effects)
  fixed <- if (".formatted" %in% colnames(d_b)) d_b[is.na(d_b$.formatted), ] else d_b
  prior <- c(bayes_r2_prior_sentence(fit), bayes_prior_sentence(fixed, name_formatter))
  if (!is.null(prior)) {
    sentences <- c(sentences, prior, bayes_centered_sentence(fixed, name_formatter))
  }
  if (bayes_is_prior_only(fit)) {
    sentences <- c(sentences, "The estimates are from the priors alone, without the data.")
  }

  # Link scale
  link <- bayes_family(fit)$link
  if (length(link) == 1 && !identical(link, "identity")) {
    sentences <- c(sentences, paste0(
      "Coefficients are on the ", link_name(link), " scale",
      # exp() is monotonic, so the exponentiated median is the median of the
      # exponentiated posterior
      if (exponentiated) "; their exponentiated values are posterior medians too",
      "."
    ))
  }

  definitions <- c(
    if (shown[["CI"]]) "credible intervals are equal-tailed",
    if (shown[["pd"]]) {
      paste0(
        "*pd* is the probability that the coefficient has the sign of its median ",
        cite("makowskiIndicesEffectExistence2019")
      )
    }
  )
  if (length(definitions) > 0) {
    definitions <- paste0(paste(definitions, collapse = ", and "), ".")
    sentences <- c(sentences, sub("^credible", "Credible", definitions))
  }
  sentences <- c(
    sentences,
    bayes_convergence_sentence(d_b, name_formatter, call = call),
    bayes_omitted_sentence(fit),
    bayes_special_terms_sentences(fit)
  )

  if (isTRUE(insight::is_mixed_model(fit)) && !random_shown) {
    sentences <- c(sentences, "Only the fixed effects are shown.")
  }
  c(sentences, model_n_sentence(fit))
}

#' The priors of the coefficients as a sentence, or NULL
#' @keywords internal
#' @noRd
bayes_prior_sentence <- function(d_b, name_formatter = the$column_formats$Parameter@formatter) {
  # Priors that are not known are left out
  if ("Prior_known" %in% colnames(d_b)) {
    d_b <- d_b[d_b$Prior_known %in% TRUE, , drop = FALSE]
  }
  if (nrow(d_b) == 0) {
    return(NULL)
  }
  needed <- c("Prior_Distribution", "Prior_Location", "Prior_Scale")
  if (!all(needed %in% colnames(d_b))) {
    return(NULL)
  }
  num <- function(x) trimws(signs::signs(x, accuracy = the$accuracy))
  name <- name_formatter(d_b$Parameter)
  distribution <- prior_distribution_name(d_b$Prior_Distribution)
  # Student t priors have degrees of freedom before the location and scale
  df <- if ("Prior_df" %in% colnames(d_b)) d_b$Prior_df else rep(NA_real_, nrow(d_b))
  df_text <- ifelse(is.na(df), "", paste0(trimws(format(df)), ", "))
  dist <- ifelse(
    is.na(d_b$Prior_Distribution),
    "flat",
    paste0(
      distribution,
      "(", df_text, num(d_b$Prior_Location), ", ", num(d_b$Prior_Scale), ")"
    )
  )
  without_location <- !is.na(d_b$Prior_Distribution) & is.na(d_b$Prior_Location)
  dist[without_location] <- distribution[without_location]
  paste0("Priors: ", paste(paste0(name, " ~ ", dist), collapse = "; "), ".")
}

#' Sentence on the prior of the intercept, which rstanarm and brms give for
#' centered predictors, or NULL
#' @keywords internal
#' @noRd
bayes_centered_sentence <- function(d_b, name_formatter = the$column_formats$Parameter@formatter) {
  if (!all(c("Prior_centered", "Prior_Distribution") %in% colnames(d_b))) {
    return(NULL)
  }
  centered <- d_b$Prior_centered %in% TRUE
  has_prior <- !is.na(d_b$Prior_Distribution)
  if ("Prior_known" %in% colnames(d_b)) {
    has_prior <- has_prior & d_b$Prior_known %in% TRUE
  }
  if (all(centered) || !any(centered & has_prior)) {
    return(NULL)
  }
  parameter <- d_b$Parameter[centered & has_prior]
  if (any(grepl("|", parameter, fixed = TRUE))) {
    return("The priors of the thresholds are for centered predictors.")
  }
  name <- name_formatter(parameter)
  paste0(
    "The prior", if (length(name) > 1) "s", " of ", and_list(name),
    if (length(name) > 1) " are" else " is", " for centered predictors."
  )
}

#' Was the model fit without its data, to show what its priors imply?
#' @keywords internal
#' @noRd
bayes_is_prior_only <- function(fit) {
  if (inherits(fit, "brmsfit")) {
    return(identical(as.character(attr(fit$prior, "sample_prior")), "only"))
  }
  isTRUE(tryCatch(eval(fit$call$prior_PD, environment(fit$formula)), error = function(e) FALSE))
}

#' Names of prior distributions as they read in a note (e.g., "student_t"
#' becomes "Student *t*")
#' @keywords internal
#' @noRd
prior_distribution_name <- function(x) {
  x <- as.character(x)
  known <- c(
    student_t = "Student *t*",
    normal = "Normal",
    cauchy = "Cauchy",
    exponential = "Exponential",
    uniform = "Uniform",
    gamma = "Gamma",
    beta = "Beta",
    laplace = "Laplace",
    double_exponential = "Laplace",
    logistic = "Logistic",
    lkj = "LKJ"
  )
  out <- unname(known[x])
  other <- is.na(out) & !is.na(x)
  out[other] <- tools::toTitleCase(gsub("_", " ", x[other], fixed = TRUE))
  out
}

#' Add the priors of a brms model's coefficients, from brms::prior_summary()
#'
#' (bayestestR::describe_prior() does not find those of the intercepts of
#' models with several outcomes.) Flat priors, brms's default for
#' coefficients, have no distribution (`NA`).
#' @param d_b the parameters, as brms names them
#' @keywords internal
#' @noRd
bayes_brms_priors <- function(fit, d_b) {
  priors <- tryCatch(as.data.frame(brms::prior_summary(fit)), error = function(e) NULL)
  if (is.null(priors)) {
    return(d_b)
  }
  for (column in setdiff(c("resp", "nlpar", "dpar", "group"), colnames(priors))) {
    priors[[column]] <- ""
  }
  priors <- priors[priors$dpar == "" & priors$group == "" & priors$class %in% c("b", "Intercept"), ]
  # A prior that is given for all the coefficients is left blank for each
  priors <- priors[!priors$prior %in% c("", "(flat)"), ]
  outcome <- bayes_outcome_of(fit, sub("^b_", "", d_b$Parameter))
  parameters <- unique(priors$nlpar[priors$nlpar != ""])
  # Without "0 + Intercept", the intercept has its own class of prior, which
  # is for centered predictors
  terms <- bayes_formula_terms(fit)
  own_intercept <- !"Intercept" %in% terms
  rows <- lapply(seq_along(outcome$rest), \(i) {
    term <- sub("^(bsp|bs|bcs)_", "", outcome$rest[i])
    nlpar <- parameters[startsWith(term, paste0(parameters, "_"))]
    nlpar <- c(nlpar[order(-nchar(nlpar))], "")[1]
    if (nlpar != "") term <- substring(term, nchar(nlpar) + 2)
    is_intercept <- grepl("^Intercept(\\[\\d+\\])?$", term, perl = TRUE) && nlpar == "" && own_intercept
    if (is_intercept) term <- gsub("^Intercept|\\[|\\]", "", term)
    response <- if (is.na(outcome$response[i])) "" else outcome$response[i]
    found <- priors[
      priors$class == (if (is_intercept) "Intercept" else "b") & priors$nlpar == nlpar &
        priors$resp %in% c("", response) & priors$coef %in% c("", term),
    ]
    # The most specific prior
    found <- found[order(found$coef == "", found$resp == ""), ]
    out <- read_brms_prior(found$prior[1])
    out$Prior_centered <- is_intercept
    out
  })
  dplyr::bind_cols(d_b, dplyr::bind_rows(rows))
}

#' The distribution, location, scale, and degrees of freedom of a prior that
#' is written as in Stan (e.g., "student_t(3, 0, 2.5)")
#' @keywords internal
#' @noRd
read_brms_prior <- function(x) {
  out <- tibble::tibble(
    Prior_Distribution = as.character(x),
    Prior_Location = NA_real_,
    Prior_Scale = NA_real_,
    Prior_df = NA_real_
  )
  parts <- stringr::str_match(x, "^(\\w+)\\((.*)\\)$")
  if (is.na(parts[1])) {
    return(out)
  }
  numbers <- suppressWarnings(as.numeric(strsplit(parts[3], ",", fixed = TRUE)[[1]]))
  has_df <- parts[2] == "student_t"
  # (Other priors, such as horseshoe(1), are written as they were given)
  if (anyNA(numbers) || length(numbers) != 2 + has_df) {
    return(out)
  }
  out$Prior_Distribution <- parts[2]
  if (has_df) out$Prior_df <- numbers[1]
  out$Prior_Location <- numbers[1 + has_df]
  out$Prior_Scale <- numbers[2 + has_df]
  out
}

#' Whether the chains converged, as a sentence, with a warning if they did not
#' @keywords internal
#' @noRd
bayes_convergence_sentence <- function(
  d_b,
  name_formatter = the$column_formats$Parameter@formatter,
  call = rlang::caller_env()
) {
  # (Approximations of the posterior have no chains)
  rhat <- d_b[["Rhat"]]
  ess <- d_b[["ESS_tail"]] %||% d_b[["ESS"]]
  if (is.null(rhat) || all(is.na(rhat))) {
    return(NULL)
  }
  bad_rhat <- !is.na(rhat) & rhat > 1.01
  bad_ess <- !is.null(ess) & !is.na(ess) & ess < 400
  if (!any(bad_rhat) && !any(bad_ess)) {
    return(paste0(
      "All *R\u0302* \u2264 1.01",
      if (!is.null(ess)) " and all tail effective sample sizes \u2265 400",
      "."
    ))
  }
  # The random effects are named by cluster already
  names <- name_formatter(d_b$Parameter)
  if (".formatted" %in% colnames(d_b)) {
    names[!is.na(d_b$.formatted)] <- d_b$Parameter[!is.na(d_b$.formatted)]
  }
  problems <- unique(names[bad_rhat | bad_ess])
  cli::cli_warn(c(
    "The chains may not have converged: {.val {problems}} {cli::qty(length(problems))}ha{?s/ve} R-hat > 1.01 or a tail effective sample size < 400.",
    i = "Run more iterations before reporting the estimates."
  ), call = call)
  paste0(
    "The chains may not have converged for ", and_list(problems),
    " (*R\u0302* > 1.01 or tail effective sample size < 400)."
  )
}

# Differences in ELPD between models ----

#' Differences in ELPD from the best model, and their standard errors
#'
#' From [loo::loo_compare()]. The best model's difference is 0, and its
#' standard error is left blank.
#' @param models Bayesian models (stanreg or brmsfit), in the order of the
#'   comparison table
#' @returns tibble with `ELPD_diff` and `ELPD_diff_SE`, one row per model
#' @keywords internal
#' @noRd
bayes_elpd_differences <- function(models, call = rlang::caller_env()) {
  rlang::check_installed("loo", reason = "for differences in ELPD.")
  # Pareto k diagnostics are summarized in one warning below
  loos <- lapply(models, \(m) suppressWarnings(loo::loo(m)))
  names(loos) <- paste0("model", seq_along(loos))
  k <- unlist(lapply(loos, \(l) loo::pareto_k_values(l)))
  if (any(k > 0.7, na.rm = TRUE)) {
    cli::cli_warn(c(
      "Some observations have Pareto {.var k} > 0.7, so the leave-one-out estimates of ELPD may be unreliable.",
      i = "See {.help loo::loo} (e.g., {.arg k_threshold}, or {.fn loo::kfold})."
    ), call = call)
  }
  compared <- as.data.frame(loo::loo_compare(loos))
  # loo 2.10 and later keep the models' names in a column
  ids <- if ("model" %in% colnames(compared)) compared$model else rownames(compared)
  i <- match(names(loos), ids)
  out <- tibble::tibble(
    ELPD_diff = compared$elpd_diff[i],
    ELPD_diff_SE = compared$se_diff[i]
  )
  out$ELPD_diff_SE[out$ELPD_diff == 0] <- NA_real_
  out
}

# Kinds of models that need their own handling ----

#' The family of a Bayesian model
#'
#' The family of `rstanarm::stan_polr()` models is only the name of the
#' distribution of the latent variable.
#' @returns list with `family` and `link` (`NULL` if unknown)
#' @keywords internal
#' @noRd
bayes_family <- function(fit) {
  family <- tryCatch(stats::family(fit), error = function(e) NULL)
  if (is.character(family) && length(family) == 1) {
    link <- if (family == "logistic") "logit" else family
    return(list(family = "cumulative", link = link))
  }
  if (is.list(family) && is.character(family$family)) {
    return(list(family = family$family, link = family$link))
  }
  list(family = NULL, link = NULL)
}

#' @keywords internal
#' @noRd
bayes_is_multivariate <- function(fit) {
  inherits(fit, "brmsfit") && inherits(fit$formula, "mvbrmsformula")
}

#' Rows that are not coefficients: predictions, dispersions, and the
#' parameters of a prior on R2 (rstanarm)
#' @keywords internal
#' @noRd
bayes_is_auxiliary <- function(fit, raw) {
  if (!inherits(fit, "stanreg")) {
    # (The steps of monotonic effects)
    return(startsWith(as.character(raw), "simo_"))
  }
  coefficients <- names(stats::coef(fit))
  is.na(raw) | (
    !raw %in% coefficients &
      grepl("^(mean_PPD.*|log-fit_ratio|R2|reciprocal_dispersion|log-posterior)$", raw)
  )
}

#' Rows that are the thresholds of an ordinal model
#' @keywords internal
#' @noRd
bayes_is_threshold <- function(fit, raw) {
  if (inherits(fit, "brmsfit")) {
    return(grepl("^b_Intercept\\[.*\\]$", raw))
  }
  if (inherits(fit, "polr")) raw %in% names(fit$zeta) else rep(FALSE, length(raw))
}

#' Must the priors come from rstanarm::prior_summary()?
#' @keywords internal
#' @noRd
bayes_needs_own_priors <- function(fit) {
  priors <- rstanarm::prior_summary(fit)
  # (A flat prior has no distribution. bayestestR fails to name the
  # coefficients that have one.)
  is_flat <- \(prior) length(prior$dist) == 1 && is.na(prior$dist)
  is_flat(priors$prior) || is_flat(priors$prior_intercept) ||
    identical(priors$prior$dist, "R2") || inherits(fit, "polr") || grepl("neg_?binom", paste(bayes_family(fit)$family, collapse = ""))
}

#' Add the priors of an rstanarm model, as parameters names them
#' @keywords internal
#' @noRd
bayes_stanreg_priors <- function(fit, d_b) {
  priors <- rstanarm::prior_summary(fit)
  terms <- names(if (is.null(fit$glmod)) stats::coef(fit) else rstanarm::fixef(fit))
  slopes <- setdiff(terms, "(Intercept)")
  one <- function(prior, terms) {
    n <- length(terms)
    if (n == 0 || is.null(prior) || identical(prior$dist, "R2")) {
      return(NULL)
    }
    # A flat prior has no distribution
    value <- \(x) rep_len(as.numeric(x %||% NA_real_), n)
    tibble::tibble(
      Parameter = terms,
      Prior_Distribution = rep_len(as.character(prior$dist %||% NA), n),
      Prior_Location = value(prior$location),
      Prior_Scale = value(prior$adjusted_scale %||% prior$scale),
      Prior_df = value(prior$df),
      Prior_known = TRUE
    )
  }
  table <- dplyr::bind_rows(
    one(priors$prior_intercept, intersect("(Intercept)", terms)),
    one(priors$prior, slopes)
  )
  if (nrow(table) == 0) {
    d_b$Prior_known <- FALSE
    return(d_b)
  }
  dplyr::left_join(d_b, table, by = "Parameter")
}

#' Sentence on a prior on R2, which is a prior on all the coefficients
#' @keywords internal
#' @noRd
bayes_r2_prior_sentence <- function(fit) {
  if (!inherits(fit, "stanreg")) {
    return(NULL)
  }
  prior <- tryCatch(rstanarm::prior_summary(fit)$prior, error = function(e) NULL)
  if (!identical(prior$dist, "R2")) {
    return(NULL)
  }
  what <- if (identical(prior$what, "log")) "mean of its logarithm" else prior$what
  value <- signs::signs(prior$location, accuracy = the$accuracy, trim_leading_zeros = what %in% c("mode", "mean", "median"))
  paste0(
    "The prior of the coefficients is a beta prior on *R*^2^ with a ", what, " of ",
    trimws(value), "."
  )
}

#' Sentence on the predictors of other parameters (brms), which the table
#' leaves out
#' @keywords internal
#' @noRd
bayes_omitted_sentence <- function(fit) {
  if (!inherits(fit, "brmsfit")) {
    return(NULL)
  }
  formulas <- bayes_formulas(fit)
  # (Parameters of nonlinear formulas are in the table)
  parts <- unique(unlist(lapply(formulas, \(f) {
    if (isTRUE(attr(f$formula, "nl"))) NULL else names(f$pforms)
  })))
  if (length(parts) == 0) {
    return(NULL)
  }
  known <- c(
    sigma = "the residual *SD*",
    zi = "the zero-inflation probability",
    hu = "the hurdle probability",
    phi = "the precision",
    shape = "the shape parameter",
    nu = "the degrees of freedom of the *t* distribution",
    disc = "the discrimination"
  )
  names <- ifelse(parts %in% names(known), known[parts], parts)
  paste0("The model also has predictors of ", and_list(unname(names)), ", whose coefficients are not shown.")
}

#' Sentences on what the table leaves out of smooth terms and monotonic effects
#' @keywords internal
#' @noRd
bayes_special_terms_sentences <- function(fit) {
  terms <- bayes_formula_terms(fit)
  variables_of <- function(pattern) {
    x <- unique(unlist(lapply(grep(pattern, terms, value = TRUE), \(term) {
      variables <- tryCatch(term_variables(term), error = function(e) NULL)
      if (length(variables) > 0) paste(display_names(variables, active_labels()), collapse = " \u00D7 ")
    })))
    if (length(x) > 0) list(names = and_list(x), s = if (length(x) > 1) "s" else "", are = if (length(x) > 1) "are" else "is")
  }
  is_brms <- inherits(fit, "brmsfit")
  # brms has coefficients for the linear part of these terms, but not for
  # Gaussian processes
  smooth <- variables_of("^(s|t2)\\(")
  process <- if (is_brms) variables_of("^gp\\(")
  steps <- if (is_brms) variables_of("^mo\\(")
  c(
    if (!is.null(smooth)) {
      if (is_brms) {
        paste0("Only the linear part", smooth$s, " of the smooth term", smooth$s, " of ", smooth$names, " ", smooth$are, " shown.")
      } else {
        paste0("The smooth term", smooth$s, " of ", smooth$names, " ", smooth$are, " not shown.")
      }
    },
    if (!is.null(process)) paste0("The Gaussian process", if (process$s == "s") "es", " of ", process$names, " ", process$are, " not shown."),
    if (!is.null(steps)) {
      paste0(
        "The coefficient", steps$s, " of the monotonic effect", steps$s, " of ", steps$names, " ", steps$are,
        " the average difference between adjacent levels."
      )
    }
  )
}

#' Fit statistics of a brms model with several outcomes
#'
#' performance::model_performance() stops with an error for these models,
#' because they have an R2 for each outcome.
#' @returns one-row tibble: `R2_` columns (one for each outcome), `ELPD`, and
#'   `LOOIC`
#' @keywords internal
#' @noRd
bayes_multivariate_fit <- function(fit) {
  rlang::check_installed("loo", reason = "for the ELPD of models with several outcomes.")
  r2 <- brms::bayes_R2(fit, summary = FALSE)
  colnames(r2) <- sub("^R2", "R2_", colnames(r2))
  estimates <- suppressWarnings(loo::loo(fit))$estimates
  tibble::as_tibble(as.list(apply(r2, 2, stats::median))) |>
    dplyr::mutate(
      ELPD = estimates["elpd_loo", "Estimate"],
      LOOIC = estimates["looic", "Estimate"]
    )
}

#' Give each outcome's R2 a column format, and name them in `metrics`
#' @keywords internal
#' @noRd
bayes_multivariate_performance <- function(fit, metrics, column_formats = NULL, call = rlang::caller_env()) {
  if (is.null(column_formats)) {
    column_formats <- the$column_formats
  }
  if (any(metrics == "all")) {
    metrics <- c("R2", "ELPD", "LOOIC")
  }
  d <- bayes_multivariate_fit(fit)
  r2 <- grep("^R2_", colnames(d), value = TRUE)
  metrics <- unlist(lapply(unname(metrics), \(m) if (m == "R2") r2 else m))
  unavailable <- setdiff(metrics, colnames(d))
  if (length(unavailable) > 0) {
    cli::cli_warn(
      "Models with several outcomes do not have {.val {unavailable}} in {.fn apa_performance}.",
      call = call
    )
  }
  all_metrics <- colnames(d)
  columns <- lapply(all_metrics, \(m) {
    column_formats[[if (m %in% r2) "R2" else m]]@formatter(d[[m]])
  })
  headers <- vapply(all_metrics, \(m) {
    if (m %in% r2) {
      paste0(column_formats$R2@header, " (", variable_name_formatter(sub("^R2_", "", m)), ")")
    } else {
      column_formats[[m]]@header
    }
  }, character(1))
  shown <- match(intersect(metrics, all_metrics), all_metrics)
  out <- as_apa7_tbl(tibble::as_tibble(stats::setNames(columns[shown], headers[shown])))
  values <- stats::setNames(vapply(columns, as.character, character(1)), all_metrics)
  set_text(out, fit_values_text(values, headers, default = r2))
}

#' Say which model a sentence is about, in the note of a list of models
#'
#' Sentences that are true of every model stay as they are. Those on how
#' Bayesian and pooled models were fit begin with the models' names if they
#' are not true of all (NOTE-10).
#' @param records note records of the models' tables
#' @param labels names of the models
#' @keywords internal
#' @noRd
label_method_sentences <- function(records, labels) {
  pattern <- paste0("^(", paste(c(
    "Estimates are posterior medians",
    "Estimates were pooled",
    "Missing values were imputed",
    "Each imputed data set was analyzed",
    "Within each data set,",
    "Degrees of freedom are based on the number of observations",
    "Coefficients are on the .* scale; their exponentiated values are posterior medians",
    "The chains may not have converged",
    "All [*]R.[*] ",
    "The estimates are from the priors alone",
    "The priors? of .* (is|are) for centered",
    "The model also has predictors of ",
    "Only the linear part",
    "The (smooth term|Gaussian process|coefficients? of the monotonic)"
  ), collapse = "|"), ")")
  sentences <- lapply(records, \(r) r$model_sentences)
  method <- lapply(sentences, \(s) s[grepl(pattern, s)])
  shared <- Reduce(intersect, method)
  for (i in seq_along(records)) {
    s <- records[[i]]$model_sentences
    own <- which(s %in% setdiff(method[[i]], shared))
    s[own] <- vapply(s[own], \(x) {
      about <- labels[vapply(method, \(m) x %in% m, NA)]
      paste0(and_list(about), ": ", x)
    }, character(1), USE.NAMES = FALSE)
    records[[i]]$model_sentences <- s
  }
  records
}

#' Say which model each set of priors is for, when they differ in a list
#' @param records note records of the models' tables
#' @param labels names of the models
#' @keywords internal
#' @noRd
label_prior_sentences <- function(records, labels) {
  records <- label_method_sentences(records, labels)
  is_prior <- \(x) grepl("^(Priors: |The prior of the coefficients is )", x)
  priors <- lapply(records, \(r) r$model_sentences[is_prior(r$model_sentences)])
  if (length(unique(priors)) <= 1) {
    return(records)
  }
  labeled <- unlist(Map(\(p, label) {
    p <- sub("^Priors: ", paste0("Priors of ", label, ": "), p)
    sub("^The prior of the coefficients is ", paste0("The prior of the coefficients of ", label, " is "), p)
  }, priors, labels), use.names = FALSE)
  # Together, where the first model with priors has them
  first <- which(lengths(priors) > 0)[1]
  for (i in seq_along(records)) {
    s <- records[[i]]$model_sentences
    at <- which(is_prior(s))
    if (length(at) == 0) next
    s <- s[-at]
    records[[i]]$model_sentences <- if (i == first) append(s, labeled, after = at[1] - 1) else s
  }
  records
}
