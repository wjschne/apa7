# Robust linear mixed models (robustlmm) ----

#' @details
#' Robust linear mixed models fit with `robustlmm::rlmer()` get the table of
#' `lme4::lmer()` models: fixed effects, and then random effects.
#' Observations and clusters with unusual values have less weight in the
#' estimates. Coefficients have *t* tests with robustlmm's robust
#' Satterthwaite degrees of freedom, whatever the size of the data set
#' (robustlmm's `summary()` leaves them out for larger ones). Computing them
#' takes seconds for a few hundred cases, but many minutes for models with
#' correlated random effects (e.g., `(x | group)`) and for thousands of
#' cases, once for each model. `ci_method = "wald"` gives *z* tests without
#' the wait, whose *p*-values can be too small with few clusters. Fitting
#' the model with `method = "DASvar"` is also faster. If the degrees of
#' freedom are not available (e.g., with crossed random slopes), the table
#' has *z* tests, with a warning and a sentence in the note. With fewer than
#' about 20 clusters, the degrees of freedom are imprecise, so *p*-values
#' near .05 deserve caution. [apa_note()] names the estimator and gives the
#' number of observations and clusters whose robustness weights are below
#' .10. `vcov` gives an error, and there is no `apa_anova()` table.
#' @references
#' Koller, M. (2016). robustlmm: An R package for robust estimation of linear
#' mixed-effects models. *Journal of Statistical Software, 75*(6), 1--24.
#' \doi{10.18637/jss.v075.i06}
#' @export
#' @rdname apa_parameters
#' @examples
#' \donttest{
#' if (requireNamespace("robustlmm", quietly = TRUE)) {
#'   # Robust mixed model
#'   robustlmm::rlmer(
#'     Reaction ~ Days + (1 | Subject),
#'     data = lme4::sleepstudy
#'   ) |>
#'     apa_parameters()
#' }
#' }
apa_parameters.rlmerMod <- function(
  fit,
  predictor_parameters = c("Parameter", "Coefficient", "SE", "t", "z", "df_error", "p"),
  starred = NA,
  bolded = NA,
  column_formats = NULL,
  t_with_df = TRUE,
  random = TRUE,
  effect_headings = TRUE,
  random_scale = c("sd", "variance"),
  ...,
  labels = NULL
) {
  local_call_labels(labels, column_formats, fit)
  check_model_class(fit, "apa_parameters", "rlmerMod")
  rlang::check_installed("robustlmm", reason = "for robust linear mixed models.")
  if (is.null(column_formats)) {
    column_formats <- the$column_formats
  }
  names(predictor_parameters) <- NULL
  random_scale <- match.arg(random_scale)

  dots <- list(...)
  call <- rlang::current_env()
  if (!is.null(dots[["vcov"]])) {
    cli::cli_abort(c(
      "{.arg vcov} is not supported yet for robust mixed models ({.cls rlmerMod}).",
      i = "The standard errors are those of {.fn robustlmm::rlmer}, whose random effects account for clusters."
    ))
  }
  fit <- set_rlmer_ci_method(fit, dots[["ci_method"]], call = call)
  if (!rlmer_converged(fit)) {
    cli::cli_warn("The robust mixed model did not converge, so its estimates may not be trustworthy.")
  }

  d_b <- rlmer_coefficients(fit, ci = dots[["ci"]] %||% 0.95)
  has_df <- "t" %in% colnames(d_b)
  no_df <- !has_df && rlmer_ci_method(fit) == "satterthwaite"
  if (no_df) {
    cli::cli_warn(c(
      "Satterthwaite degrees of freedom are not available for this model, so its coefficients have {.emph z} tests.",
      i = "Their {.emph p}-values may be too small if there are few clusters."
    ))
  }

  # Format variable names here, because random-effect labels are built below
  name_formatter <- column_formats$Parameter@formatter
  original_names <- gsub("`", "", d_b$Parameter, fixed = TRUE)
  d_b$Parameter <- name_formatter(format_model_terms(fit))
  # Before the rows of random effects, which have no tests, are added
  text <- fixed_effects_text(d_b, original_names, column_formats)

  random_abbreviations <- NULL
  if (random) {
    random_rows <- parameters::model_parameters(fit, effects = "random", ci = NULL) |>
      tibble::as_tibble() |>
      random_effect_rows(
        name_formatter,
        column_formats@accuracy,
        scale = random_scale,
        symbols_in_labels = !effect_headings
      )
    kinds <- attr(random_rows, "kinds")
    text$random <- attr(random_rows, "text")
    random_abbreviations <- random_effect_abbreviations(random_scale, kinds)
    d_b$Coefficient <- signs::signs(d_b$Coefficient, accuracy = column_formats@accuracy)
    d_b <- mixed_effect_sections(
      d_b,
      random_rows,
      headings = effect_headings,
      random_heading = random_effects_heading(random_scale, kinds)
    )
  }

  # Names were formatted above
  column_formats$Parameter@formatter <- \(x, ...) x

  low <- rlmer_low_weights(fit)
  format_apa_parameters(
    d_b,
    predictor_parameters = predictor_parameters,
    starred = starred,
    bolded = bolded,
    column_formats = column_formats,
    t_with_df = t_with_df,
    note = list(
      df_method = if (has_df) "satterthwaite",
      model_sentences = c(
        rlmer_estimator_sentence(fit),
        if (no_df) {
          "Coefficients have *z* tests, because Satterthwaite degrees of freedom are not available for the model."
        },
        model_n_sentence(fit)
      ),
      robust_low = low[["observations"]],
      robust_low_clusters = low[["clusters"]],
      random_abbreviations = random_abbreviations
    )
  ) |>
    labels_formatted() |>
    set_text(text)
}

#' @details
#' Robust linear mixed models (`robustlmm::rlmer`) have the metrics of mixed
#' models, computed from the robust estimates of the variances. They have no
#' likelihood, so they have no *AIC*. In [apa_performance_comparison()],
#' nested models are compared with robust Wald *F* tests of the added fixed
#' effects, with Satterthwaite degrees of freedom (or \eqn{\chi^2}{chi^2}
#' tests, where these are not available).
#' @export
#' @rdname apa_performance
apa_performance.rlmerMod <- function(
  fit,
  metrics = c("R2_marginal", "R2_conditional", "ICC"),
  column_formats = NULL,
  labels = NULL
) {
  local_call_labels(labels, column_formats, fit)
  check_model_class(fit, "apa_performance", "rlmerMod")
  if (is.null(column_formats)) {
    column_formats <- the$column_formats
  }
  names(metrics) <- NULL
  if (any(metrics == "all")) {
    metrics <- c("R2_marginal", "R2_conditional", "ICC", "Sigma")
  }
  d <- rlmer_performance(fit)
  format_performance(d, metrics, column_formats) |>
    add_fit_text(fit, d, column_formats)
}

#' @export
#' @noRd
apa_anova.rlmerMod <- function(fit, ...) {
  cli::cli_abort(c(
    "{.fn apa_anova} has no table for robust mixed models ({.cls rlmerMod}).",
    i = "Use {.fn apa_parameters} for tests of coefficients, or {.fn apa_performance_comparison} to test the terms that a model adds."
  ))
}

# Degrees of freedom and coefficients ----

#' Check `ci_method` for a robust mixed model, and keep it with the model, so
#' that the tests of a list use the reference distribution of its coefficients
#' @param ci_method `NULL` for the default
#' @keywords internal
#' @noRd
set_rlmer_ci_method <- function(fit, ci_method = NULL, call = rlang::caller_env()) {
  if (is.null(ci_method)) {
    return(fit)
  }
  if (identical(tolower(ci_method), "kenward") || identical(tolower(ci_method), "kr")) {
    cli::cli_abort(
      c(
        "Kenward\u2013Roger degrees of freedom do not exist for robust mixed models.",
        i = "Use {.code ci_method = \"satterthwaite\"} (the default) or {.code ci_method = \"wald\"}."
      ),
      call = call
    )
  }
  attr(fit, "apa7_ci_method") <- rlang::arg_match0(
    ci_method,
    c("satterthwaite", "wald"),
    arg_nm = "ci_method",
    error_call = call
  )
  fit
}

#' @keywords internal
#' @noRd
rlmer_ci_method <- function(fit) {
  attr(fit, "apa7_ci_method", exact = TRUE) %||% "satterthwaite"
}

#' Silence robustlmm's messages about computing time, and its notes and
#' warnings about degrees of freedom, which apa7 gives itself
#' @keywords internal
#' @noRd
quiet_robustlmm <- function(expr) {
  suppressWarnings(suppressMessages(expr))
}

#' Fixed effects of a robust mixed model
#'
#' From robustlmm's `summary()`. parameters (0.32.0) uses the residual
#' degrees of freedom. robustlmm keeps what it computes for the degrees of
#' freedom with the model, so asking again is fast.
#' @returns tibble with the columns of `parameters::model_parameters()`: with
#'   `t` and `df_error`, or with `z` if degrees of freedom are not asked for
#'   or not available
#' @keywords internal
#' @noRd
rlmer_coefficients <- function(fit, ci = 0.95) {
  wald <- rlmer_ci_method(fit) == "wald" || rlmer_has_no_df(fit)
  if (!wald) inform_slow_rlmer(fit)
  b <- quiet_robustlmm(stats::coef(summary(fit, df = if (wald) "none" else "satterthwaite")))
  estimate <- unname(b[, "Estimate"])
  se <- unname(b[, "Std. Error"])
  statistic <- estimate / se
  df <- if ("df" %in% colnames(b)) unname(b[, "df"]) else rep(NA_real_, length(estimate))
  has_df <- !wald && all(is.finite(df))
  margin <- (if (has_df) stats::qt((1 + ci) / 2, df) else stats::qnorm((1 + ci) / 2)) * se
  out <- tibble::tibble(
    Parameter = rownames(b),
    Coefficient = estimate,
    SE = se,
    CI = ci,
    CI_low = estimate - margin,
    CI_high = estimate + margin
  )
  if (has_df) {
    out$t <- statistic
    out$df_error <- df
    out$p <- 2 * stats::pt(abs(statistic), df, lower.tail = FALSE)
  } else {
    out$z <- statistic
    out$p <- 2 * stats::pnorm(abs(statistic), lower.tail = FALSE)
  }
  out
}

#' Does a robust mixed model have a design for which robustlmm has no
#' Satterthwaite degrees of freedom?
#'
#' It has none for crossed grouping factors with correlated random effects.
#' robustlmm (3.5.1) finds that out only after a long computation (more than a
#' minute for 40 cases), so the design is checked first.
#' @keywords internal
#' @noRd
rlmer_has_no_df <- function(fit) {
  factors <- fit@flist
  if (length(factors) < 2 || all(lengths(fit@cnms) == 1)) {
    return(FALSE)
  }
  # Nested if every factor is nested in the one with the fewest levels
  top <- factors[[which.min(purrr::map_int(factors, nlevels))]]
  nested <- \(f) all(rowSums(table(f, top) > 0) <= 1)
  !all(purrr::map_lgl(factors, nested))
}

#' Say that Satterthwaite degrees of freedom will take long
#'
#' With correlated random effects, about 40 seconds for 180 cases, and 6
#' minutes for 200 others (robustlmm 3.5.1, `method = "DAStau"`); otherwise,
#' seconds, except in large data sets. robustlmm keeps the result with the
#' model, so there is no message the next time.
#' @keywords internal
#' @noRd
inform_slow_rlmer <- function(fit) {
  correlated <- any(lengths(fit@cnms) > 1) && identical(fit@method, "DAStau")
  slow <- correlated || length(lme4::getME(fit, "y")) >= 1000
  if (!slow || rlmer_df_is_cached(fit)) {
    return(invisible())
  }
  cli::cli_inform(c(
    i = "Computing Satterthwaite degrees of freedom for a robust mixed model, which can take many minutes (once for each model).",
    i = "For {.emph z} tests without the wait, use {.code ci_method = \"wald\"} in {.fn apa_parameters}."
  ))
}

#' @keywords internal
#' @noRd
rlmer_df_is_cached <- function(fit) {
  isTRUE(tryCatch(length(fit@pp$cache.IFfull) > 0, error = function(e) FALSE))
}

#' Did a robust mixed model converge?
#' @keywords internal
#' @noRd
rlmer_converged <- function(fit) {
  code <- fit@optinfo$conv$opt
  is.null(code) || identical(as.numeric(code), 0)
}

#' Fit statistics of a robust mixed model
#' @returns tibble with `R2_marginal`, `R2_conditional`, `ICC`, and `Sigma`
#' @keywords internal
#' @noRd
rlmer_performance <- function(fit) {
  # With the default tolerance, a random effect whose variance is near 0
  # removes all the random effects from the marginal R2
  r2 <- tryCatch(
    quiet_output(quiet_robustlmm(performance::r2_nakagawa(fit, tolerance = 0, verbose = FALSE))),
    error = function(e) NULL
  )
  icc <- tryCatch(
    quiet_output(quiet_robustlmm(performance::icc(fit, tolerance = 0, verbose = FALSE))),
    error = function(e) NULL
  )
  value <- \(x) if (is.numeric(x) && length(x) == 1) as.numeric(x) else NA_real_
  tibble::tibble(
    R2_marginal = value(r2$R2_marginal),
    R2_conditional = value(r2$R2_conditional),
    ICC = value(icc$ICC_adjusted),
    Sigma = stats::sigma(fit)
  )
}

# Robust Wald tests of lists of models ----

#' @keywords internal
#' @noRd
is_rlmer_list <- function(models) {
  length(models) > 0 && all(purrr::map_lgl(models, \(m) inherits(m, "rlmerMod")))
}

#' How a robust mixed model weights observations and clusters
#'
#' The names and tuning constants of its weight functions, and the method that
#' estimates its variances.
#' @keywords internal
#' @noRd
rlmer_settings <- function(fit) {
  functions <- c(list(fit@rho.e, fit@rho.sigma.e), fit@rho.b, fit@rho.sigma.b)
  c(
    fit@method,
    purrr::map_chr(functions, \(f) paste(f@name, paste(names(f@tDefs), signif(f@tDefs, 6), collapse = " ")))
  )
}

#' Random effects of a robust mixed model: the terms of each grouping factor,
#' and the number of parameters (which correlated effects have more of)
#' @keywords internal
#' @noRd
rlmer_random_structure <- function(fit) {
  list(
    sort(paste(names(fit@cnms), purrr::map_chr(fit@cnms, \(x) paste(sort(x), collapse = "+")))),
    length(fit@theta)
  )
}

#' The larger of two nested robust mixed models, with the coefficients that
#' it adds
#' @returns a list, or `NULL` if the models cannot be tested
#' @keywords internal
#' @noRd
rlmer_nested_pair <- function(fit1, fit0) {
  data <- \(fit) {
    list(
      y = unname(lme4::getME(fit, "y")),
      weights = unname(stats::weights(fit)),
      offset = unname(lme4::getME(fit, "offset"))
    )
  }
  x1 <- as.matrix(lme4::getME(fit1, "X"))
  x0 <- as.matrix(lme4::getME(fit0, "X"))
  if (ncol(x1) < ncol(x0)) {
    return(rlmer_nested_pair(fit0, fit1))
  }
  added <- added_coefficients(colnames(x1), colnames(x0))
  same <- isTRUE(all.equal(data(fit1), data(fit0))) &&
    identical(rlmer_random_structure(fit1), rlmer_random_structure(fit0)) &&
    identical(rlmer_settings(fit1), rlmer_settings(fit0))
  if (!same || length(added) == 0) {
    return(NULL)
  }
  # The same names with other values are other variables
  shared <- x1[, match(sort_interactions(colnames(x0)), sort_interactions(colnames(x1))), drop = FALSE]
  if (!isTRUE(all.equal(unname(shared), unname(x0), check.attributes = FALSE))) {
    return(NULL)
  }
  list(fit = fit1, added = added)
}

#' Robust Wald test that some fixed effects are 0
#' @param added names of the coefficients
#' @returns tibble with `F`, `df_diff`, `df` (infinite if the degrees of
#'   freedom are not available), and `p`
#' @keywords internal
#' @noRd
rlmer_wald <- function(fit, added) {
  terms <- names(lme4::fixef(fit))
  contrasts <- diag(length(terms))[match(added, terms), , drop = FALSE]
  ddf <- if (rlmer_ci_method(fit) == "wald" || rlmer_has_no_df(fit)) "none" else "satterthwaite"
  if (ddf == "satterthwaite") inform_slow_rlmer(fit)
  test <- as.data.frame(quiet_robustlmm(robustlmm::contrast_test(fit, contrasts, ddf = ddf)))
  # One contrast has a t test
  statistic <- if (length(added) == 1) test[["t value"]]^2 else test[["F value"]]
  df <- if (length(added) == 1) test[["df"]] else test[["DenDF"]]
  df <- if (is.null(df) || !is.finite(df)) Inf else df
  tibble::tibble(
    F = statistic,
    df_diff = length(added),
    df = df,
    p = stats::pf(statistic, length(added), df, lower.tail = FALSE)
  )
}

#' Tests of the changes in a list of robust mixed models
#' @param null whether the first model is tested against one with only a
#'   constant (otherwise, the first row is empty)
#' @returns tibble with `F`, `df_diff`, `df`, and `p`. The degrees of freedom
#'   `df` are infinite for every model if they are for any, so that a table
#'   has one kind of test.
#' @keywords internal
#' @noRd
rlmer_wald_tests <- function(models, null = FALSE) {
  rlang::check_installed("robustlmm", reason = "for tests of robust linear mixed models.")
  empty <- tibble::tibble(F = NA_real_, df_diff = NA_real_, df = NA_real_, p = NA_real_)
  tests <- dplyr::bind_rows(lapply(seq_along(models), \(i) {
    if (i == 1) {
      slopes <- setdiff(names(lme4::fixef(models[[1]])), "(Intercept)")
      return(if (null && length(slopes) > 0) rlmer_wald(models[[1]], slopes) else empty)
    }
    pair <- rlmer_nested_pair(models[[i]], models[[i - 1]])
    if (is.null(pair)) empty else rlmer_wald(pair$fit, pair$added)
  }))
  if (any(is.infinite(tests$df))) {
    tests$df[!is.na(tests$df)] <- Inf
    tests$p <- stats::pchisq(tests$F * tests$df_diff, tests$df_diff, lower.tail = FALSE)
  }
  tests
}

#' Kind of test of a list of robust mixed models (see `test_row_definition()`)
#' @returns `"rlmer"` for *F* tests, or `"rlmer_wald"` for chi-square tests
#' @keywords internal
#' @noRd
rlmer_test_kind <- function(models, null = TRUE) {
  if (any(is.infinite(rlmer_wald_tests(models, null = null)$df))) "rlmer_wald" else "rlmer"
}

#' Why a list of robust mixed models has a model without a test
#' @returns a sentence, or `NULL`
#' @keywords internal
#' @noRd
rlmer_untested_sentence <- function(models) {
  if (length(models) < 2 || !is_rlmer_list(models)) {
    return(NULL)
  }
  tested <- purrr::map_lgl(seq_along(models)[-1], \(i) !is.null(rlmer_nested_pair(models[[i]], models[[i - 1]])))
  if (!all(tested)) {
    "Models are tested only if they are nested with the previous model and have the same cases, outcome, weights, random effects, and robustness settings."
  }
}

# Note sentences ----

#' The estimator of a robust mixed model
#' @keywords internal
#' @noRd
rlmer_estimator_sentence <- function(fit) {
  name <- sub(", Proposal 2$", "", fit@rho.e@name)
  weights <- if (nzchar(name)) paste0(" with ", name, " weights")
  paste0(
    "Estimates are from a robust linear mixed model", weights, " ",
    cite("kollerRobustlmmPackageRobust2016"), "."
  )
}

#' Numbers of observations and clusters whose robustness weights are below .10
#' @returns named vector: `observations` and `clusters`
#' @keywords internal
#' @noRd
rlmer_low_weights <- function(fit, cutoff = 0.1) {
  by_factor <- lme4::getME(fit, "w_b")
  # A factor with uncorrelated effects may be listed more than once, and a
  # cluster has a weight for each effect
  clusters <- purrr::map2(names(by_factor), by_factor, \(name, w) {
    low <- which(rowSums(as.matrix(w) < cutoff) > 0)
    if (length(low) > 0) paste(name, low)
  })
  c(
    observations = sum(lme4::getME(fit, "w_e") < cutoff),
    clusters = length(unique(unlist(clusters)))
  )
}
