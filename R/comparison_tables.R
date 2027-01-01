# Unformatted tables of fit statistics and tests for
# apa_performance_comparison(). Each kind of model whose statistics or tests
# performance does not compute names one in model_kinds (R/model_kinds.R); the
# others have usual_comparison_table().
#
# Each function takes the list of models and `opts`, a list of what
# apa_performance_comparison() was asked for: `metrics`; `column_formats`;
# `test`, a name of `change_test_kinds`, or `NULL` if the changes in fit are
# not tested; `compare`, `FALSE` if the models have different outcomes,
# samples, or cases, so that they have no tests or changes in fit; `vcov` (`NULL` if the tests
# do not use it) and `vcov_args`; `se`; and `call`, the environment that errors
# and warnings name. Each returns a list of `data`, with one row per model,
# and, where they differ from what was asked for, `column_formats` and
# `metrics`, and `refit`, whether the tests are of models refit by maximum
# likelihood.

#' Statistics of the change from one model to the next, or from the best model
#' @keywords internal
#' @noRd
change_metrics <- c("deltaR2", "deltaR2_conditional", "F", "Chi2", "df", "p", "V", "ELPD_diff", "ELPD_diff_SE")

# Rows of comparisons ----

#' Put the columns that name the models first
#' @keywords internal
#' @noRd
name_comparison_rows <- function(cp, models) {
  tibble::add_column(cp, Name = paste("Model", seq_len(nrow(cp))), Model = class(models[[1]])[1], .before = 1)
}

#' Name the R2 that performance gives as `R2` but is of another kind
#'
#' Multinomial models report McFadden's R2, and beta regression models report
#' Ferrari and Cribari-Neto's pseudo-R2.
#' @keywords internal
#' @noRd
name_own_r2 <- function(cp, models) {
  for (cls in c("multinom", "betareg")) {
    if ("R2" %in% colnames(cp) && all(purrr::map_lgl(models, \(m) inherits(m, cls)))) {
      names(cp)[names(cp) == "R2"] <- c(multinom = "R2_McFadden", betareg = "R2_pseudo")[[cls]]
    }
  }
  cp
}

#' Fit statistics of each model beside the tests of their changes
#' @param performance function of one model that returns a row of statistics
#' @param tests tibble with a row per model
#' @keywords internal
#' @noRd
comparison_rows <- function(models, performance, tests = NULL) {
  dplyr::bind_cols(dplyr::bind_rows(purrr::map(models, performance)), tests)
}

#' Rows of a comparison of models that have tests, but no fit statistics
#' @param tests function of the list of models
#' @keywords internal
#' @noRd
test_only_table <- function(models, opts, tests) {
  cp <- if (opts$compare) tests(models) else tibble::tibble(.rows = length(models))
  list(data = name_comparison_rows(cp, models))
}

#' The value of the first model, and then the change from the previous one
#' @keywords internal
#' @noRd
change_from_previous <- function(x) c(x[1], diff(x))

#' Rows of a comparison whose *R*^2^ may be a pseudo-*R*^2^
#' @param changes *R*^2^ columns to add the changes of
#' @keywords internal
#' @noRd
pseudo_r2_comparison <- function(cp, models, opts, changes = character(0)) {
  pr2 <- use_pseudo_r2(cp, opts$column_formats)
  cp <- pr2$data
  for (r2 in if (opts$compare) intersect(changes, colnames(cp))) {
    cp[[paste0("delta", r2)]] <- change_from_previous(cp[[r2]])
  }
  list(data = name_comparison_rows(cp, models), column_formats = pr2$column_formats)
}

# Kinds of models with their own statistics or tests ----

#' Meta-analyses: heterogeneity, information criteria, and likelihood ratio
#' tests
#' @keywords internal
#' @noRd
meta_comparison_table <- function(models, opts) {
  purrr::walk(models, meta_check_class, call = opts$call)
  metrics <- opts$metrics
  if (!meta_comparison_has(models)$R2) {
    metrics <- setdiff(metrics, c("R2", "deltaR2"))
  }
  comparison <- if (length(models) > 1) meta_comparison_fits(models) else list(fits = NULL, refit = FALSE)
  if (is.null(comparison$fits)) {
    metrics <- setdiff(metrics, c("Chi2", "df", "p"))
  }
  cp <- dplyr::bind_cols(
    meta_comparison_statistics(models, comparison),
    meta_lr_tests(models, comparison)
  )
  if ("deltaR2" %in% metrics) {
    cp$deltaR2 <- c(cp$R2[1], diff(dplyr::coalesce(cp$R2, 0)))
  }
  list(
    data = name_comparison_rows(cp, models),
    column_formats = meta_comparison_formats(opts$column_formats),
    metrics = metrics,
    refit = comparison$refit
  )
}

#' Quantile regressions: *R*^1^, *AIC*, and Wald tests
#' @keywords internal
#' @noRd
rq_comparison_table <- function(models, opts) {
  cp <- comparison_rows(models, rq_performance, if (opts$compare) rq_wald_tests(models, se = opts$se %||% "nid"))
  list(data = name_comparison_rows(cp, models))
}

#' Generalized estimating equations: *QIC* and Wald tests
#' @keywords internal
#' @noRd
gee_comparison_table <- function(models, opts) {
  if (inherits(models[[1]], "geeglm")) {
    rlang::check_installed(
      "geepack",
      reason = "for the QIC of generalized estimating equations.",
      call = opts$call
    )
  }
  cp <- comparison_rows(models, gee_performance, if (opts$compare) gee_wald_tests(models, se = opts$se %||% "robust"))
  list(data = name_comparison_rows(cp, models))
}

#' Instrumental-variable, fixed-effects, panel, and `lm_robust` models: Wald
#' *F* tests of the added coefficients, from each model's covariance matrix
#' @keywords internal
#' @noRd
econ_comparison_table <- function(models, opts) {
  tests <- if (opts$compare) coef_wald_tests(models, vcov = opts$vcov, vcov_args = opts$vcov_args)
  cp <- comparison_rows(models, econ_performance, tests)
  pseudo_r2_comparison(cp, models, opts, changes = if ("deltaR2" %in% opts$metrics) "R2")
}

#' Survey-weighted models: design-based Wald *F* tests of the added terms
#' @keywords internal
#' @noRd
svy_comparison_table <- function(models, opts) {
  rlang::check_installed("survey", reason = "for comparisons of survey-weighted models.", call = opts$call)
  cp <- comparison_rows(models, svy_performance, if (opts$compare) svy_wald_tests(models))
  pseudo_r2_comparison(cp, models, opts, changes = if ("deltaR2" %in% opts$metrics) "R2")
}

#' Pooled models after multiple imputation: pooled *R*^2^ and Wald *F* tests
#' @keywords internal
#' @noRd
mice_comparison_table <- function(models, opts) {
  mixed <- all(purrr::map_lgl(models, is_mice_mixed))
  cp <- comparison_rows(models, mice_performance, if (opts$compare) mice_wald_tests(models))
  if (opts$compare) {
    warn_few_imputations(cp$df, models, call = opts$call)
  }
  if (mixed) {
    warn_mixed_performance(cp, opts$metrics, models, call = opts$call)
    out <- pseudo_r2_comparison(cp, models, opts, changes = c("R2", "R2_conditional"))
    out$column_formats <- mice_mixed_r2_formats(out$column_formats)
    return(out)
  }
  column_formats <- mice_r2_formats(opts$column_formats)
  # (mice pools no fit statistics for glm analyses)
  if (only_some_mixed(models)) {
    warn_mixed_performance(
      cp[purrr::map_lgl(models, is_mice_mixed), ], setdiff(opts$metrics, "R2"),
      purrr::keep(models, is_mice_mixed),
      call = opts$call
    )
    cp <- cp[purrr::map_lgl(cp, \(x) !all(is.na(x)))]
    column_formats <- mice_mixed_r2_formats(column_formats)
    marginal <- the$columns$R2_marginal@abbreviation
    if (!is.null(column_formats$R2_marginal) && identical(column_formats$R2_marginal@abbreviation, marginal)) {
      column_formats$R2_marginal@abbreviation <- paste0(marginal, ", averaged across the imputed data sets")
    }
  } else if (!mice_lm_analyses(models)) {
    cp <- dplyr::select(cp, -dplyr::any_of(c("R2", "R2_adjusted")))
  } else {
    cp$deltaR2 <- change_from_previous(cp$R2)
  }
  list(
    data = name_comparison_rows(cp, models),
    column_formats = column_formats
  )
}

#' Check that the packages of pooled comparisons are installed, and that the
#' analyses are of kinds that apa7 pools
#' @keywords internal
#' @noRd
check_mice_comparison <- function(models, call = rlang::caller_env()) {
  if (length(models) == 0 || !all(purrr::map_lgl(models, \(m) inherits(m, "mira")))) {
    return(invisible(NULL))
  }
  rlang::check_installed(
    "mice",
    reason = "for comparisons of pooled models after multiple imputation.",
    call = call
  )
  # mice::D1() needs mitml; the tests are computed where errors give empty
  # cells, so a missing package is reported here
  if (!all(purrr::map_lgl(models, is_mice_mixed))) {
    rlang::check_installed("mitml", reason = "for pooled Wald tests (mice::D1()).", call = call)
  }
  purrr::walk(models, mice_first_analysis, call = call)
}

#' Mixed-effects Cox models: likelihood ratio tests of the integrated partial
#' likelihoods
#' @keywords internal
#' @noRd
coxme_comparison_table <- function(models, opts) {
  cp <- comparison_rows(models, coxme_fit_statistics, if (opts$compare) coxme_lr_tests(models))
  list(data = name_comparison_rows(cp, models))
}

#' Firth logistic regressions: Tjur's *R*^2^ and penalized likelihood ratio
#' tests
#' @keywords internal
#' @noRd
logistf_comparison_table <- function(models, opts) {
  cp <- comparison_rows(models, logistf_performance, if (opts$compare) logistf_lr_tests(models))
  pseudo_r2_comparison(cp, models, opts, changes = "R2")
}

#' Robust mixed models: marginal and conditional *R*^2^, and robust Wald tests
#' of the added fixed effects
#' @keywords internal
#' @noRd
rlmer_comparison_table <- function(models, opts) {
  tests <- if (opts$compare) rlmer_wald_tests(models)
  if (identical(opts$test, "rlmer_wald")) {
    tests <- tibble::tibble(Chi2 = tests$F * tests$df_diff, df = tests$df_diff, p = tests$p)
  }
  cp <- comparison_rows(models, rlmer_performance, tests)
  pseudo_r2_comparison(cp, models, opts, changes = c("R2", "R2_conditional"))
}

#' Robust regressions: robust Wald tests for `lmrob` models, and only the
#' robust scale for `rlm` models, whose *F* tests are not robust
#' @keywords internal
#' @noRd
robust_comparison_table <- function(models, opts) {
  if (!all(purrr::map_lgl(models, \(m) inherits(m, "lmrob")))) {
    return(list(data = name_comparison_rows(comparison_rows(models, robust_performance), models)))
  }
  cp <- comparison_rows(models, robust_performance, if (opts$compare) lmrob_wald_tests(models))
  cp$deltaR2 <- change_from_previous(cp$R2_robust)
  pseudo_r2_comparison(cp, models, opts)
}

# Other models ----

#' Comparison of models whose statistics performance computes
#'
#' With likelihood ratio tests for models with a fixed dispersion, and *F*
#' tests otherwise.
#' @param ... the models as `apa_performance_comparison()` got them (one by
#'   one, or in a list). They come first, and the other arguments have dots,
#'   so that the name of a model (e.g., `m`) does not match an argument.
#' @param .models,.opts the list of models and what was asked for
#' @keywords internal
#' @noRd
usual_comparison_table <- function(..., .models, .opts) {
  # Prevent warnings
  Name <- Model <- R2 <- NULL
  models <- .models
  opts <- .opts
  all_of_class <- \(cls) all(purrr::map_lgl(models, \(m) inherits(m, cls)))
  use_lrt <- all(purrr::map_lgl(models, has_fixed_dispersion))
  # Cox models have no residuals, so performance's residual-based metrics
  # (RMSE, Sigma) do not apply, as in apa_performance(); asking for them
  # gives NaN warnings when survey is loaded, because survey's deviance()
  # method for coxph is negative
  performance_metrics <- if (all_of_class("coxph")) c("AIC", "AICc", "BIC", "R2") else metrics_to_compute(models)
  # Counted by models, not by the length of the first argument, which is 1
  # for models that are S4 objects (e.g., lme4's)
  if (length(models) < 2) {
    cp <- quiet_output(muffle_backtick_warning(
      performance::performance(models[[1]], metrics = performance_metrics)
    )) |>
      correct_mixed_r2(models) |>
      tibble::as_tibble() |>
      name_own_r2(models)
    # (e.g., the marginal R2 of a mixed model)
    pr2 <- use_pseudo_r2(cp, opts$column_formats)
    return(list(
      data = name_comparison_rows(pr2$data, models),
      column_formats = pr2$column_formats
    ))
  }
  # Likelihoods of REML models with different fixed effects cannot be
  # compared, so the tests and the information criteria are those of refits
  # (Models that are not compared are shown as they were fit)
  fits <- if (!opts$compare) {
    NULL
  } else if (all_of_class("gls")) {
    ml_refit_gls(models)
  } else if (is_reml_list(models)) {
    mixed_comparison_fits(models)
  }
  refit <- !is.null(fits) && !identical(unname(fits), unname(models))
  cp <- if (any(purrr::map_lgl(models, bayes_is_multivariate))) {
    # (With an R2 for each outcome, these models have no R2 to compare)
    dplyr::bind_rows(purrr::map(models, \(m) bayes_multivariate_fit(m)[c("ELPD", "LOOIC")])) |>
      tibble::add_column(Name = paste("Model", seq_along(models)), Model = "brmsfit", .before = 1)
  } else if (any(purrr::map_lgl(models, \(m) inherits(m, "mira") || bayes_is_approximate(m)))) {
    # performance cannot compare pooled models with others, and has no
    # statistics of approximated Bayesian models
    dplyr::bind_rows(purrr::map(models, \(m) {
      if (inherits(m, "mira")) {
        mice_performance(m)
      } else if (bayes_is_approximate(m)) {
        tibble::tibble(R2 = NA_real_)
      } else {
        quiet_output(muffle_backtick_warning(suppressMessages(
          tibble::as_tibble(performance::model_performance(m, metrics = performance_metrics))
        )))
      }
    })) |>
      tibble::add_column(
        Name = paste("Model", seq_along(models)),
        Model = purrr::map_chr(models, \(m) class(m)[1]),
        .before = 1
      )
  } else {
    # (performance has a message about models of different data, which the note
    # of the table explains)
    hide <- if (opts$compare) identity else suppressMessages
    hide(quiet_output(muffle_backtick_warning(performance::compare_performance(
      ...,
      metrics = performance_metrics
    ))))
  }
  cp <- cp |>
    tibble::as_tibble() |>
    # (Models fit by REML that are not compared have the criteria of base R, as
    # in their own tables)
    correct_criteria(models, if (!opts$compare && is_reml_list(models)) models else fits) |>
    name_own_r2(models)

  # Robust GLMs have no likelihood, so no fit statistics
  # (in lists with other kinds of models)
  cp[purrr::map_lgl(models, \(m) inherits(m, c("glmrob", weightit_classes))), setdiff(colnames(cp), c("Name", "Model"))] <- NA

  # Firth logistic regressions have Tjur's R2 alone, as in their own tables
  for (i in which(purrr::map_lgl(models, \(m) inherits(m, "logistf")))) {
    cp[i, setdiff(colnames(cp), c("Name", "Model"))] <- NA
    cp$R2_Tjur[i] <- logistf_performance(models[[i]])$R2_Tjur
  }
  # Robust mixed models (in lists with other kinds of models)
  for (i in which(purrr::map_lgl(models, \(m) inherits(m, "rlmerMod")))) {
    d_i <- rlmer_performance(models[[i]])
    cp[i, setdiff(colnames(cp), c("Name", "Model"))] <- NA
    for (m in colnames(d_i)) cp[[m]][i] <- d_i[[m]]
  }
  # Survey-weighted models have no likelihood (in lists with other kinds of
  # models), so of the criteria they have at most the design-based AIC. Their
  # adjusted R2 would use the degrees of freedom of the design.
  for (i in which(purrr::map_lgl(models, \(m) inherits(m, c("svyglm", "svyolr", "svycoxph"))))) {
    none <- c("AICc", "BIC", "R2_adjusted", if (!inherits(models[[i]], "svyglm")) "AIC")
    cp[i, intersect(none, colnames(cp))] <- NA
  }
  if ("R2" %in% colnames(cp) && all(is.na(cp$R2))) {
    cp$R2 <- NULL
  }

  # (The marginal R2 of mixed models is not the R2 of a list with other models)
  pr2 <- use_pseudo_r2(cp, opts$column_formats, marginal = !only_some_mixed(models))
  cp <- pr2$data

  # Likelihood ratio tests for fixed-dispersion GLMs, F tests otherwise
  # (none for GAMs, whose nested tests are not well defined)
  t_nested <- if (is.null(opts$test)) {
    tibble::tibble(Name = cp$Name, Model = cp$Model)
  } else if (!is.null(opts$vcov)) {
    w <- model_wald_tests(models, vcov = opts$vcov, vcov_args = opts$vcov_args)
    w[[if (use_lrt) "F" else "Chi2"]] <- NULL
    dplyr::bind_cols(tibble::tibble(Name = cp$Name, Model = cp$Model), w)
  } else if (!is.null(fits)) {
    dplyr::bind_cols(tibble::tibble(Name = cp$Name, Model = cp$Model), likelihood_tests(fits))
  } else if (is_reml_list(models)) {
    # A model could not be refit
    tibble::tibble(
      Name = cp$Name, Model = cp$Model,
      df = NA_real_, df_diff = NA_real_, Chi2 = NA_real_, p = NA_real_
    )
  } else {
    empty <- tibble::tibble(df = NA_real_, df_diff = NA_real_, "{if (use_lrt) 'Chi2' else 'F'}" := NA_real_, p = NA_real_)
    dplyr::bind_cols(
      tibble::tibble(Name = cp$Name, Model = cp$Model),
      run_test(
        if (use_lrt) likelihood_tests(unname(models)) else mean_square_change(models),
        otherwise = empty[rep(1, length(models)), ],
        what = "The test of each change in fit"
      )
    )
  }
  t_nested <- tibble::as_tibble(t_nested) |>
    dplyr::select(-dplyr::any_of("Criterion"))

  # Some models have no R2 (e.g., binomial models of counts)
  if ("deltaR2" %in% opts$metrics && "R2" %in% colnames(cp)) {
    cp <- cp |>
      dplyr::mutate(deltaR2 = ifelse(is.na(dplyr::lag(R2)), R2, R2 - dplyr::lag(R2)))
  }
  if (
    "deltaR2_conditional" %in% opts$metrics &&
      "R2_conditional" %in% colnames(cp)
  ) {
    r2c <- cp$R2_conditional
    cp$deltaR2_conditional <- ifelse(
      is.na(dplyr::lag(r2c)),
      r2c,
      r2c - dplyr::lag(r2c)
    )
  }
  cp <- cp |>
    dplyr::left_join(t_nested, by = dplyr::join_by(Name, Model))
  if (all_of_class(c("stanreg", "brmsfit")) && any(c("ELPD_diff", "ELPD_diff_SE") %in% opts$metrics)) {
    cp <- dplyr::bind_cols(cp, bayes_elpd_differences(models, call = opts$call))
  }
  list(data = cp, column_formats = pr2$column_formats, refit = refit)
}
