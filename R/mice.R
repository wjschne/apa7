# Pooled regression tables after multiple imputation (mice) ----

#' @param ci_method for `lme4::lmer` models pooled after multiple imputation
#'   (`mira`), how the standard errors and degrees of freedom of each data set
#'   are computed: `"kenward"` (Kenward-Roger, the default when `NULL`),
#'   `"satterthwaite"`, or `"mice"` (those of `mice::pool()`). Other pooled
#'   models do not use it. For the `ci_method` of mixed models that are not
#'   pooled, see Details.
#' @details
#' For regressions fit to each data set imputed with mice (a `mira` object,
#' from `with(imp, lm(...))` or `with(imp, glm(...))`), coefficients are
#' pooled across the imputed data sets with Rubin's rules (with
#' `mice::pool()`). The table has the layout of `lm` or `glm` tables, with
#' exponentiated coefficients for logit and log links. Each coefficient is
#' tested with a *t* test on its own degrees of freedom, which are adjusted
#' for small samples (Barnard & Rubin, 1999), so the *df* are shown in their
#' own column. Confidence intervals (`"CI"`, `"Exp_CI"`) use the same *df*.
#' Add `"FMI"` to `predictor_parameters` to show each coefficient's fraction
#' of missing information. Standardized coefficients and robust standard errors
#' (`vcov`) are not available.
#' [apa_note()] gives the number of imputed data sets, the pooling rules, and
#' *N*. A pooled object (`mipo`, from `mice::pool()`) gives the same table,
#' but its note cannot name the link of `glm` analyses, so exponentiated
#' coefficients are added only with `exponentiate = TRUE`. Lists of `mira`
#' objects are compared with pooled Wald *F* tests of the terms each model
#' adds to the previous one (`mice::D1()`; Li et al., 1991). The test of one
#' coefficient is the square of its *t* test, with the same *df* and *p*.
#' Tests of several coefficients are left out, with a warning, when there are
#' too few imputations for them (when the number of coefficients times the
#' number of imputations minus 1 is not more than 4).
#'
#' Mixed models fit to each imputed data set (`with(imp, lme4::lmer(...))` or
#' `with(imp, lme4::glmer(...))`) have the layout of other mixed models, with
#' the same `random`, `effect_headings`, and `random_scale` arguments. Models
#' fit to data imputed by other packages (e.g., pan, jomo, or mitml) can be
#' converted with `mice::as.mira()`. For `lmer` models, Rubin's rules start
#' from the Kenward-Roger standard errors and degrees of freedom of each data
#' set (`ci_method = "kenward"`, which requires the pbkrtest package), so that
#' tests take the number of clusters into account. `"satterthwaite"` (which
#' requires lmerTest) is faster with large data sets, and `"mice"` gives the
#' results of `mice::pool()`, whose degrees of freedom are based on the number
#' of observations and can be much too large for tests of cluster-level
#' predictors and random slopes. The pooled *df* are a little smaller than
#' those of an ordinary `lmer` table even when no data are missing. `glmer`
#' models have large-sample tests. Variances and covariances of the random
#' effects are averaged across the data sets, and standard deviations and correlations are
#' computed from the averages. In lists, the added fixed effects are tested
#' with the same standard errors as the coefficients. The denominator *df* of
#' a test of several combine those of Li et al. (1991) with the smallest *df*
#' that the coefficients would have without missing data. Models whose random
#' effects differ are not tested. Pooled objects (`mipo`) of `lmer` models
#' show only the fixed effects, with the *df* of `mice::pool()`.
#' @references
#' Barnard, J., & Rubin, D. B. (1999). Small-sample degrees of freedom with
#' multiple imputation. *Biometrika, 86*(4), 948--955.
#' \doi{10.1093/biomet/86.4.948}
#'
#' Kenward, M. G., & Roger, J. H. (1997). Small sample inference for fixed
#' effects from restricted maximum likelihood. *Biometrics, 53*(3), 983--997.
#' \doi{10.2307/2533558}
#'
#' Li, K. H., Raghunathan, T. E., & Rubin, D. B. (1991). Large-sample
#' significance levels from multiply imputed data using moment-based
#' statistics and an *F* reference distribution. *Journal of the American
#' Statistical Association, 86*(416), 1065--1073.
#' \doi{10.1080/01621459.1991.10475152}
#'
#' Nakagawa, S., & Schielzeth, H. (2013). A general and simple method for
#' obtaining \eqn{R^2} from generalized linear mixed-effects models. *Methods
#' in Ecology and Evolution, 4*(2), 133--142.
#' \doi{10.1111/j.2041-210x.2012.00261.x}
#'
#' Rubin, D. B. (1987). *Multiple imputation for nonresponse in surveys*.
#' Wiley. \doi{10.1002/9780470316696}
#'
#' van Buuren, S., & Groothuis-Oudshoorn, K. (2011). mice: Multivariate
#' imputation by chained equations in R. *Journal of Statistical Software,
#' 45*(3), 1--67. \doi{10.18637/jss.v045.i03}
#' @export
#' @rdname apa_parameters
#' @examples
#' # Regression pooled across data sets imputed with mice
#' \donttest{
#' if (requireNamespace("mice", quietly = TRUE)) {
#'   imp <- mice::mice(mice::nhanes2, m = 5, seed = 1, printFlag = FALSE)
#'   with(imp, lm(chl ~ age + bmi)) |>
#'     apa_parameters()
#' }
#' }
apa_parameters.mira <- function(
  fit,
  predictor_parameters = c(
    "Parameter",
    "Coefficient",
    "SE",
    "Exp_Coefficient",
    "t",
    "df_error",
    "p"
  ),
  starred = NA,
  bolded = NA,
  column_formats = NULL,
  t_with_df = TRUE,
  exponentiate = NULL,
  ci = getOption("apa7.ci", .95),
  random = TRUE,
  effect_headings = TRUE,
  random_scale = c("sd", "variance"),
  ci_method = NULL,
  ...,
  labels = NULL
) {
  local_call_labels(labels, column_formats, fit)
  check_model_class(fit, "apa_parameters", "mira")
  rlang::check_installed("mice", reason = "for tables of pooled models after multiple imputation.")
  random_scale <- match.arg(random_scale)
  first <- mice_first_analysis(fit)
  fit <- set_mice_ci_method(fit, ci_method)
  if (wants_standardized(predictor_parameters)) {
    stop_mice_standardized()
  }
  if (is_mice_mixed(fit)) {
    return(mice_mixed_table(
      fit,
      predictor_parameters = predictor_parameters,
      starred = starred,
      bolded = bolded,
      column_formats = column_formats,
      t_with_df = t_with_df,
      exponentiate = exponentiate,
      ci = ci,
      random = random,
      effect_headings = effect_headings,
      random_scale = random_scale
    ))
  }
  link <- stats::family(first)$link
  if (is.null(exponentiate)) {
    exponentiate <- link %in% c("logit", "log")
  }
  pooled <- mice::pool(fit)
  mice_parameters_table(
    pooled = pooled,
    names = format_model_terms(first),
    exp_label = exp_coefficient_label(first),
    predictor_parameters = predictor_parameters,
    starred = starred,
    bolded = bolded,
    column_formats = column_formats,
    t_with_df = t_with_df,
    exponentiate = exponentiate,
    model_sentences = mice_note_sentences(pooled, first = first, imputed = imputed_with_mice(fit)),
    ci = ci
  )
}

#' @export
#' @rdname apa_parameters
apa_parameters.mipo <- function(
  fit,
  predictor_parameters = c(
    "Parameter",
    "Coefficient",
    "SE",
    "Exp_Coefficient",
    "t",
    "df_error",
    "p"
  ),
  starred = NA,
  bolded = NA,
  column_formats = NULL,
  t_with_df = TRUE,
  exponentiate = FALSE,
  ci = getOption("apa7.ci", .95),
  ...,
  labels = NULL
) {
  local_call_labels(labels, column_formats, fit)
  check_model_class(fit, "apa_parameters", "mipo")
  rlang::check_installed("mice", reason = "for tables of pooled models after multiple imputation.")
  stop_one_imputation(fit$m)
  first <- pooled_first_analysis(fit, parent.frame())
  mice_parameters_table(
    pooled = fit,
    # format_parameters() finds the model by evaluating the pool() call, which
    # can fail (then the raw names are used)
    names = tryCatch(format_model_terms(first %||% fit), error = function(e) NULL),
    exp_label = NULL,
    predictor_parameters = predictor_parameters,
    starred = starred,
    bolded = bolded,
    column_formats = column_formats,
    t_with_df = t_with_df,
    exponentiate = isTRUE(exponentiate),
    model_sentences = c(
      mice_note_sentences(fit),
      if (inherits(first, "lmerMod")) mice_observations_df_sentence
    ),
    ci = ci
  )
}

#' @details
#' For regressions fit to data sets imputed with mice (`mira`), `R2` and
#' `R2_adjusted` are pooled across the imputed data sets with
#' `mice::pool.r.squared()` (Harel, 2009), which pools only `lm` analyses.
#' mice pools no fit statistics for `glm` analyses, so they give an error;
#' compare nested models with [apa_performance_comparison()] instead, which
#' tests them with pooled Wald tests (`mice::D1()`, or, for one added
#' coefficient, the square of its pooled *t* test). For mixed models
#' (`lme4::lmer()` and `lme4::glmer()` analyses), the marginal *R*^2^,
#' conditional *R*^2^, and ICC are averaged across the data sets. One that
#' cannot be computed in every data set is left out, with a warning.
#' @references
#' Harel, O. (2009). The estimation of *R*^2^ and adjusted *R*^2^ in
#' incomplete data sets using multiple imputation. *Journal of Applied
#' Statistics, 36*(10), 1109--1118. \doi{10.1080/02664760802553000}
#' @export
#' @rdname apa_performance
apa_performance.mira <- function(
  fit,
  metrics = NULL,
  column_formats = NULL,
  labels = NULL
) {
  local_call_labels(labels, column_formats, fit)
  check_model_class(fit, "apa_performance", "mira")
  rlang::check_installed("mice", reason = "for the fit of pooled models after multiple imputation.")
  first <- mice_first_analysis(fit)
  if (is_mice_mixed(fit)) {
    column_formats <- column_formats %||% the$column_formats
    names(metrics) <- NULL
    if (is.null(metrics) || any(metrics == "all")) {
      metrics <- c("R2_marginal", "R2_conditional", "ICC")
    }
    d <- mice_mixed_performance(fit, warn = TRUE)
    return(
      format_performance(d, metrics, column_formats) |>
        add_fit_text(fit, d, column_formats)
    )
  }
  if (inherits(first, "glm")) {
    cli::cli_abort(c(
      "mice pools no fit statistics for {.cls glm} analyses.",
      i = "Compare nested models with pooled Wald tests ({.fn mice::D1}, mice's default): {.code apa_performance_comparison(fit0, fit1)}, or a list of models in {.fn apa_parameters}."
    ))
  }
  if (is.null(column_formats)) {
    column_formats <- the$column_formats
  }
  names(metrics) <- NULL
  if (is.null(metrics) || any(metrics == "all")) {
    metrics <- c("R2", "R2_adjusted")
  }
  column_formats <- mice_r2_formats(column_formats)
  d <- mice_performance(fit)
  format_performance(d, metrics, column_formats) |>
    add_fit_text(fit, d, column_formats)
}

# Pooled coefficients ----

#' @keywords internal
#' @noRd
stop_mice_standardized <- function(call = rlang::caller_env()) {
  cli::cli_abort(
    c(
      "Standardized coefficients ({.val Std_Coefficient}) are not available for pooled models.",
      i = "{.pkg parameters} does not pool coefficients standardized within each imputed data set."
    ),
    call = call
  )
}

#' The table of pooled coefficients of a mira or mipo object
#' @param pooled the mipo object
#' @param names formatted parameter names, named by the raw names (or NULL)
#' @param ci confidence level
#' @param exp_label label of the exponentiated coefficients (from
#'   exp_coefficient_label()), or NULL for Exp(*B*)
#' @keywords internal
#' @noRd
mice_parameters_table <- function(
  pooled,
  names,
  exp_label,
  predictor_parameters,
  starred,
  bolded,
  column_formats,
  t_with_df,
  exponentiate,
  model_sentences,
  ci = getOption("apa7.ci", .95)
) {
  if (is.null(column_formats)) {
    column_formats <- the$column_formats
  }
  names(predictor_parameters) <- NULL
  if (wants_standardized(predictor_parameters)) {
    stop_mice_standardized(call = rlang::caller_env())
  }
  d_b <- mice_pooled_estimates(pooled, ci = ci)
  text <- list(kind = "coefficients", names = d_b$Parameter)
  if (length(names) > 0) {
    names(names) <- gsub("`", "", names(names), fixed = TRUE)
  }
  formatted <- if (length(names) > 0) unname(names[d_b$Parameter]) else NA_character_
  d_b$Parameter <- ifelse(is.na(formatted), d_b$Parameter, formatted)

  if (exponentiate) {
    d_b <- add_exp_columns(d_b, predictor_parameters)
    if (!is.null(exp_label)) {
      column_formats <- label_exp_columns(column_formats, exp_label)
    }
  }

  format_apa_parameters(
    d_b,
    predictor_parameters = predictor_parameters,
    starred = starred,
    bolded = bolded,
    column_formats = column_formats,
    t_with_df = t_with_df,
    note = list(model_sentences = model_sentences),
    text = text
  )
}

#' Pooled estimates in the columns of parameters::model_parameters()
#'
#' From mice's own summary, because parameters drops terms whose names need
#' backticks (e.g., `body mass`) from pooled models, and its `exponentiate`
#' fails for them. Confidence intervals use each coefficient's pooled *df*, as
#' mice's do.
#' @param pooled mipo object
#' @param ci confidence level
#' @keywords internal
#' @noRd
mice_pooled_estimates <- function(pooled, ci = getOption("apa7.ci", .95)) {
  s <- summary(pooled)
  margin <- stats::qt(1 - (1 - ci) / 2, s$df) * s$std.error
  tibble::tibble(
    # Backticks of non-syntactic names are removed (as format_parameters()
    # names them)
    Parameter = gsub("`", "", as.character(s$term), fixed = TRUE),
    Coefficient = s$estimate,
    SE = s$std.error,
    CI = ci,
    CI_low = s$estimate - margin,
    CI_high = s$estimate + margin,
    t = s$statistic,
    df_error = s$df,
    p = s$p.value,
    FMI = pooled$pooled$fmi
  )
}

#' The first analysis of a mira object, after checking that every analysis
#' is an lm, glm, or lme4 model
#' @keywords internal
#' @noRd
mice_first_analysis <- function(fit, call = rlang::caller_env()) {
  analyses <- fit$analyses
  supported <- length(analyses) > 0 &&
    all(purrr::map_lgl(analyses, \(m) class(m)[1] %in% c("lm", "glm", "lmerMod", "lmerModLmerTest", "glmerMod")))
  if (!supported) {
    cls <- if (length(analyses) > 0) class(analyses[[1]])[1] else "none"
    cli::cli_abort(
      c(
        "apa7 has tables of pooled models only for {.fn lm}, {.fn glm}, {.fn lme4::lmer}, and {.fn lme4::glmer} analyses, not {.cls {cls}}.",
        i = "For a basic table without an apa7 note: {.code parameters::model_parameters(fit) |> apa_format_columns() |> apa_flextable()}",
        i = "To ask for support, open an issue at {.url https://github.com/wjschne/apa7/issues}."
      ),
      call = call
    )
  }
  stop_one_imputation(length(analyses), call = call)
  analyses[[1]]
}

#' Stop if there are too few imputed data sets to pool
#' @param m number of imputed data sets
#' @keywords internal
#' @noRd
stop_one_imputation <- function(m, call = rlang::caller_env()) {
  if (m < 2) {
    cli::cli_abort("Pooling needs the models of at least 2 imputed data sets, not {m}.", call = call)
  }
  invisible(m)
}

#' The first analysis of a pooled object, if the models it was made from can
#' be found
#' @param fit mipo object
#' @param envir where the user called apa7
#' @keywords internal
#' @noRd
pooled_first_analysis <- function(fit, envir) {
  models <- tryCatch(eval(fit$call$object, envir), error = function(e) NULL)
  first <- if (inherits(models, "mira")) models$analyses[[1]]
  terms <- if (!is.null(first)) tryCatch(insight::find_parameters(first, effects = "fixed", flatten = TRUE), error = function(e) NULL)
  # (The name may be that of another object by now)
  if (setequal(terms, gsub("`", "", as.character(fit$pooled$term), fixed = TRUE))) first
}

# Pooled fit statistics and Wald tests after multiple imputation ----

#' Are all the analyses of each mira object lm models (whose R2 mice pools)?
#' @param models list of mira objects
#' @keywords internal
#' @noRd
mice_lm_analyses <- function(models) {
  all(purrr::map_lgl(models, \(m) all(purrr::map_lgl(m$analyses, \(a) class(a)[1] == "lm"))))
}

#' Pooled R2 and adjusted R2 of a mira object of lm analyses (NA for glm
#' analyses)
#' @keywords internal
#' @noRd
mice_performance <- function(fit) {
  if (is_mice_mixed(fit)) {
    return(mice_mixed_performance(fit))
  }
  if (!mice_lm_analyses(list(fit))) {
    return(tibble::tibble(R2 = NA_real_, R2_adjusted = NA_real_))
  }
  r2 <- function(adjusted) {
    tryCatch(
      unname(mice::pool.r.squared(fit, adjusted = adjusted)[1, "est"]),
      error = function(e) NA_real_
    )
  }
  tibble::tibble(R2 = r2(FALSE), R2_adjusted = r2(TRUE))
}

#' Were the data of a mira object imputed with mice?
#'
#' `mice::as.mira()` makes these objects from any list of models, whose data
#' may have been imputed by another package.
#' @keywords internal
#' @noRd
imputed_with_mice <- function(fit) {
  !is.null(fit$call1) && !identical(as.list(fit$call1)[[1]], quote(mira))
}

#' Define pooled R2 in the note (unless a definition was given)
#' @keywords internal
#' @noRd
mice_r2_formats <- function(column_formats) {
  definition <- paste0(
    "proportion of variance explained, pooled across imputed data sets ",
    cite("harelEstimationR2Adjusted2009")
  )
  for (cl in c("R2", "R2_adjusted")) {
    if (!is.null(column_formats[[cl]]) && length(column_formats[[cl]]@abbreviation) == 0) {
      column_formats[[cl]]@abbreviation <- paste0(
        if (cl == "R2_adjusted") "adjusted ",
        definition
      )
    }
  }
  column_formats
}

#' Pooled Wald F tests (mice::D1()) of the terms each model adds to the
#' previous one (the first row is empty)
#' @keywords internal
#' @noRd
mice_wald_tests <- function(models) {
  rows <- purrr::map(seq_along(models), \(i) {
    empty <- tibble::tibble(F = NA_real_, df_diff = NA_real_, df = NA_real_, p = NA_real_)
    if (i == 1) {
      return(empty)
    }
    run_test(mice_d1(models[[i]], models[[i - 1]]), empty)
  })
  dplyr::bind_rows(rows)
}

#' A pooled Wald F test of a model against a smaller one nested in it
#'
#' The formula of `mice::D1()` for the denominator degrees of freedom needs
#' more than 4 for the number of added terms times the number of imputations
#' minus 1. With fewer (always the case for one term and the default of 5
#' imputations), it gives 4, or less, or `NaN`, whatever the data. The test
#' of one term is therefore the square of its pooled *t* test, with the same
#' degrees of freedom and *p*. The test of several terms is then missing, with
#' `NaN` as its `df` (see `warn_few_imputations()`).
#' @keywords internal
#' @noRd
mice_d1 <- function(fit1, fit0) {
  if (is_mice_mixed(fit1) && is_mice_mixed(fit0)) {
    return(mice_mixed_test(fit1, fit0))
  }
  # D1() does not check that the models are nested
  if (!compare_nesting(list(fit0, fit1))$grows[2]) {
    return(tibble::tibble(F = NA_real_, df_diff = NA_real_, df = NA_real_, p = NA_real_))
  }
  # (It warns of NaNs when the degrees of freedom cannot be computed)
  test <- suppressWarnings(mice::D1(fit1, fit0))$result
  terms <- \(fit) names(stats::coef(fit$analyses[[1]]))
  added <- added_coefficients(terms(fit1), terms(fit0))
  if (test[1, 2] == 1 && length(added) == 1) {
    pooled <- summary(mice::pool(fit1))
    pooled <- pooled[as.character(pooled$term) == added, ]
    return(tibble::tibble(F = pooled$statistic^2, df_diff = 1, df = pooled$df, p = pooled$p.value))
  }
  if (is.nan(test[1, 3]) || test[1, 2] * (length(fit1$analyses) - 1) <= 4) {
    return(tibble::tibble(F = NA_real_, df_diff = NA_real_, df = NaN, p = NA_real_))
  }
  tibble::tibble(
    F = unname(test[1, 1]),
    df_diff = unname(test[1, 2]),
    df = unname(test[1, 3]),
    p = unname(test[1, 4])
  )
}

#' Warn that pooled tests are left out because there are too few imputations
#' @param df denominator degrees of freedom from `mice_d1()`
#' @param models the pooled models
#' @keywords internal
#' @noRd
warn_few_imputations <- function(df, models, call = rlang::caller_env()) {
  if (any(is.nan(df))) {
    m <- length(models[[1]]$analyses)
    cli::cli_warn(
      c(
        "{sum(is.nan(df))} pooled test{?s} {?is/are} left out, because the degrees of freedom cannot be computed with {m} imputation{?s}.",
        i = "Impute more data sets (e.g., {.code mice::mice(data, m = 20)})."
      ),
      class = "apa7_few_imputations",
      call = call
    )
  }
}

#' A pooled Wald F test of a mira object against a model with only a constant,
#' fit to the same imputed data sets
#' @keywords internal
#' @noRd
mice_null_test <- function(fit) {
  if (is_mice_mixed(fit)) {
    return(mice_mixed_null_test(fit))
  }
  null_fit <- fit
  null_fit$analyses <- purrr::map(fit$analyses, \(m) {
    tryCatch(
      stats::update(m, . ~ 1),
      error = function(e) stats::update(m, . ~ 1, data = stats::model.frame(m))
    )
  })
  w <- mice_d1(fit, null_fit)
  tibble::tibble(statistic = w$F, df1 = w$df_diff, df2 = w$df, p = w$p)
}

# Note sentences ----

#' Note sentences of a pooled model
#' @param pooled mipo object
#' @param first the first analysis of a mira object (NULL for a mipo object)
#' @param imputed whether the data are known to have been imputed with mice
#' @param in_mice whether mice pooled the estimates (named when it did not
#'   impute the data)
#' @keywords internal
#' @noRd
mice_note_sentences <- function(pooled, first = NULL, imputed = FALSE, in_mice = TRUE) {
  m <- pooled$m
  sets <- paste0(m, " imputed data set", if (m != 1) "s")
  dfcom <- pooled$pooled$dfcom
  small <- length(dfcom) > 0 && all(is.finite(dfcom))
  df_text <- if (small) {
    paste0(
      ", with degrees of freedom adjusted for small samples ",
      cite("barnardSmallsampleDegreesFreedom1999")
    )
  } else {
    ""
  }
  mice_cite <- cite("vanbuurenMiceMultivariateImputation2011")
  pooling <- if (imputed) {
    paste0(
      "Missing values were imputed with mice ",
      mice_cite,
      ", and estimates were pooled across ",
      sets,
      " with Rubin's rules ",
      cite("rubinMultipleImputationNonresponse1987"),
      df_text,
      "."
    )
  } else {
    paste0(
      "Estimates were pooled across ",
      sets,
      " with Rubin's rules ",
      cite("rubinMultipleImputationNonresponse1987"),
      if (in_mice) paste0(" in mice ", mice_cite),
      df_text,
      "."
    )
  }
  model <- NULL
  if (inherits(first, c("glm", "glmerMod"))) {
    fam <- stats::family(first)
    if (!(fam$family == "gaussian" && fam$link == "identity")) {
      model <- paste0(
        "Each imputed data set was analyzed with a generalized linear ",
        if (inherits(first, "glmerMod")) "mixed ",
        "model with ",
        with_article(fam$family),
        " family and ",
        with_article(link_name(fam$link)),
        " link."
      )
    }
  }
  c(pooling, model, mice_n_sentence(pooled))
}

# The degrees of freedom of mice::pool() for mixed models
mice_observations_df_sentence <- "Degrees of freedom are based on the number of observations, not the number of clusters."

#' The number of observations in each imputed data set, or NULL if it differs
#' or is unknown
#' @keywords internal
#' @noRd
mice_n_sentence <- function(pooled) {
  n <- unique(pooled$glanced$nobs)
  if (length(n) != 1 || is.na(n)) {
    return(NULL)
  }
  n_sentence(n)
}
