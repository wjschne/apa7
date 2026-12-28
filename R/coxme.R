# Mixed-effects Cox model tables ----

#' @details
#' For mixed-effects Cox models (`coxme::coxme`), fixed effects are shown as
#' for Cox models (log hazard ratios with Wald *z* tests, and hazard ratios,
#' *HR*, by default), and random effects as for `lme4` models: the standard
#' deviations (*SD*) and correlations (*r*) of the log hazard across clusters,
#' or with `random_scale = "variance"`, variances and covariances. Cox models
#' have no residual. [apa_note()] names the model and gives the numbers of
#' cases, events, and clusters.
#' @references
#' Therneau, T. M. (2024). *coxme: Mixed effects Cox models* (Version 2.2-22)
#' \[Computer software\]. \doi{10.32614/CRAN.package.coxme}
#' @export
#' @rdname apa_parameters
#' @examples
#' \donttest{
#' if (requireNamespace("coxme", quietly = TRUE)) {
#'   # Survival of patients with lung cancer, clustered in institutions
#'   coxme::coxme(
#'     survival::Surv(time, status) ~ age + sex + (1 | inst),
#'     data = survival::lung
#'   ) |>
#'     apa_parameters()
#' }
#' }
apa_parameters.coxme <- function(
  fit,
  predictor_parameters = c(
    "Parameter",
    "Coefficient",
    "SE",
    "Exp_Coefficient",
    "z",
    "p"
  ),
  starred = NA,
  bolded = NA,
  column_formats = NULL,
  t_with_df = TRUE,
  exponentiate = TRUE,
  random = TRUE,
  effect_headings = TRUE,
  random_scale = c("sd", "variance"),
  ...,
  labels = NULL
) {
  local_call_labels(labels, column_formats, fit)
  check_model_class(fit, "apa_parameters", "coxme")
  rlang::check_installed("coxme", reason = "for mixed-effects Cox models.")
  if (is.null(column_formats)) {
    column_formats <- the$column_formats
  }
  random_scale <- match.arg(random_scale)
  d_b <- muffle_coxme_nesting_warning(
    parameters::model_parameters(fit, effects = "fixed", ...)
  ) |>
    tibble::as_tibble()
  d_b$Effects <- NULL
  d_b$Group <- NULL

  # Format variable names here, because random-effect labels are built below
  name_formatter <- column_formats$Parameter@formatter
  original_names <- d_b$Parameter
  d_b$Parameter <- name_formatter(muffle_coxme_nesting_warning(format_model_terms(fit)))

  names(predictor_parameters) <- NULL
  if (isTRUE(exponentiate)) {
    d_b <- add_exp_columns(d_b, predictor_parameters)
    column_formats <- label_exp_columns(
      column_formats,
      c(header = "*HR*", latex = "$HR$", abbreviation = "hazard ratio")
    )
  }
  # Before the rows of random effects, which have no tests, are added
  text <- fixed_effects_text(d_b, original_names, column_formats)

  random_abbreviations <- NULL
  if (random) {
    random_rows <- random_effect_rows(
      coxme_random_parameters(fit),
      name_formatter,
      column_accuracy(column_formats, "Coefficient"),
      scale = random_scale,
      symbols_in_labels = !effect_headings
    )
    kinds <- attr(random_rows, "kinds")
    text$random <- attr(random_rows, "text")
    random_abbreviations <- random_effect_abbreviations(random_scale, kinds)
    d_b$Coefficient <- signs::signs(d_b$Coefficient, accuracy = column_accuracy(column_formats, "Coefficient"))
    d_b <- mixed_effect_sections(
      d_b,
      random_rows,
      headings = effect_headings,
      random_heading = random_effects_heading(random_scale, kinds)
    )
  }

  # Names were formatted above
  column_formats$Parameter@formatter <- \(x, ...) x

  cox_parameters_table(
    d_b,
    predictor_parameters = predictor_parameters,
    starred = starred,
    bolded = bolded,
    column_formats = column_formats,
    t_with_df = t_with_df,
    # Added above
    exponentiate = FALSE,
    exp_label = NULL,
    note = list(
      model_sentences = coxme_note_sentences(fit),
      random_abbreviations = random_abbreviations
    )
  ) |>
    labels_formatted() |>
    set_text(text)
}

#' @details
#' For mixed-effects Cox models (`coxme::coxme`), *AIC* and *BIC* are from
#' the integrated partial likelihood, with the fixed effects and the
#' variance parameters counted as parameters, and *BIC* uses the number of
#' events as the sample size, as coxme does. The default metrics are `AIC`
#' and `BIC`. Nested models are compared with likelihood ratio tests of the
#' integrated partial likelihoods in [apa_performance_comparison()], the
#' first model against a model with only the random effects.
#' @export
#' @rdname apa_performance
apa_performance.coxme <- function(
  fit,
  metrics = c("AIC", "BIC"),
  column_formats = NULL,
  labels = NULL
) {
  local_call_labels(labels, column_formats, fit)
  check_model_class(fit, "apa_performance", "coxme")
  if (is.null(column_formats)) {
    column_formats <- the$column_formats
  }
  names(metrics) <- NULL
  if (any(metrics == "all")) {
    metrics <- c("AIC", "BIC")
  }
  d <- coxme_fit_statistics(fit)
  format_performance(d, metrics, column_formats) |>
    add_fit_text(fit, d, column_formats)
}

# Random effects and fit statistics of mixed-effects Cox models ----

#' Random-effect parameters of a coxme model, as for lme4 models
#'
#' parameters adds an empty residual row (Cox models have none), and names
#' nested clusters "outer/inner", which become "inner:outer" as in lme4.
#' @keywords internal
#' @noRd
coxme_random_parameters <- function(fit) {
  d_r <- muffle_coxme_nesting_warning(
    parameters::model_parameters(fit, effects = "random", ci = NULL)
  ) |>
    tibble::as_tibble()
  d_r <- d_r[d_r$Group != "Residual" & !is.na(d_r$Coefficient), , drop = FALSE]
  d_r$Group <- coxme_group_names(d_r$Group)
  d_r
}

#' Muffle the warnings of insight's model frame of nested coxme clusters
#'
#' insight (1.8.0) finds the data of a coxme model with model.frame() of its
#' whole formula, which evaluates a nested cluster such as `inst/sex` as a
#' division and warns "'/' not meaningful for factors" (once per call). The
#' data are not used for the table. Workaround listed in dev/priorities.md
#' ("Workarounds for easystats bugs"), with a test that fails once it is fixed.
#' @keywords internal
#' @noRd
muffle_coxme_nesting_warning <- function(expr) {
  withCallingHandlers(
    expr,
    warning = function(w) {
      if (grepl("not meaningful for factors", conditionMessage(w), fixed = TRUE)) {
        invokeRestart("muffleWarning")
      }
    }
  )
}

#' "inst/sexf" (sexf in inst) to "sexf:inst", as lme4 names nested clusters
#' @keywords internal
#' @noRd
coxme_group_names <- function(groups) {
  purrr::map_chr(groups, \(g) paste(rev(strsplit(g, "/", fixed = TRUE)[[1]]), collapse = ":"))
}

#' Number of clusters of each grouping factor of a coxme model, named as
#' lme4 names them
#' @keywords internal
#' @noRd
coxme_cluster_sizes <- function(fit) {
  sizes <- purrr::map_int(fit$frail, NROW)
  stats::setNames(sizes, coxme_group_names(names(fit$frail)))
}

#' Integrated partial log-likelihood of a coxme model, with its df (the
#' fixed effects and the variance parameters)
#'
#' `logLik()` of coxme models gives the penalized log-likelihood with the
#' effective df, which cannot compare models with different random effects.
#' @keywords internal
#' @noRd
coxme_loglik <- function(fit) {
  structure(unname(fit$loglik[["Integrated"]]), df = unname(fit$df[1]), class = "logLik")
}

#' AIC and BIC of a coxme model, from the integrated partial likelihood
#' (BIC with the number of events, as coxme does)
#' @keywords internal
#' @noRd
coxme_fit_statistics <- function(fit) {
  ll <- coxme_loglik(fit)
  k <- attr(ll, "df")
  events <- unname(fit$n[1])
  tibble::tibble(
    AIC = -2 * as.numeric(ll) + 2 * k,
    BIC = -2 * as.numeric(ll) + log(events) * k
  )
}

#' Likelihood ratio tests of each coxme model against the one before it,
#' from the integrated partial likelihoods (the first row is empty)
#' @keywords internal
#' @noRd
coxme_lr_tests <- function(models) {
  ll <- purrr::map(models, coxme_loglik)
  value <- purrr::map_dbl(ll, as.numeric)
  df <- purrr::map_dbl(ll, \(x) attr(x, "df"))
  chisq <- c(NA_real_, abs(2 * diff(value)))
  df_diff <- c(NA_real_, abs(diff(df)))
  not_nested <- !nested_with_previous(models)
  chisq[not_nested] <- NA_real_
  df_diff[not_nested] <- NA_real_
  tibble::tibble(
    df = df,
    df_diff = df_diff,
    Chi2 = chisq,
    p = stats::pchisq(chisq, df_diff, lower.tail = FALSE)
  )
}

#' A coxme model with only the random effects, fit to the same data
#' @keywords internal
#' @noRd
coxme_null_model <- function(fit) {
  rlang::check_installed("coxme", reason = "for mixed-effects Cox models.")
  # formula() of coxme models has no environment; their terms keep the one
  # the model was fit in
  env <- environment(fit$terms)
  f <- fit$formulaList$fixed
  response <- paste(deparse(f[[2]]), collapse = "")
  bars <- purrr::map_chr(fit$formulaList$random, \(b) paste(deparse(b), collapse = ""))
  cl <- fit$call
  cl$formula <- stats::as.formula(
    paste(response, "~", paste(bars, collapse = " + ")),
    env = env
  )
  eval(cl, env)
}

#' Note sentences for mixed-effects Cox models
#' @keywords internal
#' @noRd
coxme_note_sentences <- function(fit) {
  c(
    paste0(
      "Estimates are from a mixed-effects Cox proportional hazards model ",
      cite(c("coxRegressionModelsLifetables1972", "therneauCoxmeMixedEffects2024")),
      ", with normally distributed random effects on the log hazard."
    ),
    survival_n_sentence(fit)
  )
}
