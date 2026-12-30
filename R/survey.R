# Survey-weighted GLM parameter tables ----

#' @details
#' For survey-weighted generalized linear models (`survey::svyglm`),
#' coefficients are shown as for `glm` models, with exponentiated
#' coefficients for logit and log links. Standard errors are design-based:
#' Taylor series linearization estimates or, for designs with replicate
#' weights (`survey::svrepdesign()` or `survey::as.svrepdesign()`), replicate
#' estimates. Coefficients are tested with *t* tests on the design's degrees of
#' freedom. [apa_note()] names the link, describes the design (strata, primary
#' sampling units, stages, weights, and finite population correction) and how
#' the standard errors were estimated, and gives the number of observations
#' and the sum of their weights. Standardized coefficients are not available,
#' because standardizing with unweighted standard deviations would not fit a
#' weighted model. Lists of models are compared with design-based Wald *F*
#' tests of the terms each model adds to the previous one (from
#' `survey::regTermTest()`), because survey-weighted models have no
#' likelihood.
#' @references
#' Lumley, T. (2004). Analysis of complex survey samples. *Journal of
#' Statistical Software, 9*(8), 1--19. \doi{10.18637/jss.v009.i08}
#'
#' Lumley, T., & Scott, A. (2015). AIC and BIC for modeling with complex
#' survey data. *Journal of Survey Statistics and Methodology, 3*(1), 1--18.
#' \doi{10.1093/jssam/smu021}
#' @export
#' @rdname apa_parameters
#' @examples
#' # Survey-weighted regression
#' \donttest{
#' if (requireNamespace("survey", quietly = TRUE)) {
#'   data(api, package = "survey")
#'   design <- survey::svydesign(
#'     id = ~1,
#'     strata = ~stype,
#'     weights = ~pw,
#'     fpc = ~fpc,
#'     data = apistrat
#'   )
#'   survey::svyglm(api00 ~ ell + meals, design = design) |>
#'     apa_parameters()
#' }
#' }
apa_parameters.svyglm <- function(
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
  ...,
  labels = NULL
) {
  local_call_labels(labels, column_formats, fit)
  check_model_class(fit, "apa_parameters", "svyglm")
  rlang::check_installed("survey", reason = "for tables of survey-weighted models.")
  if (is.null(column_formats)) {
    column_formats <- the$column_formats
  }
  names(predictor_parameters) <- NULL
  if (wants_standardized(predictor_parameters)) {
    cli::cli_abort(c(
      "Standardized coefficients ({.val Std_Coefficient}) are not available for survey-weighted models.",
      i = "Standardizing with unweighted standard deviations would not fit a weighted model."
    ))
  }
  link <- stats::family(fit)$link
  if (is.null(exponentiate)) {
    exponentiate <- link %in% c("logit", "log")
  }

  d_b <- model_parameters(fit, ...) |>
    tibble::as_tibble() |>
    dplyr::mutate(Parameter = format_model_terms(fit, .data$Parameter))
  text <- list(kind = "coefficients", names = names(d_b$Parameter))

  if (exponentiate) {
    d_b <- add_exp_columns(d_b, predictor_parameters)
    column_formats <- label_exp_columns(column_formats, exp_coefficient_label(fit))
  }

  format_apa_parameters(
    d_b,
    predictor_parameters = predictor_parameters,
    starred = starred,
    bolded = bolded,
    column_formats = column_formats,
    t_with_df = t_with_df,
    note = list(model_sentences = svy_note_sentences(fit)),
    text = text
  )
}

# Survey-weighted ordinal regression tables ----

#' @details
#' For survey-weighted ordinal regression models (`survey::svyolr`, cumulative
#' link models such as proportional odds logistic regression), coefficients
#' and thresholds are shown as for `polr` models, with cumulative odds ratios
#' (*OR*) for a logit link and threshold rows that show only the estimate,
#' its standard error, and its confidence interval. The estimates and their
#' design-based standard errors come from `summary(fit)`, and coefficients
#' are tested with *t* tests on the design's degrees of freedom (the
#' `parameters` package does not compute these tests correctly for `svyolr`
#' models). [apa_note()] describes the design as for `svyglm` models.
#' [apa_anova()] tests each term, and lists of models are compared with
#' design-based Wald *F* tests of the added terms.
#' @export
#' @rdname apa_parameters
apa_parameters.svyolr <- function(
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
  thresholds = TRUE,
  ci = getOption("apa7.ci", .95),
  ...,
  labels = NULL
) {
  local_call_labels(labels, column_formats, fit)
  check_model_class(fit, "apa_parameters", "svyolr")
  rlang::check_installed("survey", reason = "for tables of survey-weighted models.")
  if (is.null(column_formats)) {
    column_formats <- the$column_formats
  }
  names(predictor_parameters) <- NULL
  if (wants_standardized(predictor_parameters)) {
    cli::cli_abort(c(
      "Standardized coefficients ({.val Std_Coefficient}) are not available for survey-weighted models.",
      i = "Standardizing with unweighted standard deviations would not fit a weighted model."
    ))
  }
  link <- svyolr_link(fit)
  if (is.null(exponentiate)) {
    exponentiate <- link == "logit"
  }

  co <- summary(fit)$coefficients
  df <- fit$df.residual
  crit <- stats::qt((1 + ci) / 2, df)
  is_threshold <- rownames(co) %in% names(fit$zeta)
  d_b <- tibble::tibble(
    # Named by the original names, for apa_text()
    Parameter = stats::setNames(pretty_parameter_names(fit, rownames(co)), rownames(co)),
    Coefficient = unname(co[, "Value"]),
    SE = unname(co[, "Std. Error"]),
    CI = ci,
    CI_low = unname(co[, "Value"] - crit * co[, "Std. Error"]),
    CI_high = unname(co[, "Value"] + crit * co[, "Std. Error"]),
    t = unname(co[, "t value"]),
    df_error = df,
    p = 2 * stats::pt(-abs(unname(co[, "t value"])), df)
  )

  if (exponentiate) {
    d_b <- add_exp_columns(d_b, predictor_parameters)
    exp_columns <- intersect(c("Exp_Coefficient", "Exp_CI_low", "Exp_CI_high"), colnames(d_b))
    d_b[is_threshold, exp_columns] <- NA
    if (link == "logit") {
      column_formats <- label_exp_columns(
        column_formats,
        c(header = "*OR*", latex = "$OR$", abbreviation = "cumulative odds ratio")
      )
    }
  }
  # Testing whether a threshold equals 0 is not meaningful
  d_b$t[is_threshold] <- NA
  d_b$p[is_threshold] <- NA
  d_b$df_error[is_threshold] <- NA

  # Predictors first, then thresholds
  d_b <- d_b[order(is_threshold), ]
  if (!thresholds) {
    d_b <- d_b[!sort(is_threshold), ]
  }

  format_apa_parameters(
    d_b,
    predictor_parameters = predictor_parameters,
    starred = starred,
    bolded = bolded,
    column_formats = column_formats,
    t_with_df = t_with_df,
    # The thresholds sentence follows the sentence that names the model
    note = list(model_sentences = append(
      svy_note_sentences(fit),
      if (thresholds && any(is_threshold)) threshold_sentence(link),
      after = 1
    )),
    text = list(kind = "coefficients")
  )
}

#' @details
#' For survey-weighted ordinal regression models (`survey::svyolr`), `R2` is
#' McFadden's pseudo-*R*^2^, computed from the weighted deviances of the
#' model and of a model with only the thresholds, refit to the same design.
#' These models have no likelihood, so there is no *AIC* or *BIC*.
#' @export
#' @rdname apa_performance
apa_performance.svyolr <- function(
  fit,
  metrics = "R2",
  column_formats = NULL,
  labels = NULL
) {
  local_call_labels(labels, column_formats, fit)
  check_model_class(fit, "apa_performance", "svyolr")
  rlang::check_installed("survey", reason = "for the fit of survey-weighted models.")
  if (is.null(column_formats)) {
    column_formats <- the$column_formats
  }
  names(metrics) <- NULL
  if (any(metrics == "all")) {
    metrics <- "R2"
  }
  d <- svy_performance(fit)
  format_performance(d, metrics, column_formats) |>
    add_fit_text(fit, d, column_formats)
}

# Survey-weighted GLM fit statistics ----

#' @details
#' For survey-weighted generalized linear models (`survey::svyglm`), `R2` is
#' the weighted *R*^2^ (1 minus the ratio of the residual to the null
#' deviance) for linear models and Nagelkerke's pseudo-*R*^2^ from
#' `survey::psrsq()` for binomial and Poisson models. `AIC` is the
#' design-based *AIC* of Lumley and Scott (2015), from `survey::AIC.svyglm()`.
#' Survey-weighted models have no likelihood, so there is no *BIC* or
#' likelihood-based *AICc*.
#' @references
#' Lumley, T., & Scott, A. (2015). AIC and BIC for modeling with complex
#' survey data. *Journal of Survey Statistics and Methodology, 3*(1), 1--18.
#' \doi{10.1093/jssam/smu021}
#' @export
#' @rdname apa_performance
apa_performance.svyglm <- function(
  fit,
  metrics = c("R2", "AIC"),
  column_formats = NULL,
  labels = NULL
) {
  local_call_labels(labels, column_formats, fit)
  check_model_class(fit, "apa_performance", "svyglm")
  rlang::check_installed("survey", reason = "for the fit of survey-weighted models.")
  if (is.null(column_formats)) {
    column_formats <- the$column_formats
  }
  names(metrics) <- NULL
  if (any(metrics == "all")) {
    metrics <- c("R2", "AIC")
  }
  d <- svy_performance(fit)
  format_performance(d, metrics, column_formats) |>
    add_fit_text(fit, d, column_formats)
}

# Design-based tests of each term ----

#' @details
#' For survey-weighted generalized linear models (`survey::svyglm`), each
#' term is tested with a design-based Wald *F* test, from [car::Anova()]
#' with `test.statistic = "F"`, which uses the design-based covariance
#' matrix of the coefficients and the design's degrees of freedom (the
#' same tests as `survey::regTermTest()`). Factors with several levels get
#' one test. Tests are Type II by default (each term adjusted for the terms
#' that do not contain it), or Type III with `type = 3`. The table shows each
#' term's degrees of freedom (*df*~effect~, *df*~error~), *F*, and *p*.
#' Sums of squares and effect sizes are not defined for weighted
#' design-based tests, so they are not shown. ANOVA tables from `anova()` or
#' `car::Anova()` of an `lm` fit to the same data would ignore the design.
#' @references
#' Lumley, T. (2004). Analysis of complex survey samples. *Journal of
#' Statistical Software, 9*(8), 1--19. \doi{10.18637/jss.v009.i08}
#' @export
#' @rdname apa_anova
#' @examples
#' # Design-based tests of each term of a survey-weighted regression
#' if (requireNamespace("survey", quietly = TRUE) &&
#'   requireNamespace("car", quietly = TRUE)) {
#'   data(api, package = "survey")
#'   design <- survey::svydesign(
#'     id = ~1,
#'     strata = ~stype,
#'     weights = ~pw,
#'     fpc = ~fpc,
#'     data = apistrat
#'   )
#'   survey::svyglm(api00 ~ ell + meals + stype, design = design) |>
#'     apa_anova()
#' }
apa_anova.svyglm <- function(
  fit,
  anova_parameters = mixed_anova_parameters,
  effect_size = NULL,
  partial = TRUE,
  generalized = FALSE,
  type = NULL,
  ci = getOption("apa7.ci", .95),
  residual_label = "Error",
  starred = NA,
  bolded = NA,
  column_formats = NULL,
  ...,
  labels = NULL
) {
  local_call_labels(labels, column_formats, fit)
  check_model_class(fit, "apa_anova", "svyglm")
  check_unknown_arguments(...names(), "apa_anova")
  df_residual <- fit$df.residual
  rlang::check_installed("survey", reason = "for tests of survey-weighted models.")
  rlang::check_installed("car", reason = "for design-based tests of each term.")
  if (!is.null(effect_size)) {
    cli::cli_abort(c(
      "Effect sizes are not available for survey-weighted models.",
      i = "Their design-based tests have no sums of squares to compute them from."
    ))
  }
  type <- if (is.null(type)) 2L else anova_ss_type(type)
  if (!type %in% c(2L, 3L)) {
    cli::cli_abort(c(
      "Survey-weighted models are tested with Type II or Type III tests.",
      i = "Use {.code type = 2} (default) or {.code type = 3}."
    ))
  }
  # survey's methods refit the model from its call, which names svyglm()
  # without the namespace
  if (is.call(fit$call) && identical(fit$call[[1]], quote(svyglm))) {
    fit$call[[1]] <- quote(survey::svyglm)
  }
  tab <- as.data.frame(car::Anova(fit, type = type, test.statistic = "F"))
  residual <- rownames(tab) == "Residuals"
  df_error <- if (any(residual)) tab$Df[residual][1] else df_residual
  tab <- tab[!residual & rownames(tab) != "(Intercept)", , drop = FALSE]
  # In the form of an lmerTest ANOVA table, for apa_anova_mixed()
  tab <- data.frame(
    `Sum Sq` = NA_real_,
    `Mean Sq` = NA_real_,
    NumDF = tab$Df,
    DenDF = df_error,
    `F value` = tab$F,
    `Pr(>F)` = tab[["Pr(>F)"]],
    row.names = rownames(tab),
    check.names = FALSE
  )
  apa_anova_mixed(
    tab,
    anova_parameters = anova_parameters,
    effect_size = NULL,
    partial = partial,
    generalized = generalized,
    ci = ci,
    starred = starred,
    bolded = bolded,
    column_formats = column_formats,
    mixed = FALSE,
    model_sentences = svy_anova_sentences(fit, type)
  )
}

#' @export
#' @rdname apa_anova
apa_anova.svyolr <- apa_anova.svyglm

# Survey-weighted Cox model tables ----

#' @details
#' For survey-weighted Cox proportional hazards models (`survey::svycoxph`),
#' coefficients are shown as for `coxph` models: log hazard ratios with
#' their exponentiated values, hazard ratios (*HR*), tested with *z* tests
#' (as `summary()` of the model tests them). Standard errors are
#' design-based, as for `svyglm` models, and [apa_note()] describes the
#' design and gives the number of cases, the sum of their weights, and the
#' number of events. Lists of models are compared by the concordance and
#' design-based Wald *F* tests of the added terms (from
#' `survey::regTermTest()`).
#' @export
#' @rdname apa_parameters
#' @examples
#' # Survey-weighted Cox model
#' \donttest{
#' if (requireNamespace("survey", quietly = TRUE) &&
#'     requireNamespace("survival", quietly = TRUE)) {
#'   # Patients of a clinical trial, weighted by their probability of having
#'   # been randomized (from the survey::svycoxph() examples)
#'   d <- survival::pbc
#'   d$randomized <- !is.na(d$trt) & d$trt > 0
#'   d$prob <- fitted(glm(randomized ~ age * edema, data = d, family = binomial))
#'   design <- survey::svydesign(
#'     id = ~1,
#'     prob = ~prob,
#'     strata = ~edema,
#'     data = subset(d, randomized)
#'   )
#'   survey::svycoxph(
#'     survival::Surv(time, status > 0) ~ bili + protime + albumin,
#'     design = design
#'   ) |>
#'     apa_parameters()
#' }
#' }
apa_parameters.svycoxph <- function(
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
  ...,
  labels = NULL
) {
  local_call_labels(labels, column_formats, fit)
  check_model_class(fit, "apa_parameters", "svycoxph")
  rlang::check_installed("survey", reason = "for tables of survey-weighted models.")
  if (is.null(column_formats)) {
    column_formats <- the$column_formats
  }
  names(predictor_parameters) <- NULL
  if (wants_standardized(predictor_parameters)) {
    cli::cli_abort(c(
      "Standardized coefficients ({.val Std_Coefficient}) are not available for survey-weighted models.",
      i = "Standardizing with unweighted standard deviations would not fit a weighted model."
    ))
  }

  d_b <- model_parameters(fit, ...) |>
    tibble::as_tibble()
  text <- list(kind = "coefficients", names = d_b$Parameter)
  d_b$Parameter <- pretty_parameter_names(fit, d_b$Parameter)
  if (isTRUE(exponentiate)) {
    d_b <- add_exp_columns(d_b, predictor_parameters)
    column_formats <- label_exp_columns(
      column_formats,
      c(header = "*HR*", latex = "$HR$", abbreviation = "hazard ratio")
    )
  }
  # z tests have infinite df, which should not be displayed
  if ("df_error" %in% colnames(d_b) && all(is.infinite(d_b$df_error))) {
    d_b$df_error <- NULL
  }

  format_apa_parameters(
    d_b,
    predictor_parameters = predictor_parameters,
    starred = starred,
    bolded = bolded,
    column_formats = column_formats,
    t_with_df = t_with_df,
    note = list(model_sentences = svy_note_sentences(fit)),
    text = text
  )
}

#' @details
#' For survey-weighted Cox models (`survey::svycoxph`), `Concordance` is the
#' weighted concordance index (Harrell's *C*). These models have no
#' likelihood, so there is no *AIC*, *BIC*, or likelihood-based *R*^2^.
#' @export
#' @rdname apa_performance
apa_performance.svycoxph <- function(
  fit,
  metrics = "Concordance",
  column_formats = NULL,
  labels = NULL
) {
  local_call_labels(labels, column_formats, fit)
  check_model_class(fit, "apa_performance", "svycoxph")
  rlang::check_installed("survey", reason = "for the fit of survey-weighted models.")
  if (is.null(column_formats)) {
    column_formats <- the$column_formats
  }
  names(metrics) <- NULL
  if (any(metrics == "all")) {
    metrics <- "Concordance"
  }
  d <- svy_performance(fit)
  format_performance(d, metrics, column_formats) |>
    add_fit_text(fit, d, column_formats)
}

# Fit statistics and Wald tests of lists of survey models ----

#' R2 (or Nagelkerke's pseudo-R2) and design-based AIC of a survey-weighted
#' GLM
#' @keywords internal
#' @noRd
svy_performance <- function(fit) {
  if (inherits(fit, "svycoxph")) {
    return(tibble::tibble(Concordance = unname(fit$concordance[["concordance"]])))
  }
  if (inherits(fit, "svyolr")) {
    return(tibble::tibble(R2_McFadden = svyolr_r2(fit)))
  }
  # survey's AIC() refits the model from its call, which names svyglm()
  # without the namespace (survey may be loaded but not attached)
  if (is.call(fit$call) && identical(fit$call[[1]], quote(svyglm))) {
    fit$call[[1]] <- quote(survey::svyglm)
  }
  aic <- tryCatch(
    unname(suppressWarnings(stats::AIC(fit))[["AIC"]]),
    error = function(e) NA_real_
  )
  family <- stats::family(fit)$family
  if (family == "gaussian") {
    return(tibble::tibble(R2 = 1 - fit$deviance / fit$null.deviance, AIC = aic))
  }
  r2 <- tryCatch(
    # psrsq() warns that the model was not fit by maximum likelihood
    unname(suppressWarnings(survey::psrsq(fit, method = "Nagelkerke"))),
    error = function(e) NA_real_
  )
  tibble::tibble(R2_Nagelkerke = as.numeric(r2), AIC = aic)
}

#' Design-based Wald F tests of the terms each survey-weighted model adds to
#' the previous one (the first row is empty), from survey::regTermTest()
#' @keywords internal
#' @noRd
svy_wald_tests <- function(models) {
  term_labels <- function(m) attr(stats::terms(m), "term.labels")
  rows <- purrr::map(seq_along(models), \(i) {
    empty <- tibble::tibble(F = NA_real_, df_diff = NA_real_, df = NA_real_, p = NA_real_)
    if (i == 1) {
      return(empty)
    }
    added <- setdiff(term_labels(models[[i]]), term_labels(models[[i - 1]]))
    nested <- all(term_labels(models[[i - 1]]) %in% term_labels(models[[i]]))
    if (length(added) == 0 || !nested) {
      return(empty)
    }
    test <- survey::regTermTest(models[[i]], stats::reformulate(added), method = "Wald")
    tibble::tibble(
      F = as.numeric(test$Ftest),
      df_diff = as.numeric(test$df),
      df = as.numeric(test$ddf),
      p = as.numeric(test$p)
    )
  })
  dplyr::bind_rows(rows)
}

# Links, R2, and sample sizes of survey models ----

#' The link of a svyolr model, named as for polr models
#' @keywords internal
#' @noRd
svyolr_link <- function(fit) {
  if (identical(fit$method, "logistic")) "logit" else fit$method
}

#' McFadden's pseudo-R2 of a svyolr model, from its weighted deviance and
#' that of a model with only the thresholds, refit to the same design
#' @keywords internal
#' @noRd
svyolr_r2 <- function(fit) {
  null_formula <- stats::update(stats::formula(fit$terms), . ~ 1)
  null_fit <- tryCatch(
    suppressWarnings(survey::svyolr(null_formula, design = fit$survey.design, method = fit$method)),
    error = function(e) NULL
  )
  if (is.null(null_fit)) {
    return(NA_real_)
  }
  1 - fit$deviance / null_fit$deviance
}

#' The number of observations of a survey model (svyolr stores the sum of
#' the weights as its n)
#' @keywords internal
#' @noRd
svy_nobs <- function(fit) {
  # Cox models: nobs() is the number of events
  if (inherits(fit, "svycoxph")) {
    return(fit$n)
  }
  if (inherits(fit, "svyolr")) {
    return(NROW(fit$fitted.values))
  }
  stats::nobs(fit)
}

#' Whether every survey-weighted GLM in a list is Gaussian with an identity
#' link (the models whose R2 is a proportion of variance)
#' @keywords internal
#' @noRd
svy_gaussian <- function(models) {
  all(purrr::map_lgl(models, \(m) {
    family <- stats::family(m)
    family$family == "gaussian" && family$link == "identity"
  }))
}

# Note sentences ----

#' Note sentences of a survey-weighted GLM
#' @keywords internal
#' @noRd
svy_note_sentences <- function(fit) {
  model <- svy_model_text(fit)
  design <- fit$survey.design
  c(
    paste0(
      "Estimates are from ",
      model,
      ", fit with the survey package ",
      cite("lumleyAnalysisComplexSurvey2004"),
      "."
    ),
    svy_design_sentence(design),
    if (inherits(fit, "svycoxph")) {
      paste0(svy_se_text(design), ".")
    } else {
      paste0(svy_se_text(design), ", and *t* tests use the design's degrees of freedom.")
    },
    svy_n_sentence(fit, design)
  )
}

#' Note sentences of the design-based tests of each term of a
#' survey-weighted GLM
#' @param type 2 or 3
#' @keywords internal
#' @noRd
svy_anova_sentences <- function(fit, type) {
  model <- svy_model_text(fit)
  design <- fit$survey.design
  c(
    paste0(
      "*F* tests are design-based Wald tests of each term (Type ",
      c("I", "II", "III")[type],
      ") of ",
      model,
      ", fit with the survey package ",
      cite("lumleyAnalysisComplexSurvey2004"),
      "."
    ),
    type3_contrasts_sentence(fit, type),
    svy_design_sentence(design),
    paste0(
      "The tests use the ",
      if (inherits(design, "svyrep.design")) {
        sub("^Standard errors are from ", "covariances of the coefficients from ", svy_se_text(design))
      } else {
        "design-based (Taylor series linearization) covariances of the coefficients"
      },
      " and the design's degrees of freedom."
    ),
    svy_n_sentence(fit, design)
  )
}

#' The kind of survey model, as a noun phrase ("a survey-weighted linear
#' regression")
#' @keywords internal
#' @noRd
svy_model_text <- function(fit) {
  if (inherits(fit, "svycoxph")) {
    return(paste0(
      "a survey-weighted Cox proportional hazards model ",
      cite("coxRegressionModelsLifetables1972")
    ))
  }
  if (inherits(fit, "svyolr")) {
    link <- svyolr_link(fit)
    if (link == "logit") {
      return("a survey-weighted ordinal (proportional odds) logistic regression")
    }
    return(paste0("a survey-weighted ordinal regression with a ", link_name(link), " link"))
  }
  fam <- stats::family(fit)
  if (fam$family == "gaussian" && fam$link == "identity") {
    return("a survey-weighted linear regression")
  }
  paste0(
    "a survey-weighted generalized linear model with a ",
    fam$family,
    " family and a ",
    link_name(fam$link),
    " link"
  )
}

#' The survey design as a sentence (strata, primary sampling units, stages,
#' weights, and finite population correction), or NULL for designs with
#' replicate weights, whose structure is in the replicates
#' @keywords internal
#' @noRd
svy_design_sentence <- function(design) {
  if (!inherits(design, "survey.design2")) {
    return(NULL)
  }
  n <- NROW(design$cluster)
  strata <- if (isTRUE(design$has.strata)) design$strata[, 1] else rep(1, n)
  n_strata <- length(unique(strata))
  psu <- design$cluster[, 1]
  n_psu <- length(unique(paste(strata, psu)))
  stages <- NCOL(design$cluster)
  weighted <- length(unique(signif(design$prob, 8))) > 1 ||
    !is.null(design$call$weights) ||
    !is.null(design$call$probs)
  big <- function(x) format(x, big.mark = ",", trim = TRUE)
  parts <- c(
    if (isTRUE(design$has.strata)) {
      paste0(big(n_strata), if (n_strata == 1) " stratum" else " strata")
    },
    if (n_psu == n) {
      "independently sampled units"
    } else {
      paste0(
        big(n_psu),
        " primary sampling units (clusters)",
        if (stages > 1) paste0(" in ", stages, " stages")
      )
    },
    if (weighted) "sampling weights" else "equal sampling probabilities",
    if (!is.null(design$fpc$popsize)) "a finite population correction"
  )
  paste0("The survey design had ", and_list(parts), ".")
}

#' How the standard errors were estimated, as the start of a sentence
#' @keywords internal
#' @noRd
svy_se_text <- function(design) {
  if (inherits(design, "svyrep.design")) {
    type <- switch(
      as.character(design$type),
      JK1 = "jackknife (JK1)",
      JKn = "stratified jackknife (JKn)",
      JK2 = "paired jackknife (JK2)",
      BRR = "balanced repeated replication",
      Fay = "Fay's balanced repeated replication",
      bootstrap = "bootstrap",
      subbootstrap = "subsample bootstrap",
      mrbbootstrap = "multistage rescaled bootstrap",
      `successive-difference` = "successive difference",
      ACS = "successive difference",
      as.character(design$type)
    )
    return(paste0(
      "Standard errors are from ",
      format(NCOL(design$repweights), big.mark = ","),
      " ",
      type,
      " replicate weights"
    ))
  }
  if (inherits(design, "survey.design2")) {
    return("Standard errors are design-based (Taylor series linearization) estimates")
  }
  "Standard errors are design-based estimates"
}

#' The number of observations and the sum of their weights
#' @keywords internal
#' @noRd
svy_n_sentence <- function(fit, design) {
  n <- svy_nobs(fit)
  w <- tryCatch(
    if (inherits(design, "svyrep.design")) {
      stats::weights(design, "sampling")
    } else {
      stats::weights(design)
    },
    error = function(e) NULL
  )
  # Cox models also give the number of events
  events <- if (inherits(fit, "svycoxph")) events_text(fit$nevent) else ""
  if (length(w) != n) {
    return(n_sentence(n, events))
  }
  n_sentence(
    n,
    paste0(" (sum of weights = ", format(round(sum(w)), big.mark = ",", trim = TRUE), ")", events)
  )
}
