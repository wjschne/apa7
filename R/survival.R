# Cox proportional hazards tables ----

#' @details
#' For Cox proportional hazards models (`survival::coxph`), coefficients are
#' log hazard ratios, tested with Wald *z* tests, and their exponentiated
#' values (shown by default) are hazard ratios, labeled *HR*. A hazard ratio
#' above 1 means that the event happens sooner (at a higher rate) as the
#' predictor increases. The model has no intercept. [apa_note()] names the
#' model and gives the number of cases and of events.
#' @references
#' Cox, D. R. (1972). Regression models and life-tables. *Journal of the Royal
#' Statistical Society: Series B (Methodological), 34*(2), 187--202.
#' \doi{10.1111/j.2517-6161.1972.tb00899.x}
#'
#' Harrell, F. E., Califf, R. M., Pryor, D. B., Lee, K. L., & Rosati, R. A.
#' (1982). Evaluating the yield of medical tests. *JAMA, 247*(18),
#' 2543--2546. \doi{10.1001/jama.1982.03320430047030}
#' @export
#' @rdname apa_parameters
#' @examples
#' \donttest{
#' if (requireNamespace("survival", quietly = TRUE) &&
#'     requireNamespace("carData", quietly = TRUE)) {
#'   # Time to rearrest after release from prison
#'   survival::coxph(
#'     survival::Surv(week, arrest) ~ fin + age + prio,
#'     data = carData::Rossi
#'   ) |>
#'     apa_parameters()
#' }
#' }
apa_parameters.coxph <- function(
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
  check_model_class(fit, "apa_parameters", "coxph")
  d_b <- cox_coefficients(fit, ...)
  text <- list(kind = "coefficients", names = d_b$Parameter)
  if (length(stats::coef(fit)) > 0) {
    d_b$Parameter <- pretty_parameter_names(fit, d_b$Parameter)
  }
  cox_parameters_table(
    d_b,
    predictor_parameters = predictor_parameters,
    starred = starred,
    bolded = bolded,
    column_formats = column_formats,
    t_with_df = t_with_df,
    exponentiate = exponentiate,
    exp_label = c(header = "*HR*", latex = "$HR$", abbreviation = "hazard ratio"),
    note = list(
      vcov = used_vcov_sentence(fit, ...),
      model_sentences = cox_note_sentences(fit)
    ),
    text = text
  )
}

#' Coefficients of a Cox model
#'
#' A Cox model without predictors has no constant either, so its table has one
#' row that says so (`no_predictors_label`).
#' @keywords internal
#' @noRd
cox_coefficients <- function(fit, ...) {
  if (length(stats::coef(fit)) > 0) {
    return(tibble::as_tibble(parameters::model_parameters(fit, ...)))
  }
  tibble::tibble(
    Parameter = no_predictors_label,
    Coefficient = NA_real_, SE = NA_real_,
    CI = 0.95, CI_low = NA_real_, CI_high = NA_real_,
    z = NA_real_, df_error = Inf, p = NA_real_
  )
}

#' The row of a model that has no coefficients
#' @keywords internal
#' @noRd
no_predictors_label <- "No predictors"

# Conditional logistic regression tables ----

#' @details
#' Conditional logistic regressions (`survival::clogit`), which compare cases
#' with the controls matched to them, get the table of Cox models, but their
#' exponentiated coefficients are odds ratios, labeled *OR*. [apa_note()]
#' names the variable that defines the matched sets and gives the numbers of
#' observations, matched sets, and cases. Fit and comparisons are as for Cox
#' models, from the conditional likelihood.
#' @export
#' @rdname apa_parameters
#' @examples
#' # Conditional logistic regression: infertility after spontaneous and
#' # induced abortions, in cases matched to controls
#' \donttest{
#' if (requireNamespace("survival", quietly = TRUE)) {
#'   # clogit() needs survival attached
#'   library(survival)
#'   clogit(case ~ spontaneous + induced + strata(stratum), data = infert) |>
#'     apa_parameters()
#' }
#' }
apa_parameters.clogit <- function(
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
  check_model_class(fit, "apa_parameters", "clogit")
  d_b <- cox_coefficients(fit, ...)
  text <- list(kind = "coefficients", names = d_b$Parameter)
  if (length(stats::coef(fit)) > 0) {
    d_b$Parameter <- pretty_parameter_names(fit, d_b$Parameter)
  }
  cox_parameters_table(
    d_b,
    predictor_parameters = predictor_parameters,
    starred = starred,
    bolded = bolded,
    column_formats = column_formats,
    t_with_df = t_with_df,
    exponentiate = exponentiate,
    exp_label = c(header = "*OR*", latex = "$OR$", abbreviation = "odds ratio"),
    note = list(
      vcov = used_vcov_sentence(fit, ...),
      model_sentences = clogit_note_sentences(fit)
    ),
    text = text
  )
}

# Penalized Cox model tables ----

#' @details
#' Penalized Cox models (`coxph.penal`, from Cox models with `frailty()` or
#' `ridge()` terms) show the coefficients with survival's penalized standard
#' errors and Wald *z* tests. A frailty (random effect) has no coefficient,
#' so [apa_note()] gives its distribution, its estimated variance, and its
#' Wald test, with survival's approximate degrees of freedom. Predictors in
#' a `ridge()` term are named by their variables, and the note gives the
#' penalty. Models with `pspline()` terms give an error. For mixed-effects
#' Cox models, `coxme::coxme()` is the more common choice.
#' @export
#' @rdname apa_parameters
apa_parameters.coxph.penal <- function(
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
  ci = .95,
  ...,
  labels = NULL
) {
  local_call_labels(labels, column_formats, fit)
  check_model_class(fit, "apa_parameters", "coxph.penal")
  rlang::check_installed("survival", reason = "for penalized Cox models.")
  terms <- cox_penalized_terms(fit)
  if (any(terms$kind == "pspline")) {
    cli::cli_abort(c(
      "Cox models with {.fn pspline} terms are not supported yet.",
      i = "Their linear and nonlinear parts are tested separately, which needs a table of its own. {.code summary(fit)} shows them."
    ))
  }
  co <- summary(fit)$coefficients
  co <- co[!is.na(co[, "coef"]), , drop = FALSE]
  raw <- rownames(co)
  est <- unname(co[, "coef"])
  se <- unname(co[, "se(coef)"])
  half <- stats::qnorm(1 - (1 - ci) / 2) * se
  names_shown <- pretty_parameter_names(fit, raw)
  # Ridge terms are named by their variables (e.g., "ridge(age)" by "age")
  ridge <- grepl("^ridge[(]", raw)
  names_shown[ridge] <- sub("^ridge[(](.*)[)]$", "\\1", raw[ridge])
  d_b <- tibble::tibble(
    Parameter = names_shown,
    Coefficient = est,
    SE = se,
    CI = ci,
    CI_low = est - half,
    CI_high = est + half,
    z = est / se,
    p = unname(co[, "p"])
  )
  cox_parameters_table(
    d_b,
    predictor_parameters = predictor_parameters,
    starred = starred,
    bolded = bolded,
    column_formats = column_formats,
    t_with_df = t_with_df,
    exponentiate = exponentiate,
    exp_label = c(header = "*HR*", latex = "$HR$", abbreviation = "hazard ratio"),
    note = list(model_sentences = cox_penal_note_sentences(fit, terms)),
    text = list(kind = "coefficients", names = raw)
  )
}

#' @details
#' For Cox proportional hazards models (`survival::coxph`), `R2` is
#' Nagelkerke's pseudo-*R*^2^ and `Concordance` is the concordance index
#' (Harrell's *C*): the proportion of pairs of cases in which the case with
#' the higher predicted risk had the event sooner. The default metrics are
#' `R2`, `Concordance`, and `AIC`. `BIC` and `AICc` use the number of events
#' as the sample size, as [stats::BIC()] does. Nested models are compared with
#' likelihood ratio tests in [apa_performance_comparison()].
#' @export
#' @rdname apa_performance
apa_performance.coxph <- function(
  fit,
  metrics = c("R2", "Concordance", "AIC"),
  column_formats = NULL,
  labels = NULL
) {
  local_call_labels(labels, column_formats, fit)
  check_model_class(fit, "apa_performance", "coxph")
  if (is.null(column_formats)) {
    column_formats <- the$column_formats
  }
  names(metrics) <- NULL
  if (any(metrics == "all")) {
    metrics <- c("R2", "Concordance", "AIC", "AICc", "BIC")
  }
  # performance's residual-based metrics (e.g., RMSE) do not apply
  d <- muffle_backtick_warning(
    performance::model_performance(fit, metrics = c("AIC", "AICc", "BIC", "R2"))
  ) |>
    tibble::as_tibble() |>
    correct_criteria(list(fit))
  d$Concordance <- unname(fit$concordance[["concordance"]])
  format_performance(d, metrics, column_formats) |>
    add_fit_text(fit, d, column_formats)
}

# Parametric survival model tables ----

#' @details
#' For parametric survival models (`survival::survreg`), which are
#' accelerated failure time models for distributions of log time (e.g., the
#' default Weibull, exponential, log-normal, and log-logistic), coefficients
#' are changes in log survival time, tested with Wald *z* tests, and their
#' exponentiated values (shown by default) are time ratios, labeled *TR*. A
#' time ratio above 1 means that the event happens later as the predictor
#' increases, the opposite of a hazard ratio above 1. The constant and the
#' log of the scale parameter, `Log(scale)`, are not exponentiated. The scale
#' is tested only for Weibull models, where a scale of 1 is the exponential
#' model. [apa_note()] names the distribution and gives the number of cases
#' and of events.
#' @references
#' Wei, L. J. (1992). The accelerated failure time model: A useful
#' alternative to the Cox regression model in survival analysis. *Statistics
#' in Medicine, 11*(14--15), 1871--1879. \doi{10.1002/sim.4780111409}
#' @export
#' @rdname apa_parameters
apa_parameters.survreg <- function(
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
  exponentiate = NULL,
  ...,
  labels = NULL
) {
  local_call_labels(labels, column_formats, fit)
  check_model_class(fit, "apa_parameters", "survreg")
  survreg_parameters_table(
    fit,
    predictor_parameters = predictor_parameters,
    starred = starred,
    bolded = bolded,
    column_formats = column_formats,
    t_with_df = t_with_df,
    exponentiate = exponentiate,
    ...
  )
}

#' @details
#' Parametric survival models fit with `rms::psm()` get the table of
#' `survival::survreg` models, from the same estimates.
#' @export
#' @rdname apa_parameters
apa_parameters.psm <- function(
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
  exponentiate = NULL,
  ...,
  labels = NULL
) {
  local_call_labels(labels, column_formats, fit)
  check_model_class(fit, "apa_parameters", "psm")
  survreg_parameters_table(
    psm_as_survreg(fit),
    predictor_parameters = predictor_parameters,
    starred = starred,
    bolded = bolded,
    column_formats = column_formats,
    t_with_df = t_with_df,
    exponentiate = exponentiate,
    ...
  )
}

#' @details
#' For parametric survival models (`survival::survreg`), `R2` is
#' Nagelkerke's pseudo-*R*^2^ and `Concordance` is the concordance index
#' (Harrell's *C*), as for Cox models, which is left out for left- or
#' interval-censored outcomes. The default metrics are `R2`, `Concordance`,
#' and `AIC`, and nested models are compared with likelihood ratio tests in
#' [apa_performance_comparison()].
#' @export
#' @rdname apa_performance
apa_performance.survreg <- function(
  fit,
  metrics = c("R2", "Concordance", "AIC"),
  column_formats = NULL,
  labels = NULL
) {
  local_call_labels(labels, column_formats, fit)
  check_model_class(fit, "apa_performance", "survreg")
  if (is.null(column_formats)) {
    column_formats <- the$column_formats
  }
  names(metrics) <- NULL
  if (any(metrics == "all")) {
    metrics <- c("R2", "Concordance", "AIC", "AICc", "BIC")
  }
  d <- muffle_backtick_warning(
    performance::model_performance(fit, metrics = c("AIC", "AICc", "BIC", "R2"))
  ) |>
    tibble::as_tibble()
  concordance <- survival_concordance(fit)
  if (is.na(concordance)) {
    metrics <- setdiff(metrics, "Concordance")
  } else {
    d$Concordance <- concordance
  }
  format_performance(d, metrics, column_formats) |>
    add_fit_text(fit, d, column_formats)
}

#' Concordance index of a Cox or parametric survival model
#' @returns `NA` for models of left- or interval-censored outcomes (e.g., Tobit
#'   models), for which `survival::concordance()` gives an error
#' @keywords internal
#' @noRd
survival_concordance <- function(fit, call = rlang::caller_env()) {
  rlang::check_installed("survival", reason = "for the concordance of survival models.", call = call)
  outcome <- if (inherits(fit, "survreg")) stats::model.response(stats::model.frame(fit))
  if (isTRUE(attr(outcome, "type") %in% c("left", "interval"))) {
    return(NA_real_)
  }
  unname(survival::concordance(fit)$concordance)
}

# Cox model note sentences ----

#' Note sentences for Cox models
#' @keywords internal
#' @noRd
cox_note_sentences <- function(fit) {
  c(
    paste0(
      "Estimates are from a Cox proportional hazards model ",
      cite("coxRegressionModelsLifetables1972"),
      "."
    ),
    survival_n_sentence(fit)
  )
}

#' The N sentence of a survival model: cases and events (for conditional
#' logistic regressions, observations and cases)
#' @keywords internal
#' @noRd
survival_n_sentence <- function(fit) {
  # coxme stores the events and then the cases
  if (inherits(fit, "coxme")) {
    clusters <- coxme_cluster_sizes(fit)
    labels <- purrr::map_chr(names(clusters), \(g) cluster_label(g, the$variable_name_formatter))
    return(n_sentence(
      fit$n[[2]],
      paste0(
        events_text(fit$n[[1]]),
        " (",
        paste0(labels, ": ", format(clusters, big.mark = ",", trim = TRUE), " clusters", collapse = "; "),
        ")"
      )
    ))
  }
  if (inherits(fit, "clogit")) {
    return(n_sentence(fit$n, events_text(fit$nevent, "case")))
  }
  if (inherits(fit, "coxph")) {
    return(n_sentence(fit$n, events_text(fit$nevent)))
  }
  y <- fit$y
  # The last column of a Surv object is the event indicator
  n_sentence(nrow(y), events_text(sum(y[, ncol(y)] == 1)))
}

#' ", with 165 events" (or "1 event") for the sample-size sentence
#' @keywords internal
#' @noRd
events_text <- function(events, unit = "event") {
  paste0(", with ", format(events, big.mark = ","), " ", unit, if (events != 1) "s")
}

# Parametric survival model note sentences ----

#' Does a survreg model's distribution model log time?
#' @keywords internal
#' @noRd
survreg_log_time <- function(fit) {
  rlang::check_installed("survival", reason = "for parametric survival models.")
  dist <- survival::survreg.distributions[[fit$dist]]
  !is.null(dist) && !is.null(dist$trans)
}

#' Note sentences for parametric survival models
#' @keywords internal
#' @noRd
survreg_note_sentences <- function(fit) {
  dist_names <- c(
    weibull = "Weibull",
    exponential = "exponential",
    lognormal = "log-normal",
    loglogistic = "log-logistic",
    gaussian = "normal",
    logistic = "logistic",
    rayleigh = "Rayleigh",
    t = "*t*"
  )
  dist <- if (fit$dist %in% names(dist_names)) dist_names[[fit$dist]] else fit$dist
  article <- if (grepl("^[aeiou]", dist)) "an" else "a"
  log_time <- survreg_log_time(fit)
  c(
    paste0(
      "Estimates are from ",
      if (log_time) "an accelerated failure time model " else "a parametric survival model ",
      cite("weiAcceleratedFailureTime1992"),
      " with ",
      article,
      " ",
      dist,
      " distribution."
    ),
    if (log_time) "Coefficients are changes in log survival time.",
    if (identical(fit$dist, "weibull")) "The test of Log(scale) is a test of the exponential model (scale = 1).",
    survival_n_sentence(fit)
  )
}

# Parameters of Cox models ----

#' The table of a Cox model (also clogit and coxph.penal) from its parameters
#' @param d_b tibble of parameters, with names already made pretty
#' @param exp_label header, LaTeX header, and abbreviation of the
#'   exponentiated coefficients (e.g., *HR* or *OR*)
#' @keywords internal
#' @noRd
cox_parameters_table <- function(
  d_b,
  predictor_parameters,
  starred,
  bolded,
  column_formats,
  t_with_df,
  exponentiate,
  exp_label,
  note,
  text = NULL
) {
  if (is.null(column_formats)) {
    column_formats <- the$column_formats
  }
  names(predictor_parameters) <- NULL
  if (isTRUE(exponentiate)) {
    d_b <- add_exp_columns(d_b, predictor_parameters)
    column_formats <- label_exp_columns(column_formats, exp_label)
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
    note = note,
    text = text
  )
}

#' The penalized terms of a coxph.penal model
#' @returns tibble with `label` (e.g., "frailty(inst)"), `kind` ("frailty",
#'   "ridge", "pspline", or "other"), `variables`, and `theta` (the variance
#'   of a frailty, or the penalty of a ridge term)
#' @keywords internal
#' @noRd
cox_penalized_terms <- function(fit) {
  pterms <- fit$pterms
  labels <- names(pterms)[pterms > 0]
  if (length(labels) == 0) {
    return(tibble::tibble(label = character(0), kind = character(0), variables = list(), theta = numeric(0)))
  }
  history <- fit$history
  theta <- purrr::map_dbl(seq_along(labels), \(i) {
    h <- if (length(history) >= i) history[[i]] else NULL
    if (!is.null(h$history)) {
      h$history[nrow(h$history), 1]
    } else if (is.numeric(h$theta)) {
      h$theta[1]
    } else {
      NA_real_
    }
  })
  kind <- dplyr::case_when(
    grepl("^frailty", labels) ~ "frailty",
    grepl("^ridge[(]", labels) ~ "ridge",
    grepl("^pspline[(]", labels) ~ "pspline",
    .default = "other"
  )
  variables <- purrr::map(labels, \(l) all.vars(str2lang(l)))
  tibble::tibble(label = labels, kind = kind, variables = variables, theta = theta)
}

#' A psm model (rms) as a survreg model: rms marks a fit that did not fail
#' with `fail = FALSE`, where survival's summary() expects NULL
#' @keywords internal
#' @noRd
psm_as_survreg <- function(fit) {
  fit$fail <- NULL
  class(fit) <- "survreg"
  fit
}

# Note sentences of conditional logistic and penalized Cox models ----

#' Note sentences of a conditional logistic regression: the matched sets and
#' N with the number of cases
#' @keywords internal
#' @noRd
clogit_note_sentences <- function(fit) {
  strata <- tryCatch(
    {
      tt <- stats::terms(fit)
      at <- attr(tt, "specials")$strata
      labels <- rownames(attr(tt, "factors"))[at]
      list(
        variables = unique(unlist(lapply(labels, \(l) all.vars(str2lang(l))))),
        n = nrow(unique(stats::model.frame(fit)[labels]))
      )
    },
    error = function(e) NULL
  )
  sets <- if (!is.null(strata) && length(strata$variables) > 0) {
    paste0(
      " of cases and controls matched within levels of ",
      and_list(display_names(strata$variables, active_labels())),
      " (", format(strata$n, big.mark = ",", trim = TRUE), " matched sets)"
    )
  } else {
    " of cases and matched controls"
  }
  method <- switch(
    fit$method %||% "exact",
    exact = NULL,
    efron = "The conditional likelihood is approximated with Efron's method.",
    "The conditional likelihood is approximated with Breslow's method."
  )
  c(
    paste0("Estimates are from a conditional logistic regression", sets, "."),
    method,
    survival_n_sentence(fit)
  )
}

#' Note sentences of a penalized Cox model: the model, its frailties (with
#' their variances and Wald tests) and ridge penalties, and N
#' @param terms output of cox_penalized_terms()
#' @keywords internal
#' @noRd
cox_penal_note_sentences <- function(fit, terms) {
  co <- summary(fit)$coefficients
  labels <- active_labels()
  frailty <- purrr::map_chr(which(terms$kind == "frailty"), \(i) {
    label <- terms$label[i]
    dist <- if (grepl("gaussian", label)) {
      "normal"
    } else if (grepl("frailty[.]t|\"t\"", label)) {
      "*t*"
    } else {
      "gamma"
    }
    test <- if (label %in% rownames(co)) {
      paste0(
        "; Wald *&chi;*^2^(",
        sub("^< ", "<", small_number(co[label, "DF"])),
        ")",
        equals_small(co[label, "Chisq"]),
        ", *p* = ",
        sub("^<", "< ", apa_p(co[label, "p"]))
      )
    } else {
      ""
    }
    paste0(
      "The model includes a ", dist, " frailty (random effect) for ",
      and_list(display_names(terms$variables[[i]], labels)),
      " (variance", equals_small(terms$theta[i]), test, ")."
    )
  })
  ridge <- purrr::map_chr(which(terms$kind == "ridge"), \(i) {
    paste0(
      "The coefficients of ",
      and_list(display_names(terms$variables[[i]], labels)),
      " are shrunk by a ridge penalty (*&theta;* = ",
      format(signif(terms$theta[i], 3)),
      ")."
    )
  })
  c(
    paste0(
      "Estimates are from a penalized Cox proportional hazards model ",
      cite("coxRegressionModelsLifetables1972"),
      "."
    ),
    frailty,
    ridge,
    survival_n_sentence(fit)
  )
}

# Parameters of parametric survival models ----

#' The table of a survreg model (also for psm models converted to survreg)
#' @keywords internal
#' @noRd
survreg_parameters_table <- function(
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
  exponentiate = NULL,
  ...
) {
  if (is.null(column_formats)) {
    column_formats <- the$column_formats
  }
  names(predictor_parameters) <- NULL
  log_time <- survreg_log_time(fit)
  if (is.null(exponentiate)) {
    exponentiate <- log_time
  }

  d_b <- parameters::model_parameters(fit, ...) |>
    tibble::as_tibble()
  is_scale <- d_b$Parameter == "Log(scale)"
  is_constant <- d_b$Parameter == "(Intercept)"
  text <- list(kind = "coefficients", names = d_b$Parameter)
  # Format variable names here, so that the scale row keeps its label
  name_formatter <- column_formats$Parameter@formatter
  d_b$Parameter <- name_formatter(pretty_parameter_names(fit, d_b$Parameter))
  d_b$Parameter[is_scale] <- "Log(scale)"
  column_formats$Parameter@formatter <- \(x, ...) x

  # The scale is tested only where a value of 1 means something: for a
  # Weibull model, it is the exponential model
  if (!identical(fit$dist, "weibull")) {
    for (col in intersect(c("z", "p"), colnames(d_b))) {
      d_b[[col]][is_scale] <- NA
    }
  }

  if (isTRUE(exponentiate)) {
    d_b <- add_exp_columns(d_b, predictor_parameters)
    for (col in intersect(c("Exp_Coefficient", "Exp_CI_low", "Exp_CI_high"), colnames(d_b))) {
      d_b[[col]][is_scale | is_constant] <- NA
    }
    column_formats <- label_exp_columns(
      column_formats,
      if (log_time) {
        c(header = "*TR*", latex = "$TR$", abbreviation = "time ratio")
      } else {
        c(header = the$columns$Exp_Coefficient@header, latex = the$columns$Exp_Coefficient@latex)
      }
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
    note = list(
      vcov = used_vcov_sentence(fit, ...),
      model_sentences = survreg_note_sentences(fit)
    ),
    text = text
  ) |>
    labels_formatted()
}

#' A number with two decimals, or "< 0.01" for positive numbers that would
#' round to 0 (e.g., a frailty variance estimated near 0)
#' @keywords internal
#' @noRd
small_number <- function(x) {
  if (!is.na(x) && x > 0 && x < .005) "< 0.01" else sprintf("%.2f", x)
}

#' " = 0.12", or " < 0.01" for positive numbers that would round to 0
#' @keywords internal
#' @noRd
equals_small <- function(x) {
  v <- small_number(x)
  if (startsWith(v, "<")) paste0(" ", v) else paste0(" = ", v)
}
