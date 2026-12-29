# Firth logistic regression (logistf) ----

#' @details
#' Logistic regressions fit with Firth's penalized likelihood
#' (`logistf::logistf()`), which gives finite estimates when an outcome is rare
#' or a predictor separates the outcomes perfectly, show the tests and
#' confidence intervals of the model. By default, they are penalized likelihood
#' ratio \eqn{\chi^2}{chi^2} tests with 1 degree of freedom and profile
#' likelihood intervals (Heinze & Schemper, 2002), so neither follows from the
#' coefficient and its standard error, as [apa_note()] says. Models fit with
#' `pl = FALSE` have Wald tests and intervals. The confidence interval of the
#' odds ratio is shown by default, because odds ratios from such data are often
#' imprecise; with `exponentiate = FALSE`, it is the interval of the
#' coefficient. Its level is set when the model is fit (`alpha`). `vcov` and
#' standardized coefficients give an error. In lists, the added terms are tested
#' with penalized likelihood ratio tests, with the penalty of the larger model.
#' (apa7 does not use logistf's `anova()`, which in version 1.26.1 gives wrong
#' results when the outcome is a factor or an interaction is added.) Models from `logistf::flic()` and
#' `logistf::flac()`, which correct predicted probabilities, are not supported.
#' Loading logistf (1.26.1) also loads formula.tools, which makes some
#' functions of other packages fail or change their results (e.g.,
#' `oneway.test()`, `afex::mixed()`, and ratios from
#' `marginaleffects::hypotheses()`), so run those in another R session.
#' @references
#' Firth, D. (1993). Bias reduction of maximum likelihood estimates.
#' *Biometrika, 80*(1), 27--38. \doi{10.1093/biomet/80.1.27}
#'
#' Heinze, G., & Schemper, M. (2002). A solution to the problem of
#' separation in logistic regression. *Statistics in Medicine, 21*(16),
#' 2409--2419. \doi{10.1002/sim.1047}
#' @export
#' @rdname apa_parameters
#' @examples
#' # Firth logistic regression: every participant with dia = 1 is a case, so
#' # the ordinary odds ratio is infinite
#' if (requireNamespace("logistf", quietly = TRUE)) {
#'   data("sex2", package = "logistf")
#'   logistf::logistf(case ~ age + dia, data = sex2) |>
#'     apa_parameters()
#' }
apa_parameters.logistf <- function(
  fit,
  predictor_parameters = c(
    "Parameter",
    "Coefficient",
    "SE",
    "Exp_Coefficient",
    "Exp_CI",
    "Chi2",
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
  check_model_class(fit, "apa_parameters", "logistf")
  stop_flic(fit)
  if (missing(predictor_parameters) && !isTRUE(exponentiate)) {
    # The interval of the coefficient goes after its standard error
    predictor_parameters <- c("Parameter", "Coefficient", "SE", "CI", "Chi2", "p")
  }
  names(predictor_parameters) <- NULL
  check_logistf_arguments(fit, predictor_parameters, list(...))
  warn_logistf_convergence(fit)
  d_b <- logistf_coefficients(fit)
  # (The Cox table is that of any model with a note of sentences)
  cox_parameters_table(
    d_b[setdiff(colnames(d_b), "Name")],
    predictor_parameters = predictor_parameters,
    starred = starred,
    bolded = bolded,
    column_formats = column_formats,
    t_with_df = t_with_df,
    exponentiate = exponentiate,
    exp_label = c(header = "*OR*", latex = "$OR$", abbreviation = "odds ratio"),
    note = logistf_note(fit, predictor_parameters),
    text = list(kind = "coefficients", names = gsub("`", "", d_b$Name, fixed = TRUE))
  )
}

# Checks ----

#' Stop for models with corrected predictions (`flic()` and `flac()`)
#'
#' `logistf(flic = TRUE)` models are of class logistf, but the constant has a
#' Wald interval beside the test of the uncorrected constant.
#' @keywords internal
#' @noRd
stop_flic <- function(fit, call = rlang::caller_env()) {
  corrected <- inherits(fit, c("flic", "flac")) || (inherits(fit, "logistf") && isTRUE(fit$flic))
  if (!corrected) {
    return(invisible(NULL))
  }
  cli::cli_abort(
    c(
      "Logistic regressions corrected with {.fn logistf::flic} or {.fn logistf::flac} are not supported.",
      i = "The corrections are for predicted probabilities. To report coefficients, use the model from {.fn logistf::logistf} (with {.code flic = FALSE})."
    ),
    call = call
  )
}

#' Stop for arguments that would change the model's own tests and intervals
#' @keywords internal
#' @noRd
check_logistf_arguments <- function(fit, predictor_parameters, dots, call = rlang::caller_env()) {
  changed <- intersect(c("vcov", "vcov_args", "ci_method"), names(purrr::compact(dots)))
  if (length(changed) > 0) {
    cli::cli_abort(
      c(
        "{.arg {changed}} cannot be used for Firth logistic regressions ({.cls logistf}).",
        i = "Their tests and confidence intervals are those of the fitted model. Fit it with {.code pl = FALSE} for Wald tests and intervals."
      ),
      call = call
    )
  }
  ci <- dots[["ci"]]
  if (!is.null(ci) && !isTRUE(all.equal(ci, fit$conflev))) {
    cli::cli_abort(
      c(
        "The confidence level of a Firth logistic regression is set when it is fit.",
        i = "This model has {round(100 * fit$conflev, 1)}% intervals. For another level, fit it with {.arg alpha} (e.g., {.code logistf(..., alpha = .10)} for 90% intervals)."
      ),
      call = call
    )
  }
  if ("Std_Coefficient" %in% predictor_parameters) {
    cli::cli_abort(
      "Standardized coefficients ({.val Std_Coefficient}) are not available for Firth logistic regressions ({.cls logistf}).",
      call = call
    )
  }
  invisible(NULL)
}

#' Warn when the estimates or the profile intervals did not converge
#'
#' logistf warns when it fits the model, but the model may have been saved.
#' @keywords internal
#' @noRd
warn_logistf_convergence <- function(fit, call = rlang::caller_env()) {
  limits <- unlist(fit$control[c("lconv", "gconv", "xconv")])
  estimates <- length(fit$conv) == length(limits) && any(fit$conv > limits)
  # The control parameters of the profiles are not stored (the default limit
  # is 1e-5)
  profiles <- !is.null(fit$pl.conv) && any(fit$pl.conv > 1e-4, na.rm = TRUE)
  if (estimates || profiles) {
    what <- c("estimates", "confidence intervals")[c(estimates, profiles)]
    cli::cli_warn(c(
      "The {what} of a Firth logistic regression did not converge, so the table may be wrong.",
      i = if (estimates) "Fit the model with more iterations: {.code logistf(..., control = logistf.control(maxit = 1000))}.",
      i = if (profiles) "Compute the intervals with more iterations: {.code logistf(..., plcontrol = logistpl.control(maxit = 1000))}."
    ), call = call)
  }
  invisible(NULL)
}

# Coefficients ----

#' Coefficients of a logistf model with its own tests and intervals
#'
#' Coefficients that were not profiled (`plconf`) are stored with *p* = 0 and
#' an interval from 0 to 0, which are left out.
#' @returns tibble in the columns of `parameters::model_parameters()`, with the
#'   `Name` of each coefficient in the model
#' @keywords internal
#' @noRd
logistf_coefficients <- function(fit) {
  b <- stats::coef(fit)
  tested <- fit$method.ci != "-"
  only_tested <- \(x) ifelse(tested, unname(x), NA_real_)
  p <- only_tested(fit$prob)
  se <- sqrt(diag(as.matrix(fit$var)))
  # The z statistic keeps the precision that a very small p loses
  wald <- fit$method.ci == "Wald"
  chi2 <- ifelse(wald, unname((b / se)^2), stats::qchisq(p, 1, lower.tail = FALSE))
  # logistf stores p as 1 minus a probability, which is 0 for a chi-squared
  # above about 70, so these tests are computed again
  lost <- which(!wald & !is.na(p) & p < 1e-8)
  if (length(lost) > 0) {
    design <- logistf_design(fit)
    for (i in lost) {
      test <- if (!is.null(design)) {
        logistf_lr_test(fit, design, setdiff(seq_along(b), i), "The chi-squared of a coefficient is not shown")
      }
      chi2[i] <- test$Chi2 %||% NA_real_
      if (!is.na(chi2[i])) {
        p[i] <- test$p
      }
    }
  }
  tibble::tibble(
    Parameter = pretty_parameter_names(fit, names(b)),
    Coefficient = unname(b),
    SE = unname(se),
    CI = fit$conflev,
    CI_low = only_tested(fit$ci.lower),
    CI_high = only_tested(fit$ci.upper),
    Chi2 = chi2,
    df = ifelse(tested, 1, NA_real_),
    p = p,
    Name = names(b)
  )
}

# Note ----

#' Is this model fit with a penalty?
#' @keywords internal
#' @noRd
logistf_penalized <- function(fit) !isFALSE(fit$firth)

#' Weight of the penalty (.5 for Firth's method, 0 for none)
#' @keywords internal
#' @noRd
logistf_penalty <- function(fit) {
  if (!logistf_penalized(fit)) {
    return(0)
  }
  fit$modcontrol$tau %||% 0.5
}

#' Note record of a logistf model
#'
#' The sentences about the method and its tests are kept like those of
#' weighted models (`merge_weighting_records()`), so that the note of a list
#' names the models they describe when they differ (e.g., beside a `glm`).
#' @keywords internal
#' @noRd
logistf_note <- function(fit, predictor_parameters) {
  penalty <- logistf_penalty(fit)
  keys <- c("firthBiasReductionMaximum1993", "heinzeSolutionProblemSeparation2002")
  method <- if (penalty == 0) {
    "Estimates are from a logistic regression fit by maximum likelihood, without a penalty."
  } else {
    paste0(
      "Estimates are from a logistic regression fit with Firth's penalized likelihood ",
      cite(keys),
      if (!isTRUE(all.equal(penalty, 0.5))) {
        paste0(", with a penalty weight of ", sub("^0", "", format(penalty)), " instead of .5")
      },
      "."
    )
  }
  tests <- logistf_tests_sentence(fit, predictor_parameters)
  n <- logistf_n_sentences(fit)
  list(
    weighting = list(
      weights = method,
      se = tests,
      covariates = if (!is.null(tests) && "-" %in% fit$method.ci) {
        "Coefficients without a test were not profiled when the model was fit."
      }
    ),
    n = n[1],
    model_sentences = n[-1]
  )
}

#' What the tests and intervals of a logistf model are
#' @returns a sentence, or `NULL`
#' @keywords internal
#' @noRd
logistf_tests_sentence <- function(fit, predictor_parameters) {
  tests <- any(c("Chi2", "p") %in% predictor_parameters)
  intervals <- shows_ci(predictor_parameters, exponentiated = TRUE)
  kinds <- unique(fit$method.ci)
  if (!tests && !intervals || all(kinds == "-")) {
    return(NULL)
  }
  penalized <- if (logistf_penalty(fit) > 0) "penalized "
  if ("Wald" %in% kinds) {
    what <- c(if (tests) "tests (with 1 degree of freedom)", if (intervals) "confidence intervals")
    return(paste0("Wald ", and_list(what), " are based on the standard errors."))
  }
  text <- paste(
    c(
      if (tests) paste0("tests of coefficients are ", penalized, "likelihood ratio tests with 1 degree of freedom"),
      if (intervals) paste0("confidence intervals are from the profile ", penalized, "likelihood")
    ),
    collapse = ", and "
  )
  paste0(
    toupper(substring(text, 1, 1)), substring(text, 2),
    if (tests && intervals) "; neither is" else ", not",
    " based on the standard errors."
  )
}

#' *N*, and whether the cases were weighted
#'
#' logistf multiplies each row by its weight, so whole-number weights are
#' counts of cases.
#' @keywords internal
#' @noRd
logistf_n_sentences <- function(fit) {
  w <- logistf_weights(fit)
  if (is.null(w) || all(w == 1)) {
    return(n_sentence(fit$n))
  }
  if (all(w == round(w))) {
    return(c(
      n_sentence(sum(w)),
      "Each row of the data counts as many times as its weight."
    ))
  }
  c(n_sentence(length(w)), "Cases were weighted.")
}

#' @keywords internal
#' @noRd
logistf_weights <- function(fit) {
  if (is.null(fit$model)) NULL else stats::model.weights(fit$model)
}

# Fit ----

#' @details
#' For Firth logistic regressions (`logistf::logistf`), `R2` is Tjur's
#' *R*^2^, as for logistic regressions fit with `glm()`. They have no *AIC*,
#' because their likelihood is penalized.
#' @export
#' @rdname apa_performance
apa_performance.logistf <- function(
  fit,
  metrics = "R2",
  column_formats = NULL,
  labels = NULL
) {
  local_call_labels(labels, column_formats, fit)
  check_model_class(fit, "apa_performance", "logistf")
  stop_flic(fit)
  if (is.null(column_formats)) {
    column_formats <- the$column_formats
  }
  names(metrics) <- NULL
  if (any(metrics == "all")) {
    metrics <- "R2"
  }
  d <- logistf_performance(fit)
  format_performance(d, metrics, column_formats) |>
    add_fit_text(fit, d, column_formats)
}

#' Tjur's R2: the difference between the mean predicted probabilities of the
#' two outcomes (performance 0.18.0 gives another R2)
#' @keywords internal
#' @noRd
logistf_performance <- function(fit) {
  weights <- logistf_weights(fit)
  if (is.null(weights) && is.null(fit$model) && !is.null(fit$call$weights)) {
    # (With `model = FALSE`, the weights are not kept)
    return(tibble::tibble(R2_Tjur = NA_real_))
  }
  tibble::tibble(R2_Tjur = tjur_r2(as.numeric(fit$y), fit$predict, weights))
}

# Comparisons ----

#' @keywords internal
#' @noRd
is_logistf_list <- function(models) {
  length(models) > 0 && all(purrr::map_lgl(models, \(m) inherits(m, "logistf")))
}

#' Kind of test of a list of logistf models (see `test_row_definition()`)
#' @keywords internal
#' @noRd
logistf_test_kind <- function(models) {
  if (any(purrr::map_lgl(models, logistf_penalized))) "logistf" else "logistf_ml"
}

#' Design matrix, outcome, weights, and offset of a logistf model
#' @returns a list, or `NULL` if the model did not keep its data
#' @keywords internal
#' @noRd
logistf_design <- function(fit) {
  frame <- fit$model
  if (is.null(frame)) {
    return(NULL)
  }
  x <- stats::model.matrix(attr(frame, "terms"), frame)
  colnames(x) <- sort_interactions(colnames(x))
  n <- nrow(x)
  list(
    x = x,
    y = as.numeric(fit$y),
    weights = unname(stats::model.weights(frame)) %||% rep(1, n),
    offset = unname(stats::model.offset(frame)) %||% rep(0, n)
  )
}

#' Penalized log-likelihood of a logistf model with some coefficients at 0
#'
#' The penalty is that of the whole model (Heinze & Schemper, 2002). logistf's
#' `anova()` does this too, but in version 1.26.1 it reads a factor outcome as
#' 1 and 2 instead of 0 and 1, and does not test added interactions whose
#' coefficients it names in another order (e.g., "hp:g1" and "g1:hp").
#' @param design from `logistf_design()`
#' @param keep columns of the design matrix whose coefficients are estimated
#' @param consequence what the warning says if the model does not converge
#' @keywords internal
#' @noRd
logistf_restricted_loglik <- function(fit, design, keep, consequence = "A test of the change in fit is left out") {
  data <- as.data.frame(unname(design$x))
  names(data) <- paste0("x", seq_along(data))
  formula <- stats::reformulate(names(data), "outcome", intercept = FALSE)
  data$outcome <- design$y
  data$case_weight <- design$weights
  data$case_offset <- design$offset
  # (Its own warning about iterations is replaced by the one below)
  refit_with <- function(algorithm) {
    suppressWarnings(logistf::logistf(
      formula,
      data = data,
      pl = FALSE,
      firth = logistf_penalized(fit),
      weights = data$case_weight,
      offset = data$case_offset,
      control = logistf::logistf.control(maxit = 1000, fit = algorithm),
      modcontrol = logistf::logistf.mod.control(tau = fit$modcontrol$tau %||% 0.5, terms.fit = keep)
    ))
  }
  failed <- function(refit) is.null(refit) || !all(refit$conv < 1e-4)
  # Newton-Raphson, logistf's default, can diverge (e.g., with an offset)
  # where iteratively reweighted least squares does not
  refit <- tryCatch(refit_with("NR"), error = function(e) NULL)
  if (failed(refit)) {
    refit <- tryCatch(refit_with("IRLS"), error = function(e) NULL)
  }
  if (failed(refit)) {
    cli::cli_warn("{consequence}, because the smaller Firth logistic regression did not converge.", call = NULL)
    return(NA_real_)
  }
  refit$loglik[["full"]]
}

#' Likelihood ratio test that some coefficients of a logistf model are 0
#' @returns tibble with `Chi2`, `df`, and `p`
#' @keywords internal
#' @noRd
logistf_lr_test <- function(fit, design, keep, ...) {
  df <- ncol(design$x) - length(keep)
  chi2 <- 2 * (fit$loglik[["full"]] - logistf_restricted_loglik(fit, design, keep, ...))
  if (is.na(chi2)) {
    df <- NA_real_
  }
  tibble::tibble(Chi2 = chi2, df = df, p = stats::pchisq(chi2, df, lower.tail = FALSE))
}

#' Likelihood ratio tests of the terms each logistf model adds to the
#' previous one
#' @returns tibble with `Chi2`, `df`, and `p` (empty where models cannot be
#'   tested, and in the first row)
#' @keywords internal
#' @noRd
logistf_lr_tests <- function(models) {
  rlang::check_installed("logistf", reason = "for likelihood ratio tests of Firth logistic regressions.")
  empty <- tibble::tibble(Chi2 = NA_real_, df = NA_real_, p = NA_real_)
  dplyr::bind_rows(lapply(seq_along(models), \(i) {
    if (i == 1) {
      return(empty)
    }
    pair <- logistf_nested_pair(models[[i]], models[[i - 1]])
    if (is.null(pair)) {
      return(empty)
    }
    logistf_lr_test(pair$fit, pair$design, pair$keep)
  }))
}

#' The larger of two nested logistf models, with its design matrix and the
#' columns that the smaller model has
#' @returns a list, or `NULL` if the models cannot be tested
#' @keywords internal
#' @noRd
logistf_nested_pair <- function(fit1, fit0) {
  design1 <- logistf_design(fit1)
  design0 <- logistf_design(fit0)
  if (is.null(design1) || is.null(design0)) {
    return(NULL)
  }
  same <- isTRUE(all.equal(logistf_penalty(fit1), logistf_penalty(fit0))) &&
    isTRUE(all.equal(design1[c("y", "weights", "offset")], design0[c("y", "weights", "offset")]))
  if (!same || ncol(design1$x) == ncol(design0$x)) {
    return(NULL)
  }
  if (ncol(design1$x) < ncol(design0$x)) {
    return(logistf_nested_pair(fit0, fit1))
  }
  keep <- match(colnames(design0$x), colnames(design1$x))
  # The same names with other values are other variables (or other cases)
  if (anyNA(keep) || !isTRUE(all.equal(unname(design1$x[, keep, drop = FALSE]), unname(design0$x), check.attributes = FALSE))) {
    return(NULL)
  }
  list(fit = fit1, design = design1, keep = keep)
}

#' Test of a logistf model against a model with only a constant
#' @returns tibble as from `null_test()`
#' @keywords internal
#' @noRd
logistf_null_test <- function(fit) {
  slopes <- setdiff(names(stats::coef(fit)), "(Intercept)")
  has_constant <- "(Intercept)" %in% names(stats::coef(fit))
  # (Without a constant, logistf's null model is not one that is nested)
  chi2 <- if (has_constant && length(slopes) > 0) {
    2 * (fit$loglik[["full"]] - fit$loglik[["null"]])
  } else {
    NA_real_
  }
  df <- if (is.na(chi2)) NA_real_ else length(slopes)
  tibble::tibble(
    statistic = chi2,
    df1 = df,
    df2 = NA_real_,
    p = stats::pchisq(chi2, df, lower.tail = FALSE)
  )
}

#' Why a list of logistf models has a model without a test
#' @returns a sentence, or `NULL`
#' @keywords internal
#' @noRd
logistf_untested_sentence <- function(models) {
  if (length(models) < 2 || !is_logistf_list(models)) {
    return(NULL)
  }
  tested <- purrr::map_lgl(seq_along(models)[-1], \(i) !is.null(logistf_nested_pair(models[[i]], models[[i - 1]])))
  if (all(tested)) {
    return(NULL)
  }
  if (any(purrr::map_lgl(models, \(m) is.null(m$model)))) {
    return("Models fit without keeping their data are not tested.")
  }
  "Models are tested only if they are nested with the previous model and have the same cases, outcome, weights, and penalty."
}
