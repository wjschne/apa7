# Tobit model tables ----

#' @details
#' For Tobit models (`AER::tobit()`, `censReg::censReg()`, and
#' `VGAM::vglm()` with the `VGAM::tobit()` family), regressions of an
#' outcome censored below, above, or both (e.g., a test with floor or
#' ceiling effects), coefficients are effects on the latent, uncensored
#' outcome, tested with Wald *z* tests. They are not exponentiated, and the
#' log of the residual standard deviation is left out. [apa_note()] gives
#' the number of observations and how many were censored at each limit.
#' Panel (random-effects) models from `censReg::censReg()`, `vglm` models
#' of the standard deviation, and lists of `censReg` and `vglm` models are
#' not supported; fit the model with `AER::tobit()` to compare models.
#' @references
#' Tobin, J. (1958). Estimation of relationships for limited dependent
#' variables. *Econometrica, 26*(1), 24--36. \doi{10.2307/1907382}
#' @export
#' @rdname apa_parameters
apa_parameters.tobit <- function(
  fit,
  predictor_parameters = c(
    "Parameter",
    "Coefficient",
    "SE",
    "z",
    "p"
  ),
  starred = NA,
  bolded = NA,
  column_formats = NULL,
  t_with_df = TRUE,
  ...,
  labels = NULL
) {
  local_call_labels(labels, column_formats, fit)
  check_model_class(fit, "apa_parameters", "tobit")
  # (parameters stops for tobit models with redundant predictors, but not for
  # the survreg models that they are)
  shown <- fit
  if (anyNA(stats::coef(fit))) {
    class(shown) <- "survreg"
  }
  d_b <- parameters::model_parameters(shown, ...) |>
    tibble::as_tibble()
  d_b <- d_b[d_b$Parameter != "Log(scale)", ]
  dist <- if (is.character(fit$dist)) fit$dist else "gaussian"
  tobit_parameters_table(
    d_b,
    predictor_parameters = predictor_parameters,
    starred = starred,
    bolded = bolded,
    column_formats = column_formats,
    t_with_df = t_with_df,
    vcov = used_vcov_sentence(fit, ...),
    model_sentences = tobit_note_sentences(tobit_censoring(fit), dist)
  )
}

#' @export
#' @rdname apa_parameters
apa_parameters.censReg <- function(
  fit,
  predictor_parameters = c(
    "Parameter",
    "Coefficient",
    "SE",
    "z",
    "p"
  ),
  starred = NA,
  bolded = NA,
  column_formats = NULL,
  t_with_df = TRUE,
  ...,
  labels = NULL
) {
  local_call_labels(labels, column_formats, fit)
  check_model_class(fit, "apa_parameters", "censReg")
  stop_censreg_panel(fit)
  # censReg's tests are asymptotic (normal), as in its own summary
  d_b <- parameters::model_parameters(fit, ci_method = "normal", ...) |>
    tibble::as_tibble()
  d_b <- d_b[d_b$Parameter != "logSigma", ]
  if ("t" %in% colnames(d_b)) {
    d_b <- dplyr::rename(d_b, z = "t")
  }
  d_b$df_error <- NULL
  tobit_parameters_table(
    d_b,
    predictor_parameters = predictor_parameters,
    starred = starred,
    bolded = bolded,
    column_formats = column_formats,
    t_with_df = t_with_df,
    vcov = used_vcov_sentence(fit, ...),
    model_sentences = tobit_note_sentences(censreg_censoring(fit))
  )
}

#' @export
#' @rdname apa_parameters
apa_parameters.vglm <- function(
  fit,
  predictor_parameters = c(
    "Parameter",
    "Coefficient",
    "SE",
    "z",
    "p"
  ),
  starred = NA,
  bolded = NA,
  column_formats = NULL,
  t_with_df = TRUE,
  ...,
  labels = NULL
) {
  local_call_labels(labels, column_formats, fit)
  check_model_class(fit, "apa_parameters", "vglm")
  stop_vglm_not_tobit(fit)
  d_b <- parameters::model_parameters(fit, ...) |>
    tibble::as_tibble()
  # The second linear predictor is the log of the standard deviation
  d_b <- d_b[d_b$Parameter != "(Intercept):2", ]
  d_b$Parameter[d_b$Parameter == "(Intercept):1"] <- "(Intercept)"
  d_b$Parameter <- sub(":1$", "", d_b$Parameter)
  if ("df_error" %in% colnames(d_b) && all(is.infinite(d_b$df_error))) {
    d_b$df_error <- NULL
  }
  tobit_parameters_table(
    d_b,
    predictor_parameters = predictor_parameters,
    starred = starred,
    bolded = bolded,
    column_formats = column_formats,
    t_with_df = t_with_df,
    vcov = used_vcov_sentence(fit, ...),
    model_sentences = tobit_note_sentences(vglm_censoring(fit))
  )
}

#' @details
#' For Tobit models (`AER::tobit()`, `censReg::censReg()`, and
#' `VGAM::vglm()` with the `VGAM::tobit()` family), `R2` is Nagelkerke's
#' pseudo-*R*^2^ and `Sigma` is the residual standard deviation of the
#' latent outcome (the model's scale). The default metrics are `R2`,
#' `Sigma`, and `AIC`. For `censReg` and `vglm` models, the *R*^2^ compares
#' the model with a refit that has only a constant, so the data must still
#' exist where the model was fit (otherwise the *R*^2^ is left out, with a
#' warning). Lists of `AER::tobit()` models are
#' compared with likelihood ratio tests in [apa_performance_comparison()].
#' @export
#' @rdname apa_performance
apa_performance.tobit <- function(
  fit,
  metrics = c("R2", "Sigma", "AIC"),
  column_formats = NULL,
  labels = NULL
) {
  local_call_labels(labels, column_formats, fit)
  check_model_class(fit, "apa_performance", "tobit")
  if (is.null(column_formats)) {
    column_formats <- the$column_formats
  }
  names(metrics) <- NULL
  if (any(metrics == "all")) {
    metrics <- tobit_all_metrics
  }
  # performance's residual-based metrics (e.g., RMSE) do not apply to the
  # latent outcome
  d <- muffle_backtick_warning(
    performance::model_performance(fit, metrics = c("AIC", "AICc", "BIC", "R2"))
  ) |>
    tibble::as_tibble()
  d$Sigma <- unname(fit$scale)
  format_performance(d, metrics, column_formats) |>
    add_fit_text(fit, d, column_formats)
}

#' @export
#' @rdname apa_performance
apa_performance.censReg <- function(
  fit,
  metrics = c("R2", "Sigma", "AIC"),
  column_formats = NULL,
  labels = NULL
) {
  local_call_labels(labels, column_formats, fit)
  check_model_class(fit, "apa_performance", "censReg")
  stop_censreg_panel(fit)
  tobit_performance_table(
    fit,
    sigma = exp(unname(stats::coef(fit)[["logSigma"]])),
    metrics = metrics,
    column_formats = column_formats
  )
}

#' @export
#' @rdname apa_performance
apa_performance.vglm <- function(
  fit,
  metrics = c("R2", "Sigma", "AIC"),
  column_formats = NULL,
  labels = NULL
) {
  local_call_labels(labels, column_formats, fit)
  check_model_class(fit, "apa_performance", "vglm")
  stop_vglm_not_tobit(fit)
  tobit_performance_table(
    fit,
    sigma = exp(unname(stats::coef(fit)[["(Intercept):2"]])),
    metrics = metrics,
    column_formats = column_formats
  )
}

# Parameter and fit tables of Tobit models ----

#' Metrics of `metrics = "all"` for Tobit models
#' @keywords internal
#' @noRd
tobit_all_metrics <- c("R2", "Sigma", "AIC", "AICc", "BIC")

#' Formatted parameter table of a Tobit model
#' @param d_b parameters of the latent outcome, without the scale
#' @param vcov note sentence about the covariance matrix, or `NULL`
#' @keywords internal
#' @noRd
tobit_parameters_table <- function(
  d_b,
  predictor_parameters,
  starred,
  bolded,
  column_formats,
  t_with_df,
  vcov,
  model_sentences
) {
  if (is.null(column_formats)) {
    column_formats <- the$column_formats
  }
  names(predictor_parameters) <- NULL
  # z tests have infinite df, which should not be displayed
  if ("df_error" %in% colnames(d_b) && all(is.infinite(d_b$df_error))) {
    d_b$df_error <- NULL
  }
  text <- list(kind = "coefficients", names = d_b$Parameter)
  format_apa_parameters(
    d_b,
    predictor_parameters = predictor_parameters,
    starred = starred,
    bolded = bolded,
    column_formats = column_formats,
    t_with_df = t_with_df,
    note = list(
      vcov = vcov,
      model_sentences = model_sentences
    ),
    text = text
  ) |>
    labels_formatted()
}

#' Fit table of a censReg or vglm Tobit model, whose fit statistics
#' performance does not compute
#' @param sigma residual standard deviation of the latent outcome
#' @keywords internal
#' @noRd
tobit_performance_table <- function(fit, sigma, metrics, column_formats, call = rlang::caller_env()) {
  if (is.null(column_formats)) {
    column_formats <- the$column_formats
  }
  names(metrics) <- NULL
  if (any(metrics == "all")) {
    metrics <- tobit_all_metrics
  }
  ll <- stats::logLik(fit)
  # VGAM's log-likelihoods have no df attribute
  k <- attr(ll, "df") %||% length(stats::coef(fit))
  n <- stats::nobs(fit)
  ll <- as.numeric(ll)
  d <- tibble::tibble(
    AIC = -2 * ll + 2 * k,
    AICc = -2 * ll + 2 * k + 2 * k * (k + 1) / (n - k - 1),
    BIC = -2 * ll + log(n) * k
  )
  test <- NULL
  if ("R2" %in% metrics) {
    ll0 <- null_loglik(fit, call = call)
    d$R2_Nagelkerke <- nagelkerke_r2(ll, ll0, n)
    if (is.na(d$R2_Nagelkerke)) {
      d$R2_Nagelkerke <- NULL
    } else {
      # Against the same model with only a constant (and the scale)
      chi2 <- max(2 * (ll - ll0), 0)
      test <- tibble::tibble(
        statistic = chi2,
        df1 = k - 2,
        df2 = NA_real_,
        p = stats::pchisq(chi2, k - 2, lower.tail = FALSE)
      )
    }
  }
  d$Sigma <- sigma
  format_performance(d, metrics, column_formats) |>
    set_text(fit_text(fit, d, column_formats, test = test))
}

#' Nagelkerke's pseudo-R2 from the log-likelihoods of a model and of its
#' null model
#' @keywords internal
#' @noRd
nagelkerke_r2 <- function(loglik, null_loglik, n) {
  if (is.na(null_loglik)) {
    return(NA_real_)
  }
  (1 - exp(-2 / n * (loglik - null_loglik))) / (1 - exp(2 / n * null_loglik))
}

#' Log-likelihood of a model refit with only a constant, or NA (with a
#' warning) when it cannot be refit
#' @keywords internal
#' @noRd
null_loglik <- function(fit, call = rlang::caller_env()) {
  # Evaluated where the model's formula was made, which is where its data
  # can be found (e.g., inside a function)
  null_fit <- tryCatch(
    {
      null_call <- stats::update(fit, . ~ 1, evaluate = FALSE)
      env <- environment(stats::formula(fit)) %||% parent.frame()
      suppressWarnings(eval(null_call, env))
    },
    error = function(e) NULL
  )
  if (is.null(null_fit)) {
    cli::cli_warn(c(
      "{.emph R}^2 is left out: the model could not be refit with only a constant.",
      i = "Fit the model where its data can be found (e.g., with {.arg data} set to a data frame in the global environment)."
    ), call = call)
    return(NA_real_)
  }
  as.numeric(stats::logLik(null_fit))
}

# Models that are not supported ----

#' Panel (random-effects) censReg models give an error
#' @keywords internal
#' @noRd
stop_censreg_panel <- function(fit, call = rlang::caller_env()) {
  if (!any(c("logSigmaMu", "logSigmaNu") %in% names(stats::coef(fit)))) {
    return(invisible(NULL))
  }
  cli::cli_abort(
    c(
      "Panel (random-effects) Tobit models from {.fn censReg::censReg} are not supported.",
      i = "{.fn parameters::model_parameters} supports them, and its output can be passed to {.fn apa_flextable}."
    ),
    call = call
  )
}

#' vglm models of families other than tobit, and Tobit models whose
#' standard deviation has predictors, give an error
#' @keywords internal
#' @noRd
stop_vglm_not_tobit <- function(fit, call = rlang::caller_env()) {
  if (!("tobit" %in% fit@family@vfamily)) {
    cli::cli_abort(
      c(
        "{.cls vglm} models are supported only with the {.fn VGAM::tobit} family, not {.val {fit@family@vfamily[1]}}.",
        i = "{.fn parameters::model_parameters} supports them, and its output can be passed to {.fn apa_flextable}."
      ),
      call = call
    )
  }
  if (any(grepl(":2$", setdiff(names(stats::coef(fit)), "(Intercept):2")))) {
    cli::cli_abort(
      c(
        "Tobit models whose standard deviation has predictors are not supported.",
        i = "Fit the model with {.code VGAM::tobit(zero = 2)} (the default), or use {.fn parameters::model_parameters}."
      ),
      call = call
    )
  }
  invisible(NULL)
}

#' Lists of censReg and vglm Tobit models give an error
#' @keywords internal
#' @noRd
stop_tobit_list <- function(models, call = rlang::caller_env()) {
  if (!any(purrr::map_lgl(models, \(m) inherits(m, c("censReg", "vglm"))))) {
    return(invisible(NULL))
  }
  cli::cli_abort(
    c(
      "Lists of Tobit models from {.fn censReg::censReg} or {.fn VGAM::vglm} are not supported.",
      i = "Fit the models with {.fn AER::tobit} to compare them."
    ),
    call = call
  )
}

# Tobit model note sentences ----

#' Note sentences for Tobit models
#' @param censored list from `tobit_censoring()`
#' @param dist distribution of the latent outcome
#' @keywords internal
#' @noRd
tobit_note_sentences <- function(censored, dist = "gaussian") {
  dist_names <- c(logistic = "logistic", t = "*t*")
  c(
    paste0(
      "Estimates are from a Tobit model ",
      cite("tobinEstimationRelationshipsLimited1958"),
      if (dist %in% names(dist_names)) {
        paste0(" with a ", dist_names[[dist]], " distribution")
      },
      ". Coefficients are effects on the latent, uncensored outcome."
    ),
    n_sentence(censored$n, tobit_censoring_text(censored))
  )
}

#' Number of observations, and number censored at each limit, of an
#' `AER::tobit()` model
#' @returns list with `n`, and `left` and `right`, each a list with the
#'   number censored (`n`) and the limits at which they were censored
#'   (`limits`)
#' @keywords internal
#' @noRd
tobit_censoring <- function(fit) {
  y <- fit$y
  type <- attr(y, "type")
  time <- y[, 1]
  censored_at <- function(rows) {
    list(n = sum(rows), limits = sort(unique(time[rows])))
  }
  out <- list(n = nrow(y), left = no_censoring(), right = no_censoring())
  if (identical(type, "left")) {
    out$left <- censored_at(y[, 2] == 0)
  } else if (identical(type, "right")) {
    out$right <- censored_at(y[, 2] == 0)
  } else if (identical(type, "interval")) {
    out$left <- censored_at(y[, 3] == 2)
    out$right <- censored_at(y[, 3] == 0)
  }
  out
}

#' Censoring of a censReg model, in the form of `tobit_censoring()`
#' @keywords internal
#' @noRd
censreg_censoring <- function(fit) {
  n_obs <- fit$nObs
  side <- function(count, limit) {
    if (count == 0) no_censoring() else list(n = count, limits = limit)
  }
  list(
    n = unname(n_obs[["Total"]]),
    left = side(unname(n_obs[["Left-censored"]]), fit$left),
    right = side(unname(n_obs[["Right-censored"]]), fit$right)
  )
}

#' Censoring of a vglm Tobit model, in the form of `tobit_censoring()`
#' @keywords internal
#' @noRd
vglm_censoring <- function(fit) {
  side <- function(rows, limits) {
    rows <- as.vector(rows)
    if (!any(rows)) {
      return(no_censoring())
    }
    list(n = sum(rows), limits = sort(unique(as.vector(limits)[rows])))
  }
  n <- nrow(as.matrix(fit@y))
  limits <- function(x) rep_len(as.vector(x), n)
  list(
    n = n,
    left = side(fit@extra$censoredL, limits(fit@misc$Lower)),
    right = side(fit@extra$censoredU, limits(fit@misc$Upper))
  )
}

#' No censored observations on one side
#' @keywords internal
#' @noRd
no_censoring <- function() {
  list(n = 0L, limits = numeric(0))
}

#' ", of which 451 were left-censored at 0 and 80 were right-censored at 4"
#' @keywords internal
#' @noRd
tobit_censoring_text <- function(censored) {
  parts <- character(0)
  for (side in c("left", "right")) {
    s <- censored[[side]]
    if (s$n == 0) {
      next
    }
    at <- if (length(s$limits) == 1) {
      paste0(" at ", format(s$limits, big.mark = ",", trim = TRUE))
    } else {
      " at observation-specific limits"
    }
    parts <- c(
      parts,
      paste0(
        format(s$n, big.mark = ","),
        if (s$n == 1) " was " else " were ",
        side,
        "-censored",
        at
      )
    )
  }
  if (length(parts) == 0) {
    return(", none of which were censored")
  }
  paste0(", of which ", paste(parts, collapse = " and "))
}
