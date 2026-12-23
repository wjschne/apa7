# Fixed-effects regression tables (fixest) ----

#' @details
#' For fixed-effects regressions fit with the fixest package (`feols()`,
#' `feglm()`, and `fepois()`), the table has the layout of `lm` tables, or
#' of `glm` tables for generalized linear models (with exponentiated
#' coefficients for logit and log links). The fixed effects are absorbed, so
#' they have no rows; [apa_note()] names them and their numbers of levels.
#' The note says how the standard errors were computed (e.g., clustered by
#' school), from the model or from `vcov` (e.g., `vcov = ~school`), which is
#' passed to [parameters::model_parameters()], and how many observations
#' fixest dropped because their fixed-effect groups could not be estimated.
#' Models with an instrument part (`y ~ x | fe | endogenous ~ instruments`)
#' are two-stage least squares regressions, described as for `ivreg`
#' models. Standardized coefficients are not available. Lists of models
#' are compared with Wald *F* tests of the coefficients each model adds to
#' the previous one (from `fixest::wald()`), when they have the same fixed
#' effects.
#' @references
#' Bergé, L., Butts, K., & McDermott, G. (2026). *Fast and user-friendly
#' econometrics estimations: The R package fixest* (arXiv:2601.21749).
#' arXiv. \doi{10.48550/arXiv.2601.21749}
#' @export
#' @rdname apa_parameters
#' @examples
#' # Fixed-effects regression: kindergarten reading scores in the Tennessee
#' # class-size experiment, with school fixed effects and standard errors
#' # clustered by school
#' if (requireNamespace("fixest", quietly = TRUE) &&
#'   requireNamespace("AER", quietly = TRUE)) {
#'   data("STAR", package = "AER")
#'   fixest::feols(
#'     readk ~ stark + experiencek | schoolidk,
#'     data = STAR,
#'     cluster = ~schoolidk
#'   ) |>
#'     apa_parameters()
#' }
apa_parameters.fixest <- function(
  fit,
  predictor_parameters = c(
    "Parameter",
    "Coefficient",
    "SE",
    "Exp_Coefficient",
    "t",
    "z",
    "df_error",
    "p"
  ),
  starred = NA,
  bolded = NA,
  column_formats = NULL,
  t_with_df = TRUE,
  exponentiate = NULL,
  stage = c("second", "first"),
  ...,
  labels = NULL
) {
  local_call_labels(labels, column_formats, fit)
  check_model_class(fit, "apa_parameters", "fixest")
  rlang::check_installed("fixest", reason = "for tables of fixed-effects models.")
  stage <- match.arg(stage)
  if (is.null(column_formats)) {
    column_formats <- the$column_formats
  }
  names(predictor_parameters) <- NULL
  stop_iv_standardized(predictor_parameters)
  dots <- list(...)
  vcov <- dots[["vcov"]]
  vcov_args <- dots[["vcov_args"]]
  dots[c("vcov", "vcov_args")] <- NULL
  if (stage == "first") {
    if (!fixest_is_iv(fit)) {
      cli::cli_abort(c(
        "{.code stage = \"first\"} is only for models with instruments.",
        i = "Instruments go after a second {.code |} in the formula (e.g., {.code y ~ x | fe | endogenous ~ instrument})."
      ))
    }
    return(rlang::inject(iv_first_stage_table(
      fit,
      purrr::map(iv_first_stage_models(fit), fixest_use_vcov, vcov = vcov, vcov_args = vcov_args),
      predictor_parameters = predictor_parameters,
      starred = starred,
      bolded = bolded,
      column_formats = column_formats,
      t_with_df = t_with_df,
      !!!dots
    )))
  }
  fam <- fixest_family(fit)
  if (is.null(exponentiate)) {
    exponentiate <- !is.null(fam) && fam$link %in% c("logit", "log")
  }

  fit <- fixest_use_vcov(fit, vcov, vcov_args)
  d_b <- do.call(parameters::model_parameters, c(list(fit), dots)) |>
    tibble::as_tibble()
  raw <- d_b$Parameter
  d_b$Parameter <- pretty_parameter_names(fit, raw)
  # fixest names each instrumented predictor "fit_" and its name
  instrumented <- startsWith(raw, "fit_")
  d_b$Parameter[instrumented] <- sub("^fit_", "", raw[instrumented])

  if (exponentiate) {
    d_b <- add_exp_columns(d_b, predictor_parameters)
    column_formats <- label_exp_columns(
      column_formats,
      exp_coefficient_label(fit, fam = fam %||% stats::gaussian())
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
    note = list(model_sentences = fixest_note_sentences(fit)),
    text = list(kind = "coefficients", names = sub("^fit_", "", raw))
  )
}

# Several fixest estimations at once ----

#' @details
#' A `fixest_multi` object, from one fixest call with several outcomes
#' (`feols(c(y1, y2) ~ x)`), samples (`split = ~group`), or right-hand sides
#' (`csw()`, `sw()`), is shown as a list of models named for what differs:
#' the outcome (e.g., "Reading"), the sample (e.g., "Gender: Male"), or
#' "Model 1", "Model 2", and so on for right-hand sides. Models that differ
#' in their right-hand sides are compared as other lists of fixest models,
#' with Wald *F* tests of the coefficients each model adds. Models of
#' different outcomes or samples are not nested, so they are shown with
#' their fit statistics and without tests. Objects in which more than one of
#' these differs give an error that shows how to select part of them (e.g.,
#' `fit[lhs = "reading"]`).
#' @export
#' @rdname apa_parameters
apa_parameters.fixest_multi <- function(
  fit,
  predictor_parameters = NULL,
  starred = NA,
  bolded = NA,
  column_formats = NULL,
  t_with_df = TRUE,
  ...,
  labels = NULL
) {
  local_call_labels(labels, column_formats, fit)
  check_model_class(fit, "apa_parameters", "fixest_multi")
  rlang::check_installed("fixest", reason = "for tables of fixed-effects models.")
  models <- fixest_multi_models(fit)
  args <- list(
    models,
    predictor_parameters = predictor_parameters,
    column_formats = column_formats,
    ...
  )
  if (!missing(starred)) {
    args$starred <- starred
  }
  if (!missing(bolded)) {
    args$bolded <- bolded
  }
  # Models of different outcomes or samples are not nested: their fit
  # statistics, without tests
  if (!identical(attr(models, "varies"), "rhs") && is.null(list(...)$performance_parameters)) {
    args$performance_parameters <- fixest_default_metrics(models)
  }
  do.call(apa_parameters, args)
}

#' @details
#' For `fixest_multi` objects, each model's fit statistics, in a row named
#' for the outcome, sample, or right-hand side that differs.
#' @export
#' @rdname apa_performance
apa_performance.fixest_multi <- function(
  fit,
  metrics = NULL,
  column_formats = NULL,
  labels = NULL
) {
  local_call_labels(labels, column_formats, fit)
  check_model_class(fit, "apa_performance", "fixest_multi")
  rlang::check_installed("fixest", reason = "for the fit of fixed-effects models.")
  apa_performance(fixest_multi_models(fit), metrics = metrics, column_formats = column_formats)
}

# Fixed-effects fit statistics ----

#' @details
#' For fixed-effects models fit with the fixest package, the default
#' metrics (`metrics = NULL`) are *R*^2^, the within *R*^2^ (`R2_within`,
#' the variance within the fixed-effect groups explained by the
#' predictors), and the residual *SD* for linear models, and McFadden's
#' pseudo-*R*^2^ and *AIC* for generalized linear models, from
#' `fixest::fitstat()`. `"all"` adds the adjusted values, *RMSE*, *AIC*, and
#' *BIC*. Models with an instrument part get the tests of the instruments, as
#' `ivreg` models do.
#' @export
#' @rdname apa_performance
apa_performance.fixest <- function(
  fit,
  metrics = NULL,
  column_formats = NULL,
  labels = NULL
) {
  local_call_labels(labels, column_formats, fit)
  check_model_class(fit, "apa_performance", "fixest")
  rlang::check_installed("fixest", reason = "for the fit of fixed-effects models.")
  if (fixest_is_iv(fit)) {
    return(iv_tests_table(
      iv_tests(fit),
      metrics %||% c("Weak_instruments", "Wu_Hausman", "Sargan"),
      column_formats
    ))
  }
  if (is.null(column_formats)) {
    column_formats <- the$column_formats
  }
  names(metrics) <- NULL
  linear <- is.null(fixest_family(fit))
  has_fe <- length(fit$fixef_vars) > 0
  if (is.null(metrics)) {
    metrics <- fixest_default_metrics(list(fit))
  } else if (any(metrics == "all")) {
    metrics <- if (linear) {
      c("R2", "R2_adjusted", if (has_fe) c("R2_within", "R2_within_adjusted"), "RMSE", "Sigma", "AIC", "BIC")
    } else {
      c("R2", "AIC", "BIC")
    }
  }
  d <- fixest_performance(fit)
  format_performance(d, metrics, column_formats) |>
    add_fit_text(fit, d, column_formats)
}

# Fit statistics and Wald tests of fixed-effects models ----

#' Default fit statistics of fixest models, alone or in lists
#' @keywords internal
#' @noRd
fixest_default_metrics <- function(models) {
  if (any(purrr::map_lgl(models, \(m) fixest_is_iv(m)))) {
    return("Sigma")
  }
  if (all(purrr::map_lgl(models, \(m) is.null(fixest_family(m))))) {
    has_fe <- all(purrr::map_lgl(models, \(m) length(m$fixef_vars) > 0))
    return(c("R2", if (has_fe) "R2_within", "Sigma"))
  }
  c("R2", "AIC")
}

#' Fit statistics of a fixest model, from fixest::fitstat()
#' @keywords internal
#' @noRd
fixest_performance <- function(fit) {
  stat <- function(type) {
    v <- tryCatch(
      unlist(fixest::fitstat(fit, type, simplify = TRUE)),
      error = function(e) NULL
    )
    if (length(v) == 0 || !is.numeric(v)) NA_real_ else unname(v[[1]])
  }
  if (is.null(fixest_family(fit))) {
    return(tibble::tibble(
      R2 = stat("r2"),
      R2_adjusted = stat("ar2"),
      R2_within = if (length(fit$fixef_vars) > 0) stat("wr2") else NA_real_,
      R2_within_adjusted = if (length(fit$fixef_vars) > 0) stat("war2") else NA_real_,
      RMSE = stat("rmse"),
      Sigma = sqrt(fit$sigma2 %||% NA_real_),
      AIC = stat("aic"),
      BIC = stat("bic")
    ))
  }
  # McFadden's pseudo-R2
  tibble::tibble(R2_McFadden = stat("pr2"), AIC = stat("aic"), BIC = stat("bic"))
}

#' Tests of the instruments of a fixest IV model, from fixest::fitstat()
#' @param empty an empty tibble with the columns of iv_tests()
#' @keywords internal
#' @noRd
fixest_iv_tests <- function(fit, empty) {
  fs <- tryCatch(
    fixest::fitstat(fit, ~ ivf + wh + sargan, simplify = FALSE),
    error = function(e) NULL
  )
  if (is.null(fs)) {
    return(empty)
  }
  rows <- purrr::imap(unclass(fs), \(s, name) {
    if (!is.list(s) || is.null(s$stat) || is.na(s$stat)) {
      return(NULL)
    }
    test <- if (startsWith(name, "ivf")) {
      "Weak_instruments"
    } else if (name == "wh") {
      "Wu_Hausman"
    } else {
      "Sargan"
    }
    tibble::tibble(
      test = test,
      term = if (test == "Weak_instruments") sub("^ivf[0-9]*::", "", name) else NA_character_,
      statistic = s$stat,
      df1 = s$df1 %||% s$df %||% NA_real_,
      df2 = if (test == "Sargan") NA_real_ else s$df2 %||% NA_real_,
      p = s$p
    )
  })
  dplyr::bind_rows(empty, unname(rows))
}

#' A fixest model with the standard errors that `vcov` asks for
#'
#' The model then has the degrees of freedom that go with them (e.g., the
#' number of clusters minus 1), which parameters::model_parameters() (0.31.0)
#' does not use when it is given `vcov`.
#' @param vcov,vcov_args as in apa_parameters(), or NULL to keep the model's
#'   own standard errors
#' @keywords internal
#' @noRd
fixest_use_vcov <- function(fit, vcov = NULL, vcov_args = NULL) {
  if (is.null(vcov)) {
    return(fit)
  }
  v <- insight::get_varcov(fit, vcov = vcov, vcov_args = vcov_args)
  out <- summary(fit, vcov = v)
  # fixest calls every matrix "Custom", but the note says how it was computed
  type <- attr(v, "vcov_type", exact = TRUE)
  if (!is.null(type)) {
    attr(out$cov.scaled, "vcov_type") <- type
  }
  out
}

#' Wald F test that some coefficients of a fixest model are all 0, with its
#' standard errors and degrees of freedom, or NULL
#' @keywords internal
#' @noRd
fixest_wald <- function(fit, coefs = NULL) {
  keep <- if (!is.null(coefs)) {
    paste0("^", gsub("([][{}()+*^$|\\\\?.])", "\\\\\\1", coefs), "$")
  }
  w <- tryCatch(
    if (is.null(keep)) {
      fixest::wald(fit, print = FALSE)
    } else {
      fixest::wald(fit, keep = keep, print = FALSE)
    },
    error = function(e) NULL
  )
  if (!is.list(w) || is.null(w$stat) || is.na(w$stat)) {
    return(NULL)
  }
  tibble::tibble(F = w$stat, df_diff = w$df1, df = w$df2, p = w$p)
}

# Kinds of fixest models ----

#' The family of a fixest GLM (NULL for linear models)
#' @keywords internal
#' @noRd
fixest_family <- function(fit) {
  if (identical(fit$method_type, "feols")) {
    return(NULL)
  }
  fam <- fit$family
  if (inherits(fam, "family")) {
    return(fam)
  }
  # fenegbin() and fepois() may store the family's name only
  family <- if (is.character(fam)) fam[1] else if (identical(fit$method, "fenegbin")) "negative binomial" else "poisson"
  list(family = family, link = "log")
}

#' The models of a fixest_multi object, as a list named for what differs
#' among them
#'
#' @returns named list of fixest models, with the attribute `varies`:
#'   `"lhs"`, `"sample"`, or `"rhs"`
#' @keywords internal
#' @noRd
fixest_multi_models <- function(fit, call = rlang::caller_env()) {
  info <- as.data.frame(fixest::models(fit))
  varying <- intersect(c("lhs", "sample", "rhs", "iv"), colnames(info))
  varying <- varying[vapply(varying, \(v) length(unique(info[[v]])) > 1, NA)]
  if (length(varying) > 1) {
    cli::cli_abort(
      c(
        "{.cls fixest_multi} objects in which more than one of the outcome, the sample, and the right-hand side differ are not supported.",
        i = "Select part of the object first, e.g., {.code fit[lhs = 1]} for the models of the first outcome, or {.code fit[sample = 1]} for those of the first sample."
      ),
      call = call
    )
  }
  models <- unname(as.list(fit))
  varies <- if (length(varying) == 0) "rhs" else varying
  formatter <- the$column_formats$Variable@formatter
  model_names <- switch(
    varies,
    lhs = formatter(info$lhs),
    sample = ifelse(
      info$sample == "Full sample",
      "Full sample",
      paste0(formatter(info$sample.var), ": ", formatter(info$sample))
    ),
    paste("Model", seq_along(models))
  )
  names(models) <- make.unique(model_names, sep = " ")
  attr(models, "varies") <- varies
  models
}

#' Is a fixest model an instrumental-variable model?
#' @keywords internal
#' @noRd
fixest_is_iv <- function(fit) {
  length(fit$iv_endo_names) > 0
}

# Note sentences of fixed-effects models ----

#' Note sentences of a fixest model: the model, its fixed effects, the
#' instruments, the standard errors, and N
#' @param vcov the `vcov` passed to apa_parameters(), or NULL
#' @keywords internal
#' @noRd
fixest_note_sentences <- function(fit, vcov = NULL) {
  fam <- fixest_family(fit)
  iv <- fixest_is_iv(fit)
  model <- if (iv) {
    "a two-stage least squares regression"
  } else if (is.null(fam)) {
    "a linear regression"
  } else if (fam$family == "poisson" && fam$link == "log") {
    "a Poisson regression"
  } else if (grepl("negative binomial|negbin", fam$family)) {
    "a negative binomial regression"
  } else if (fam$family %in% c("binomial", "quasibinomial") && fam$link == "logit") {
    "a logistic regression"
  } else {
    paste0(
      "a generalized linear model with a ", fam$family,
      " family and a ", link_name(fam$link), " link"
    )
  }
  fe <- fixest_fixef_text(fit)
  c(
    paste0(
      "Estimates are from ", model, fe,
      ", fit with the fixest package ",
      cite("bergeFastUserfriendlyEconometrics2026"), "."
    ),
    if (iv) iv_instrument_sentence(iv_variables(fit)),
    fixest_se_sentence(fit, vcov),
    fixest_removed_sentence(fit),
    n_sentence(fit$nobs)
  )
}

#' " with fixed effects for school (79 levels)", or ""
#' @keywords internal
#' @noRd
fixest_fixef_text <- function(fit) {
  vars <- fit$fixef_vars
  if (length(vars) == 0) {
    return("")
  }
  sizes <- fit$fixef_sizes[vars]
  parts <- paste0(
    display_names(vars, active_labels()),
    ifelse(
      is.na(sizes),
      "",
      paste0(" (", format(sizes, big.mark = ",", trim = TRUE), " levels)")
    )
  )
  paste0(" with fixed effects for ", and_list(parts))
}

#' How the standard errors were computed, from the model's covariance matrix
#' (or the one `vcov` asks for), or NULL for ordinary standard errors
#' @keywords internal
#' @noRd
fixest_se_sentence <- function(fit, vcov = NULL) {
  v <- tryCatch(
    if (is.null(vcov)) {
      stats::vcov(fit, attr = TRUE)
    } else {
      stats::vcov(fit, vcov = vcov, attr = TRUE)
    },
    error = function(e) NULL
  )
  type <- attr(v, "vcov_type", exact = TRUE)
  if (is.null(type) || identical(type, "IID")) {
    return(NULL)
  }
  if (startsWith(type, "Clustered")) {
    vars <- strsplit(sub("^Clustered \\((.*)\\)$", "\\1", type), " & ", fixed = TRUE)[[1]]
    g <- attr(v, "G", exact = TRUE)
    count <- if (length(vars) == 1 && length(g) == 1) {
      paste0(" (", format(g, big.mark = ",", trim = TRUE), " clusters)")
    } else {
      ""
    }
    return(paste0(
      "Standard errors are clustered by ",
      and_list(display_names(vars, active_labels())),
      count,
      "."
    ))
  }
  if (identical(type, "Custom")) {
    return("Standard errors are from a user-supplied covariance matrix.")
  }
  if (startsWith(type, "Heteroskedasticity")) {
    return("Standard errors are heteroskedasticity-robust.")
  }
  paste0("Standard errors are ", type, " estimates.")
}

#' The fixed-effect groups whose observations fixest dropped because their
#' effects could not be estimated, or NULL
#'
#' Counted by groups, because fixest's record of the dropped observations
#' also has those dropped for missing values.
#' @keywords internal
#' @noRd
fixest_removed_sentence <- function(fit) {
  removed <- fit$fixef_removed
  removed <- removed[lengths(removed) > 0]
  if (length(removed) == 0) {
    return(NULL)
  }
  n <- lengths(removed)
  groups <- paste0(
    format(n, big.mark = ",", trim = TRUE),
    ifelse(n == 1, " level of ", " levels of "),
    display_names(names(removed), active_labels())
  )
  paste0(
    "The observations in ",
    and_list(groups),
    " were dropped because the outcome did not vary within ",
    if (sum(n) == 1) "it" else "them",
    " or ",
    if (sum(n) == 1) "it" else "they",
    " had only one observation."
  )
}
