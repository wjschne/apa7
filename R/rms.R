# Regression models of the rms package ----

#' @details
#' Regression models fit with the rms package (`rms::ols()`, `rms::lrm()`,
#' and `rms::orm()`) are refit with the functions whose tables apa7 makes
#' (`stats::lm()`, a binomial `stats::glm()`, or `ordinal::clm()` for
#' ordinal outcomes), which give the same estimates, and get those tables.
#' The note says that the model was fit with rms. rms writes ordinal models
#' for the probability of a response at or above each level, so the
#' thresholds in the table (from `clm()`, for a response at or below each
#' level) are the negatives of the intercepts that rms reports; the slopes
#' are the same. Penalized models and terms that rms builds itself (e.g.,
#' `rcs()`, `pol()`, `lsp()`, and `strat()`) give an error.
#' @references
#' Harrell, F. E., Jr. (2026). *rms: Regression modeling strategies* (R
#' package version 8.3.0) \[Computer software\].
#' \doi{10.32614/CRAN.package.rms}
#' @export
#' @rdname apa_parameters
#' @examples
#' \donttest{
#' if (requireNamespace("rms", quietly = TRUE)) {
#'   # Binary logistic regression with rms
#'   rms::lrm(am ~ wt + hp, data = mtcars) |>
#'     apa_parameters()
#' }
#' }
apa_parameters.ols <- function(fit, ..., labels = NULL) {
  check_model_class(fit, "apa_parameters", "ols")
  refit <- rms_refit(fit)
  dots <- list(...)
  # (Some of rms's matrices are from the Matrix package)
  if (is.matrix(dots[["vcov"]]) || inherits(dots[["vcov"]], "Matrix")) {
    dots$vcov <- rms_refit_vcov(fit, refit, as.matrix(dots$vcov))
  }
  out <- rlang::inject(apa_parameters(refit, !!!dots, labels = labels))
  attr(out, "apa_note") <- add_rms_note_sentences(attr(out, "apa_note", exact = TRUE), list(refit))
  out
}

#' @export
#' @rdname apa_parameters
apa_parameters.lrm <- apa_parameters.ols

#' @export
#' @rdname apa_parameters
apa_parameters.orm <- apa_parameters.ols

#' @details
#' Regression models fit with the rms package (`rms::ols()`, `rms::lrm()`,
#' and `rms::orm()`) get the fit statistics of the models they are refit as
#' (see [apa_parameters()]): those of `lm` models for `ols()`, of binomial
#' `glm` models for `lrm()` with two outcome levels, and of `ordinal::clm()`
#' models for ordinal outcomes.
#' @param ... for models of the rms package, arguments passed to the method
#'   of the model they are refit as (e.g., `metrics`)
#' @export
#' @rdname apa_performance
apa_performance.ols <- function(fit, ...) {
  check_model_class(fit, "apa_performance", "ols")
  apa_performance(rms_refit(fit), ...)
}

#' @export
#' @rdname apa_performance
apa_performance.lrm <- apa_performance.ols

#' @export
#' @rdname apa_performance
apa_performance.orm <- apa_performance.ols

# Refitting rms models ----

#' Refit an rms model with the function whose table apa7 makes
#'
#' `ols()` becomes `lm()`, `lrm()` with two outcome levels a binomial
#' `glm()`, and other `lrm()` and `orm()` models `ordinal::clm()`, with the
#' link that matches the orm family (rms models P(Y >= y) and clm P(Y <= y),
#' so orm's log-log family is clm's complementary log-log link, and the
#' reverse). The refit keeps the formula, data, subset, weights, and
#' missing-value handling of the original call, and records the original
#' class in the attribute `apa7_rms`.
#' @param fit an `ols`, `lrm`, or `orm` model
#' @returns the refit model, or `fit` if it is not an rms model
#' @keywords internal
#' @noRd
rms_refit <- function(fit, call = rlang::caller_env()) {
  if (!inherits(fit, c("ols", "lrm", "orm"))) {
    return(fit)
  }
  stop_rms_unsupported(fit, call)
  kind <- class(fit)[1]
  env <- environment(stats::formula(fit)) %||% parent.frame()
  original <- fit$call
  data <- if (!is.null(original$data)) {
    tryCatch(eval(original$data, env), error = function(e) stop_rms_refit(kind, e, call))
  }
  f <- stats::formula(fit)
  ordinal <- kind == "orm" || (kind == "lrm" && length(fit$non.slopes %||% 1) == 1 && fit$non.slopes > 1)

  new_call <- if (kind == "ols") {
    rlang::call2(quote(stats::lm), formula = f)
  } else if (!ordinal) {
    rlang::call2(quote(stats::glm), formula = f, family = quote(stats::binomial()))
  } else {
    rlang::check_installed("ordinal", reason = "to make tables of rms models of ordinal outcomes.")
    link <- if (kind == "lrm") {
      "logit"
    } else {
      switch(fit$family %||% "logistic",
        logistic = "logit",
        probit = "probit",
        loglog = "cloglog",
        cloglog = "loglog",
        cauchit = "cauchit",
        cli::cli_abort("orm models of the {.val {fit$family}} family are not supported.", call = call)
      )
    }
    # clm needs an ordered factor as the outcome
    y_name <- all.vars(f[[2]])
    if (!is.null(data) && length(y_name) == 1 && identical(f[[2]], as.name(y_name)) &&
      !is.factor(data[[y_name]])) {
      data[[y_name]] <- ordered(data[[y_name]])
    } else if (!identical(f[[2]], as.name(y_name[1])) || is.null(data)) {
      f[[2]] <- rlang::call2("ordered", f[[2]])
    }
    rlang::call2(quote(ordinal::clm), formula = f, link = link)
  }
  if (!is.null(data)) {
    new_call$data <- data
  }
  for (arg in c("subset", "weights", "na.action")) {
    if (!is.null(original[[arg]])) {
      new_call[[arg]] <- original[[arg]]
    }
  }
  refit <- tryCatch(eval(new_call, env), error = function(e) stop_rms_refit(kind, e, call))
  attr(refit, "apa7_rms") <- kind
  refit
}

#' Covariance matrix of an rms model (e.g., from `rms::robcov()`) for its refit
#'
#' rms names its coefficients differently (e.g., "Intercept"), and the
#' thresholds of `ordinal::clm()` are the negatives of its intercepts.
#' @param vcov matrix given by the user
#' @returns the matrix with the names (and signs) of the refit model
#' @keywords internal
#' @noRd
rms_refit_vcov <- function(fit, refit, vcov, call = rlang::caller_env()) {
  coefs <- stats::coef(refit)
  if (identical(rownames(vcov), names(coefs))) {
    return(vcov)
  }
  signs <- rep(1, length(coefs))
  if (inherits(refit, "clm")) {
    signs[seq_along(refit$alpha)] <- -1
  }
  same <- all(dim(vcov) == length(coefs)) &&
    isTRUE(all.equal(unname(stats::coef(fit)), unname(coefs * signs), tolerance = 1e-2))
  if (!same) {
    kind <- class(fit)[1]
    cli::cli_abort(
      c(
        "The covariance matrix in {.arg vcov} does not match the coefficients of the {.cls {kind}} model.",
        i = "It needs a row and a column for each of the {length(coefs)} coefficients, in the order of the model.",
        i = if (kind == "orm") "{.code vcov(fit, intercepts = \"all\")} includes every intercept."
      ),
      call = call
    )
  }
  vcov <- vcov * outer(signs, signs)
  dimnames(vcov) <- list(names(coefs), names(coefs))
  vcov
}

#' Stop when an rms model cannot be refit (e.g., its data are gone)
#' @keywords internal
#' @noRd
stop_rms_refit <- function(kind, error, call) {
  cli::cli_abort(
    c(
      "The {.cls {kind}} model could not be refit for its table.",
      x = conditionMessage(error),
      i = "Its data must still exist where the model was fit."
    ),
    call = call
  )
}

#' Stop for rms models that a refit would not reproduce
#' @keywords internal
#' @noRd
stop_rms_unsupported <- function(fit, call = rlang::caller_env()) {
  penalty <- unlist(fit$penalty)
  if ((length(penalty) > 0 && any(penalty > 0)) || !is.null(fit$penalty.matrix) && any(fit$penalty.matrix != 0)) {
    cli::cli_abort(
      "Penalized {.cls {class(fit)[1]}} models are not supported.",
      call = call
    )
  }
  assume <- fit$Design$assume
  special <- !assume %in% c("asis", "category", "interaction")
  if (any(special)) {
    terms <- fit$Design$name[special]
    cli::cli_abort(
      c(
        "{.cls {class(fit)[1]}} models with terms that rms builds itself are not supported yet.",
        x = "{cli::qty(length(terms))}Term{?s} {.val {terms}} {cli::qty(length(terms))}{?is/are} {.val {unique(assume[special])}}.",
        i = "Their coefficients are the parts of a spline, polynomial, or other basis. {.code anova(fit)} tests each term as a whole."
      ),
      call = call
    )
  }
  invisible(fit)
}

#' Refit the rms models in a list of models
#' @keywords internal
#' @noRd
rms_refits <- function(models, call = rlang::caller_env()) {
  purrr::map(models, \(m) rms_refit(m, call = call))
}

# Note sentences of rms models ----

#' Note sentences of models refit from rms: the package, and for ordinal
#' models the sign of the thresholds
#' @param models refit models (with the attribute `apa7_rms`)
#' @returns character vector, empty if no model came from rms
#' @keywords internal
#' @noRd
rms_note_sentences <- function(models) {
  kinds <- purrr::map(models, \(m) attr(m, "apa7_rms", exact = TRUE)) |>
    unlist()
  if (length(kinds) == 0) {
    return(character(0))
  }
  ordinal <- any(purrr::map_lgl(models, \(m) inherits(m, "clm") && !is.null(attr(m, "apa7_rms", exact = TRUE))))
  c(
    paste0(
      if (length(models) > 1) "The models were fit " else "The model was fit ",
      "with the rms package ",
      cite("harrellRmsRegressionModeling2026"),
      "."
    ),
    if (ordinal) "The thresholds are the negatives of the intercepts that rms reports, which are for a response at or above each level.",
    rms_link_sentence(models)
  )
}

#' For orm models of the log-log families: the link of the table is the
#' other one, because it is written for a response at or below each level
#' @keywords internal
#' @noRd
rms_link_sentence <- function(models) {
  families <- purrr::map_chr(models, \(m) {
    if (identical(attr(m, "apa7_rms", exact = TRUE), "orm") && inherits(m, "clm")) m$link else NA_character_
  })
  if (any(families %in% "cloglog")) {
    "The log-log family of rms, for a response at or above each level, is the complementary log-log link for a response at or below each level."
  } else if (any(families %in% "loglog")) {
    "The complementary log-log family of rms, for a response at or above each level, is the log-log link for a response at or below each level."
  }
}

#' Add the rms sentences to a note record, before the sample size
#' @keywords internal
#' @noRd
add_rms_note_sentences <- function(record, models) {
  sentences <- rms_note_sentences(models)
  if (length(sentences) == 0 || is.null(record)) {
    return(record)
  }
  if (length(record$n) > 0) {
    record$n <- c(sentences, record$n)
  } else {
    record$model_sentences <- c(sentences, record$model_sentences)
  }
  record
}
