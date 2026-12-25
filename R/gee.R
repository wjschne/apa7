# GEE parameter tables ----

#' @param correlation_rows for generalized estimating equations
#'   (`geepack::geeglm`), whether the estimated parameters of the working
#'   correlation are shown below the coefficients. If `NULL` (default), they
#'   are shown when there is a single parameter (\eqn{\alpha}{alpha} of exchangeable and
#'   AR(1) structures), and not for unstructured correlations, which have one
#'   for each pair of occasions.
#' @details
#' For generalized estimating equations fit with `geepack::geeglm()`,
#' coefficients are shown as for `glm` models, with exponentiated
#' coefficients for logit and log links, and tested with Wald *z* tests
#' (*z*^2^ is geepack's Wald statistic). Standard errors are geepack's
#' robust (sandwich) estimates, or its jackknife estimates if the model was
#' fit with them (`std.err`). The estimated parameters of the working
#' correlation are shown below the coefficients, with their standard errors
#' but no tests (`correlation_rows`; when they are not shown, a single
#' \eqn{\alpha}{alpha} is given in the note). [apa_note()] names the link, the
#' working correlation, the kind of standard errors, and the numbers of
#' observations and clusters. Lists of models are compared with Wald tests
#' of the terms added to the previous model (from geepack's `anova()`) and
#' by QIC, because GEE models have no likelihood.
#' @references
#' Halekoh, U., Højsgaard, S., & Yan, J. (2006). The R package geepack for
#' generalized estimating equations. *Journal of Statistical Software,
#' 15*(2). \doi{10.18637/jss.v015.i02}
#'
#' Liang, K.-Y., & Zeger, S. L. (1986). Longitudinal data analysis using
#' generalized linear models. *Biometrika, 73*(1), 13--22.
#' \doi{10.1093/biomet/73.1.13}
#'
#' Pan, W. (2001). Akaike's information criterion in generalized estimating
#' equations. *Biometrics, 57*(1), 120--125.
#' \doi{10.1111/j.0006-341X.2001.00120.x}
#' @export
#' @rdname apa_parameters
#' @examples
#' # Generalized estimating equations
#' \donttest{
#' if (requireNamespace("geepack", quietly = TRUE)) {
#'   data(ohio, package = "geepack")
#'   fit_gee <- geepack::geeglm(
#'     resp ~ age + smoke,
#'     id = id,
#'     data = ohio,
#'     family = binomial,
#'     corstr = "exchangeable"
#'   )
#'   apa_parameters(fit_gee)
#' }
#' }
apa_parameters.geeglm <- function(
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
  ci = .95,
  correlation_rows = NULL,
  ...,
  labels = NULL
) {
  local_call_labels(labels, column_formats, fit)
  check_model_class(fit, "apa_parameters", "geeglm")
  rlang::check_installed("geepack", reason = "for tables of generalized estimating equations.")
  if (is.null(column_formats)) {
    column_formats <- the$column_formats
  }
  names(predictor_parameters) <- NULL
  link <- stats::family(fit)$link
  if (is.null(exponentiate)) {
    exponentiate <- link %in% c("logit", "log")
  }

  s <- summary(fit)
  co <- s$coefficients
  half <- stats::qnorm(1 - (1 - ci) / 2) * co[, "Std.err"]
  d_b <- tibble::tibble(
    Parameter = column_formats$Parameter@formatter(
      pretty_parameter_names(fit, rownames(co))
    ),
    Coefficient = co[, "Estimate"],
    SE = co[, "Std.err"],
    CI = ci,
    CI_low = co[, "Estimate"] - half,
    CI_high = co[, "Estimate"] + half,
    z = co[, "Estimate"] / co[, "Std.err"],
    p = co[, "Pr(>|W|)"]
  )
  if (exponentiate) {
    d_b <- add_exp_columns(d_b, predictor_parameters)
    column_formats <- label_exp_columns(column_formats, exp_coefficient_label(fit))
  }

  # The working correlation is not a coefficient, so apa_text() leaves it out
  text <- text_record(
    d_b,
    column_formats,
    list(kind = "coefficients", names = rownames(co)),
    labels = d_b$Parameter
  )

  # Working correlation parameters, without tests
  corr <- s$corr
  if (is.null(correlation_rows)) {
    correlation_rows <- !is.null(corr) && nrow(corr) == 1
  }
  if (isTRUE(correlation_rows) && !is.null(corr) && nrow(corr) > 0) {
    d_b <- dplyr::bind_rows(
      d_b,
      tibble::tibble(
        Parameter = gee_correlation_labels(rownames(corr)),
        Coefficient = corr[, "Estimate"],
        SE = corr[, "Std.err"]
      )
    )
  }

  # Names were formatted above
  column_formats$Parameter@formatter <- \(x, ...) x

  format_apa_parameters(
    d_b,
    predictor_parameters = predictor_parameters,
    starred = starred,
    bolded = bolded,
    column_formats = column_formats,
    t_with_df = t_with_df,
    note = list(
      model_sentences = gee_note_sentences(
        fit,
        corr = corr,
        alpha_in_note = !isTRUE(correlation_rows)
      )
    )
  ) |>
    labels_formatted() |>
    set_text(text)
}

# Parameter tables of gee models ----

#' @details
#' Generalized estimating equations fit with `gee::gee()` get the table of
#' `geepack::geeglm()` models, with robust (sandwich) standard errors by
#' default (`se = "naive"` for gee's model-based ones) and Wald *z* tests.
#' gee does not estimate standard errors of the working correlation, so its
#' rows show the estimates only. Lists of models are compared with Wald
#' \eqn{\chi^2}{chi^2} tests of the coefficients each model adds, from the
#' covariance matrix of the larger model (as geepack's `anova()` does), and
#' by QIC, computed as `geepack::QIC()` computes it (Pan, 2001).
#' @references
#' Carey, V. J. (2026). *gee: Generalized estimation equation solver* (R
#' package version 4.13-31). \doi{10.32614/CRAN.package.gee}
#' @export
#' @rdname apa_parameters
#' @examples
#' # Generalized estimating equations fit with the gee package
#' \donttest{
#' if (requireNamespace("gee", quietly = TRUE) &&
#'   requireNamespace("geepack", quietly = TRUE)) {
#'   data(ohio, package = "geepack")
#'   fit_gee2 <- gee::gee(
#'     resp ~ age + smoke,
#'     id = id,
#'     data = ohio,
#'     family = binomial,
#'     corstr = "exchangeable",
#'     silent = TRUE
#'   )
#'   apa_parameters(fit_gee2)
#' }
#' }
apa_parameters.gee <- function(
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
  ci = .95,
  se = c("robust", "naive"),
  correlation_rows = NULL,
  ...,
  labels = NULL
) {
  local_call_labels(labels, column_formats, fit)
  check_model_class(fit, "apa_parameters", "gee")
  rlang::check_installed("gee", reason = "for tables of generalized estimating equations.")
  se <- match.arg(se)
  if (is.null(column_formats)) {
    column_formats <- the$column_formats
  }
  names(predictor_parameters) <- NULL
  link <- fit$family$link
  if (is.null(exponentiate)) {
    exponentiate <- link %in% c("logit", "log")
  }

  b <- stats::coef(fit)
  v <- gee_vcov(fit, se)
  sd <- sqrt(diag(v))
  half <- stats::qnorm(1 - (1 - ci) / 2) * sd
  z <- b / sd
  d_b <- tibble::tibble(
    Parameter = column_formats$Parameter@formatter(
      pretty_parameter_names(fit, names(b))
    ),
    Coefficient = unname(b),
    SE = unname(sd),
    CI = ci,
    CI_low = unname(b - half),
    CI_high = unname(b + half),
    z = unname(z),
    p = unname(2 * stats::pnorm(-abs(z)))
  )
  if (exponentiate) {
    d_b <- add_exp_columns(d_b, predictor_parameters)
    column_formats <- label_exp_columns(column_formats, exp_coefficient_label(fit))
  }

  # The working correlation is not a coefficient, so apa_text() leaves it out
  text <- text_record(
    d_b,
    column_formats,
    list(kind = "coefficients", names = names(b)),
    labels = d_b$Parameter
  )

  # Working correlation parameters (gee estimates no standard errors for them)
  alpha <- gee_working_parameters(fit)
  if (is.null(correlation_rows)) {
    correlation_rows <- length(alpha) == 1
  }
  if (isTRUE(correlation_rows) && length(alpha) > 0) {
    d_b <- dplyr::bind_rows(
      d_b,
      tibble::tibble(
        Parameter = gee_correlation_labels(names(alpha)),
        Coefficient = unname(alpha)
      )
    )
  }

  # Names were formatted above
  column_formats$Parameter@formatter <- \(x, ...) x

  format_apa_parameters(
    d_b,
    predictor_parameters = predictor_parameters,
    starred = starred,
    bolded = bolded,
    column_formats = column_formats,
    t_with_df = t_with_df,
    note = list(
      model_sentences = gee_gee_note_sentences(
        fit,
        se = se,
        alpha_in_note = !isTRUE(correlation_rows)
      )
    )
  ) |>
    labels_formatted() |>
    set_text(text)
}

# GEE fit statistics and comparisons ----

#' @details
#' For generalized estimating equations (`geepack::geeglm`), the default
#' metrics are `QIC` and `QICu` (Pan, 2001), from `geepack::QIC()`; `"all"`
#' adds `CIC`. GEE models have no likelihood, so there is no *AIC* or
#' likelihood-based *R*^2^.
#' @export
#' @rdname apa_performance
apa_performance.geeglm <- function(
  fit,
  metrics = c("QIC", "QICu"),
  column_formats = NULL,
  labels = NULL
) {
  local_call_labels(labels, column_formats, fit)
  check_model_class(fit, "apa_performance", "geeglm")
  rlang::check_installed("geepack", reason = "for the QIC of generalized estimating equations.")
  if (is.null(column_formats)) {
    column_formats <- the$column_formats
  }
  names(metrics) <- NULL
  if (any(metrics == "all")) {
    metrics <- c("QIC", "QICu", "CIC")
  }
  d <- gee_performance(fit)
  format_performance(d, metrics, column_formats) |>
    add_fit_text(fit, d, column_formats)
}

#' @details
#' For generalized estimating equations fit with `gee::gee()`, the metrics
#' are the same, computed as `geepack::QIC()` computes them: the model is
#' refit with an independence working correlation, whose model-based
#' covariance matrix enters the penalty of QIC.
#' @export
#' @rdname apa_performance
apa_performance.gee <- function(
  fit,
  metrics = c("QIC", "QICu"),
  column_formats = NULL,
  labels = NULL
) {
  local_call_labels(labels, column_formats, fit)
  check_model_class(fit, "apa_performance", "gee")
  rlang::check_installed("gee", reason = "for the QIC of generalized estimating equations.")
  if (is.null(column_formats)) {
    column_formats <- the$column_formats
  }
  names(metrics) <- NULL
  if (any(metrics == "all")) {
    metrics <- c("QIC", "QICu", "CIC")
  }
  d <- gee_performance(fit)
  format_performance(d, metrics, column_formats) |>
    add_fit_text(fit, d, column_formats)
}

# Working correlation labels ----

#' "Working correlation (*&alpha;*)" or, for unstructured correlations,
#' "Working correlation (*&alpha;*~1,2~)", and for lags of gee::gee AR-M
#' correlations, "Working correlation, lag 1 (*&alpha;*)"
#' @keywords internal
#' @noRd
gee_correlation_labels <- function(names) {
  index <- sub("^alpha[.]?", "", names)
  index <- gsub(":", ",", index, fixed = TRUE)
  lag <- startsWith(index, "lag ")
  out <- ifelse(
    nzchar(index),
    paste0("Working correlation (*&alpha;*~", index, "~)"),
    "Working correlation (*&alpha;*)"
  )
  out[lag] <- paste0("Working correlation, ", index[lag], " (*&alpha;*)")
  out
}

# Coefficients and working correlations of gee models ----

#' Covariance matrix of the coefficients of a gee::gee model: the robust
#' (sandwich) or the naive (model-based) estimate
#' @keywords internal
#' @noRd
gee_vcov <- function(fit, se = "robust") {
  if (identical(se, "naive")) fit$naive.variance else fit$robust.variance
}

#' The estimated parameters of a gee::gee model's working correlation, named
#' as geepack names them ("alpha" for one parameter and "alpha.1:2" for each
#' pair of occasions of an unstructured correlation), and "alpha.lag 1", ...
#' for the lags of AR-M and M-dependent correlations
#' @keywords internal
#' @noRd
gee_working_parameters <- function(fit) {
  r <- fit$working.correlation
  corstr <- fit$model$corstr
  m <- fit$model$M %||% 1
  if (corstr %in% c("Independent", "Fixed") || is.null(r) || nrow(r) < 2) {
    return(numeric(0))
  }
  if (corstr == "Exchangeable") {
    return(c(alpha = r[1, 2]))
  }
  if (corstr %in% c("AR-M", "Stationary_M_dependent")) {
    lags <- r[1, 1 + seq_len(min(m, nrow(r) - 1))]
    names(lags) <- if (length(lags) == 1) "alpha" else paste0("alpha.lag ", seq_along(lags))
    return(lags)
  }
  # Unstructured and nonstationary correlations: one for each pair
  pairs <- which(upper.tri(r), arr.ind = TRUE)
  pairs <- pairs[order(pairs[, "row"], pairs[, "col"]), , drop = FALSE]
  out <- r[pairs]
  names(out) <- paste0("alpha.", pairs[, "row"], ":", pairs[, "col"])
  out
}

# Note sentences ----

#' Note sentences of a GEE model
#' @param corr the estimated correlation parameters (summary(fit)$corr)
#' @param alpha_in_note whether to give the estimate of a single correlation
#'   parameter in the note (when it is not in the table)
#' @keywords internal
#' @noRd
gee_note_sentences <- function(fit, corr = NULL, alpha_in_note = FALSE) {
  corstr <- fit$corstr
  structure_text <- switch(
    corstr,
    independence = "an independence",
    exchangeable = "an exchangeable",
    ar1 = "a first-order autoregressive (AR(1))",
    unstructured = "an unstructured",
    userdefined = "a user-defined",
    fixed = "a fixed",
    paste0("a ", corstr)
  )
  alpha <- if (alpha_in_note && !is.null(corr) && nrow(corr) == 1) corr[1, "Estimate"]
  se_text <- switch(
    if (is.null(fit$std.err)) "san.se" else fit$std.err,
    san.se = "robust (sandwich) estimates",
    jack = "approximate jackknife estimates",
    j1s = "one-step jackknife estimates",
    fij = "fully iterated jackknife estimates",
    "robust estimates"
  )
  gee_sentences(
    link = stats::family(fit)$link,
    structure_text = structure_text,
    alpha = alpha,
    package_text = paste0("geepack ", cite("halekohPackageGeepackGeneralized2006")),
    se_text = se_text,
    n = stats::nobs(fit),
    id = fit$id
  )
}

#' Note sentences of a gee::gee model
#' @param se `"robust"` or `"naive"`
#' @param alpha_in_note whether to give the estimate of a single correlation
#'   parameter in the note (when it is not in the table)
#' @keywords internal
#' @noRd
gee_gee_note_sentences <- function(fit, se = "robust", alpha_in_note = FALSE) {
  corstr <- fit$model$corstr
  m <- fit$model$M %||% 1
  structure_text <- switch(
    corstr,
    Independent = "an independence",
    Exchangeable = "an exchangeable",
    `AR-M` = if (m == 1) {
      "a first-order autoregressive (AR(1))"
    } else {
      paste0("an autoregressive (AR(", m, "))")
    },
    Unstructured = "an unstructured",
    Stationary_M_dependent = paste0("a stationary ", m, "-dependent"),
    Non_Stationary_M_dependent = paste0("a nonstationary ", m, "-dependent"),
    Fixed = "a fixed",
    paste0("a ", corstr)
  )
  alpha <- gee_working_parameters(fit)
  gee_sentences(
    link = fit$family$link,
    structure_text = structure_text,
    alpha = if (alpha_in_note && length(alpha) == 1) alpha[[1]],
    package_text = paste0("the gee package ", cite("careyGeeGeneralizedEstimation2026")),
    se_text = if (identical(se, "naive")) {
      "model-based (naive) estimates"
    } else {
      "robust (sandwich) estimates"
    },
    n = fit$nobs,
    id = fit$id
  )
}

#' Note sentences of GEE models: the method, link, and working correlation;
#' the standard errors; and N with the clusters
#' @param alpha the estimate of a single correlation parameter to give in the
#'   note, or NULL
#' @param package_text the package that fit the model, with its citation
#' @param id the cluster of each observation
#' @keywords internal
#' @noRd
gee_sentences <- function(link, structure_text, alpha, package_text, se_text, n, id) {
  alpha_text <- if (!is.null(alpha)) {
    paste0(" (*&alpha;* = ", the$trim_leading_zero(alpha), ")")
  } else {
    ""
  }
  cluster_sizes <- table(id)
  c(
    paste0(
      "Estimates are from generalized estimating equations ",
      cite("liangLongitudinalDataAnalysis1986"),
      " with a ",
      link_name(link),
      " link and ",
      structure_text,
      " working correlation",
      alpha_text,
      ", fit with ",
      package_text,
      "."
    ),
    paste0("Standard errors are ", se_text, "."),
    n_sentence(
      n,
      paste0(
        " observations in ",
        format(length(cluster_sizes), big.mark = ","),
        " clusters (",
        if (length(unique(cluster_sizes)) == 1) {
          paste0(max(cluster_sizes), " per cluster")
        } else {
          paste0("up to ", max(cluster_sizes), " per cluster")
        },
        ")"
      )
    )
  )
}

# QIC and Wald tests of GEE models ----

#' QIC, QICu, and CIC of a GEE model
#' @keywords internal
#' @noRd
gee_performance <- function(fit) {
  if (!inherits(fit, "geeglm")) {
    return(gee_gee_performance(fit))
  }
  # QIC() refits the model from its call (with an independence working
  # correlation), so the call gets the formula and the data themselves rather
  # than names that may not be found where it is evaluated
  f <- stats::formula(fit)
  fit$call$formula <- f
  if (!is.null(fit$data)) {
    fit$call$data <- fit$data
  }
  q <- geepack::QIC(fit, env = environment(f))
  tibble::tibble(
    QIC = unname(q[["QIC"]]),
    QICu = unname(q[["QICu"]]),
    CIC = unname(q[["CIC"]])
  )
}

#' Wald tests of the terms each GEE model adds to the previous one (the first
#' row is empty), from geepack's anova()
#' @keywords internal
#' @noRd
gee_wald_tests <- function(models, se = "robust") {
  rows <- purrr::map(seq_along(models), \(i) {
    if (i == 1) {
      return(tibble::tibble(Chi2 = NA_real_, df = NA_real_, p = NA_real_))
    }
    if (inherits(models[[i]], "geeglm") && inherits(models[[i - 1]], "geeglm")) {
      a <- run_test(quiet_output(stats::anova(models[[i]], models[[i - 1]])))
      if (is.null(a)) {
        return(tibble::tibble(Chi2 = NA_real_, df = NA_real_, p = NA_real_))
      }
      return(tibble::tibble(Chi2 = a$X2[1], df = a$Df[1], p = a[["P(>|Chi|)"]][1]))
    }
    added <- setdiff(names(stats::coef(models[[i]])), names(stats::coef(models[[i - 1]])))
    if (!all(names(stats::coef(models[[i - 1]])) %in% names(stats::coef(models[[i]])))) {
      added <- character(0)
    }
    gee_coef_wald(models[[i]], added, se)
  })
  dplyr::bind_rows(rows)
}

#' Wald chi-square test that some coefficients of a gee::gee model are all
#' 0, from its robust (or naive) covariance matrix
#' @keywords internal
#' @noRd
gee_coef_wald <- function(fit, coefs, se = "robust") {
  if (length(coefs) == 0) {
    return(tibble::tibble(Chi2 = NA_real_, df = NA_real_, p = NA_real_))
  }
  b <- stats::coef(fit)[coefs]
  v <- gee_vcov(fit, se)[coefs, coefs, drop = FALSE]
  chi2 <- run_test(drop(t(b) %*% solve(v, b)), NA_real_)
  q <- length(coefs)
  tibble::tibble(Chi2 = chi2, df = q, p = stats::pchisq(chi2, q, lower.tail = FALSE))
}

#' QIC, QICu, and CIC of a gee::gee model, computed as geepack::QIC() computes
#' them for geeglm models (Pan, 2001): the quasi-likelihood of the model, and
#' the trace of the product of the inverse model-based covariance matrix of
#' a refit with an independence working correlation and the model's robust
#' covariance matrix
#' @keywords internal
#' @noRd
gee_gee_performance <- function(fit) {
  mu <- fit$fitted.values
  y <- fit$y
  family <- fit$family$family
  quasi <- switch(
    family,
    poisson = sum(y * log(mu) - mu),
    gaussian = sum((y - mu)^2 / -2),
    binomial = sum(y * log(mu / (1 - mu)) + log(1 - mu)),
    Gamma = sum(-y / (mu - log(mu))),
    NA_real_
  )
  # The refit gets the formula and data themselves, so that names in the call
  # need not be found where it is evaluated
  call <- fit$call
  f <- stats::formula(fit)
  call$formula <- f
  call$corstr <- "independence"
  call$Mv <- NULL
  call$R <- NULL
  call$silent <- TRUE
  # gee prints its initial estimates, which are not wanted here
  indep <- tryCatch(
    {
      utils::capture.output(out <- suppressMessages(eval(call, environment(f))))
      out
    },
    error = function(e) NULL
  )
  trace <- if (is.null(indep)) {
    NA_real_
  } else {
    sum(diag(solve(indep$naive.variance) %*% fit$robust.variance))
  }
  params <- length(stats::coef(fit))
  tibble::tibble(
    QIC = -2 * (quasi - trace),
    QICu = -2 * (quasi - params),
    CIC = trace
  )
}
