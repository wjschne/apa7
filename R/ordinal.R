# Parameter tables of ordinal models ----

#' @param thresholds for ordinal models, if `TRUE` (default), threshold (cutpoint) rows are displayed below the predictors. For `lavaan` models, if `TRUE`, a section for the thresholds of ordinal indicators is added (`FALSE` by default).
#' @details
#' For ordinal regression models (`MASS::polr` and `ordinal::clm`), coefficients are tested with Wald *z* tests. (`parameters` reports *t* for `polr`, but the test is asymptotically normal, and `clm` reports *z* for the same model.) With a logit link, exponentiated coefficients are cumulative odds ratios, labeled *OR*. Threshold rows show only the estimate, its standard error, and its confidence interval, because their exponentiated values are not odds ratios, and testing whether a threshold equals 0 is not meaningful. Confidence intervals (`"CI"`, `"Exp_CI"`) are Wald *z* intervals, consistent with the *z* tests.
#' @export
#' @rdname apa_parameters
#' @examples
#' \donttest{
#' if (requireNamespace("MASS", quietly = TRUE) &&
#'     requireNamespace("carData", quietly = TRUE)) {
#'   MASS::polr(poverty ~ gender + age, data = carData::WVS, Hess = TRUE) |>
#'     apa_parameters()
#' }
#' }
apa_parameters.polr <- function(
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
  thresholds = TRUE,
  ...,
  labels = NULL
) {
  local_call_labels(labels, column_formats, fit)
  check_model_class(fit, "apa_parameters", "polr")
  link <- if (fit$method == "logistic") "logit" else fit$method
  apa_parameters_ordinal(
    fit,
    link = link,
    predictor_parameters = predictor_parameters,
    starred = starred,
    bolded = bolded,
    column_formats = column_formats,
    t_with_df = t_with_df,
    exponentiate = exponentiate,
    thresholds = thresholds,
    ...
  )
}

#' @export
#' @rdname apa_parameters
apa_parameters.clm <- function(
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
  thresholds = TRUE,
  ...,
  labels = NULL
) {
  local_call_labels(labels, column_formats, fit)
  check_model_class(fit, "apa_parameters", "clm")
  # (parameters stops for models with redundant predictors)
  if (anyNA(fit$beta)) {
    estimated <- !is.na(fit$beta)
    fit$beta <- fit$beta[estimated]
    fit$aliased$beta <- fit$aliased$beta[estimated]
    fit$coefficients <- fit$coefficients[!is.na(fit$coefficients)]
  }
  apa_parameters_ordinal(
    fit,
    link = as.character(fit$link),
    predictor_parameters = predictor_parameters,
    starred = starred,
    bolded = bolded,
    column_formats = column_formats,
    t_with_df = t_with_df,
    exponentiate = exponentiate,
    thresholds = thresholds,
    ...
  )
}

# Parameters of ordinal cumulative link models ----

#' Parameters of ordinal cumulative link models
#' @param link link function ("logit", "probit", ...)
#' @keywords internal
#' @noRd
apa_parameters_ordinal <- function(
  fit,
  link,
  predictor_parameters,
  starred,
  bolded,
  column_formats,
  t_with_df,
  exponentiate,
  thresholds,
  ...,
  d_b = NULL,
  note = NULL
) {

  if (is.null(column_formats)) {
    column_formats <- the$column_formats
  }
  names(predictor_parameters) <- NULL

  if (is.null(exponentiate)) {
    exponentiate <- link == "logit"
  }

  # (Models whose coefficients parameters does not give are passed as `d_b`)
  d_b <- d_b %||% (parameters::model_parameters(fit, ...) |>
    tibble::as_tibble() |>
    dplyr::mutate(Parameter = format_model_terms(fit, .data$Parameter)))

  # Thresholds are "alpha" (polr) or "intercept" (clm)
  # (parameters gives no component when there are no predictors)
  is_threshold <- if ("Component" %in% colnames(d_b)) {
    d_b$Component %in% c("alpha", "intercept")
  } else {
    rep(TRUE, nrow(d_b))
  }

  # Wald tests of ordinal models are asymptotically normal
  if ("t" %in% colnames(d_b)) {
    d_b <- dplyr::rename(d_b, z = "t")
    # Wald z intervals, consistent with the z test
    if (all(c("CI", "CI_low", "CI_high", "SE") %in% colnames(d_b))) {
      crit <- stats::qnorm((1 + d_b$CI) / 2)
      d_b$CI_low <- d_b$Coefficient - crit * d_b$SE
      d_b$CI_high <- d_b$Coefficient + crit * d_b$SE
    }
  }
  d_b$p <- 2 * stats::pnorm(-abs(d_b$z))
  d_b$df_error <- NULL

  if (exponentiate) {
    d_b <- add_exp_columns(d_b, predictor_parameters)
    exp_columns <- intersect(
      c("Exp_Coefficient", "Exp_CI_low", "Exp_CI_high"),
      colnames(d_b)
    )
    d_b[is_threshold, exp_columns] <- NA
    if (link == "logit") {
      column_formats <- label_exp_columns(
        column_formats,
        c(header = "*OR*", latex = "$OR$", abbreviation = "cumulative odds ratio")
      )
    }
  }

  # Testing whether a threshold equals 0 is not meaningful
  d_b$z[is_threshold] <- NA
  d_b$p[is_threshold] <- NA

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
    note = c(
      note %||% list(
        n = model_n_sentence(fit),
        vcov = describe_vcov(list(...)[["vcov"]], list(...)[["vcov_args"]])
      ),
      list(thresholds = if (thresholds && any(is_threshold)) link)
    ),
    text = list(kind = "coefficients")
  )
}
