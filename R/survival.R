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
  ...
) {
  if (is.null(column_formats)) {
    column_formats <- the$column_formats
  }
  names(predictor_parameters) <- NULL

  d_b <- parameters::model_parameters(fit, ...) |>
    tibble::as_tibble()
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
    note = list(
      vcov = describe_vcov(list(...)$vcov),
      model_sentences = cox_note_sentences(fit)
    )
  )
}

#' @details
#' For Cox proportional hazards models (`survival::coxph`), `R2` is
#' Nagelkerke's pseudo-*R*^2^ and `Concordance` is the concordance index
#' (Harrell's *C*): the proportion of pairs of cases in which the case with
#' the higher predicted risk had the event sooner. The default metrics are
#' `R2`, `Concordance`, and `AIC`. Nested models are compared with likelihood
#' ratio tests in [apa_performance_comparison()].
#' @export
#' @rdname apa_performance
apa_performance.coxph <- function(
  fit,
  metrics = c("R2", "Concordance", "AIC"),
  column_formats = NULL
) {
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
    tibble::as_tibble()
  d$Concordance <- unname(fit$concordance[["concordance"]])
  format_performance(d, metrics, column_formats)
}

#' Note sentences for Cox models
#' @keywords internal
#' @noRd
cox_note_sentences <- function(fit) {
  paste0(
    "Estimates are from a Cox proportional hazards model ",
    cite("coxRegressionModelsLifetables1972"),
    ". *N* = ",
    format(fit$n, big.mark = ","),
    ", with ",
    format(fit$nevent, big.mark = ","),
    if (fit$nevent == 1) " event." else " events."
  )
}
