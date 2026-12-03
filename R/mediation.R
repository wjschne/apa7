# Causal mediation analysis tables ----

#' @details
#' For causal mediation analyses fit with [mediation::mediate()], the table
#' shows the indirect effect (the average causal mediation effect, ACME), the
#' direct effect (the average direct effect, ADE), the total effect, and the
#' proportion of the total effect that is mediated, each with its confidence
#' interval and *p*-value from the simulations (quasi-Bayesian or bootstrap).
#' When the indirect and direct effects differ between the treatment and
#' control conditions (e.g., with a treatment-by-mediator interaction, or a
#' logistic outcome model), they are averaged over the conditions by
#' default; `conditions = "separate"` shows them for each condition.
#' [apa_note()] names the treatment, mediator, and outcome, the treatment
#' and control values compared, how the confidence intervals were computed,
#' and *N*. For mediation estimated as defined parameters of a structural
#' equation model (e.g., `indirect := a*b` in lavaan), see the `lavaan`
#' method.
#' @param conditions for [mediation::mediate()] objects whose effects differ
#'   between the treatment and control conditions, `"average"` (default) for
#'   effects averaged over the conditions, or `"separate"` for the effects in
#'   each condition. Effects that do not differ are shown once either way.
#' @references
#' Imai, K., Keele, L., & Tingley, D. (2010). A general approach to causal
#' mediation analysis. *Psychological Methods, 15*(4), 309--334.
#' \doi{10.1037/a0020761}
#'
#' Tingley, D., Yamamoto, T., Hirose, K., Keele, L., & Imai, K. (2014).
#' mediation: R package for causal mediation analysis. *Journal of
#' Statistical Software, 59*(5). \doi{10.18637/jss.v059.i05}
#' @export
#' @rdname apa_parameters
#' @examples
#' \donttest{
#' if (requireNamespace("mediation", quietly = TRUE)) {
#'   # Does a job-search intervention reduce depression by raising
#'   # job-search self-efficacy?
#'   data(jobs, package = "mediation")
#'   fit_m <- lm(job_seek ~ treat + econ_hard + sex + age, data = jobs)
#'   fit_y <- lm(depress2 ~ treat + job_seek + econ_hard + sex + age, data = jobs)
#'   set.seed(1)
#'   med <- mediation::mediate(fit_m, fit_y, treat = "treat", mediator = "job_seek", sims = 100)
#'   apa_parameters(med)
#' }
#' }
apa_parameters.mediate <- function(
  fit,
  predictor_parameters = c("Parameter", "Coefficient", "CI", "p"),
  starred = NA,
  bolded = NA,
  column_formats = NULL,
  t_with_df = TRUE,
  conditions = c("average", "separate"),
  ...,
  labels = NULL
) {
  local_call_labels(labels, column_formats, fit$model.y)
  conditions <- rlang::arg_match(conditions)
  if (is.null(column_formats)) {
    column_formats <- the$column_formats
  }
  names(predictor_parameters) <- NULL

  d_b <- mediate_rows(fit, conditions)
  # The effects are differences on the outcome's scale, not coefficients
  column_formats$Coefficient@header <- "Effect"
  column_formats$Coefficient@abbreviation <- character(0)
  # Row labels are written here
  column_formats$Parameter@formatter <- \(x, ...) x

  format_apa_parameters(
    d_b,
    predictor_parameters = predictor_parameters,
    starred = starred,
    bolded = bolded,
    column_formats = column_formats,
    t_with_df = t_with_df,
    note = list(model_sentences = mediate_note_sentences(fit, conditions))
  )
}

#' Do the indirect and direct effects of a mediate object differ between the
#' treatment and control conditions?
#' @keywords internal
#' @noRd
mediate_effects_differ <- function(fit) {
  !isTRUE(all.equal(fit$d0, fit$d1)) || !isTRUE(all.equal(fit$z0, fit$z1))
}

#' Rows of a mediation table: effect, interval, and p-value of each effect
#' @keywords internal
#' @noRd
mediate_rows <- function(fit, conditions = "average") {
  row <- function(label, est, ci, p) {
    tibble::tibble(
      Parameter = label,
      Coefficient = unname(est),
      CI = fit$conf.level,
      CI_low = unname(ci[1]),
      CI_high = unname(ci[2]),
      p = unname(p)
    )
  }
  if (!mediate_effects_differ(fit)) {
    rows <- list(
      row("Indirect effect", fit$d0, fit$d0.ci, fit$d0.p),
      row("Direct effect", fit$z0, fit$z0.ci, fit$z0.p),
      row("Total effect", fit$tau.coef, fit$tau.ci, fit$tau.p),
      row("Proportion mediated", fit$n0, fit$n0.ci, fit$n0.p)
    )
  } else if (conditions == "average") {
    rows <- list(
      row("Indirect effect", fit$d.avg, fit$d.avg.ci, fit$d.avg.p),
      row("Direct effect", fit$z.avg, fit$z.avg.ci, fit$z.avg.p),
      row("Total effect", fit$tau.coef, fit$tau.ci, fit$tau.p),
      row("Proportion mediated", fit$n.avg, fit$n.avg.ci, fit$n.avg.p)
    )
  } else {
    rows <- list(
      row("Indirect effect (control)", fit$d0, fit$d0.ci, fit$d0.p),
      row("Indirect effect (treatment)", fit$d1, fit$d1.ci, fit$d1.p),
      row("Direct effect (control)", fit$z0, fit$z0.ci, fit$z0.p),
      row("Direct effect (treatment)", fit$z1, fit$z1.ci, fit$z1.p),
      row("Total effect", fit$tau.coef, fit$tau.ci, fit$tau.p),
      row("Proportion mediated (control)", fit$n0, fit$n0.ci, fit$n0.p),
      row("Proportion mediated (treatment)", fit$n1, fit$n1.ci, fit$n1.p)
    )
  }
  dplyr::bind_rows(rows)
}

#' Note sentences of a mediation table, written when the table is made
#' (FMT-9)
#' @keywords internal
#' @noRd
mediate_note_sentences <- function(fit, conditions = "average") {
  name <- function(x) variable_name_formatter(x)
  outcome <- tryCatch(
    insight::find_response(fit$model.y),
    error = function(e) NULL
  )
  value <- function(x) {
    x <- format(x, trim = TRUE)
    sub("^-", "\u2212", x)
  }
  sentences <- paste0(
    "Effects are from a causal mediation analysis ",
    cite(c("imaiGeneralApproachCausal2010", "tingleyMediationPackageCausal2014")),
    " of the effect of ", name(fit$treat),
    if (length(outcome) == 1) paste0(" on ", name(outcome)),
    " through ", name(fit$mediator),
    ", comparing ", name(fit$treat), " = ", value(fit$treat.value),
    " with ", value(fit$control.value), "."
  )
  sentences <- c(
    sentences,
    "The indirect effect is the average causal mediation effect (ACME), and the direct effect is the average direct effect (ADE)."
  )
  if (mediate_effects_differ(fit)) {
    sentences <- c(
      sentences,
      if (conditions == "average") {
        "The indirect and direct effects differ between the treatment and control conditions and are averaged over them."
      } else {
        "The indirect and direct effects differ between the treatment and control conditions and are shown for each."
      }
    )
  }
  ci_text <- if (isTRUE(fit$boot)) {
    paste0(
      if (identical(fit$boot.ci.type, "bca")) {
        "bias-corrected and accelerated bootstrap intervals"
      } else {
        "percentile bootstrap intervals"
      },
      " (", format(fit$sims, big.mark = ","), " resamples)"
    )
  } else {
    paste0("quasi-Bayesian intervals (", format(fit$sims, big.mark = ","), " simulations)")
  }
  sentences <- c(
    sentences,
    paste0(
      "Confidence intervals are ", ci_text,
      ", and *p*-values are from the same ",
      if (isTRUE(fit$boot)) "resamples." else "simulations."
    )
  )
  if (!is.null(fit$cluster)) {
    sentences <- c(sentences, "The simulations used cluster-robust standard errors.")
  } else if (isTRUE(fit$robustSE)) {
    sentences <- c(sentences, "The simulations used heteroskedasticity-consistent standard errors.")
  }
  # N comes last, in a sentence of its own (NOTE-6)
  c(sentences, n_sentence(fit$nobs))
}
