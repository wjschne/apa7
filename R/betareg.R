# Beta regression tables ----

#' @param component_headings for models with two components, if `TRUE`
#'   (default), each component is introduced by a heading row, with its
#'   coefficients indented below it. If `FALSE`, there are no heading rows, and
#'   the second component's coefficients are labeled instead: "Precision: " for
#'   the precision model of beta regression models (`betareg::betareg`), and
#'   "Zero-inflation: " or "Zero hurdle: " for the zero model of zero-inflated
#'   and hurdle models (`pscl::zeroinfl`, `pscl::hurdle`).
#' @details
#' For beta regression models (`betareg::betareg`), which model outcomes
#' between 0 and 1 (e.g., proportions), the mean model and the precision
#' model (\eqn{\phi}{phi}) are each introduced by a heading row ("Mean model"
#' and "Precision model"). Coefficients are tested with Wald *z* tests. With
#' a logit link for the mean (the default), mean coefficients are log odds of
#' the mean proportion, and their exponentiated values (shown by default) are
#' odds ratios, labeled *OR*. Precision coefficients are not exponentiated.
#' Higher precision means less variability around the mean. A constant
#' precision (a model without a `|` part, as in `y ~ x`) is shown as one
#' \eqn{\phi}{phi} row with its estimate and standard error, without a test.
#' [apa_note()] names the links and gives the number of cases.
#' @references
#' Ferrari, S. L. P., & Cribari-Neto, F. (2004). Beta regression for
#' modelling rates and proportions. *Journal of Applied Statistics, 31*(7),
#' 799--815. \doi{10.1080/0266476042000214501}
#'
#' Smithson, M., & Verkuilen, J. (2006). A better lemon squeezer?
#' Maximum-likelihood regression with beta-distributed dependent variables.
#' *Psychological Methods, 11*(1), 54--71. \doi{10.1037/1082-989X.11.1.54}
#' @export
#' @rdname apa_parameters
#' @examples
#' \donttest{
#' if (requireNamespace("betareg", quietly = TRUE)) {
#'   data("ReadingSkills", package = "betareg")
#'   d <- ReadingSkills
#'   d$dyslexia <- factor(d$dyslexia, levels = c("no", "yes"))
#'   # Reading accuracy, with the precision depending on dyslexia and IQ
#'   betareg::betareg(accuracy ~ dyslexia * iq | dyslexia + iq, data = d) |>
#'     apa_parameters()
#' }
#' }
apa_parameters.betareg <- function(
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
  component_headings = TRUE,
  ...,
  labels = NULL
) {
  local_call_labels(labels, column_formats, fit)
  check_model_class(fit, "apa_parameters", "betareg")
  if (is.null(column_formats)) {
    column_formats <- the$column_formats
  }
  names(predictor_parameters) <- NULL
  mean_link <- fit$link$mean$name
  if (is.null(exponentiate)) {
    exponentiate <- identical(mean_link, "logit")
  }

  d_b <- parameters::model_parameters(fit, component = "all", ...) |>
    tibble::as_tibble()
  if (!("Component" %in% colnames(d_b))) {
    d_b$Component <- "conditional" # nocov
  }

  # Format variable names here, because headings are added below
  name_formatter <- column_formats$Parameter@formatter
  is_phi <- d_b$Parameter == "(phi)"
  original_names <- d_b$Parameter
  d_b$Parameter <- name_formatter(pretty_parameter_names(fit, d_b$Parameter))
  d_b$Parameter[is_phi] <- "*&phi;*"

  # A constant precision is not tested: phi = 0 is not a meaningful hypothesis
  for (col in intersect(c("z", "p"), colnames(d_b))) {
    d_b[[col]][is_phi] <- NA
  }

  # Only the mean model is exponentiated, because the precision model has its
  # own link and meaning
  if (isTRUE(exponentiate)) {
    d_b <- add_exp_columns(d_b, predictor_parameters)
    not_mean <- d_b$Component != "conditional"
    for (col in intersect(c("Exp_Coefficient", "Exp_CI_low", "Exp_CI_high"), colnames(d_b))) {
      d_b[[col]][not_mean] <- NA
    }
    column_formats <- label_exp_columns(
      column_formats,
      if (identical(mean_link, "logit")) {
        c(header = "*OR*", latex = "$OR$", abbreviation = "odds ratio of the mean proportion")
      } else {
        c(header = the$columns$Exp_Coefficient@header, latex = the$columns$Exp_Coefficient@latex)
      }
    )
  }

  # z tests have infinite df, which should not be displayed
  if ("df_error" %in% colnames(d_b) && all(is.infinite(d_b$df_error))) {
    d_b$df_error <- NULL
  }

  headings <- c(conditional = "Mean model", precision = "Precision model")
  components <- intersect(names(headings), d_b$Component)
  # The parts are named as in betareg or as in the headings, which are part of
  # the labels when they have no rows of their own
  text <- fixed_effects_text(d_b, original_names, column_formats, headings = headings)
  text$heading_names <- c(conditional = "mean", precision = "precision")[text$heading_names]
  if (component_headings) {
    pieces <- purrr::map(components, \(component) {
      block <- d_b[d_b$Component == component, ]
      block$Parameter <- paste0("\u2003", block$Parameter)
      dplyr::bind_rows(tibble::tibble(Parameter = headings[[component]]), block)
    })
    d_b <- dplyr::bind_rows(pieces)
  } else {
    is_precision <- d_b$Component == "precision" & d_b$Parameter != "*&phi;*"
    d_b$Parameter[is_precision] <- paste0("Precision: ", d_b$Parameter[is_precision])
  }
  d_b$Component <- NULL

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
      vcov = used_vcov_sentence(fit, ...),
      model_sentences = betareg_note_sentences(fit)
    )
  ) |>
    labels_formatted() |>
    set_text(text)
}

#' @details
#' For beta regression models (`betareg::betareg`), `R2` is the pseudo-*R*^2^
#' of Ferrari and Cribari-Neto (2004): the squared correlation of the linear
#' predictor and the link-transformed outcome. The default metrics are `R2`
#' and `AIC`. Nested models are compared with likelihood ratio tests in
#' [apa_performance_comparison()].
#' @export
#' @rdname apa_performance
apa_performance.betareg <- function(
  fit,
  metrics = c("R2", "AIC"),
  column_formats = NULL,
  labels = NULL
) {
  local_call_labels(labels, column_formats, fit)
  check_model_class(fit, "apa_performance", "betareg")
  if (is.null(column_formats)) {
    column_formats <- the$column_formats
  }
  names(metrics) <- NULL
  if (any(metrics == "all")) {
    metrics <- c("R2", "AIC", "AICc", "BIC")
  }
  # performance's residual-based metrics (e.g., RMSE) are not used
  d <- muffle_backtick_warning(
    performance::model_performance(fit, metrics = c("AIC", "AICc", "BIC", "R2"))
  ) |>
    tibble::as_tibble() |>
    # (A model with only a constant has no pseudo-R2)
    dplyr::rename(dplyr::any_of(c(R2_pseudo = "R2")))
  format_performance(d, metrics, column_formats) |>
    add_fit_text(fit, d, column_formats)
}

# Note sentences ----

#' Note sentences for beta regression models
#' @keywords internal
#' @noRd
betareg_note_sentences <- function(fit) {
  mean_link <- fit$link$mean$name
  precision_link <- fit$link$precision$name
  constant_precision <- !("(phi)_(Intercept)" %in% names(stats::coef(fit))) &&
    "(phi)" %in% names(stats::coef(fit))
  # Separate sentences, so that the notes of lists of models share them
  c(
    paste0(
      "Estimates are from a beta regression ",
      cite(c("ferrariBetaRegressionModelling2004", "smithsonBetterLemonSqueezer2006")),
      " with ",
      with_article(link_name(mean_link)),
      " link for the mean."
    ),
    n_sentence(fit$nobs),
    if (identical(mean_link, "logit")) "Mean coefficients are log odds of the mean proportion.",
    "Higher precision (*&phi;*) means less variability around the mean.",
    if (!constant_precision) {
      paste0("Precision coefficients are on the ", link_name(precision_link), " scale.")
    }
  )
}
