# Models weighted for covariate balance (WeightIt) ----

#' First classes of WeightIt's outcome models
#' @keywords internal
#' @noRd
weightit_classes <- c("glm_weightit", "ordinal_weightit", "multinom_weightit", "coxph_weightit")

#' @keywords internal
#' @noRd
is_weightit_model <- function(fit) inherits(fit, weightit_classes)

#' @param covariates for models fit with WeightIt, if `TRUE` (default), all
#'   coefficients are shown. If `FALSE`, only the constant (or thresholds) and
#'   the terms with the treatment, including its interactions, are shown.
#' @details
#' For outcome models weighted for covariate balance with WeightIt
#' (`WeightIt::lm_weightit()`, `glm_weightit()`, `ordinal_weightit()`,
#' `multinom_weightit()`, and `coxph_weightit()`), tables have the layout of
#' the unweighted model. Standard errors are those chosen when the model was
#' fit (by default, asymptotic standard errors that account for the
#' estimation of the weights), so `vcov` gives an error here; use the `vcov`
#' and `cluster` arguments of the WeightIt function instead. As in
#' WeightIt's `summary()`, tests are Wald *z* tests, also for linear models.
#' [apa_note()] names the weighting method, the estimand (e.g., the average
#' treatment effect in the treated), and the kind of standard errors. Only
#' the treatment effect has a causal interpretation, which the note says when
#' coefficients of covariates are shown (`covariates = FALSE` leaves them
#' out). Odds, risk, and hazard ratios of models with covariates are
#' conditional on the covariates; for marginal effects, use
#' `marginaleffects::avg_comparisons()` with [apa_contrasts()]. For the
#' balance of the covariates, use [apa_balance()]. In lists,
#' the added terms are tested with Wald \eqn{\chi^2}{chi^2} tests (WeightIt's
#' `anova()`), unless the models have different weights.
#' @references
#' Hainmueller, J. (2012). Entropy balancing for causal effects: A
#' multivariate reweighting method to produce balanced samples in
#' observational studies. *Political Analysis, 20*(1), 25--46.
#' \doi{10.1093/pan/mpr025}
#'
#' Imai, K., & Ratkovic, M. (2014). Covariate balancing propensity score.
#' *Journal of the Royal Statistical Society Series B: Statistical
#' Methodology, 76*(1), 243--263. \doi{10.1111/rssb.12027}
#'
#' Rosenbaum, P. R., & Rubin, D. B. (1983). The central role of the
#' propensity score in observational studies for causal effects.
#' *Biometrika, 70*(1), 41--55. \doi{10.1093/biomet/70.1.41}
#'
#' Greifer, N. (2026). *WeightIt: Weighting for covariate balance in
#' observational studies* (R package).
#' \doi{10.32614/CRAN.package.WeightIt}
#' @export
#' @rdname apa_parameters
#' @examples
#' # Effect of job training on earnings, with propensity score weights
#' \donttest{
#' if (requireNamespace("WeightIt", quietly = TRUE) &&
#'     requireNamespace("cobalt", quietly = TRUE)) {
#'   data("lalonde", package = "cobalt")
#'   w <- WeightIt::weightit(
#'     treat ~ age + educ + race + re74,
#'     data = lalonde,
#'     estimand = "ATT"
#'   )
#'   WeightIt::lm_weightit(re78 ~ treat + age, data = lalonde, weightit = w) |>
#'     apa_parameters()
#' }
#' }
apa_parameters.glm_weightit <- function(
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
  covariates = TRUE,
  ci = getOption("apa7.ci", .95),
  ...,
  labels = NULL
) {
  local_call_labels(labels, column_formats, fit)
  check_model_class(fit, "apa_parameters", "glm_weightit")
  d_b <- weightit_coefficients(fit, predictor_parameters, covariates, ci, ...)
  if (is.null(exponentiate)) {
    exponentiate <- stats::family(fit)$link %in% c("logit", "log")
  }
  # (The Cox table is that of any model with z tests and a note of sentences)
  cox_parameters_table(
    d_b[setdiff(colnames(d_b), c("Name", "Response", "Threshold"))],
    predictor_parameters = predictor_parameters,
    starred = starred,
    bolded = bolded,
    column_formats = column_formats,
    t_with_df = t_with_df,
    exponentiate = exponentiate,
    exp_label = exp_coefficient_label(fit),
    note = list(
      n = model_n_sentence(fit),
      weighting = weightit_note(fit, covariates)
    ),
    text = list(kind = "coefficients", names = gsub("`", "", d_b$Name, fixed = TRUE))
  )
}

#' @export
#' @rdname apa_parameters
apa_parameters.ordinal_weightit <- function(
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
  covariates = TRUE,
  ci = getOption("apa7.ci", .95),
  ...,
  labels = NULL
) {
  local_call_labels(labels, column_formats, fit)
  check_model_class(fit, "apa_parameters", "ordinal_weightit")
  d_b <- weightit_coefficients(fit, predictor_parameters, covariates, ci, ...)
  d_b$Component <- ifelse(d_b$Threshold, "intercept", "conditional")
  apa_parameters_ordinal(
    fit,
    link = fit$family$link,
    predictor_parameters = predictor_parameters,
    starred = starred,
    bolded = bolded,
    column_formats = column_formats,
    t_with_df = t_with_df,
    exponentiate = exponentiate,
    thresholds = thresholds,
    d_b = d_b[setdiff(colnames(d_b), c("Name", "Response", "Threshold"))],
    note = list(
      n = model_n_sentence(fit),
      weighting = weightit_note(fit, covariates)
    )
  )
}

#' @export
#' @rdname apa_parameters
apa_parameters.multinom_weightit <- function(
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
  category_headings = TRUE,
  covariates = TRUE,
  ci = getOption("apa7.ci", .95),
  ...,
  labels = NULL
) {
  local_call_labels(labels, column_formats, fit)
  check_model_class(fit, "apa_parameters", "multinom_weightit")
  d_b <- weightit_coefficients(fit, predictor_parameters, covariates, ci, ...)
  row_labels <- d_b$Parameter
  d_b$Parameter <- gsub("`", "", d_b$Name, fixed = TRUE)
  multinom_parameters_table(
    fit,
    d_b = d_b[setdiff(colnames(d_b), c("Name", "Threshold"))],
    row_labels = row_labels,
    categories = weightit_outcome_levels(fit),
    predictor_parameters = predictor_parameters,
    starred = starred,
    bolded = bolded,
    column_formats = column_formats,
    t_with_df = t_with_df,
    exponentiate = exponentiate,
    category_headings = category_headings,
    note = list(
      n = model_n_sentence(fit),
      weighting = weightit_note(fit, covariates)
    )
  )
}

#' @export
#' @rdname apa_parameters
apa_parameters.coxph_weightit <- function(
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
  covariates = TRUE,
  ci = getOption("apa7.ci", .95),
  ...,
  labels = NULL
) {
  local_call_labels(labels, column_formats, fit)
  check_model_class(fit, "apa_parameters", "coxph_weightit")
  d_b <- weightit_coefficients(fit, predictor_parameters, covariates, ci, ...)
  cox_parameters_table(
    d_b[setdiff(colnames(d_b), c("Name", "Response", "Threshold"))],
    predictor_parameters = predictor_parameters,
    starred = starred,
    bolded = bolded,
    column_formats = column_formats,
    t_with_df = t_with_df,
    exponentiate = exponentiate,
    exp_label = c(header = "*HR*", latex = "$HR$", abbreviation = "hazard ratio"),
    note = list(
      model_sentences = cox_note_sentences(fit),
      weighting = weightit_note(fit, covariates)
    ),
    text = list(kind = "coefficients", names = gsub("`", "", d_b$Name, fixed = TRUE))
  )
}

# Coefficients ----

#' Coefficients of a WeightIt model, as its summary() gives them
#'
#' parameters (0.32.0) labels the *z* statistics of linear models as *t*, with
#' residual degrees of freedom that their *p*-values do not use, and fails
#' for Cox models.
#' @returns tibble in the columns of `parameters::model_parameters()`, with
#'   the `Name` of each coefficient in the model, its `Response` category
#'   (multinomial models), and whether it is a `Threshold`
#' @keywords internal
#' @noRd
weightit_coefficients <- function(fit, predictor_parameters, covariates = TRUE, ci = getOption("apa7.ci", .95), ..., call = rlang::caller_env()) {
  rlang::check_installed("WeightIt", reason = "for tables of models weighted with WeightIt.")
  dots <- list(...)
  if (!is.null(dots[["vcov"]])) {
    cli::cli_abort(
      c(
        "{.arg vcov} cannot be changed in the table of a WeightIt model.",
        i = "Fit the model with the standard errors you want (e.g., {.code WeightIt::glm_weightit(..., vcov = \"HC0\", cluster = ~school)})."
      ),
      call = call
    )
  }
  if (wants_standardized(predictor_parameters)) {
    cli::cli_abort(
      "Standardized coefficients ({.val Std_Coefficient}) are not available for WeightIt models.",
      call = call
    )
  }
  b <- stats::coef(fit)
  # (A Cox model without predictors)
  if (length(b) == 0) {
    return(tibble::add_column(cox_coefficients(fit), Name = no_predictors_label, Response = NA_character_, Threshold = FALSE))
  }
  v <- suppressWarnings(stats::vcov(fit))
  # (Models fit with `vcov = "none"` have no standard errors)
  se <- if (is.null(v)) rep(NA_real_, length(b)) else sqrt(diag(as.matrix(v)))[names(b)]
  z <- b / se
  margin <- stats::qnorm((1 + ci) / 2) * se
  parts <- weightit_coefficient_names(fit)
  d <- tibble::tibble(
    Parameter = parts$label,
    Coefficient = unname(b),
    SE = unname(se),
    CI = ci,
    CI_low = unname(b - margin),
    CI_high = unname(b + margin),
    z = unname(z),
    p = unname(2 * stats::pnorm(-abs(z))),
    Name = parts$name,
    Response = parts$response,
    Threshold = parts$threshold
  )
  if (isTRUE(covariates)) {
    return(d)
  }
  if (is.null(weightit_treatment(fit))) {
    cli::cli_abort(
      c(
        "{.code covariates = FALSE} needs to know which variable is the treatment.",
        i = "Give the model the output of {.fn WeightIt::weightit} ({.arg weightit}), not weights as numbers ({.arg weights})."
      ),
      call = call
    )
  }
  d[weightit_coefficient_kind(fit, d$Name, d$Threshold) != "covariate", ]
}

#' Names of the coefficients of a WeightIt model
#' @returns tibble with the `name` of each coefficient (without the outcome
#'   category), its `label` (as `parameters::format_parameters()` gives it), the
#'   `response` category, and whether it is a `threshold`
#' @keywords internal
#' @noRd
weightit_coefficient_names <- function(fit) {
  full <- names(stats::coef(fit))
  labels <- unname(format_model_terms(fit))
  threshold <- rep(FALSE, length(full))
  response <- rep(NA_character_, length(full))
  name <- full
  if (inherits(fit, "ordinal_weightit")) {
    # The thresholds come last
    k <- length(weightit_outcome_levels(fit)) - 1
    threshold <- seq_along(full) > length(full) - k
  } else if (inherits(fit, "multinom_weightit")) {
    # "low~age": every category has the same terms in the same order
    categories <- weightit_outcome_levels(fit)[-1]
    response <- rep(categories, each = length(full) / length(categories))
    name <- substring(full, nchar(response) + 2)
    labels <- rep_len(labels, length(full))
  }
  tibble::tibble(name = name, label = labels, response = response, threshold = threshold)
}

#' @keywords internal
#' @noRd
weightit_outcome_levels <- function(fit) {
  levels(as.factor(stats::model.response(fit$model)))
}

#' The weightit object of a WeightIt model, or `NULL`
#'
#' Models given their weights as numbers (`weights`) store an object without
#' a treatment.
#' @keywords internal
#' @noRd
weightit_object <- function(fit) {
  w <- fit$weightit
  if (is.null(w$treat) && is.null(w$treat.list)) NULL else w
}

#' Name of the treatment variable of a WeightIt model, or `NULL`
#' @keywords internal
#' @noRd
weightit_treatment <- function(fit) {
  w <- weightit_object(fit)
  if (is.null(w)) {
    return(NULL)
  }
  # Longitudinal weights have a treatment for each time point
  if (!is.null(w$treat.list)) {
    return(unlist(purrr::map(w$treat.list, \(x) attr(x, "treat.name"))) %||% names(w$treat.list))
  }
  # (WeightIt::as.weightit() does not know the name)
  attr(w$treat, "treat.name") %||% if (!is.null(w$formula)) all.vars(w$formula)[1]
}

#' Is each coefficient of a WeightIt model a constant (or threshold), a term
#' with the treatment, or a covariate?
#' @param name names of the coefficients, as in the model
#' @returns `"constant"`, `"treatment"`, or `"covariate"`
#' @keywords internal
#' @noRd
weightit_coefficient_kind <- function(fit, name, threshold) {
  kind <- rep("covariate", length(name))
  kind[threshold | name == "(Intercept)"] <- "constant"
  terms <- stats::terms(fit)
  # (A model with only a constant has no terms)
  if (length(attr(terms, "term.labels")) == 0) {
    return(kind)
  }
  x <- stats::model.matrix(terms, fit$model, contrasts.arg = fit$contrasts)
  # The variables of the term of each column
  factors <- attr(terms, "factors")
  treatment <- weightit_treatment(fit)
  has_treatment <- purrr::map_lgl(rownames(factors), \(v) {
    any(all.vars(str2lang(v)) %in% treatment)
  })
  treated_terms <- which(colSums(factors[has_treatment, , drop = FALSE] > 0) > 0)
  treated <- colnames(x)[attr(x, "assign") %in% treated_terms]
  kind[name %in% treated] <- "treatment"
  kind
}

# Notes ----

#' Note record of the weights, standard errors, and covariates of a WeightIt
#' model
#' @param covariates whether the coefficients of covariates are shown
#' @returns list with `weights`, `se`, and `covariates`, each a sentence or
#'   `NULL`
#' @keywords internal
#' @noRd
weightit_note <- function(fit, covariates = TRUE) {
  list(
    weights = weightit_weights_sentence(weightit_object(fit), weighted = weightit_has_weights(fit)),
    se = weightit_se_sentence(fit),
    covariates = if (!is.null(weightit_treatment(fit))) {
      parts <- weightit_coefficient_names(fit)
      if (!("covariate" %in% weightit_coefficient_kind(fit, parts$name, parts$threshold))) {
        NULL
      } else if (isTRUE(covariates)) {
        "Coefficients of covariates adjust the treatment effect and should not be interpreted as causal effects."
      } else {
        "Coefficients of covariates are not shown."
      }
    }
  )
}

#' Note record of the weights of a list of models
#'
#' A sentence that all models share is given once. Otherwise, each names its
#' models ("For Models 1 and 2, cases were weighted with ...").
#' @param weighting list of the models' `weightit_note()`, or `NULL` for
#'   other models, named by model
#' @keywords internal
#' @noRd
merge_weighting_records <- function(weighting) {
  if (length(purrr::compact(weighting)) == 0) {
    return(NULL)
  }
  merged <- lapply(c(weights = "weights", se = "se"), \(part) {
    by_model <- purrr::map_chr(weighting, \(w) w[[part]] %||% NA_character_)
    sentences <- unique(by_model[!is.na(by_model)])
    if (length(sentences) == 0 || length(unique(by_model)) == 1) {
      return(sentences)
    }
    vapply(sentences, \(s) {
      who <- model_series(model_names(weighting)[by_model %in% s])
      paste0("For ", who, ", ", tolower(substring(s, 1, 1)), substring(s, 2))
    }, character(1), USE.NAMES = FALSE)
  })
  merged$covariates <- unique(unlist(purrr::map(weighting, "covariates"), use.names = FALSE))
  merged
}

#' @keywords internal
#' @noRd
weightit_has_weights <- function(fit) {
  w <- weightit_model_weights(fit)
  length(unique(w)) > 1
}

#' Weights of the cases of a WeightIt model (including sampling weights)
#' @keywords internal
#' @noRd
weightit_model_weights <- function(fit) {
  frame <- fit$model
  w <- rep(1, nrow(frame))
  for (column in intersect(c("(weights)", "(s.weights)"), colnames(frame))) {
    w <- w * frame[[column]]
  }
  unname(w)
}

#' "Cases were weighted with entropy balancing..."
#' @param w a weightit or weightitMSM object, or `NULL`
#' @param weighted whether the weights differ between cases
#' @param focal name of the focal group to show, or `NULL` for that in `w`
#' @keywords internal
#' @noRd
weightit_weights_sentence <- function(w, weighted = TRUE, focal = NULL) {
  if (!weighted) {
    return(NULL)
  }
  if (is.null(w)) {
    return("Cases were weighted.")
  }
  estimand <- weightit_estimand(w, focal = focal %||% w$focal)
  sampling <- length(unique(w$s.weights)) > 1
  paste0(
    "Cases were weighted",
    # Weights from elsewhere (WeightIt::as.weightit()) have no method
    if (!is.null(w$method)) {
      paste0(
        " with ", weightit_method_text(w$method), " in WeightIt ",
        cite("greiferWeightItWeightingCovariate2026")
      )
    },
    if (sampling) ", combined with sampling weights,",
    if (!is.null(w$treat.list)) paste0(" for ", length(w$treat.list), " time points"),
    if (!is.null(estimand)) paste0(" to estimate the ", estimand),
    "."
  )
}

#' Name of a weighting method in words
#' @param method the `method` of a weightit object: its code or a function
#' @keywords internal
#' @noRd
weightit_method_text <- function(method) {
  if (is.function(method)) {
    return("a user-defined method")
  }
  code <- as.character(method)[1]
  switch(
    code,
    glm = paste0(
      "propensity scores ",
      cite("rosenbaumCentralRolePropensity1983"),
      " from a generalized linear model"
    ),
    gbm = "propensity scores from generalized boosted modeling",
    bart = "propensity scores from Bayesian additive regression trees",
    super = "propensity scores from SuperLearner",
    cbps = paste0("covariate balancing propensity scores ", cite("imaiCovariateBalancingPropensity2014")),
    npcbps = "nonparametric covariate balancing propensity scores",
    ebal = paste0("entropy balancing ", cite("hainmuellerEntropyBalancingCausal2012")),
    ipt = "inverse probability tilting",
    optweight = "stable balancing weights",
    energy = "energy balancing",
    cfd = "characteristic function distance balancing",
    paste0("the method \"", code, "\"")
  )
}

#' The estimand of weights or matching in words, with the focal group
#' @param x a weightit or matchit object
#' @returns text such as "average treatment effect in the treated (ATT)", or
#'   `NULL` for continuous treatments, whose weights have no such estimand
#' @keywords internal
#' @noRd
weightit_estimand <- function(x, focal = x$focal) {
  code <- x$estimand
  if (is.null(code) || length(code) != 1 || identical(attr(x$treat, "treat.type"), "continuous")) {
    return(NULL)
  }
  text <- switch(
    code,
    ATE = "average treatment effect",
    ATT = "average treatment effect in the treated",
    ATC = "average treatment effect in the untreated",
    ATO = "average treatment effect in the overlap population",
    ATM = "average treatment effect in the remaining matched sample",
    ATOS = "average treatment effect in the optimal subset",
    return(code)
  )
  # With several groups, the group that the others are weighted to resemble
  if (!is.null(focal) && identical(attr(x$treat, "treat.type"), "multinomial")) {
    return(paste0("average treatment effect in the ", focal, " group (", code, ")"))
  }
  paste0(text, " (", code, ")")
}

#' Kind of standard errors of a WeightIt model
#' @keywords internal
#' @noRd
weightit_se_sentence <- function(fit) {
  type <- fit$vcov_type %||% ""
  # Weights that were estimated, but not given to the model as such, are fixed
  estimated <- !is.null(weightit_object(fit)$method)
  text <- switch(
    type,
    asympt = if (estimated) {
      "asymptotic and account for the estimation of the weights"
    } else {
      "asymptotic"
    },
    HC0 = paste0(
      "heteroskedasticity-consistent (HC0)",
      if (weightit_has_weights(fit)) " and treat the weights as fixed"
    ),
    const = "from maximum likelihood and assume a constant variance",
    BS = "bootstrapped",
    FWB = "from a fractional weighted bootstrap",
    NULL
  )
  if (is.null(text)) {
    return(NULL)
  }
  cluster <- attr(fit, "cluster")
  clusters <- if (is.data.frame(cluster) && !is.null(names(cluster)) && type != "const") {
    labels <- purrr::map_chr(names(cluster), \(v) cluster_label(v, the$variable_name_formatter))
    sizes <- purrr::map_int(cluster, \(x) length(unique(x)))
    paste0(
      ", clustered by ",
      paste0(labels, " (", sizes, " clusters)", collapse = " and ")
    )
  }
  if (type == "HC0" && !is.null(clusters)) {
    text <- paste0("cluster-robust", if (weightit_has_weights(fit)) " and treat the weights as fixed")
  }
  paste0("Standard errors are ", text, clusters, ".")
}

# Fit and comparisons ----

#' @details
#' Models weighted for covariate balance with WeightIt have no ordinary
#' likelihood, so `apa_performance()` gives an error; nested models with the
#' same weights are compared with Wald tests in
#' [apa_performance_comparison()].
#' @export
#' @rdname apa_performance
apa_performance.glm_weightit <- function(fit, ...) {
  check_model_class(fit, "apa_performance", "glm_weightit")
  cli::cli_abort(c(
    "Models fit with WeightIt ({.cls {class(fit)[1]}}) have no fit statistics.",
    i = "Their weights are not part of the likelihood, so {.emph AIC} and {.emph R}^2 do not describe their fit.",
    i = "Nested models with the same weights can be compared with Wald tests in {.fn apa_performance_comparison}.",
    i = "{.fn apa_balance} shows how well the weights balance the covariates."
  ))
}

#' @export
#' @rdname apa_performance
apa_performance.ordinal_weightit <- apa_performance.glm_weightit

#' @export
#' @rdname apa_performance
apa_performance.multinom_weightit <- apa_performance.glm_weightit

#' @export
#' @rdname apa_performance
apa_performance.coxph_weightit <- apa_performance.glm_weightit

#' Do two WeightIt models have the same cases and weights?
#' @keywords internal
#' @noRd
same_weights <- function(fit1, fit0) {
  isTRUE(all.equal(weightit_model_weights(fit1), weightit_model_weights(fit0)))
}

#' Wald tests of the terms each WeightIt model adds to the previous one
#' @returns tibble with `Chi2`, `df`, and `p` (the first row is empty)
#' @keywords internal
#' @noRd
weightit_wald_tests <- function(models) {
  empty <- tibble::tibble(Chi2 = NA_real_, df = NA_real_, p = NA_real_)
  rows <- purrr::map(seq_along(models), \(i) {
    if (i == 1 || !same_weights(models[[i]], models[[i - 1]])) {
      return(empty)
    }
    # The larger model has the coefficients that are tested
    pair <- models[c(i - 1, i)]
    pair <- pair[order(purrr::map_dbl(pair, \(m) sum(!is.na(stats::coef(m)))))]
    test <- run_test(
      # (It warns when the models have different standard errors, and uses
      # those of the larger model, as the note says of the tests)
      suppressWarnings(as.data.frame(stats::anova(pair[[2]], pair[[1]])))
    )
    if (is.null(test)) {
      return(empty)
    }
    tibble::tibble(Chi2 = test$Chisq[2], df = test$Df[2], p = test[["Pr(>Chisq)"]][2])
  })
  dplyr::bind_rows(rows)
}

#' Wald test of all the coefficients of a WeightIt model except constants and
#' thresholds
#' @returns tibble as from `null_test()`
#' @keywords internal
#' @noRd
weightit_null_test <- function(fit) {
  parts <- weightit_coefficient_names(fit)
  # (Coefficients of redundant predictors are missing)
  tested <- which(!parts$threshold & parts$name != "(Intercept)" & !is.na(stats::coef(fit)))
  v <- suppressWarnings(stats::vcov(fit))
  chi2 <- if (length(tested) > 0 && !is.null(v)) {
    b <- stats::coef(fit)[tested]
    run_test(drop(crossprod(b, solve(v[tested, tested, drop = FALSE], b))), NA_real_)
  } else {
    NA_real_
  }
  tibble::tibble(
    statistic = chi2,
    df1 = if (is.na(chi2)) NA_real_ else length(tested),
    df2 = NA_real_,
    p = stats::pchisq(chi2, length(tested), lower.tail = FALSE)
  )
}

#' Why a list of WeightIt models has a model without a test
#' @returns a sentence, or `NULL`
#' @keywords internal
#' @noRd
weights_differ_sentence <- function(models) {
  if (length(models) < 2 || !all(purrr::map_lgl(models, is_weightit_model))) {
    return(NULL)
  }
  same <- purrr::map_lgl(seq_along(models)[-1], \(i) same_weights(models[[i]], models[[i - 1]]))
  if (!all(same)) {
    "Models whose cases or weights differ from those of the previous model are not tested."
  }
}
