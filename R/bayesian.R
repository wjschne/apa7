# Bayesian regression tables (rstanarm and brms) ----

#' @details
#' For Bayesian regression models fit with `rstanarm` (`stanreg`) or `brms`
#' (`brmsfit`), the table shows each coefficient's posterior median (*Mdn*),
#' its 95% equal-tailed credible interval (CrI), and its probability of
#' direction (*pd*, the proportion of the posterior with the median's sign;
#' Makowski et al., 2019), computed by the parameters and bayestestR
#' packages. Add `"ROPE_Percentage"` (the percentage of the posterior in the
#' region of practical equivalence), `"Rhat"`, `"ESS_tail"`, or `"ESS_bulk"`
#' to `predictor_parameters` to show them. [apa_note()] names the model and
#' package, the chains, iterations, and warmup, and the prior of each
#' coefficient, says whether the chains converged (all \eqn{\hat{R}}{R-hat}
#' \eqn{\le}{<=} 1.01 and tail effective sample sizes \eqn{\ge}{>=} 400; a
#' warning is given when they did not), and gives *N*. Coefficients of models
#' with a link function (e.g., logistic regression) are on the link scale.
#' Only the fixed effects of mixed models are shown so far, and the note
#' says so.
#' @references
#' Bürkner, P.-C. (2017). brms: An R package for Bayesian multilevel models
#' using Stan. *Journal of Statistical Software, 80*(1).
#' \doi{10.18637/jss.v080.i01}
#'
#' Makowski, D., Ben-Shachar, M. S., Chen, S. H. A., & Lüdecke, D. (2019).
#' Indices of effect existence and significance in the Bayesian framework.
#' *Frontiers in Psychology, 10*, 2767. \doi{10.3389/fpsyg.2019.02767}
#'
#' Goodrich, B., Gabry, J., Ali, I., & Brilleman, S. (2025). *rstanarm:
#' Bayesian applied regression modeling via Stan* (Version 2.32.2)
#' \[Computer software\]. <https://mc-stan.org/rstanarm/>
#' @export
#' @rdname apa_parameters
#' @examples
#' \donttest{
#' if (requireNamespace("rstanarm", quietly = TRUE)) {
#'   fit_bayes <- rstanarm::stan_glm(
#'     mpg ~ wt + hp,
#'     data = mtcars,
#'     chains = 2,
#'     iter = 1000,
#'     refresh = 0,
#'     seed = 1
#'   )
#'   apa_parameters(fit_bayes)
#' }
#' }
apa_parameters.stanreg <- function(
  fit,
  predictor_parameters = c("Parameter", "Median", "CI", "pd"),
  starred = NA,
  bolded = NA,
  column_formats = NULL,
  t_with_df = TRUE,
  ...,
  labels = NULL
) {
  local_call_labels(labels, column_formats, fit)
  check_model_class(fit, "apa_parameters", "stanreg")
  bayes_parameters(fit, predictor_parameters, starred, bolded, column_formats, t_with_df, ...)
}

#' @export
#' @rdname apa_parameters
apa_parameters.brmsfit <- function(
  fit,
  predictor_parameters = c("Parameter", "Median", "CI", "pd"),
  starred = NA,
  bolded = NA,
  column_formats = NULL,
  t_with_df = TRUE,
  ...,
  labels = NULL
) {
  local_call_labels(labels, column_formats, fit)
  check_model_class(fit, "apa_parameters", "brmsfit")
  bayes_parameters(fit, predictor_parameters, starred, bolded, column_formats, t_with_df, ...)
}

#' The table of a Bayesian regression model (stanreg or brmsfit)
#' @keywords internal
#' @noRd
bayes_parameters <- function(fit, predictor_parameters, starred, bolded, column_formats, t_with_df, ...) {
  if (is.null(column_formats)) {
    column_formats <- the$column_formats
  }
  names(predictor_parameters) <- NULL
  tests <- c("pd", if ("ROPE_Percentage" %in% predictor_parameters) "rope")
  d_b <- muffle_backtick_warning(suppressMessages(parameters::model_parameters(
    fit,
    centrality = "median",
    ci_method = "eti",
    test = tests,
    diagnostic = c("Rhat", "ESS"),
    effects = "fixed",
    component = "conditional",
    ...
  ))) |>
    tibble::as_tibble()

  # Intervals are credible intervals
  column_formats$CI@header <- "{round(ci * 100)}% CrI"
  column_formats$CI@latex <- "{round(ci * 100)}\\% CrI"
  column_formats$CI@abbreviation <- c(CrI = "credible interval")

  format_apa_parameters(
    d_b,
    predictor_parameters = predictor_parameters,
    starred = starred,
    bolded = bolded,
    column_formats = column_formats,
    t_with_df = t_with_df,
    note = list(model_sentences = bayes_note_sentences(fit, d_b))
  )
}

# Note sentences ----

#' The package that fit a Bayesian model, and the key of its citation
#' @keywords internal
#' @noRd
bayes_package <- function(fit) {
  if (inherits(fit, "brmsfit")) {
    list(name = "brms", cite = cite("burknerBrmsPackageBayesian2017"))
  } else {
    list(name = "rstanarm", cite = cite("goodrichRstanarmBayesianApplied2025"))
  }
}

#' The kind of Bayesian regression, from its family
#' @keywords internal
#' @noRd
bayes_model_kind <- function(fit) {
  info <- tryCatch(insight::model_info(fit, verbose = FALSE), error = function(e) NULL)
  family <- tryCatch(stats::family(fit)$family, error = function(e) NULL)
  if (isTRUE(info$is_linear)) {
    "linear regression"
  } else if (isTRUE(info$is_logit) || isTRUE(info$is_binomial)) {
    "logistic regression"
  } else if (isTRUE(info$is_negbin)) {
    "negative binomial regression"
  } else if (isTRUE(info$is_poisson)) {
    "Poisson regression"
  } else if (length(family) == 1) {
    paste0("regression with a ", family, " family")
  } else {
    "regression"
  }
}

#' Note sentences of a Bayesian regression table, written when the table is
#' made (FMT-9)
#' @param d_b the table's parameters, with Rhat, ESS, and priors
#' @keywords internal
#' @noRd
bayes_note_sentences <- function(fit, d_b) {
  pkg <- bayes_package(fit)
  algorithm <- tryCatch(insight::find_algorithm(fit), error = function(e) list())
  sampling <- if (length(algorithm$chains) == 1 && length(algorithm$iterations) == 1) {
    warmup <- algorithm$warmup %||% 0
    paste0(
      ", with ", algorithm$chains, " chains of ",
      format(algorithm$iterations, big.mark = ","), " iterations (",
      format(warmup, big.mark = ","), " of them warmup)"
    )
  } else {
    ""
  }
  sentences <- paste0(
    "Estimates are posterior medians from a Bayesian ", bayes_model_kind(fit),
    " fit with ", pkg$name,
    if (!is.null(pkg$cite)) paste0(" ", pkg$cite),
    sampling, "."
  )

  # Priors of the coefficients
  prior <- bayes_prior_sentence(d_b)
  if (!is.null(prior)) {
    sentences <- c(sentences, prior)
  }

  # Link scale
  link <- tryCatch(stats::family(fit)$link, error = function(e) NULL)
  if (length(link) == 1 && !identical(link, "identity")) {
    sentences <- c(sentences, paste0("Coefficients are on the ", link_name(link), " scale."))
  }

  sentences <- c(
    sentences,
    paste0(
      "Credible intervals are equal-tailed, and *pd* is the probability that the coefficient has the sign of its median ",
      cite("makowskiIndicesEffectExistence2019"),
      "."
    ),
    bayes_convergence_sentence(d_b)
  )

  if (isTRUE(insight::is_mixed_model(fit))) {
    sentences <- c(sentences, "Only the fixed effects are shown.")
  }
  c(sentences, n_sentence(stats::nobs(fit)))
}

#' The priors of the coefficients as a sentence, or NULL
#' @keywords internal
#' @noRd
bayes_prior_sentence <- function(d_b) {
  needed <- c("Prior_Distribution", "Prior_Location", "Prior_Scale")
  if (!all(needed %in% colnames(d_b))) {
    return(NULL)
  }
  num <- function(x) trimws(signs::signs(x, accuracy = the$accuracy))
  name <- the$column_formats$Parameter@formatter(d_b$Parameter)
  dist <- ifelse(
    is.na(d_b$Prior_Distribution),
    "flat",
    paste0(
      tools::toTitleCase(as.character(d_b$Prior_Distribution)),
      "(", num(d_b$Prior_Location), ", ", num(d_b$Prior_Scale), ")"
    )
  )
  dist[!is.na(d_b$Prior_Distribution) & is.na(d_b$Prior_Location)] <- tools::toTitleCase(
    as.character(d_b$Prior_Distribution[!is.na(d_b$Prior_Distribution) & is.na(d_b$Prior_Location)])
  )
  paste0("Priors: ", paste(paste0(name, " ~ ", dist), collapse = "; "), ".")
}

#' Whether the chains converged, as a sentence, with a warning if they did not
#' @keywords internal
#' @noRd
bayes_convergence_sentence <- function(d_b) {
  rhat <- d_b$Rhat
  ess <- d_b$ESS_tail %||% d_b$ESS
  if (is.null(rhat) || all(is.na(rhat))) {
    return(NULL)
  }
  bad_rhat <- !is.na(rhat) & rhat > 1.01
  bad_ess <- !is.null(ess) & !is.na(ess) & ess < 400
  if (!any(bad_rhat) && !any(bad_ess)) {
    return(paste0(
      "All *R\u0302* \u2264 1.01",
      if (!is.null(ess)) " and all tail effective sample sizes \u2265 400",
      "."
    ))
  }
  names <- the$column_formats$Parameter@formatter(d_b$Parameter)
  problems <- unique(names[bad_rhat | bad_ess])
  cli::cli_warn(c(
    "The chains may not have converged: {.val {problems}} {cli::qty(length(problems))}ha{?s/ve} *R*-hat > 1.01 or a tail effective sample size < 400.",
    i = "Run more iterations before reporting the estimates."
  ))
  paste0(
    "The chains may not have converged for ", and_list(problems),
    " (*R\u0302* > 1.01 or tail effective sample size < 400)."
  )
}

# Fit statistics ----

#' @details
#' For Bayesian regression models (`rstanarm` and `brms`), the default
#' metrics are the Bayesian *R*^2^, the expected log pointwise predictive
#' density (`ELPD`), and the leave-one-out information criterion (`LOOIC`),
#' from [performance::model_performance()]. Lists of these models are
#' compared by these statistics, without tests.
#' @export
#' @rdname apa_performance
apa_performance.stanreg <- function(
  fit,
  metrics = c("R2", "ELPD", "LOOIC"),
  column_formats = NULL
) {
  check_model_class(fit, "apa_performance", "stanreg")
  muffle_backtick_warning(suppressMessages(
    performance_table(fit, metrics = metrics, column_formats = column_formats)
  ))
}

#' @export
#' @rdname apa_performance
apa_performance.brmsfit <- function(
  fit,
  metrics = c("R2", "ELPD", "LOOIC"),
  column_formats = NULL
) {
  check_model_class(fit, "apa_performance", "brmsfit")
  muffle_backtick_warning(suppressMessages(
    performance_table(fit, metrics = metrics, column_formats = column_formats)
  ))
}
