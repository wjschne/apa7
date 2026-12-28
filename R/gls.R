# Generalized least squares tables (nlme::gls) ----

#' @details
#' For generalized least squares models fit with [nlme::gls()] (e.g., repeated
#' measures with correlated or unequal residual variances, without random
#' effects), coefficients are tested with *t* tests, as in linear regression.
#' As in tables of `nlme::lme` models, the residual *SD* and the parameters of
#' the residual structure (e.g., the residual correlation, *SD* ratios of
#' groups, or the power of a variance function) are shown under a "Residual
#' structure" heading below the fixed effects. [apa_note()] names the
#' estimation method (REML or ML), describes the correlation structure (e.g.,
#' compound symmetry or first-order autoregression within each subject) and
#' the variance function, and gives *N* and the number of clusters.
#' @export
#' @rdname apa_parameters
#' @examples
#' \donttest{
#' if (requireNamespace("nlme", quietly = TRUE)) {
#'   # Growth of children's jaws, with residuals correlated within each child
#'   # and residual variances that differ by sex
#'   fit_gls <- nlme::gls(
#'     distance ~ age * Sex,
#'     data = nlme::Orthodont,
#'     correlation = nlme::corCompSymm(form = ~ 1 | Subject),
#'     weights = nlme::varIdent(form = ~ 1 | Sex)
#'   )
#'   apa_parameters(fit_gls)
#' }
#' }
apa_parameters.gls <- function(
  fit,
  predictor_parameters = c("Parameter", "Coefficient", "SE", "t", "df_error", "p"),
  starred = NA,
  bolded = NA,
  column_formats = NULL,
  t_with_df = TRUE,
  ...,
  labels = NULL
) {
  fit <- nlme_with_data(fit)
  local_call_labels(labels, column_formats, fit)
  check_model_class(fit, "apa_parameters", "gls")
  if (is.null(column_formats)) {
    column_formats <- the$column_formats
  }
  names(predictor_parameters) <- NULL

  d_b <- parameters::model_parameters(fit, ...) |>
    tibble::as_tibble()
  # Names are formatted here, because the residual rows are built below
  name_formatter <- column_formats$Parameter@formatter
  original_names <- d_b$Parameter
  d_b$Parameter <- name_formatter(format_model_terms(fit) %||% gls_term_names(fit, original_names))
  # Before the rows of the residual structure, which have no tests, are added
  text <- fixed_effects_text(d_b, original_names, column_formats)
  d_b$Coefficient <- signs::signs(d_b$Coefficient, accuracy = column_accuracy(column_formats, "Coefficient"))

  # The residual SD and the residual structures, under their own heading, as
  # the random effects of lme models are (the same rows and note sentences)
  residual <- lme_residual_structures(fit, name_formatter, column_accuracy(column_formats, "Coefficient"))
  residual_rows <- dplyr::bind_rows(
    tibble::tibble(
      Parameter = "Residual *SD*",
      Coefficient = signs::signs(stats::sigma(fit), accuracy = column_accuracy(column_formats, "Coefficient"))
    ),
    residual$rows
  )
  d_b <- mixed_effect_sections(
    d_b,
    residual_rows,
    headings = TRUE,
    random_heading = "Residual structure"
  )
  column_formats$Parameter@formatter <- \(x, ...) x

  format_apa_parameters(
    d_b,
    predictor_parameters = predictor_parameters,
    starred = starred,
    bolded = bolded,
    column_formats = column_formats,
    t_with_df = t_with_df,
    note = list(
      vcov = describe_vcov(list(...)[["vcov"]], list(...)[["vcov_args"]]),
      # How the model was fit comes before its residual structures
      residual = c(gls_note_sentences(fit), residual$note),
      model_sentences = gls_n_sentence(fit)
    )
  ) |>
    labels_formatted() |>
    set_text(text)
}

#' @details
#' For generalized least squares models fit with [nlme::gls()], the default
#' metrics are *AIC*, *BIC*, and the residual standard deviation (`Sigma`).
#' Nested models are compared with likelihood ratio tests, after models fit
#' by REML are refit by maximum likelihood, since REML likelihoods cannot
#' compare models with different fixed effects.
#' @export
#' @rdname apa_performance
apa_performance.gls <- function(
  fit,
  metrics = c("AIC", "BIC", "Sigma"),
  column_formats = NULL,
  labels = NULL
) {
  fit <- nlme_with_data(fit)
  local_call_labels(labels, column_formats, fit)
  check_model_class(fit, "apa_performance", "gls")
  performance_table(fit, metrics = metrics, column_formats = column_formats, text = TRUE)
}

# Note sentences ----

#' Note sentences on how a gls model was fit, written when the table is made
#' (FMT-9)
#' @keywords internal
#' @noRd
gls_note_sentences <- function(fit) {
  method <- if (identical(fit$method, "ML")) {
    "maximum likelihood (ML)"
  } else {
    "restricted maximum likelihood (REML)"
  }
  paste0("Estimates are from generalized least squares, fit by ", method, ".")
}

#' The N sentence of a gls table, with the number of clusters of its
#' correlation structure (NOTE-6)
#' @keywords internal
#' @noRd
gls_n_sentence <- function(fit) {
  groups <- gls_group_name(fit$modelStruct$corStruct)
  n_groups <- if (!is.null(groups)) {
    tryCatch(length(unique(nlme::getGroups(fit))), error = function(e) NULL)
  }
  if (length(n_groups) == 1) {
    n_sentence(stats::nobs(fit), paste0(
      " observations (", variable_name_formatter(groups), ": ",
      format(n_groups, big.mark = ","), " clusters)"
    ))
  } else {
    n_sentence(stats::nobs(fit))
  }
}

#' The grouping variable of a correlation or variance structure (e.g.,
#' "Subject" in ~ 1 | Subject), or NULL
#' @keywords internal
#' @noRd
gls_group_name <- function(struct) {
  f <- attr(struct, "formula")
  if (is.null(f)) {
    return(NULL)
  }
  rhs <- f[[length(f)]]
  if (is.call(rhs) && identical(rhs[[1]], as.name("|"))) {
    return(paste(deparse(rhs[[3]]), collapse = ""))
  }
  NULL
}

# Finding the data ----

#' An nlme model that has its data
#'
#' gls() keeps the name of the data, not the data. nlme and insight look for
#' the name in the workspace, so they do not find the data of a model that was
#' fit in a function, or they find something else with the same name (e.g., the
#' function `data()`). The model's formula remembers where the model was fit.
#' @returns the model, with the data themselves in its call if they were found
#' @keywords internal
#' @noRd
nlme_with_data <- function(fit) {
  if (!is.null(fit$data) || is.null(fit$call$data)) {
    return(fit)
  }
  places <- list(environment(stats::formula(fit)), globalenv())
  for (place in places[!vapply(places, is.null, NA)]) {
    data <- tryCatch(eval(fit$call$data, place), error = \(e) NULL)
    if (is.data.frame(data)) {
      fit$call$data <- data
      break
    }
  }
  fit
}

#' The rows of the data that an nlme model used, to refit it
#' @keywords internal
#' @noRd
nlme_data <- function(fit) {
  name <- paste(deparse(fit$call$data), collapse = "")
  data <- tryCatch(nlme::getData(nlme_with_data(fit)), error = \(e) NULL)
  if (!is.data.frame(data)) {
    cli::cli_abort(c(
      "The data of the model ({.code {name}}) could not be found, and the test needs them to refit the model.",
      i = "Fit the model again where {.code {name}} exists, and make the table there."
    ), call = NULL)
  }
  data
}

#' Names of the terms of a gls model whose data cannot be found
#'
#' The model keeps the contrasts of its factors, which say what part of a
#' name is the level (e.g., "SexFemale" is "Sex \[Female\]").
#' @param raw names of the coefficients
#' @keywords internal
#' @noRd
gls_term_names <- function(fit, raw) {
  known <- purrr::imap(fit$contrasts, \(contrast, variable) {
    levels <- if (is.matrix(contrast)) colnames(contrast)
    stats::setNames(paste0(variable, " [", levels, "]", recycle0 = TRUE), paste0(variable, levels, recycle0 = TRUE))
  })
  known <- unlist(unname(known))
  purrr::map_chr(strsplit(raw, ":", fixed = TRUE), \(parts) {
    paste(dplyr::coalesce(unname(known[parts]), parts), collapse = " \u00d7 ")
  })
}

# Refitting by maximum likelihood ----

#' Refit an nlme::gls model by maximum likelihood, optionally with another
#' model formula
#'
#' The call names gls(), which cannot be found unless nlme is attached, so
#' the call is rebuilt with nlme::gls(), and the data are taken from the fit.
#' @keywords internal
#' @noRd
gls_refit <- function(fit, model = NULL) {
  cl <- fit$call
  cl[[1]] <- quote(nlme::gls)
  cl$method <- "ML"
  cl$data <- nlme_data(fit)
  if (!is.null(model)) {
    # The model formula is the argument named model, or the first one
    at <- which(names(cl) == "model")
    if (length(at) == 0) {
      at <- 2
    }
    cl[[at]] <- model
  }
  eval(cl, environment(stats::formula(fit)))
}

#' Models fit by REML, refit by maximum likelihood for likelihood ratio tests
#' of different fixed effects
#' @keywords internal
#' @noRd
ml_refit_gls <- function(models) {
  lapply(models, \(m) {
    if (inherits(m, "gls") && identical(m$method, "REML")) gls_refit(m) else m
  })
}

#' Likelihood ratio tests of nested gls models, each against the one before
#'
#' From the log-likelihoods of maximum likelihood refits, laid out as
#' performance::test_likelihoodratio() lays out its tests (the first row is
#' empty).
#' @param models list of nested gls models, from the least to the most
#'   complex
#' @keywords internal
#' @noRd
gls_lr_tests <- function(models) {
  likelihood_tests(ml_refit_gls(models))
}

#' Likelihood ratio tests of models fit by maximum likelihood, each against
#' the one before
#' @param ml list of models fit by maximum likelihood
#' @keywords internal
#' @noRd
likelihood_tests <- function(ml, nested = nested_with_previous(ml)) {
  ll <- purrr::map(ml, stats::logLik)
  value <- purrr::map_dbl(ll, as.numeric)
  df <- purrr::map_dbl(ll, \(x) attr(x, "df"))
  chisq <- c(NA_real_, abs(2 * diff(value)))
  df_diff <- c(NA_real_, abs(diff(df)))
  # Models with the same number of parameters are not nested
  same <- !is.na(df_diff) & (df_diff == 0 | !nested)
  df_diff[same] <- NA_real_
  chisq[same] <- NA_real_
  tibble::tibble(
    df = df,
    df_diff = df_diff,
    Chi2 = chisq,
    p = stats::pchisq(chisq, df_diff, lower.tail = FALSE)
  )
}
