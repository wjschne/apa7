# Pooled mixed models after multiple imputation (mice with lme4) ----

#' Is this a mira object of lme4 analyses?
#' @keywords internal
#' @noRd
is_mice_mixed <- function(fit) {
  inherits(fit, "mira") && length(fit$analyses) > 0 && inherits(fit$analyses[[1]], "merMod")
}

#' How the degrees of freedom of pooled linear mixed models start in each
#' data set
#'
#' The method is kept in the mira object (see `set_mice_ci_method()`), so that
#' the tests of a list of models use the method of its coefficients.
#' @returns `"kenward"`, `"satterthwaite"`, or `"mice"`, or `NULL` for
#'   generalized linear mixed models
#' @keywords internal
#' @noRd
mice_ci_method <- function(fit) {
  if (inherits(fit$analyses[[1]], "glmerMod")) {
    return(NULL)
  }
  fit$apa7_ci_method %||% "kenward"
}

#' Check `ci_method` for pooled models, and keep it with the model
#' @param ci_method `NULL` for the default
#' @keywords internal
#' @noRd
set_mice_ci_method <- function(fit, ci_method = NULL, call = rlang::caller_env()) {
  if (is.null(ci_method)) {
    return(fit)
  }
  if (!inherits(fit$analyses[[1]], "lmerMod")) {
    cli::cli_abort(
      "{.arg ci_method} is only for pooled {.fn lme4::lmer} models. The degrees of freedom of other pooled models are those of {.fn mice::pool}.",
      call = call
    )
  }
  fit$apa7_ci_method <- rlang::arg_match0(
    ci_method,
    c("kenward", "satterthwaite", "mice"),
    arg_nm = "ci_method",
    error_call = call
  )
  fit
}

#' Fixed effects of the analysis of one imputed data set
#' @param m an lme4 model
#' @param ci_method see `mice_ci_method()`
#' @returns list with the estimates `b`, their covariance matrix `v`, and the
#'   degrees of freedom `df` that they would have without missing data
#' @keywords internal
#' @noRd
mixed_analysis_estimates <- function(m, ci_method = NULL) {
  b <- lme4::fixef(m)
  v <- stats::vcov(m)
  df <- rep(Inf, length(b))
  if (identical(ci_method, "mice")) {
    # As mice::pool() takes them
    df[] <- stats::df.residual(m)
  } else if (identical(ci_method, "satterthwaite")) {
    d <- parameters::model_parameters(m, effects = "fixed", ci_method = "satterthwaite")
    df <- d$df_error
  } else if (identical(ci_method, "kenward")) {
    adjusted <- pbkrtest::vcovAdj(m)
    df <- purrr::map_dbl(seq_along(b), \(j) {
      pbkrtest::Lb_ddf(as.numeric(seq_along(b) == j), v, adjusted)
    })
    v <- adjusted
  }
  list(b = b, v = as.matrix(v), df = df)
}

#' Fixed effects of each analysis of a mira object of lme4 models
#' @returns list with `b` (coefficients in rows, data sets in columns), `v`
#'   (covariance matrices, in the third dimension), and `df` (complete-data
#'   degrees of freedom, averaged across the data sets)
#' @keywords internal
#' @noRd
mixed_estimates <- function(fit, call = rlang::caller_env()) {
  method <- mice_ci_method(fit)
  if (identical(method, "kenward")) {
    rlang::check_installed("pbkrtest", reason = "for Kenward-Roger degrees of freedom.")
  } else if (identical(method, "satterthwaite")) {
    rlang::check_installed("lmerTest", reason = "for Satterthwaite degrees of freedom.")
  }
  if (length(fit$analyses) < 2) {
    cli::cli_abort(
      "Pooling needs the models of at least 2 imputed data sets, not {length(fit$analyses)}.",
      call = call
    )
  }
  # (Not purrr::map(), which would wrap errors, CODE-2)
  parts <- lapply(fit$analyses, mixed_analysis_estimates, ci_method = method)
  terms <- names(parts[[1]]$b)
  if (!all(purrr::map_lgl(parts, \(x) identical(names(x$b), terms)))) {
    cli::cli_abort(
      c(
        "The models of the imputed data sets do not have the same coefficients.",
        i = "This happens when a level of a factor, or a predictor's variation, is missing from some data sets."
      ),
      call = call
    )
  }
  k <- length(terms)
  m <- length(parts)
  list(
    b = matrix(unlist(purrr::map(parts, "b")), nrow = k, dimnames = list(terms, NULL)),
    v = array(unlist(purrr::map(parts, "v")), dim = c(k, k, m), dimnames = list(terms, terms, NULL)),
    df = stats::setNames(
      rowMeans(matrix(unlist(purrr::map(parts, "df")), nrow = k)),
      terms
    )
  )
}

#' Degrees of freedom after multiple imputation (Barnard & Rubin, 1999), as
#' mice computes them
#' @param lambda proportion of the variance due to the missing data
#' @param m number of imputed data sets
#' @param complete degrees of freedom without missing data
#' @keywords internal
#' @noRd
barnard_rubin_df <- function(lambda, m, complete) {
  lambda <- pmax(lambda, 1e-4)
  from_imputation <- (m - 1) / lambda^2
  observed <- (complete + 1) / (complete + 3) * complete * (1 - lambda)
  ifelse(
    is.infinite(complete),
    from_imputation,
    from_imputation * observed / (from_imputation + observed)
  )
}

#' Pooled fixed effects, in the columns of parameters::model_parameters()
#' @param estimates from `mixed_estimates()`
#' @param ci confidence level
#' @keywords internal
#' @noRd
pool_mixed_estimates <- function(estimates, ci = 0.95) {
  m <- ncol(estimates$b)
  b <- rowMeans(estimates$b)
  within <- purrr::map_dbl(seq_along(b), \(j) mean(estimates$v[j, j, ]))
  between <- apply(estimates$b, 1, stats::var)
  total <- within + (1 + 1 / m) * between
  lambda <- (1 + 1 / m) * between / total
  df <- unname(barnard_rubin_df(lambda, m, estimates$df))
  riv <- (1 + 1 / m) * between / within
  se <- sqrt(total)
  t <- b / se
  margin <- stats::qt(1 - (1 - ci) / 2, df) * se
  tibble::tibble(
    Parameter = names(b),
    Coefficient = unname(b),
    SE = unname(se),
    CI = ci,
    CI_low = unname(b - margin),
    CI_high = unname(b + margin),
    t = unname(t),
    df_error = df,
    p = unname(2 * stats::pt(abs(t), df, lower.tail = FALSE)),
    FMI = unname((riv + 2 / (df + 3)) / (riv + 1))
  )
}

#' Pooled Wald *F* test that some fixed effects are 0
#'
#' The statistic is that of Li et al. (1991), as in `mice::D1()`. A test of
#' one coefficient is the square of its *t* test. The denominator degrees of
#' freedom of a test of several combine those of Li et al., for the missing
#' data, with the smallest degrees of freedom that the coefficients would have
#' without missing data, as Barnard and Rubin (1999) combine them for one
#' coefficient. (The formula that `mice::D1()` uses for small samples breaks
#' down when there are few clusters, and gives nearly the same *p* otherwise.)
#' @param estimates from `mixed_estimates()`
#' @param terms names of the coefficients
#' @returns tibble with `F`, `df_diff`, `df` (`NaN` if there are too few
#'   imputations for the test), and `p`
#' @keywords internal
#' @noRd
mixed_pooled_wald <- function(estimates, terms) {
  k <- length(terms)
  m <- ncol(estimates$b)
  if (k == 1) {
    d <- pool_mixed_estimates(estimates)
    d <- d[d$Parameter == terms, ]
    return(tibble::tibble(F = d$t^2, df_diff = 1, df = d$df_error, p = d$p))
  }
  t <- k * (m - 1)
  if (t <= 4) {
    return(tibble::tibble(F = NA_real_, df_diff = NA_real_, df = NaN, p = NA_real_))
  }
  b <- estimates$b[terms, , drop = FALSE]
  pooled <- rowMeans(b)
  within <- apply(estimates$v[terms, terms, , drop = FALSE], 1:2, mean)
  between <- stats::cov(t(b))
  r <- (1 + 1 / m) * sum(diag(between %*% solve(within))) / k
  f <- drop(pooled %*% solve(within, pooled)) / ((1 + r) * k)
  from_imputation <- 4 + (t - 4) * (1 + (1 - 2 / t) / r)^2
  complete <- min(estimates$df[terms])
  observed <- if (is.finite(complete)) {
    (complete + 1) / (complete + 3) * complete / (1 + r)
  } else {
    Inf
  }
  df <- 1 / (1 / from_imputation + 1 / observed)
  tibble::tibble(
    F = f,
    df_diff = k,
    df = df,
    p = stats::pf(f, k, df, lower.tail = FALSE)
  )
}

#' Do two pooled mixed models have the same random effects?
#' @keywords internal
#' @noRd
same_random_effects <- function(fit1, fit0) {
  random <- function(fit) {
    parts <- lme4::VarCorr(fit$analyses[[1]])
    sort(paste(names(parts), purrr::map_chr(parts, \(x) paste(sort(rownames(x)), collapse = "+"))))
  }
  # Correlated and uncorrelated random effects have different numbers of
  # parameters
  identical(random(fit1), random(fit0)) &&
    length(lme4::getME(fit1$analyses[[1]], "theta")) == length(lme4::getME(fit0$analyses[[1]], "theta"))
}

#' Pooled test of a mixed model against a smaller one with the same random
#' effects
#' @returns as `mixed_pooled_wald()`, with missing values if the models differ
#'   in their random effects or are not nested
#' @keywords internal
#' @noRd
mice_mixed_test <- function(fit1, fit0) {
  terms <- \(fit) names(lme4::fixef(fit$analyses[[1]]))
  added <- added_coefficients(terms(fit1), terms(fit0))
  if (length(added) == 0 || !same_random_effects(fit1, fit0)) {
    return(tibble::tibble(F = NA_real_, df_diff = NA_real_, df = NA_real_, p = NA_real_))
  }
  mixed_pooled_wald(mixed_estimates(fit1), added)
}

#' Pooled test of a mixed model against one with only a constant and the same
#' random effects
#' @returns tibble as from `null_test()`, or `NULL` if the model has no
#'   predictors
#' @keywords internal
#' @noRd
mice_mixed_null_test <- function(fit) {
  slopes <- setdiff(names(lme4::fixef(fit$analyses[[1]])), "(Intercept)")
  if (length(slopes) == 0) {
    return(tibble::tibble(statistic = NA_real_, df1 = NA_real_, df2 = NA_real_, p = NA_real_))
  }
  w <- mixed_pooled_wald(mixed_estimates(fit), slopes)
  tibble::tibble(statistic = w$F, df1 = w$df_diff, df2 = w$df, p = w$p)
}

#' Random effects averaged across the imputed data sets
#'
#' Variances and covariances are averaged, and the standard deviations and
#' correlations are those of the averages (as in `mitml::testEstimates()`).
#' @param analyses list of lme4 models
#' @returns random effects as from `parameters::model_parameters()`
#' @keywords internal
#' @noRd
pool_random_effects <- function(analyses) {
  tables <- purrr::map(analyses, \(m) {
    suppressMessages(suppressWarnings(
      parameters::model_parameters(m, effects = "random", ci = NULL)
    )) |>
      tibble::as_tibble()
  })
  out <- tables[[1]]
  parts <- stringr::str_match(out$Parameter, "^(SD|Cor) \\((.*)\\)$")
  is_cor <- parts[, 2] == "Cor"
  # Rows of the two standard deviations of each correlation
  pairs <- purrr::map(which(is_cor), \(i) {
    terms <- strsplit(parts[i, 3], "~", fixed = TRUE)[[1]]
    purrr::map_int(terms, \(x) which(!is_cor & out$Group == out$Group[i] & parts[, 3] == x)[1])
  })
  values <- purrr::map(tables, \(d) {
    sds <- d$Coefficient
    v <- sds^2
    for (j in seq_along(pairs)) {
      i <- which(is_cor)[j]
      # (A variance of 0 has no correlation, and a covariance of 0)
      v[i] <- if (is.na(sds[i])) 0 else sds[i] * prod(sds[pairs[[j]]])
    }
    v
  })
  pooled <- rowMeans(matrix(unlist(values), nrow = nrow(out)))
  out$Coefficient <- sqrt(ifelse(is_cor, NA, pooled))
  for (j in seq_along(pairs)) {
    i <- which(is_cor)[j]
    out$Coefficient[i] <- pooled[i] / prod(out$Coefficient[pairs[[j]]])
  }
  out
}

#' Warn about imputed data sets whose mixed models have problems
#' @keywords internal
#' @noRd
warn_mixed_analyses <- function(fit, call = rlang::caller_env()) {
  m <- length(fit$analyses)
  singular <- sum(purrr::map_lgl(fit$analyses, lme4::isSingular))
  failed <- sum(purrr::map_lgl(fit$analyses, \(x) {
    any(grepl("failed to converge", unlist(x@optinfo$conv$lme4$messages), fixed = TRUE))
  }))
  if (singular + failed > 0) {
    cli::cli_warn(
      c(
        "Some models of the {m} imputed data sets have problems.",
        "!" = if (singular > 0) "Singular (a random-effect variance of 0, or a correlation of 1 or -1): {singular}. See {.help lme4::isSingular}.",
        "!" = if (failed > 0) "Failed to converge: {failed}. See {.help lme4::convergence}."
      ),
      class = "apa7_mixed_analyses",
      call = call
    )
  }
}

#' The table of a mira object of lme4 analyses
#' @inheritParams apa_parameters
#' @keywords internal
#' @noRd
mice_mixed_table <- function(
  fit,
  predictor_parameters,
  starred,
  bolded,
  column_formats,
  t_with_df,
  exponentiate,
  ci,
  random,
  effect_headings,
  random_scale
) {
  if (is.null(column_formats)) {
    column_formats <- the$column_formats
  }
  names(predictor_parameters) <- NULL
  first <- fit$analyses[[1]]
  call <- rlang::caller_env()
  estimates <- mixed_estimates(fit, call = call)
  warn_mixed_analyses(fit, call = call)
  d_b <- pool_mixed_estimates(estimates, ci = ci)

  # Format variable names here, because random-effect labels are built below
  name_formatter <- column_formats$Parameter@formatter
  original_names <- gsub("`", "", d_b$Parameter, fixed = TRUE)
  d_b$Parameter <- name_formatter(format_model_terms(first))

  if (inherits(first, "glmerMod")) {
    exponentiate <- exponentiate %||% (stats::family(first)$link %in% c("logit", "log"))
  }
  if (isTRUE(exponentiate)) {
    d_b <- add_exp_columns(d_b, predictor_parameters)
    column_formats <- label_exp_columns(column_formats, exp_coefficient_label(first))
  }
  # Before the rows of random effects, which have no tests, are added
  text <- fixed_effects_text(d_b, original_names, column_formats)

  random_abbreviations <- NULL
  if (random) {
    random_rows <- random_effect_rows(
      pool_random_effects(fit$analyses),
      name_formatter,
      column_formats@accuracy,
      scale = random_scale,
      symbols_in_labels = !effect_headings
    )
    kinds <- attr(random_rows, "kinds")
    text$random <- attr(random_rows, "text")
    random_abbreviations <- random_effect_abbreviations(random_scale, kinds)
    d_b$Coefficient <- signs::signs(d_b$Coefficient, accuracy = column_formats@accuracy)
    d_b <- mixed_effect_sections(
      d_b,
      random_rows,
      headings = effect_headings,
      random_heading = random_effects_heading(random_scale, kinds)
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
      model_sentences = mice_mixed_sentences(fit, estimates, random_kinds = if (random) kinds, random_scale),
      random_abbreviations = random_abbreviations
    )
  ) |>
    labels_formatted() |>
    set_text(text)
}

#' Note sentences of a pooled mixed model
#' @param random_kinds kinds of random effects shown (see
#'   `random_effect_rows()`), or `NULL` if none are
#' @keywords internal
#' @noRd
mice_mixed_sentences <- function(fit, estimates, random_kinds = NULL, random_scale = "sd") {
  first <- fit$analyses[[1]]
  method <- mice_ci_method(fit)
  n <- unique(purrr::map_dbl(fit$analyses, stats::nobs))
  within <- switch(
    method %||% "none",
    kenward = paste0(
      "Within each data set, standard errors and degrees of freedom are Kenward\u2013Roger approximations ",
      df_method_citation("kenward"), "."
    ),
    satterthwaite = paste0(
      "Within each data set, degrees of freedom are Satterthwaite approximations ",
      df_method_citation("satterthwaite"), "."
    ),
    mice = "Degrees of freedom are based on the number of observations, not the number of clusters."
  )
  averaged <- if (!is.null(random_kinds)) pooled_random_sentence(random_kinds, random_scale)
  c(
    mice_note_sentences(
      list(m = length(fit$analyses), pooled = list(dfcom = estimates$df)),
      first = if (inherits(first, "glmerMod")) first,
      imputed = imputed_with_mice(fit),
      in_mice = FALSE
    ),
    within,
    averaged,
    if (length(n) == 1) model_n_sentence(first)
  )
}

#' Marginal and conditional *R*^2^ and *ICC*, averaged across the imputed data
#' sets
#'
#' A statistic that cannot be computed in every data set (e.g., because a
#' random-effect variance is 0) is missing.
#' @param warn warn about statistics that are missing
#' @keywords internal
#' @noRd
mice_mixed_performance <- function(fit, warn = FALSE, call = rlang::caller_env()) {
  metrics <- c("R2_marginal", "R2_conditional", "ICC")
  each <- purrr::map(fit$analyses, \(m) {
    # (Not model_performance(), which prints a message for singular fits even
    # when it is not verbose)
    d <- suppressMessages(suppressWarnings(list(
      r2 = as.list(performance::r2(m, verbose = FALSE)),
      icc = as.list(performance::icc(m, verbose = FALSE))
    )))
    purrr::map_dbl(
      list(d$r2$R2_marginal, d$r2$R2_conditional, d$icc$ICC_adjusted),
      \(x) as.numeric(x %||% NA_real_)[1]
    )
  })
  values <- matrix(unlist(each), nrow = length(metrics))
  if (warn && anyNA(values)) {
    incomplete <- rowSums(is.na(values)) > 0
    cli::cli_warn(
      c(
        "The {.val {metrics[incomplete]}} of {max(rowSums(is.na(values)))} of the {length(fit$analyses)} imputed data sets could not be computed, so {?it is/they are} left out.",
        i = "This happens when a random-effect variance is 0 (see {.help lme4::isSingular})."
      ),
      class = "apa7_mixed_performance",
      call = call
    )
  }
  stats::setNames(as.list(rowMeans(values)), metrics) |>
    tibble::as_tibble()
}

#' Warn about the fit of models of a list that could not be pooled
#' @param cp fit statistics, with a row for each model
#' @keywords internal
#' @noRd
warn_mixed_performance <- function(cp, metrics, models, call = rlang::caller_env()) {
  shown <- intersect(
    c("R2_marginal", "R2_conditional", "ICC"),
    c(metrics, if (any(c("R2", "deltaR2") %in% metrics)) "R2_marginal", if ("deltaR2_conditional" %in% metrics) "R2_conditional")
  )
  if (length(shown) == 0) {
    return(invisible(NULL))
  }
  incomplete <- rowSums(is.na(cp[shown])) > 0
  if (any(incomplete)) {
    cli::cli_warn(
      c(
        "Fit statistics that could not be computed in every imputed data set are left out for {.val {model_names(models)[incomplete]}}.",
        i = "This happens when a random-effect variance is 0 (see {.help lme4::isSingular})."
      ),
      class = "apa7_mixed_performance",
      call = call
    )
  }
}

#' Say in the note that R2 was averaged across the imputed data sets
#' @keywords internal
#' @noRd
mice_mixed_r2_formats <- function(column_formats) {
  averaged <- ", averaged across the imputed data sets"
  if (!is.null(column_formats$R2) && length(column_formats$R2@abbreviation) == 0) {
    column_formats$R2@abbreviation <- paste0(
      "variance explained by fixed effects ",
      cite("nakagawaGeneralSimpleMethod2013"),
      averaged
    )
  }
  # (A definition that was given is kept)
  default <- the$columns$R2_conditional@abbreviation
  if (
    !is.null(column_formats$R2_conditional) && length(default) == 1 &&
      identical(column_formats$R2_conditional@abbreviation, default)
  ) {
    column_formats$R2_conditional@abbreviation <- paste0(default, averaged)
  }
  column_formats
}

#' Keep one sentence about pooled random effects in the note of a list
#'
#' Models without correlated random effects have a shorter sentence than those
#' with them, which says nothing more.
#' @keywords internal
#' @noRd
drop_shorter_random_sentence <- function(sentences) {
  short <- purrr::map_chr(c("sd", "variance"), \(s) pooled_random_sentence("spread", s))
  long <- purrr::map_chr(c("sd", "variance"), \(s) pooled_random_sentence(c("spread", "association"), s))
  for (i in which(short %in% sentences & long %in% sentences)) {
    # In the place of the first, before *N* (NOTE-6)
    sentences <- sentences[sentences != long[i]]
    sentences[sentences == short[i]] <- long[i]
  }
  sentences
}

#' How the random effects were pooled
#' @inheritParams mice_mixed_sentences
#' @keywords internal
#' @noRd
pooled_random_sentence <- function(random_kinds, random_scale) {
  both <- "association" %in% random_kinds
  if (random_scale == "variance") {
    return(paste0("Random-effect variances", if (both) " and covariances", " are averages across the imputed data sets."))
  }
  paste0(
    "Random-effect standard deviations", if (both) " and correlations",
    " are from variances", if (both) " and covariances",
    " averaged across the imputed data sets."
  )
}

#' Why a list of pooled mixed models has a model without a test
#' @param models list of mira objects
#' @returns a sentence, or `NULL`
#' @keywords internal
#' @noRd
random_effects_differ_sentence <- function(models) {
  if (length(models) < 2 || !all(purrr::map_lgl(models, is_mice_mixed))) {
    return(NULL)
  }
  same <- purrr::map_lgl(seq_along(models)[-1], \(i) same_random_effects(models[[i]], models[[i - 1]]))
  if (!all(same)) {
    "Models whose random effects differ from those of the previous model are not tested, because the pooled tests are of fixed effects."
  }
}
