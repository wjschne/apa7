# Instrumental-variable regression tables (ivreg) ----

#' @details
#' For instrumental-variable regressions fit by two-stage least squares
#' (`ivreg::ivreg()`, or the older `AER::ivreg()`), the table has the
#' layout of `lm` tables without standardized coefficients, which the usual
#' formula does not give for instrumental-variable estimates. [apa_note()]
#' names the instrumented (endogenous) predictors and their instruments.
#' Robust standard errors can be requested with `vcov` (e.g., `vcov =
#' "HC1"`), which is passed to [parameters::model_parameters()].
#' [apa_performance()] gives the tests of the instruments, and lists of models
#' are compared with Wald *F* tests of the coefficients each model adds to
#' the previous one, not with changes in *R*^2^, which are not valid for
#' instrumental-variable models. With `stage = "first"`, the table shows the
#' first-stage regressions instead: the regression of each instrumented
#' predictor on the instruments and the other predictors, under a heading row
#' for each instrumented predictor (for `fixest` models, with the same fixed
#' effects and standard errors as the model).
#' @param stage for instrumental-variable models (`ivreg`, and `fixest`
#'   models with instruments), which regressions to show: `"second"`
#'   (default), the model's estimates, or `"first"`, the first-stage
#'   regression of each instrumented predictor on the instruments and the
#'   other predictors.
#' @references
#' Fox, J., Kleiber, C., & Zeileis, A. (2026). *ivreg: Instrumental-variables
#' regression by '2SLS', '2SM', or '2SMM', with diagnostics* (R package
#' version 0.6-8). \doi{10.32614/CRAN.package.ivreg}
#'
#' Stock, J. H., & Yogo, M. (2005). Testing for weak instruments in linear
#' IV regression. In D. W. K. Andrews & J. H. Stock (Eds.), *Identification
#' and inference for econometric models* (pp. 80--108). Cambridge University
#' Press. \doi{10.1017/CBO9780511614491.006}
#' @export
#' @rdname apa_parameters
#' @examples
#' # Instrumental-variable regression: the return to schooling, with
#' # education instrumented by growing up near a four-year college
#' if (requireNamespace("ivreg", quietly = TRUE)) {
#'   data("SchoolingReturns", package = "ivreg")
#'   ivreg::ivreg(
#'     log(wage) ~ education + experience + ethnicity + south |
#'       nearcollege + experience + ethnicity + south,
#'     data = SchoolingReturns
#'   ) |>
#'     apa_parameters()
#' }
apa_parameters.ivreg <- function(
  fit,
  predictor_parameters = c(
    "Parameter",
    "Coefficient",
    "SE",
    "t",
    "df_error",
    "p"
  ),
  starred = NA,
  bolded = NA,
  column_formats = NULL,
  t_with_df = TRUE,
  stage = c("second", "first"),
  ...,
  labels = NULL
) {
  local_call_labels(labels, column_formats, fit)
  check_model_class(fit, "apa_parameters", "ivreg")
  stage <- match.arg(stage)
  names(predictor_parameters) <- NULL
  stop_iv_standardized(predictor_parameters)
  if (stage == "first") {
    return(iv_first_stage_table(
      fit,
      iv_first_stage_models(fit),
      predictor_parameters = predictor_parameters,
      starred = starred,
      bolded = bolded,
      column_formats = column_formats,
      t_with_df = t_with_df,
      ...
    ))
  }

  d_b <- if (isTRUE(constant_only(fit))) {
    iv_constant_parameters(fit, ...)
  } else {
    tibble::as_tibble(parameters::model_parameters(fit, ...))
  }
  d_b <- dplyr::mutate(d_b, Parameter = format_model_terms(fit, .data$Parameter))

  format_apa_parameters(
    d_b,
    predictor_parameters = predictor_parameters,
    starred = starred,
    bolded = bolded,
    column_formats = column_formats,
    t_with_df = t_with_df,
    # N comes last (NOTE-6)
    note = list(model_sentences = c(
      iv_note_sentences(fit),
      describe_vcov(list(...)[["vcov"]], list(...)[["vcov_args"]]),
      model_n_sentence(fit)
    )),
    text = list(kind = "coefficients")
  )
}

#' The constant of an ivreg model without predictors, as parameters gives it
#'
#' ivreg's summary(), which parameters uses, has an error for these models,
#' because it tests all the slopes together.
#' @keywords internal
#' @noRd
iv_constant_parameters <- function(fit, ci = 0.95, vcov = NULL, vcov_args = NULL, ...) {
  b <- stats::coef(fit)
  v <- if (is.null(vcov)) {
    stats::vcov(fit)
  } else {
    insight::get_varcov(fit, vcov = vcov, vcov_args = vcov_args)
  }
  se <- sqrt(diag(as.matrix(v)))
  df <- stats::df.residual(fit)
  margin <- stats::qt((1 + ci) / 2, df) * se
  tibble::tibble(
    Parameter = names(b),
    Coefficient = unname(b),
    SE = unname(se),
    CI = ci,
    CI_low = unname(b - margin),
    CI_high = unname(b + margin),
    t = unname(b / se),
    df_error = df,
    p = unname(2 * stats::pt(-abs(b / se), df))
  )
}

#' @details
#' For instrumental-variable models (`ivreg::ivreg()`, `AER::ivreg()`, and
#' `fixest::feols()` with an instrument part), the table has a row for each
#' test of the instruments, with its statistic, *df*, and *p*: the
#' first-stage *F* test of the excluded instruments for each instrumented
#' predictor (`"Weak_instruments"`; small values mean weak instruments, Stock
#' & Yogo, 2005), the Wu--Hausman test of whether the instrumented predictors
#' are endogenous (`"Wu_Hausman"`), and, when there are more instruments than
#' instrumented predictors, Sargan's test of the overidentifying restrictions
#' (`"Sargan"`). *R*^2^ is not reported, because it does not measure the fit
#' of an instrumental-variable model (it can even be negative).
#' @references
#' Stock, J. H., & Yogo, M. (2005). Testing for weak instruments in linear
#' IV regression. In D. W. K. Andrews & J. H. Stock (Eds.), *Identification
#' and inference for econometric models* (pp. 80--108). Cambridge University
#' Press. \doi{10.1017/CBO9780511614491.006}
#' @export
#' @rdname apa_performance
apa_performance.ivreg <- function(
  fit,
  metrics = c("Weak_instruments", "Wu_Hausman", "Sargan"),
  column_formats = NULL,
  labels = NULL
) {
  local_call_labels(labels, column_formats, fit)
  check_model_class(fit, "apa_performance", "ivreg")
  iv_tests_table(iv_tests(fit), metrics, column_formats)
}

# First-stage regressions ----

#' The first-stage regressions of an IV model, one per instrumented
#' predictor, named by its display name
#'
#' For ivreg models, each instrumented column of the model matrix is
#' regressed with lm() on the instrument formula, in the model's data, so
#' that the instruments are named as in other tables. fixest models store
#' theirs.
#' @returns named list of models
#' @keywords internal
#' @noRd
iv_first_stage_models <- function(fit, call = rlang::caller_env()) {
  if (inherits(fit, "fixest")) {
    models <- fit$iv_first_stage
    endogenous <- names(models)
    names(models) <- the$column_formats$Variable@formatter(endogenous)
    attr(models, "endogenous") <- endogenous
    return(models)
  }
  endogenous <- iv_model_endogenous(fit)
  instruments <- insight::find_formula(fit, verbose = FALSE)$instruments
  data <- insight::get_data(fit, verbose = FALSE)
  x <- stats::model.matrix(fit, component = "regressors")
  if (length(endogenous) == 0 || is.null(instruments) || nrow(x) != nrow(data)) {
    cli::cli_abort("The first-stage regressions of this model could not be found.", call = call)
  }
  formula <- stats::as.formula(
    call("~", as.name(".apa7_first_stage"), instruments[[2]]),
    env = environment(instruments)
  )
  w <- stats::weights(fit)
  models <- purrr::map(endogenous, \(e) {
    data$.apa7_first_stage <- x[, e]
    if (is.null(w)) {
      stats::lm(formula, data = data)
    } else {
      stats::lm(formula, data = data, weights = w)
    }
  })
  names(models) <- the$column_formats$Variable@formatter(pretty_parameter_names(fit, endogenous))
  attr(models, "endogenous") <- endogenous
  models
}

#' The table of the first-stage regressions of an IV model: each
#' instrumented predictor's coefficients under a heading row (as in the rows
#' layout of mlm tables)
#' @param models output of iv_first_stage_models()
#' @param ... passed to parameters::model_parameters() (e.g., vcov)
#' @keywords internal
#' @noRd
iv_first_stage_table <- function(
  fit,
  models,
  predictor_parameters,
  starred,
  bolded,
  column_formats,
  t_with_df,
  ...
) {
  if (is.null(column_formats)) {
    column_formats <- the$column_formats
  }
  name_formatter <- column_formats$Parameter@formatter
  pieces <- purrr::imap(models, \(m, label) {
    block <- parameters::model_parameters(m, ...) |>
      tibble::as_tibble()
    block$Parameter <- paste0("\u2003", name_formatter(pretty_parameter_names(m, block$Parameter)))
    dplyr::bind_rows(tibble::tibble(Parameter = label), block)
  })
  text <- purrr::map(seq_along(models), \(i) {
    block <- parameters::model_parameters(models[[i]], ...) |>
      tibble::as_tibble()
    block$raw <- block$Parameter
    block$Parameter <- name_formatter(pretty_parameter_names(models[[i]], block$Parameter))
    block$part <- i
    block
  }) |>
    dplyr::bind_rows() |>
    parts_text(column_formats, headings = names(models), heading_names = attr(models, "endogenous"))
  # Names were formatted above
  column_formats$Parameter@formatter <- \(x, ...) x
  vcov <- list(...)[["vcov"]]
  first <- models[[1]]
  se <- if (inherits(first, "fixest")) fixest_se_sentence(first, vcov) else describe_vcov(vcov, list(...)[["vcov_args"]])
  n <- if (inherits(first, "fixest")) n_sentence(first$nobs) else model_n_sentence(first)
  format_apa_parameters(
    dplyr::bind_rows(pieces),
    predictor_parameters = predictor_parameters,
    starred = starred,
    bolded = bolded,
    column_formats = column_formats,
    t_with_df = t_with_df,
    # N comes last (NOTE-6)
    note = list(model_sentences = c(iv_first_stage_sentence(fit, names(models)), se, n))
  ) |>
    labels_formatted() |>
    set_text(text)
}

#' "Estimates are from the first stage of a two-stage least squares
#' regression, fit with ...: the regression of Education on the excluded
#' instrument (Nearcollege) and the other predictors."
#' @param endogenous display names of the instrumented predictors (or of
#'   their columns in the model matrix)
#' @keywords internal
#' @noRd
iv_first_stage_sentence <- function(fit, endogenous) {
  vars <- iv_variables(fit)
  instruments <- display_names(vars$instruments, active_labels())
  several <- length(endogenous) > 1
  package <- if (inherits(fit, "fixest")) {
    paste0(", fit with the fixest package ", cite("bergeFixestFastFeaturerich2026"))
  } else if (!is.null(fit$method)) {
    paste0(", fit with the ivreg package ", cite("foxIvregInstrumentalvariablesRegression2026"))
  } else {
    ""
  }
  paste0(
    "Estimates are from the first stage of a two-stage least squares regression",
    if (inherits(fit, "fixest")) fixest_fixef_text(fit),
    package,
    ": the ",
    if (several) "regressions" else "regression",
    " of ",
    and_list(endogenous),
    " on the excluded ",
    if (length(instruments) > 1) "instruments" else "instrument",
    " (", and_list(instruments), ") and the other predictors."
  )
}

# Tests of the instruments ----

#' The tests of the instruments of an IV model
#'
#' @returns tibble with `test` ("Weak_instruments", "Wu_Hausman", or
#'   "Sargan"), `term` (the instrumented predictor of a weak-instruments
#'   test, as the model names it), `statistic`, `df1`, `df2` (`NA` for
#'   Sargan's chi-squared), and `p`, without tests that could not be computed
#' @keywords internal
#' @noRd
iv_tests <- function(fit) {
  empty <- tibble::tibble(
    test = character(0), term = character(0), statistic = numeric(0),
    df1 = numeric(0), df2 = numeric(0), p = numeric(0)
  )
  if (inherits(fit, "fixest")) {
    return(fixest_iv_tests(fit, empty))
  }
  diagnostics <- function(m) {
    tryCatch(
      suppressWarnings(summary(m, diagnostics = TRUE)$diagnostics),
      error = function(e) NULL
    )
  }
  d <- diagnostics(fit)
  # AER::ivreg() objects do not store their instrumented predictors, which
  # the ivreg package's summary() needs when ivreg was loaded after AER: the
  # model is refit with ivreg::ivreg(), which supersedes AER::ivreg()
  if (is.null(d) && is.null(fit$endogenous) && requireNamespace("ivreg", quietly = TRUE)) {
    refit <- iv_refit_ivreg(fit)
    if (!is.null(refit)) {
      d <- diagnostics(refit)
    }
  }
  if (is.null(d)) {
    return(empty)
  }
  rn <- rownames(d)
  weak <- startsWith(rn, "Weak instruments")
  term <- ifelse(
    weak & grepl("(", rn, fixed = TRUE),
    sub("^Weak instruments \\((.*)\\)$", "\\1", rn),
    NA_character_
  )
  # One instrumented predictor: its name is not in the row name
  endogenous <- iv_model_endogenous(fit)
  if (sum(weak) == 1 && length(endogenous) == 1) {
    term[weak] <- endogenous
  }
  # Readable names of model-matrix columns (e.g., poly() terms)
  term[weak & !is.na(term)] <- pretty_parameter_names(fit, term[weak & !is.na(term)])
  out <- tibble::tibble(
    test = ifelse(weak, "Weak_instruments", ifelse(rn == "Sargan", "Sargan", "Wu_Hausman")),
    term = term,
    statistic = unname(d[, "statistic"]),
    df1 = unname(d[, "df1"]),
    df2 = unname(d[, "df2"]),
    p = unname(d[, "p-value"])
  )
  out[!is.na(out$statistic) & !is.na(out$df1) & out$df1 > 0, , drop = FALSE]
}

#' Refit an AER::ivreg() model with ivreg::ivreg(), or NULL
#' @keywords internal
#' @noRd
iv_refit_ivreg <- function(fit) {
  call <- fit$call
  if (!is.call(call)) {
    return(NULL)
  }
  call[[1]] <- quote(ivreg::ivreg)
  env <- environment(stats::formula(fit)) %||% parent.frame()
  tryCatch(eval(call, env), error = function(e) NULL)
}

#' The instrumented predictors of an ivreg model, as columns of its model
#' matrix
#' @keywords internal
#' @noRd
iv_model_endogenous <- function(fit) {
  if (!is.null(fit$endogenous)) {
    return(names(fit$endogenous))
  }
  # AER::ivreg() does not store them: the columns of the model matrix that
  # are not among the instruments
  x <- tryCatch(colnames(stats::model.matrix(fit, component = "regressors")), error = function(e) NULL)
  z <- tryCatch(colnames(stats::model.matrix(fit, component = "instruments")), error = function(e) NULL)
  setdiff(x, z)
}

#' The table of the tests of the instruments (TAB-8: one row per test, with
#' shared columns)
#' @param tests output of iv_tests()
#' @param metrics tests to show
#' @keywords internal
#' @noRd
iv_tests_table <- function(tests, metrics, column_formats = NULL, call = rlang::caller_env()) {
  if (is.null(column_formats)) {
    column_formats <- the$column_formats
  }
  names(metrics) <- NULL
  if (any(metrics == "all")) {
    metrics <- c("Weak_instruments", "Wu_Hausman", "Sargan")
  }
  tests <- tests[tests$test %in% metrics, , drop = FALSE]
  tests <- tests[order(match(tests$test, metrics)), , drop = FALSE]
  if (nrow(tests) == 0) {
    cli::cli_warn("The tests of the instruments could not be computed for this model.", call = call)
    out <- tibble::tibble(Test = character(0), Statistic = character(0), `*df*` = character(0), `*p*` = character(0))
    attr(out, "apa_note") <- note_record("iv_tests", tests = character(0))
    return(as_apa7_tbl(out))
  }
  df_text <- function(x) {
    ifelse(
      is.na(x),
      NA_character_,
      ifelse(abs(x - round(x)) < 1e-8, formatC(round(x), format = "d", big.mark = ","), sprintf("%.2f", x))
    )
  }
  weak <- tests$test == "Weak_instruments"
  names_shown <- rep(NA_character_, nrow(tests))
  if (any(weak)) {
    names_shown[weak] <- column_formats$Variable@formatter(
      sub("^fit_", "", tests$term[weak])
    )
  }
  test_label <- c(Weak_instruments = "Weak instruments", Wu_Hausman = "Wu\u2013Hausman", Sargan = "Sargan")
  label <- unname(test_label[tests$test])
  # Each instrumented predictor's first-stage test is named for it
  several <- sum(weak) > 1 || any(!is.na(names_shown[weak]))
  label[weak & several & !is.na(names_shown)] <- paste0(
    "Weak instruments: ", names_shown[weak & several & !is.na(names_shown)]
  )
  symbol <- ifelse(tests$test == "Sargan", "*&chi;*^2^", "*F*")
  df <- ifelse(
    is.na(tests$df2),
    df_text(tests$df1),
    paste0(df_text(tests$df1), ", ", df_text(tests$df2))
  )
  out <- tibble::tibble(
    Test = paste0(label, " (", symbol, ")"),
    Statistic = align_chr(tests$statistic, accuracy = column_formats@accuracy),
    `*df*` = df,
    `*p*` = column_formats$p@formatter(tests$p, accuracy = column_accuracy(column_formats, "p"))
  )
  # The note record (RET-2); apa_note() writes the sentences
  attr(out, "apa_note") <- note_record("iv_tests", tests = unique(tests$test))
  attr(out, "no_format_columns") <- colnames(out)
  attr(out, "apa7_text") <- iv_tests_text(tests, names_shown, test_label, column_formats)
  as_apa7_tbl(labels_formatted(out))
}

#' Values of the tests of instruments, for `apa_text()`
#'
#' A test is named by its metric or label (e.g., `"Wu_Hausman"`), and a
#' first-stage test also by its predictor.
#' @param tests rows of `iv_tests()` that the table shows
#' @param names_shown display names of the instrumented predictors
#' @param test_label labels of the tests, named by metric
#' @keywords internal
#' @noRd
iv_tests_text <- function(tests, names_shown, test_label, column_formats) {
  label <- unname(test_label[tests$test])
  named <- !is.na(names_shown)
  is_f <- tests$test != "Sargan"
  text_record(
    tibble::tibble(
      Parameter = ifelse(named, sub("^fit_", "", tests$term), label),
      F = ifelse(is_f, tests$statistic, NA_real_),
      Chi2 = ifelse(is_f, NA_real_, tests$statistic),
      df = tests$df1,
      df_error = ifelse(is_f, tests$df2, NA_real_),
      p = tests$p
    ),
    column_formats,
    list(
      kind = "htest",
      names = tests$test,
      heading = ifelse(named, label, NA_character_),
      heading_names = ifelse(named, tests$test, NA_character_)
    ),
    labels = ifelse(named, names_shown, label)
  )
}

#' Note sentences of a table of the tests of the instruments
#' @keywords internal
#' @noRd
iv_tests_note_sentences <- function(record) {
  definitions <- c(
    Weak_instruments = paste0(
      "Weak instruments = first-stage *F* test of the excluded instruments for each instrumented predictor, whose small values mean weak instruments ",
      cite("stockTestingWeakInstruments2005")
    ),
    Wu_Hausman = "Wu\u2013Hausman = test of whether the instrumented predictors are endogenous (if they are not, ordinary least squares estimates are consistent and more precise)",
    Sargan = "Sargan = test of the overidentifying restrictions (whether the instruments are uncorrelated with the errors)"
  )
  shown <- definitions[intersect(names(definitions), record$tests)]
  if (length(shown) == 0) {
    return(character(0))
  }
  mark_note_kind("abbreviations", paste0(paste(shown, collapse = "; "), "."))
}

# Wald tests of lists of IV and fixed-effects models ----

#' Wald F tests of the coefficients each model adds to the previous one (the
#' first row is empty), from each model's own covariance matrix
#'
#' For fixest models, from `fixest::wald()`, which uses the model's standard
#' errors and degrees of freedom. A pair of models that is not nested (the
#' later model does not have all the coefficients of the earlier one, or the
#' fixest models have different fixed effects) gets no test. `vcov` and
#' `vcov_args` replace the covariance matrix, except that of lm_robust models,
#' which is chosen when fitting. plm models need the same estimator and effects.
#' @param vcov,vcov_args as in apa_parameters()
#' @returns tibble with `F`, `df_diff`, `df`, and `p`, one row per model
#' @keywords internal
#' @noRd
coef_wald_tests <- function(models, vcov = NULL, vcov_args = NULL) {
  rows <- purrr::map(seq_along(models), \(i) {
    empty <- tibble::tibble(F = NA_real_, df_diff = NA_real_, df = NA_real_, p = NA_real_)
    if (i == 1) {
      return(empty)
    }
    m0 <- models[[i - 1]]
    m1 <- models[[i]]
    # (Redundant predictors have no coefficients)
    b0 <- names(which(!is.na(stats::coef(m0))))
    b1 <- names(which(!is.na(stats::coef(m1))))
    added <- added_coefficients(b1, b0)
    if (length(added) == 0) {
      return(empty)
    }
    if (inherits(m1, "fixest")) {
      if (!identical(m0$fixef_vars, m1$fixef_vars)) {
        return(empty)
      }
      return(fixest_wald(fixest_use_vcov(m1, vcov, vcov_args), added) %||% empty)
    }
    if (inherits(m1, "lm_robust")) {
      if (!identical(m0$call$fixed_effects, m1$call$fixed_effects)) {
        return(empty)
      }
      # Clustered standard errors: the number of clusters minus 1
      df2 <- if (isTRUE(m1$clustered)) m1$nclusters - 1 else m1$df.residual
      return(coef_wald(m1, added, df2 = df2))
    }
    if (inherits(m1, "plm")) {
      if (!identical(m0$args$model, m1$args$model) || !identical(m0$args$effect, m1$args$effect)) {
        return(empty)
      }
      v <- plm_vcov(m1, vcov, vcov_args)
      return(coef_wald(m1, added, df2 = plm_wald_df(m1, v), v = v))
    }
    v <- if (!is.null(vcov)) model_vcov(m1, vcov, vcov_args)
    coef_wald(m1, added, df2 = m1$df.residual, v = v)
  })
  dplyr::bind_rows(rows)
}

#' Wald F test that some coefficients of a model are all 0, from its
#' covariance matrix
#' @param v the covariance matrix of the coefficients, or `NULL` for the
#'   model's own
#' @keywords internal
#' @noRd
coef_wald <- function(fit, coefs, df2, v = NULL) {
  b <- stats::coef(fit)[coefs]
  v <- (v %||% stats::vcov(fit))[coefs, coefs, drop = FALSE]
  w <- run_test(drop(t(b) %*% solve(v, b)), NA_real_)
  q <- length(coefs)
  f <- w / q
  tibble::tibble(
    F = f,
    df_diff = q,
    df = df2,
    p = stats::pf(f, q, df2, lower.tail = FALSE)
  )
}

# Note sentences ----

#' Note sentences of an IV model: how it was estimated (and with which
#' package), and which predictors were instrumented by which instruments
#' @keywords internal
#' @noRd
iv_note_sentences <- function(fit) {
  method <- switch(
    fit$method %||% "OLS",
    M = "robust two-stage regression with M-estimation",
    MM = "robust two-stage regression with MM-estimation",
    "two-stage least squares regression"
  )
  # AER::ivreg() objects have no method; only the ivreg package is cited
  package <- if (!is.null(fit$method)) {
    paste0(", fit with the ivreg package ", cite("foxIvregInstrumentalvariablesRegression2026"))
  } else {
    ""
  }
  c(
    paste0("Estimates are from ", method, package, "."),
    iv_instrument_sentence(iv_variables(fit))
  )
}

#' The instrumented predictors and the excluded instruments of an IV model,
#' as variable names
#' @returns list of `endogenous` and `instruments`
#' @keywords internal
#' @noRd
iv_variables <- function(fit) {
  if (inherits(fit, "fixest")) {
    iv <- fit$fml_all$iv
    if (is.null(iv)) {
      return(list(endogenous = character(0), instruments = character(0)))
    }
    return(list(
      endogenous = all.vars(iv[[2]]),
      instruments = all.vars(iv[[3]])
    ))
  }
  v <- insight::find_variables(fit)
  list(
    endogenous = setdiff(v$conditional, v$instruments),
    instruments = setdiff(v$instruments, v$conditional)
  )
}

#' "Education was instrumented by college proximity."
#' @keywords internal
#' @noRd
iv_instrument_sentence <- function(vars) {
  if (length(vars$endogenous) == 0 || length(vars$instruments) == 0) {
    return(NULL)
  }
  endogenous <- display_names(vars$endogenous, active_labels())
  instruments <- display_names(vars$instruments, active_labels())
  paste0(
    and_list(endogenous),
    if (length(endogenous) == 1) " was" else " were",
    " instrumented by ",
    and_list(instruments),
    "."
  )
}

#' Stop for standardized coefficients of IV and fixed-effects models
#' @keywords internal
#' @noRd
stop_iv_standardized <- function(predictor_parameters, call = rlang::caller_env()) {
  if ("Std_Coefficient" %in% predictor_parameters) {
    cli::cli_abort(
      c(
        "Standardized coefficients ({.val Std_Coefficient}) are not available for instrumental-variable and fixed-effects models.",
        i = "Standardizing with the usual formula does not fit their estimates."
      ),
      call = call
    )
  }
}

# Fit statistics of lists of IV and fixed-effects models ----

#' Default fit statistics of lists of ivreg or fixest models (without the
#' tests)
#' @keywords internal
#' @noRd
econ_default_metrics <- function(models) {
  if (all(purrr::map_lgl(models, \(m) inherits(m, "plm")))) {
    return(plm_default_metrics(models))
  }
  if (all(purrr::map_lgl(models, \(m) inherits(m, "lm_robust")))) {
    return(c("R2", "deltaR2"))
  }
  if (all(purrr::map_lgl(models, \(m) inherits(m, "fixest")))) {
    return(fixest_default_metrics(models))
  }
  "Sigma"
}

#' Fit statistics of an ivreg or fixest model, for comparisons
#' @keywords internal
#' @noRd
econ_performance <- function(fit) {
  if (inherits(fit, "plm")) {
    return(plm_performance(fit))
  }
  if (inherits(fit, "lm_robust")) {
    return(lm_robust_performance(fit))
  }
  if (inherits(fit, "fixest")) {
    out <- fixest_performance(fit)
    if (!"Sigma" %in% colnames(out) && !is.null(fit$sigma2)) {
      out$Sigma <- sqrt(fit$sigma2)
    }
    return(out)
  }
  tibble::tibble(Sigma = fit$sigma %||% NA_real_)
}
