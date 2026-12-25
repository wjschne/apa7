# Rows of statistics of lists of models in apa_parameters()
# (performance_layout = "rows"): each model's fit, the change in fit, the test
# of the change (starred, with its degrees of freedom in the label), and
# information criteria. The defaults of each kind of model are in
# R/model_kinds.R. The first model is tested against a model with only a
# constant (and the random effects of mixed models). See CONVENTIONS.md
# (TAB-7).

# Kinds of mixed models ----

#' Is x a linear or generalized linear mixed model of lme4, glmmTMB, or nlme?
#' @keywords internal
#' @noRd
is_mixed_model <- function(x) {
  inherits(x, c("lmerMod", "glmerMod", "glmmTMB", "lme")) && !inherits(x, "glmmPQL")
}

#' Does x have random effects? (Mixed models of any kind, including ordinal,
#' Cox, robust, and pooled ones.) Their text has no test when they are alone
#' in a table, and the test of the first model in a list is against a model
#' with the random effects.
#' @keywords internal
#' @noRd
has_random_effects <- function(x) {
  is_mixed_model(x) || inherits(x, c("clmm", "coxme", "rlmerMod")) || is_mice_mixed(x)
}

#' Does x have a marginal and a conditional *R*^2^? Lists of these models
#' show both, and their changes, by default.
#'
#' `model_kinds` does not use it, because robust mixed models (`rlmerMod`,
#' which do not inherit from `merMod`) are a kind of their own.
#' @keywords internal
#' @noRd
has_conditional_r2 <- function(x) {
  inherits(x, c("merMod", "rlmerMod", "glmmTMB", "lme", "clmm"))
}

# Kinds of tests of change ----

#' Tests with an *F* or a *&chi;*^2^, as `pairwise_tests()` returns them
#' @param w tests of a kind of model, one row per model: `F`, `df_diff`, `df`,
#'   and `p`, or `Chi2`, `df` (that of the difference), and `p`
#' @keywords internal
#' @noRd
f_change <- function(w) {
  tibble::tibble(statistic = w$F, df1 = w$df_diff, df2 = w$df, p = w$p)
}

chi2_change <- function(w, df = w$df) {
  tibble::tibble(statistic = w$Chi2, df1 = df, df2 = NA_real_, p = w$p)
}

#' Kinds of tests of the change in fit between models (TAB-7)
#'
#' Keyed by the `test` of `list_row_defaults()`. Each entry has:
#'
#' - `statistic`: `"F"` or `"Chi2"`
#' - `wording`: what the note calls the test (see `test_row_definition()`)
#' - `run`: a function of the list of models (and `se`, `vcov`, and
#'   `vcov_args`) that tests each model against the one before it, and
#'   returns what `pairwise_tests()` does. It calls functions of other files,
#'   so it is a function even where it only names one (files are loaded in
#'   alphabetical order).
#' - `run_all`, instead of `run`, for tests that include that of the first
#'   model against its null model, because all must be of one kind
#' @keywords internal
#' @noRd
change_test_kinds <- list(
  F = list(
    statistic = "F",
    wording = "test",
    run = \(models, ...) mean_square_tests(models)
  ),
  chisq = list(
    statistic = "Chi2",
    wording = "likelihood ratio test",
    run = \(models, ...) likelihood_ratio_tests(models)
  ),
  wald = list(
    statistic = "Chi2",
    wording = "robust Wald test",
    run = \(models, ...) chi2_change(lmrob_wald_tests(models))
  ),
  gee = list(
    statistic = "Chi2",
    wording = "Wald test",
    run = \(models, se, ...) {
      chi2_change(gee_wald_tests(models, se = if (identical(se, "naive")) "naive" else "robust"))
    }
  ),
  weightit = list(
    statistic = "Chi2",
    wording = "Wald test",
    run = \(models, ...) chi2_change(weightit_wald_tests(models))
  ),
  # Firth logistic regressions, with a penalized or an ordinary likelihood
  logistf = list(
    statistic = "Chi2",
    wording = "penalized likelihood ratio test",
    run = \(models, ...) chi2_change(logistf_lr_tests(models))
  ),
  logistf_ml = list(
    statistic = "Chi2",
    wording = "likelihood ratio test",
    run = \(models, ...) chi2_change(logistf_lr_tests(models))
  ),
  # Robust mixed models, with and without denominator degrees of freedom
  rlmer = list(
    statistic = "F",
    wording = "robust Wald test",
    run_all = \(models) f_change(rlmer_wald_tests(models, null = TRUE))
  ),
  rlmer_wald = list(
    statistic = "Chi2",
    wording = "robust Wald test",
    run_all = \(models) {
      w <- rlmer_wald_tests(models, null = TRUE)
      w$Chi2 <- w$F * w$df_diff
      chi2_change(w, df = w$df_diff)
    }
  ),
  svy = list(
    statistic = "F",
    wording = "design-based Wald test",
    run = \(models, ...) f_change(svy_wald_tests(models))
  ),
  coef_wald = list(
    statistic = "F",
    wording = "Wald test",
    run = \(models, vcov, vcov_args, ...) {
      f_change(coef_wald_tests(models, vcov = vcov, vcov_args = vcov_args))
    }
  ),
  rq = list(
    statistic = "F",
    wording = "Wald test",
    run = \(models, se, ...) f_change(rq_wald_tests(models, se = se))
  ),
  mlm = list(
    statistic = "F",
    wording = paste0(
      "approximate *F* of Pillai's trace ", cite("pillaiNewTestCriteria1955"),
      ", a multivariate test"
    ),
    run = \(models, ...) f_change(mlm_change_tests(models))
  ),
  mice = list(
    statistic = "F",
    wording = paste0("pooled Wald test ", cite("liLargesampleSignificanceLevels1991")),
    run = \(models, ...) f_change(mice_wald_tests(models))
  )
)

#' Is this kind of test (see `change_test_kinds`) an *F* test?
#' @keywords internal
#' @noRd
is_f_test <- function(test) {
  !is.null(test) && identical(change_test_kinds[[test]]$statistic, "F")
}

# Tests of change ----

#' Test of each model's change in fit
#'
#' Each model is tested against the one before it, and the first against a
#' model with only a constant (and the random effects of mixed models).
#' @param test kind of test, a name of `change_test_kinds`
#' @param se for quantile regressions, the kind of standard errors of the
#'   tests (as in `apa_parameters.rq()`)
#' @param vcov,vcov_args the covariance matrix of the tests, for models whose
#'   coefficients use it (see `tests_use_vcov()`)
#' @returns tibble with `statistic`, `df1`, `df2` (`NA` except for *F*), and
#'   `p`, one row per model (`NA` where a test could not be computed)
#' @keywords internal
#' @noRd
change_tests <- function(models, test, se = "nid", vcov = NULL, vcov_args = NULL) {
  # (All at once, so that they are of one kind)
  run_all <- change_test_kinds[[test]][["run_all"]]
  if (!is.null(run_all)) {
    return(run_all(models))
  }
  first <- null_test(models[[1]], test, se = se, vcov = vcov, vcov_args = vcov_args)
  rest <- if (length(models) > 1) {
    pairwise_tests(models, test, se = se, vcov = vcov, vcov_args = vcov_args)[-1, , drop = FALSE]
  }
  dplyr::bind_rows(first, rest)
}

#' Run a test, or warn that it is left out if it gives an error
#'
#' For errors that nobody expects (e.g., from the package of the model). Models
#' that are not nested have an empty test without a warning, because the note
#' says why (see `not_nested_sentence()`).
#' @param code the test
#' @param otherwise what to return if it gives an error
#' @param what the test, as the start of a sentence
#' @keywords internal
#' @noRd
run_test <- function(code, otherwise = NULL, what = "A test of the change in fit") {
  tryCatch(code, error = function(e) {
    warn_failed_test(e, what)
    otherwise
  })
}

#' Warn that a test is left out because of an error
#' @param e the error
#' @keywords internal
#' @noRd
warn_failed_test <- function(e, what = "A test of the change in fit") {
  if (is_nesting_error(e)) {
    return(invisible())
  }
  problem <- conditionMessage(e)
  cli::cli_warn(
    c("{what} is left out, because it gave an error.", x = "{problem}"),
    class = "apa7_test_failed",
    call = NULL
  )
}

#' Is this the error of a package for models that are not nested?
#' @keywords internal
#' @noRd
is_nesting_error <- function(e) {
  grepl("nested", paste(conditionMessage(e), if (!is.null(e$parent)) conditionMessage(e$parent)))
}

#' Test models that may not all be nested
#'
#' performance's tests stop for lists in which any model is not nested in the
#' next. Then each stretch of nested models is tested on its own, and the first
#' model of each stretch has no test.
#' @param models list of models
#' @param test function of a list of models that returns a data frame with a
#'   row for each, and gives an error if they are not nested
#' @param statistic column of the test statistic (`"F"` or `"Chi2"`)
#' @returns what `test` returns, or a tibble of its columns of numbers
#' @keywords internal
#' @noRd
test_nested_stretches <- function(models, test, statistic) {
  attempt <- function(which) {
    tryCatch(test(models[which]), error = function(e) {
      if (!is_nesting_error(e)) {
        rlang::cnd_signal(e)
      }
      NULL
    })
  }
  all <- attempt(seq_along(models))
  if (!is.null(all)) {
    return(all)
  }
  empty <- tibble::tibble(df = NA_real_, df_diff = NA_real_, "{statistic}" := NA_real_, p = NA_real_)
  rows <- rep(list(empty), length(models))
  start <- 1
  for (i in seq_along(models)[-1]) {
    stretch <- attempt(start:i)
    if (is.null(stretch)) {
      # (A smaller model after a larger one starts a stretch with it)
      stretch <- if (start < i - 1) attempt((i - 1):i)
      start <- if (is.null(stretch)) i else i - 1
    }
    if (!is.null(stretch)) {
      numbers <- tibble::as_tibble(stretch)
      numbers <- numbers[intersect(c("df", "df_diff", "F", "Chi2", "p"), colnames(numbers))]
      # The tests of a stretch are of one kind (e.g., F tests that divide by
      # the mean square of its largest model)
      rows[(start + 1):i] <- lapply(seq_len(i - start) + 1, \(k) numbers[k, ])
    }
  }
  dplyr::bind_rows(rows)
}

#' Can each model be tested against the one before it with their likelihoods?
#'
#' One of the two must have all the fixed effects of the other: the same
#' coefficients, or predictors that can produce those of the other (e.g., `x`
#' and `poly(x, 2)`). A model with more fixed effects cannot have fewer
#' parameters of random effects, or lack a grouping variable. For models whose
#' packages do not check this: mixed, `gls`, and `coxme` models.
#' @returns logical vector, `TRUE` for the first model and for pairs whose
#'   coefficients cannot be read
#' @keywords internal
#' @noRd
nested_with_previous <- function(models) {
  models <- unname(models)
  fixed <- lapply(models, \(m) {
    if (inherits(m, "coxme")) {
      return(sort_interactions(names(m$coefficients)))
    }
    d <- tryCatch(insight::get_parameters(m, effects = "fixed"), error = function(e) NULL)
    if (!is.null(d)) paste(d[["Component"]], sort_interactions(d$Parameter))
  })
  c(TRUE, purrr::map_lgl(seq_along(models)[-1], \(i) {
    a <- fixed[[i - 1]]
    b <- fixed[[i]]
    if (is.null(a) || is.null(b)) {
      return(TRUE)
    }
    grows <- all(a %in% b)
    shrinks <- all(b %in% a)
    if (!grows && !shrinks) {
      spans <- design_spans(models[[i - 1]], models[[i]])
      if (is.null(spans)) {
        return(FALSE)
      }
      grows <- spans$second
      shrinks <- spans$first
    }
    random <- compare_random_effects(models[[i - 1]], models[[i]], length(a), length(b))
    (grows && random$grows) || (shrinks && random$shrinks)
  }))
}

#' Do the predictors of one model produce those of the other?
#' @returns list with `first` (the first model's produce the second's) and
#'   `second`, or `NULL` if that cannot be found
#' @keywords internal
#' @noRd
design_spans <- function(a, b) {
  design <- function(m) {
    tryCatch(as.matrix(stats::model.matrix(m)), error = function(e) {
      tryCatch(
        stats::model.matrix(
          stats::delete.response(stats::terms(insight::find_formula(m)$conditional)),
          insight::get_data(m, verbose = FALSE)
        ),
        error = function(e) NULL
      )
    })
  }
  xa <- design(a)
  xb <- design(b)
  if (is.null(xa) || is.null(xb) || nrow(xa) != nrow(xb)) {
    return(NULL)
  }
  # Columns of a common size, so that the tolerance suits them all
  scaled <- \(x) sweep(x, 2, pmax(sqrt(colSums(x^2)), .Machine$double.eps), "/")
  rank <- \(x) qr(scaled(x), tol = 1e-7)$rank
  both <- rank(cbind(xa, xb))
  list(first = both == rank(xa), second = both == rank(xb))
}

#' Could the random effects of one model be part of those of the other?
#' @param n_a,n_b numbers of fixed effects
#' @returns list with `grows` and `shrinks` (both `TRUE` for models without
#'   random effects)
#' @keywords internal
#' @noRd
compare_random_effects <- function(a, b, n_a, n_b) {
  either <- list(grows = TRUE, shrinks = TRUE)
  if (!is_mixed_model(a) || !is_mixed_model(b)) {
    return(either)
  }
  count <- \(m, n) attr(stats::logLik(m), "df") - n
  more <- tryCatch(count(b, n_b) - count(a, n_a), error = function(e) 0)
  groups <- \(m) tryCatch(insight::find_random(m, split_nested = TRUE, flatten = TRUE), error = function(e) NULL)
  ga <- groups(a)
  gb <- groups(b)
  list(
    grows = more >= 0 && all(ga %in% gb),
    shrinks = more <= 0 && all(gb %in% ga)
  )
}

#' Tests of each model against the one before it (the first row is empty)
#' @keywords internal
#' @noRd
pairwise_tests <- function(models, test, se = "nid", vcov = NULL, vcov_args = NULL) {
  empty <- tibble::tibble(statistic = NA_real_, df1 = NA_real_, df2 = NA_real_, p = NA_real_)
  out <- run_test(
    run_pairwise_tests(models, test, se = se, vcov = vcov, vcov_args = vcov_args),
    what = "The test of each change in fit"
  )
  if (is.null(out) || nrow(out) != length(models)) {
    out <- empty[rep(1, length(models)), ]
  }
  out
}

#' The tests of `pairwise_tests()`, with their errors
#' @keywords internal
#' @noRd
run_pairwise_tests <- function(models, test, se = "nid", vcov = NULL, vcov_args = NULL) {
  if (test %in% c("F", "chisq") && tests_use_vcov(models, vcov, vcov_args)) {
    w <- model_wald_tests(models, vcov = vcov, vcov_args = vcov_args)
    return(tibble::tibble(statistic = w[[change_test_kinds[[test]]$statistic]], df1 = w$df_diff, df2 = w$df, p = w$p))
  }
  change_test_kinds[[test]][["run"]](models, se = se, vcov = vcov, vcov_args = vcov_args)
}

#' Note sentence for models that do not have a test, because the model before
#' them is not nested in them
#'
#' Tests that gave an error have a warning instead.
#' @param tests output of `change_tests()`
#' @param models names of the models
#' @keywords internal
#' @noRd
not_nested_sentence <- function(tests, models) {
  # (Identical models have a test with 0 degrees of freedom)
  untested <- (is.na(tests$statistic) | is.na(tests$df1) | tests$df1 == 0) & seq_along(models) > 1
  if (!any(untested)) {
    return(NULL)
  }
  several <- sum(untested) > 1
  paste0(
    and_list(models[untested]), if (several) " have" else " has",
    " no test of the change in fit, because ",
    if (several) "they do" else "it does",
    " not simply add predictors to the model before ", if (several) "them." else "it."
  )
}

#' Likelihood ratio tests of each model against the one before it
#'
#' From models refit by maximum likelihood where they were fit by REML, whose
#' likelihoods cannot compare different fixed effects.
#' @returns tibble like that of `pairwise_tests()`
#' @keywords internal
#' @noRd
likelihood_ratio_tests <- function(models) {
  all_of_class <- \(cls) all(purrr::map_lgl(models, \(m) inherits(m, cls)))
  t <- if (all_of_class("gls")) {
    gls_lr_tests(models)
  } else if (all_of_class("coxme")) {
    coxme_lr_tests(models)
  } else if (all_of_class("rma")) {
    # The table of fit statistics has given any warnings
    suppressWarnings(meta_lr_tests(models))
  } else if (is_reml_list(models)) {
    mixed_lr_tests(models)
  } else if (is_glm_test_list(models)) {
    test_nested_stretches(models, glm_change_tests, "Chi2")
  } else {
    test_nested_stretches(models, \(m) {
      tibble::as_tibble(suppressMessages(muffle_backtick_warning(
        do.call(
          performance::test_likelihoodratio,
          c(unname(m), lrt_estimator(models))
        )
      )))
    }, "Chi2")
  }
  chi2_change(t, df = abs(t$df_diff))
}

#' *F* tests of each model against the one before it, from the residual mean
#' square (or the dispersion) of the largest model
#' @returns tibble like that of `pairwise_tests()`
#' @keywords internal
#' @noRd
mean_square_tests <- function(models) {
  run <- if (is_glm_test_list(models)) {
    glm_change_tests
  } else {
    \(m) tibble::as_tibble(suppressMessages(muffle_backtick_warning(do.call(performance::test_wald, unname(m)))))
  }
  t <- test_nested_stretches(models, \(m) {
    t <- run(m)
    t$df <- wald_error_df(t$df)
    t
  }, "F")
  t$df_diff <- abs(t$df_diff)
  f_change(t)
}

#' Error degrees of freedom of performance::test_wald()
#'
#' Its *F* tests divide by the residual mean square of the largest model
#' compared, as `anova()` does, but its `df` column has each model's own
#' residual degrees of freedom.
#' @param df residual degrees of freedom of the models
#' @keywords internal
#' @noRd
wald_error_df <- function(df) rep(min(df, na.rm = TRUE), length(df))

# Tests with the covariance matrix of `vcov` ----

#' Do the tests of these models use the covariance matrix that `vcov` gives?
#'
#' They do for the models whose coefficients use it, so that a table has one
#' kind of standard error (ARG-2).
#' @param vcov,vcov_args the `vcov` argument, or `NULL`, and its arguments
#' @keywords internal
#' @noRd
tests_use_vcov <- function(models, vcov, vcov_args = NULL) {
  if (is.null(vcov) || length(models) == 0) {
    return(FALSE)
  }
  all(purrr::map_lgl(models, \(m) class(m)[1] %in% c("lm", "glm", "negbin"))) ||
    all(purrr::map_lgl(models, \(m) inherits(m, "ivreg"))) ||
    all(purrr::map_lgl(models, \(m) inherits(m, "fixest"))) ||
    all(purrr::map_lgl(models, \(m) inherits(m, "plm"))) ||
    # Some of these ignore some values of vcov
    (all(purrr::map_lgl(models, has_named_wald)) &&
      all(purrr::map_lgl(models, standard_errors_use_vcov, dots = list(vcov = vcov, vcov_args = vcov_args))))
}

#' Likelihood-based models whose Wald tests with `vcov` are of the
#' coefficients that a model adds, by name (see `named_wald()`)
#' @keywords internal
#' @noRd
has_named_wald <- function(fit) {
  inherits(fit, c("polr", "clm", "clmm", "survreg", "gls", "zeroinfl", "hurdle"))
}

#' Do the coefficients of these models use `vcov`, but not their tests?
#'
#' Pillai's trace, the robust tests of `lmrob` and `glmrob` models, and the
#' likelihood ratio tests of mixed models have no version with `vcov`, so the
#' note says that they do not use it.
#' @keywords internal
#' @noRd
tests_ignore_vcov <- function(models, vcov, vcov_args = NULL) {
  if (is.null(vcov)) {
    return(FALSE)
  }
  any(purrr::map_lgl(models, \(m) {
    inherits(m, c("mlm", "lmrob", "glmrob", "merMod", "glmmTMB", "lme")) &&
      standard_errors_use_vcov(m, list(vcov = vcov, vcov_args = vcov_args))
  }))
}

#' The covariance matrix that parameters::model_parameters() uses for the
#' standard errors of a model given `vcov`
#' @keywords internal
#' @noRd
model_vcov <- function(fit, vcov, vcov_args = NULL) {
  # insight (1.8.0) ignores functions and matrices for some models whose
  # standard errors parameters takes from them (tobit)
  v <- if (is.function(vcov)) {
    do.call(vcov, c(list(fit), vcov_args))
  } else if (is.matrix(vcov)) {
    vcov
  } else {
    insight::get_varcov(fit, vcov = vcov, vcov_args = vcov_args)
  }
  as.matrix(v)
}

#' How the standard errors that `vcov` asks for were computed, for the note
#' of a table that has only tests
#' @keywords internal
#' @noRd
vcov_test_sentence <- function(fit, vcov, vcov_args = NULL) {
  se <- if (inherits(fit, "fixest")) {
    fixest_se_sentence(fixest_use_vcov(fit, vcov, vcov_args))
  } else if (inherits(fit, "plm")) {
    plm_se_sentence(fit, plm_vcov(fit, vcov, vcov_args))
  } else {
    describe_vcov(vcov, vcov_args)
  }
  if (is.null(se)) {
    return(NULL)
  }
  sub("^Standard errors are", "The standard errors of the tests are", se)
}

#' Do the tests of these models have a choice of standard errors (`se`)?
#' @keywords internal
#' @noRd
tests_have_se <- function(models) {
  length(models) > 0 && (
    all(purrr::map_lgl(models, \(m) inherits(m, "rq"))) ||
      # (geeglm models choose theirs when they are fit)
      all(purrr::map_lgl(models, \(m) inherits(m, "gee") && !inherits(m, "geeglm")))
  )
}

#' Check the `se` argument of apa_performance_comparison()
#' @returns `se`, or `NULL` for the default or (with a warning) for models
#'   without a choice
#' @keywords internal
#' @noRd
test_se <- function(models, se, call = rlang::caller_env()) {
  if (is.null(se)) {
    return(NULL)
  }
  if (!tests_have_se(models)) {
    cli::cli_warn(
      c(
        "{.arg se} is ignored for these models.",
        i = "It is for lists of {.cls rq} or {.cls gee} models."
      ),
      call = call
    )
    return(NULL)
  }
  choices <- if (inherits(models[[1]], "rq")) c("nid", "iid", "ker", "boot") else c("robust", "naive")
  rlang::arg_match(se, choices, error_call = call)
}

#' How the standard errors that `se` asks for are computed, for the note of a
#' table that has only tests
#' @keywords internal
#' @noRd
se_test_sentence <- function(fit, se) {
  sentences <- if (inherits(fit, "rq")) {
    rq_note_sentences(fit, fit$tau, se)
  } else {
    gee_gee_note_sentences(fit, se)
  }
  own <- sentences[startsWith(sentences, "Standard errors are")]
  sub("^Standard errors are", "The standard errors of the tests are", own)
}

#' Wald tests of each model against the one before it (the first row is
#' empty), with the covariance matrix of `vcov`
#' @returns tibble with `F`, `Chi2`, `df_diff`, `df` (`NA` for *z* tests), and
#'   `p`
#' @keywords internal
#' @noRd
model_wald_tests <- function(models, vcov, vcov_args = NULL) {
  rows <- purrr::map(seq_along(models), \(i) {
    if (i == 1) {
      return(empty_wald())
    }
    # The larger model has the coefficients that are tested
    pair <- models[c(i - 1, i)]
    pair <- pair[order(purrr::map_dbl(pair, \(m) sum(!is.na(stats::coef(m)))))]
    wald <- if (has_named_wald(pair[[2]])) named_wald else model_wald
    wald(pair[[2]], pair[[1]], vcov = vcov, vcov_args = vcov_args)
  })
  dplyr::bind_rows(rows)
}

empty_wald <- function() {
  tibble::tibble(F = NA_real_, Chi2 = NA_real_, df_diff = NA_real_, df = NA_real_, p = NA_real_)
}

#' Wald chi-squared test of the coefficients that a model adds to a smaller
#' one, by name, for models with several kinds of coefficients (e.g.,
#' thresholds, or a count and a zero part)
#' @param null the smaller model, or `NULL` for a model with only constants or
#'   thresholds
#' @returns tibble like that of `model_wald_tests()`, empty if the larger model
#'   does not have all the coefficients of the smaller one
#' @keywords internal
#' @noRd
named_wald <- function(fit, null = NULL, vcov = NULL, vcov_args = NULL) {
  names_of <- \(m) names(stats::coef(m))[!is.na(stats::coef(m))]
  tested <- if (!is.null(null)) {
    if (insight::n_obs(null) != insight::n_obs(fit)) {
      return(empty_wald())
    }
    added_coefficients(names_of(fit), names_of(null))
  } else if (inherits(fit, c("clm", "clmm"))) {
    # Slopes that differ between thresholds (nominal) are with the thresholds
    # (e.g., "3|4.wt"), and the null model keeps the scale predictors
    alpha <- names(fit$alpha)
    nominal <- if (any(grepl(".(Intercept)", alpha, fixed = TRUE))) {
      alpha[!grepl(".(Intercept)", alpha, fixed = TRUE)]
    }
    intersect(names_of(fit), c(names(fit$beta), nominal))
  } else {
    setdiff(names_of(fit), c("(Intercept)", "count_(Intercept)", "zero_(Intercept)"))
  }
  if (length(tested) == 0) {
    return(empty_wald())
  }
  b <- stats::coef(fit)[tested]
  v <- model_vcov(fit, vcov, vcov_args)[tested, tested, drop = FALSE]
  chi2 <- run_test(drop(crossprod(b, solve(v, b))), NA_real_)
  tibble::tibble(
    F = NA_real_,
    Chi2 = chi2,
    df_diff = length(tested),
    df = NA_real_,
    p = stats::pchisq(chi2, length(tested), lower.tail = FALSE)
  )
}

#' Wald test of a model against a model nested in it
#'
#' The hypothesis is that the fitted values are those of a model with only the
#' predictors of the smaller model, so the models can be nested without
#' sharing coefficients (e.g., `x` and `poly(x, 2)`). When the smaller model's
#' coefficients are all in the larger one, it is the test of the added ones.
#' @param null the smaller model, or `NULL` for a model with only the constant
#'   that `fit` has (if any)
#' @returns tibble like that of `model_wald_tests()`, empty if the models are
#'   not nested, or have different cases or outcomes
#' @keywords internal
#' @noRd
model_wald <- function(fit, null = NULL, vcov = NULL, vcov_args = NULL) {
  b <- stats::coef(fit)
  b <- b[!is.na(b)]
  x <- stats::model.matrix(fit)[, names(b), drop = FALSE]
  if (is.null(null)) {
    x0 <- if (attr(stats::terms(fit), "intercept") == 1) matrix(1, nrow(x)) else x[, 0, drop = FALSE]
  } else {
    b0 <- stats::coef(null)
    x0 <- stats::model.matrix(null)[, names(b0)[!is.na(b0)], drop = FALSE]
    same <- identical(rownames(x), rownames(x0)) &&
      isTRUE(all.equal(
        stats::model.response(stats::model.frame(fit)),
        stats::model.response(stats::model.frame(null)),
        check.attributes = FALSE
      )) &&
      isTRUE(all.equal(fit$offset, null$offset, check.attributes = FALSE))
    if (!same) {
      return(empty_wald())
    }
  }
  # Columns of a common size, so that the tolerance suits them all
  size <- sqrt(colSums(x^2))
  x <- sweep(x, 2, size, "/")
  x0 <- sweep(x0, 2, sqrt(colSums(x0^2)), "/")
  tolerance <- 1e-7
  if (ncol(x0) > 0 && any(abs(qr.resid(qr(x), x0)) > tolerance)) {
    return(empty_wald())
  }
  # What the predictors add to those of the smaller model
  added <- svd(if (ncol(x0) > 0) qr.resid(qr(x0), x) else x)
  tested <- added$d > tolerance
  q <- sum(tested)
  if (q == 0 || q != ncol(x) - ncol(x0)) {
    return(empty_wald())
  }
  contrasts <- t(added$v[, tested, drop = FALSE]) * rep(size, each = q)
  v <- model_vcov(fit, vcov, vcov_args)[names(b), names(b), drop = FALSE]
  estimate <- contrasts %*% b
  chi2 <- run_test(
    drop(crossprod(estimate, solve(contrasts %*% v %*% t(contrasts), estimate))),
    NA_real_
  )
  # As in the table: z tests for models with a fixed dispersion
  is_z <- has_fixed_dispersion(fit)
  df <- if (is_z) NA_real_ else stats::df.residual(fit)
  tibble::tibble(
    F = if (is_z) NA_real_ else chi2 / q,
    Chi2 = if (is_z) chi2 else NA_real_,
    df_diff = q,
    df = df,
    p = if (is_z) {
      stats::pchisq(chi2, q, lower.tail = FALSE)
    } else {
      stats::pf(chi2 / q, q, df, lower.tail = FALSE)
    }
  )
}

#' Names of interactions with their parts in one order ("b:a" is "a:b")
#' @keywords internal
#' @noRd
sort_interactions <- function(x) {
  vapply(strsplit(x, ":", fixed = TRUE), \(p) paste(sort(p), collapse = ":"), character(1))
}

#' Coefficients that a model adds to a smaller one
#'
#' R names an interaction by the order of the variables in the formula, so
#' "a:b" and "b:a" are the same coefficient.
#' @param larger,smaller names of the coefficients of the models
#' @returns names in `larger`, or `NULL` if the smaller model has coefficients
#'   that the larger one does not
#' @keywords internal
#' @noRd
added_coefficients <- function(larger, smaller) {
  in_smaller <- sort_interactions(larger) %in% sort_interactions(smaller)
  if (sum(in_smaller) != length(smaller)) {
    return(NULL)
  }
  larger[!in_smaller]
}

# Tests against the null model ----

#' Test of a model against a model with only a constant
#'
#' Uses what the model stores where it can (the overall *F* test of `lm`, the
#' deviances of `glm`, and the likelihood ratio tests of `coxph` and
#' `survreg`). Otherwise, the model with only a constant (and the random
#' effects of mixed models) is fit to the same cases and tested as the other
#' models are. Both are in `model_kinds`.
#' @keywords internal
#' @noRd
null_test <- function(fit, test, se = "nid", vcov = NULL, vcov_args = NULL) {
  empty <- tibble::tibble(statistic = NA_real_, df1 = NA_real_, df2 = NA_real_, p = NA_real_)
  # The user hears of an error only if no other way gives the test
  problem <- NULL
  attempt <- function(code) {
    tryCatch(code, error = function(e) {
      problem <<- problem %||% e
      NULL
    })
  }
  untested <- function() {
    # (A model with only a constant has nothing to test)
    if (!is.null(problem) && !identical(constant_only(fit), TRUE)) {
      warn_failed_test(problem, "The test of the first model")
    }
    empty
  }
  stored <- attempt(stored_null_test(fit, test, vcov = vcov, vcov_args = vcov_args, se = se))
  if (!is.null(stored)) {
    return(stored)
  }
  if (!nests_constant(fit) || isTRUE(constant_only(fit))) {
    return(untested())
  }
  null_fit <- attempt(null_model(fit))
  if (is.null(null_fit)) {
    return(untested())
  }
  if (test == "chisq") {
    return(attempt(null_lrt(null_fit, fit)) %||% untested())
  }
  out <- attempt(run_pairwise_tests(list(null_fit, fit), test, se = se, vcov = vcov, vcov_args = vcov_args))
  if (NROW(out) != 2) {
    return(untested())
  }
  out[2, , drop = FALSE]
}

#' Is the constant the only coefficient of a model?
#' @returns `NA` if the model does not say
#' @keywords internal
#' @noRd
constant_only <- function(fit) {
  b <- tryCatch(insight::get_parameters(fit, effects = "fixed")$Parameter, error = function(e) NULL)
  if (length(b) == 0) NA else all(b == "(Intercept)")
}

#' Likelihood ratio test of a model against its null model
#'
#' Computed from the log-likelihoods, because performance::test_likelihoodratio()
#' looks for the data of each model and cannot find the null model's. Models
#' fit by REML are refit by maximum likelihood, because their fixed effects
#' differ.
#' @keywords internal
#' @noRd
null_lrt <- function(null_fit, fit) {
  if (is_mixed_model(fit)) {
    fit <- ml_refit_mixed(fit)
    null_fit <- ml_refit_mixed(null_fit)
  }
  if (inherits(fit, "gls") && identical(fit$method, "REML")) {
    fit <- gls_refit(fit)
  }
  if (inherits(fit, "rma")) {
    fit <- meta_refit(fit)
  }
  loglik <- if (inherits(fit, "coxme")) coxme_loglik else stats::logLik
  ll1 <- loglik(fit)
  ll0 <- loglik(null_fit)
  chisq <- 2 * (as.numeric(ll1) - as.numeric(ll0))
  df <- attr(ll1, "df") - attr(ll0, "df")
  tibble::tibble(
    statistic = chisq,
    df1 = df,
    df2 = NA_real_,
    p = stats::pchisq(chisq, df, lower.tail = FALSE)
  )
}

#' Null test from what a model stores, or `NULL`
#'
#' The test is the `null_test` of the model's kind in `model_kinds`.
#' @keywords internal
#' @noRd
stored_null_test <- function(fit, test, vcov = NULL, vcov_args = NULL, se = "nid") {
  # (Their null models have a constant, so they would not be nested)
  if ((inherits(fit, "survreg") || (inherits(fit, "mira") && !is_mice_mixed(fit))) && !nests_constant(fit)) {
    return(NULL)
  }
  # Models with other standard errors: the Wald test of all the slopes,
  # instead of the test that the model stores
  if (
    test %in% c("F", "chisq") && !inherits(fit, c("ivreg", "fixest", "plm")) &&
      tests_use_vcov(list(fit), vcov, vcov_args)
  ) {
    wald <- if (has_named_wald(fit)) named_wald else model_wald
    w <- wald(fit, vcov = vcov, vcov_args = vcov_args)
    return(tibble::tibble(statistic = if (test == "F") w$F else w$Chi2, df1 = w$df_diff, df2 = w$df, p = w$p))
  }
  own_test <- model_kind(list(fit))$null_test
  if (is.null(own_test)) {
    return(NULL)
  }
  own_test(fit, test = test, se = se, vcov = vcov, vcov_args = vcov_args)
}

# Null tests of kinds of models (`null_test` in `model_kinds`) ----

#' A null test from the *F* statistic that a model stores
#' @param f named vector of `value`, `numdf`, and `dendf`, or `NULL`
#' @keywords internal
#' @noRd
fstatistic_null_test <- function(f) {
  if (is.null(f)) {
    return(NULL)
  }
  tibble::tibble(
    statistic = unname(f[["value"]]),
    df1 = unname(f[["numdf"]]),
    df2 = unname(f[["dendf"]]),
    p = stats::pf(f[["value"]], f[["numdf"]], f[["dendf"]], lower.tail = FALSE)
  )
}

#' GEE models: the Wald test of all the slopes, from the covariance matrix of
#' the table (the test geepack's `anova()` gives against the refit null model)
#'
#' `geeglm` models have no likelihood or deviance test, so their null model is
#' refit.
#' @keywords internal
#' @noRd
gee_null_test <- function(fit, se) {
  slopes <- setdiff(names(stats::coef(fit)), "(Intercept)")
  if (inherits(fit, "geeglm") || length(slopes) == 0) {
    return(NULL)
  }
  w <- gee_coef_wald(fit, slopes, if (identical(se, "naive")) "naive" else "robust")
  tibble::tibble(statistic = w$Chi2, df1 = w$df, df2 = NA_real_, p = w$p)
}

#' Survey-weighted models: the design-based Wald test of all the terms
#' @keywords internal
#' @noRd
svy_null_test <- function(fit) {
  terms <- attr(stats::terms(fit), "term.labels")
  if (length(terms) == 0) {
    return(NULL)
  }
  w <- survey::regTermTest(fit, stats::reformulate(terms), method = "Wald")
  tibble::tibble(
    statistic = as.numeric(w$Ftest), df1 = as.numeric(w$df), df2 = as.numeric(w$ddf), p = as.numeric(w$p)
  )
}

#' Instrumental-variable models: the Wald test of all the coefficients, which
#' ivreg stores, or with the covariance matrix of `vcov`
#' @keywords internal
#' @noRd
ivreg_null_test <- function(fit, vcov, vcov_args) {
  if (!is.null(vcov)) {
    slopes <- setdiff(names(stats::coef(fit)), "(Intercept)")
    if (length(slopes) == 0) {
      return(NULL)
    }
    return(f_change(coef_wald(fit, slopes, df2 = fit$df.residual, v = model_vcov(fit, vcov, vcov_args))))
  }
  w <- summary(fit)$waldtest
  if (is.null(w)) {
    return(NULL)
  }
  tibble::tibble(statistic = unname(w[1]), df1 = unname(w[3]), df2 = unname(w[4]), p = unname(w[2]))
}

#' Fixed-effects models: the Wald test of all the coefficients (the null model
#' has only the fixed effects)
#' @keywords internal
#' @noRd
fixest_null_test <- function(fit, vcov, vcov_args) {
  w <- fixest_wald(fixest_use_vcov(fit, vcov, vcov_args))
  if (is.null(w)) NULL else f_change(w)
}

#' Survival models: the likelihood ratio test that `coxph` stores, or from the
#' two log-likelihoods that `survreg` stores
#' @keywords internal
#' @noRd
survival_null_test <- function(fit) {
  if (inherits(fit, "coxph")) {
    lt <- summary(fit)$logtest
    return(tibble::tibble(statistic = unname(lt[["test"]]), df1 = unname(lt[["df"]]), df2 = NA_real_, p = unname(lt[["pvalue"]])))
  }
  chisq <- 2 * diff(fit$loglik)
  df <- sum(fit$df) - fit$idf
  tibble::tibble(statistic = chisq, df1 = df, df2 = NA_real_, p = stats::pchisq(chisq, df, lower.tail = FALSE))
}

#' Generalized linear models: from the deviances they store
#' @keywords internal
#' @noRd
glm_null_test <- function(fit, test) {
  change <- fit$null.deviance - fit$deviance
  df1 <- fit$df.null - fit$df.residual
  if (test == "chisq") {
    return(tibble::tibble(statistic = change, df1 = df1, df2 = NA_real_, p = stats::pchisq(change, df1, lower.tail = FALSE)))
  }
  dispersion <- summary(fit)$dispersion
  f <- (change / df1) / dispersion
  tibble::tibble(statistic = f, df1 = df1, df2 = fit$df.residual, p = stats::pf(f, df1, fit$df.residual, lower.tail = FALSE))
}

# Models with and without a constant ----

#' Was a model fit without a constant (e.g., `y ~ 0 + x`)?
#'
#' Models that absorb fixed effects have constants, and Cox models never do.
#' @keywords internal
#' @noRd
lacks_constant <- function(fit) {
  if (inherits(fit, "mira")) {
    fit <- fit$analyses[[1]]
  }
  if (has_absorbed_fixed_effects(fit) || inherits(fit, c("coxph", "coxme", "rma"))) {
    return(FALSE)
  }
  if (inherits(fit, c("ivreg", "fixest", "lm_robust", "plm"))) {
    return(!("(Intercept)" %in% names(stats::coef(fit))))
  }
  if (inherits(fit, "rlmerMod")) {
    return(!("(Intercept)" %in% names(lme4::fixef(fit))))
  }
  terms <- tryCatch(stats::terms(fit), error = function(e) {
    tryCatch(stats::terms(stats::formula(fit)), error = function(e) NULL)
  })
  identical(as.numeric(attr(terms, "intercept")), 0)
}

#' Is a model with only a constant nested in this one?
#'
#' It is if the model has a constant, or predictors that add up to one (e.g.,
#' an indicator of each group).
#' @keywords internal
#' @noRd
nests_constant <- function(fit) {
  if (!lacks_constant(fit)) {
    return(TRUE)
  }
  if (inherits(fit, "mira")) {
    fit <- fit$analyses[[1]]
  }
  x <- tryCatch(as.matrix(stats::model.matrix(fit)), error = function(e) {
    # (e.g., gls models have no model.matrix() method)
    tryCatch(
      stats::model.matrix(
        stats::delete.response(stats::terms(stats::formula(fit))),
        insight::get_data(fit, verbose = FALSE)
      ),
      error = function(e) NULL
    )
  })
  !is.null(x) && qr(cbind(1, x))$rank == qr(x)$rank
}

#' Is the first model of a list tested against one with no predictors at all?
#'
#' The tests that models store, and Wald tests of all the coefficients, are,
#' if the model has no constant. (Null models that are fit for the test have
#' one.)
#' @param test,vcov,vcov_args as in `null_test()`
#' @keywords internal
#' @noRd
null_has_no_predictors <- function(fit, test, vcov = NULL, vcov_args = NULL) {
  if (inherits(fit, c("coxph", "svycoxph", "coxme"))) {
    return(TRUE)
  }
  if (inherits(fit, "rlmerMod")) {
    return(lacks_constant(fit))
  }
  lacks_constant(fit) && !inherits(fit, "survreg") &&
    (!inherits(fit, "mira") || is_mice_mixed(fit)) &&
    !is.null(tryCatch(stored_null_test(fit, test, vcov = vcov, vcov_args = vcov_args), error = function(e) NULL))
}

# Null models ----

#' A model with only a constant (and the random effects of mixed models),
#' fit to the same cases as `fit`
#'
#' With the `null_model` of the model's kind in `model_kinds`, if it has one.
#' @returns a model, or `NULL` if there is none to test against
#' @keywords internal
#' @noRd
null_model <- function(fit) {
  own_model <- model_kind(list(fit))$null_model %||% refit_null_model
  own_model(fit)
}

#' Refit a model with only a constant
#' @param bars random-effect terms to keep, as text
#' @param ml whether to refit a model fit by REML by maximum likelihood
#' @keywords internal
#' @noRd
refit_null_model <- function(fit, bars = NULL, ml = FALSE) {
  f <- stats::formula(fit)
  used <- stats::model.frame(fit)
  # The original data, limited to the cases the model used, so that the
  # response (e.g., factor(gear)) and any weights are found as in the model
  data <- tryCatch(
    {
      # (lme4 models are S4 objects, which have no fit$call)
      original <- eval(stats::getCall(fit)$data, environment(f))
      original[rownames(used), , drop = FALSE]
    },
    error = function(e) NULL
  )
  if (is.null(data)) {
    data <- used
  }
  response <- paste(deparse(f[[2]]), collapse = "")
  new_formula <- stats::as.formula(
    paste(response, "~", paste(c("1", bars), collapse = " + ")),
    env = environment(f)
  )
  if (ml) {
    return(stats::update(fit, formula. = new_formula, data = data, REML = FALSE))
  }
  stats::update(fit, formula. = new_formula, data = data)
}

#' Mixed models with only a constant and the random effects
#'
#' By maximum likelihood, because the fixed effects differ from the model's.
#' `null_lrt()` refits both models by maximum likelihood, too.
#' @keywords internal
#' @noRd
mixed_null_model <- function(fit) {
  if (inherits(fit, "lme")) {
    return(lme_refit(fit, fixed = stats::update(stats::formula(fit), . ~ 1)))
  }
  refit_null_model(
    fit,
    bars = lme4_bars(stats::formula(fit)),
    ml = inherits(fit, "glmmTMB") && isTRUE(fit$modelInfo$REML)
  )
}

#' Meta-analyses without moderators, by maximum likelihood
#' @returns `NULL` for models that have no moderators, or that apa7 does not
#'   test
#' @keywords internal
#' @noRd
meta_null_model <- function(fit) {
  if (isTRUE(fit$int.only) || inherits(fit, c("rma.ls", "rma.uni.selmodel", "robust.rma", "rma.gen"))) {
    return(NULL)
  }
  meta_refit(fit, null = TRUE)
}

#' Random-effect terms of a mixed-model formula, as text (e.g., "(1 | id)")
#' @keywords internal
#' @noRd
lme4_bars <- function(f) {
  rlang::check_installed("lme4", reason = "for the tests of mixed models.")
  # lme4 warns that findbars() has moved to the reformulas package
  bars <- suppressWarnings(lme4::findbars(f))
  vapply(bars, \(b) paste0("(", paste(deparse(b), collapse = ""), ")"), character(1))
}

# Performance rows of lists of models ----

#' Model comparison statistics as rows below each model's parameters
#'
#' For `apa_parameters(performance_layout = "rows")`. Each statistic of
#' `comparison` (e.g., *R*^2^ and its change) becomes a row after the model's
#' parameters (and random effects), labeled with its header in the label
#' column and with its value in the first value column. Statistics without a
#' value (e.g., the change in *R*^2^ of the first model) are left out.
#' @param d_fit stacked parameter tables, with `Model` first and the labels
#'   second
#' @param comparison output of [apa_performance_comparison()]
#' @returns `d_fit` with the rows added, in the order of the models
#' @keywords internal
#' @noRd
performance_rows <- function(d_fit, comparison, tests = NULL, after_tests = character(0)) {
  label_column <- colnames(d_fit)[2]
  value_column <- colnames(d_fit)[3]
  statistics <- setdiff(colnames(comparison), "Model")
  models <- unique(d_fit$Model)
  pieces <- purrr::map(models, \(model) {
    values <- comparison[comparison$Model == model, statistics, drop = FALSE]
    values <- if (nrow(values) == 1) unlist(values[1, ], use.names = TRUE) else character()
    values <- values[!is.na(values) & trimws(values) != ""]
    rows <- tibble::tibble(
      Model = rep(model, length(values)),
      # (as.character() keeps the column when there are no statistics, e.g.,
      # for models with only a test)
      label = as.character(names(values)),
      value = unname(as.character(values))
    )
    # The test of the change goes after the fit statistics and before the
    # information criteria (e.g., AIC)
    if (!is.null(tests)) {
      after <- rows$label %in% after_tests
      rows <- dplyr::bind_rows(rows[!after, ], tests[tests$Model == model, ], rows[after, ])
    }
    names(rows) <- c("Model", label_column, value_column)
    dplyr::bind_rows(d_fit[d_fit$Model == model, , drop = FALSE], rows)
  })
  d <- dplyr::bind_rows(pieces)
  # The statistics share the column with the parameter estimates, so the
  # column is aligned again (but a column of confidence intervals is left as
  # it is)
  if (!is_ci_md(d_fit[[value_column]])) {
    blank <- is.na(d[[value_column]]) | d[[value_column]] == ""
    d[[value_column]][!blank] <- realign_values(d[[value_column]][!blank])
  }
  d[] <- lapply(d, \(x) if (is.character(x)) dplyr::replace_values(x, from = NA, to = "") else x)
  d
}

# Test rows and their note ----

#' Rows of the tests of change, one per model
#' @param tests output of change_tests()
#' @returns tibble with `Model`, `label` (e.g., "*F*(1, 29)"), and `value`
#'   (the statistic with stars)
#' @keywords internal
#' @noRd
test_rows <- function(tests, models, test) {
  # Each df on its own, so that they are not padded to a common width
  df_text <- function(x) {
    vapply(x, \(v) {
      if (is.na(v)) {
        NA_character_
      } else if (abs(v - round(v)) < 1e-8) {
        formatC(round(v), format = "d", big.mark = ",")
      } else {
        sprintf("%.2f", v)
      }
    }, character(1))
  }
  label <- if (is_f_test(test)) {
    paste0("*F*(", df_text(tests$df1), ", ", df_text(tests$df2), ")")
  } else {
    paste0("*&chi;*^2^(", df_text(tests$df1), ")")
  }
  stars <- p2stars(tests$p, superscript = TRUE)
  stars[is.na(stars)] <- ""
  value <- paste0(align_chr(tests$statistic, accuracy = the$accuracy), stars)
  # A model that already has only a constant (df = 0) is not tested against
  # itself
  keep <- !is.na(tests$statistic) & !is.na(tests$df1) & tests$df1 > 0
  tibble::tibble(Model = models, label = label, value = value)[keep, , drop = FALSE]
}

#' Does a model absorb fixed effects? (fixest, estimatr's lm_robust, and plm
#' within models)
#'
#' The first model of a list of such models is tested against a model with
#' only the fixed effects, which the note says.
#' @keywords internal
#' @noRd
has_absorbed_fixed_effects <- function(m) {
  (inherits(m, "fixest") && length(m$fixef_vars) > 0) ||
    (inherits(m, "lm_robust") && isTRUE(m$fes)) ||
    plm_is_within(m)
}

#' Note definition of the test rows
#' @param test kind of test, a name of `change_test_kinds`
#' @param no_constant whether the models have no constant (Cox models), so
#'   that the first is tested against a model with no predictors (or, for
#'   mixed-effects Cox models, with only the random effects)
#' @param first whether the first model is tested (against a model with only
#'   a constant, or only the random or fixed effects), as in the rows of
#'   `apa_parameters()` lists; `apa_performance_comparison()` does not test
#'   it
#' @param vcov whether the tests use the covariance matrix that `vcov` gave
#' @param ignores_vcov whether the coefficients use `vcov`, but not the tests
#' @keywords internal
#' @noRd
test_row_definition <- function(test, mixed = FALSE, fixed_effects = FALSE, first = TRUE, no_constant = FALSE, vcov = FALSE, ignores_vcov = FALSE) {
  null_text <- if (!first) {
    NULL
  } else if (no_constant && mixed) {
    "for the first model, from a model with only the random effects"
  } else if (no_constant) {
    "for the first model, from a model with no predictors"
  } else if (mixed) {
    "for the first model, from a model with only a constant and the random effects"
  } else if (fixed_effects) {
    "for the first model, from a model with only the fixed effects"
  } else {
    "for the first model, from a model with only a constant"
  }
  kind <- change_test_kinds[[test]]$wording
  if (vcov) {
    # Not the F or likelihood ratio test of ordinary standard errors
    kind <- "Wald test, based on these standard errors,"
  }
  symbol <- if (is_f_test(test)) "*F*" else "*&chi;*^2^"
  stats::setNames(
    paste0(
      kind,
      " of the change in fit from the previous model",
      if (!is.null(null_text)) paste0(" (", null_text, ")"),
      if (ignores_vcov) ", which does not use the covariance matrix of the standard errors"
    ),
    symbol
  )
}

#' Which statistics of a list of models are from refits by maximum likelihood
#' (see `refit_sentence()`)
#' @param comparison the list's `apa_performance_comparison()` table
#' @param changes the tests from `change_tests()`, or `NULL` if none are shown
#' @keywords internal
#' @noRd
list_refit <- function(models, comparison, changes = NULL) {
  refit <- attr(comparison, "apa_note", exact = TRUE)$refit
  if (is.null(changes)) {
    return(refit)
  }
  shown <- !is.na(changes$statistic)
  # The null model has different fixed effects, so its test always refits
  # models that were fit by REML
  first <- shown[1] && fit_by_reml(models[[1]])
  others <- any(shown[-1]) && list_is_refit(models)
  c(if (others) "Chi2" else if (first) "Chi2_first", setdiff(refit, "Chi2"))
}

#' Are models refit for the tests of their changes in fit?
#' @keywords internal
#' @noRd
list_is_refit <- function(models) {
  models <- unname(models)
  if (all(purrr::map_lgl(models, \(m) inherits(m, "rma")))) {
    return(suppressWarnings(meta_comparison_fits(models))$refit)
  }
  if (all(purrr::map_lgl(models, \(m) inherits(m, "gls")))) {
    return(any(purrr::map_lgl(models, fit_by_reml)))
  }
  is_reml_list(models) &&
    !identical(suppressWarnings(mixed_comparison_fits(models)), models)
}

#' Was a model fit by REML, or another method without a maximum likelihood?
#' @keywords internal
#' @noRd
fit_by_reml <- function(fit) {
  if (inherits(fit, "rma")) {
    return(!fit$method %in% c("ML", "FE", "EE", "CE"))
  }
  if (inherits(fit, "gls")) {
    return(identical(fit$method, "REML"))
  }
  is_mixed_model(fit) && is_reml(fit)
}

# Refitting nlme models ----

#' Refit an nlme::lme model by maximum likelihood, optionally with other
#' fixed effects
#'
#' The call of an lme model names lme.formula(), which cannot be found unless
#' nlme is attached, so the call is rebuilt with nlme::lme().
#' @keywords internal
#' @noRd
lme_refit <- function(fit, fixed = NULL) {
  cl <- fit$call
  cl[[1]] <- quote(nlme::lme)
  cl$method <- "ML"
  cl$data <- nlme::getData(fit)
  if (!is.null(fixed)) {
    cl$fixed <- fixed
  }
  env <- environment(stats::formula(fit))
  tryCatch(
    eval(cl, env),
    error = function(e) {
      # The other optimizer of nlme often converges when nlminb() does not
      cl$control <- nlme::lmeControl(opt = "optim", maxIter = 200, msMaxIter = 500)
      eval(cl, env)
    }
  )
}

#' Was a mixed model fit by restricted maximum likelihood?
#' @keywords internal
#' @noRd
is_reml <- function(fit) {
  if (inherits(fit, "merMod")) {
    return(lme4::isREML(fit))
  }
  if (inherits(fit, "glmmTMB")) {
    return(isTRUE(fit$modelInfo$REML))
  }
  inherits(fit, "lme") && identical(fit$method, "REML")
}

#' Are these mixed models, at least one of which was fit by REML?
#' @keywords internal
#' @noRd
is_reml_list <- function(models) {
  length(models) > 0 && all(purrr::map_lgl(models, is_mixed_model)) && any(purrr::map_lgl(models, is_reml))
}

#' Refit a mixed model by maximum likelihood if it was fit by REML
#' @keywords internal
#' @noRd
ml_refit_mixed <- function(fit) {
  if (!is_reml(fit)) {
    return(fit)
  }
  if (inherits(fit, "merMod")) {
    return(lme4::refitML(fit))
  }
  if (inherits(fit, "lme")) {
    return(lme_refit(fit))
  }
  cl <- fit$call
  cl[[1]] <- quote(glmmTMB::glmmTMB)
  cl$REML <- FALSE
  # Where the formula was written, so that data in a function are found
  eval(cl, environment(stats::formula(fit)))
}

#' Likelihood ratio tests of nested mixed models, some of them fit by REML
#'
#' REML likelihoods of models with different fixed effects cannot be compared,
#' so the models are refit by maximum likelihood. When the fixed effects are the
#' same, lme4 models are also refit, but the REML likelihoods of nlme and
#' glmmTMB models are compared, as each package's anova() does. A refit that
#' does not converge leaves the tests empty, with a warning.
#' performance::test_likelihoodratio() (0.20.0) evaluates the likelihood at the
#' REML estimates instead, and compares the REML likelihoods of glmmTMB models.
#' @returns as `gls_lr_tests()`
#' @keywords internal
#' @noRd
mixed_lr_tests <- function(models, call = rlang::caller_env()) {
  fits <- mixed_comparison_fits(models, call = call)
  if (is.null(fits)) {
    empty <- rep(NA_real_, length(models))
    return(tibble::tibble(df = empty, df_diff = empty, Chi2 = empty, p = empty))
  }
  likelihood_tests(fits)
}

#' The mixed models whose likelihoods the tests compare: the models as they
#' were fit, or refit by maximum likelihood (see `mixed_lr_tests()`)
#' @returns list of models, or `NULL` (with a warning) if a refit fails
#' @keywords internal
#' @noRd
mixed_comparison_fits <- function(models, call = rlang::caller_env()) {
  models <- unname(models)
  fixed <- lapply(models, \(m) {
    d <- insight::get_parameters(m, effects = "fixed")
    sort(paste(d[["Component"]], d$Parameter))
  })
  # (REML and maximum likelihoods cannot be compared with each other, either)
  refit <- length(unique(fixed)) > 1 ||
    any(purrr::map_lgl(models, \(m) inherits(m, "merMod"))) ||
    !all(purrr::map_lgl(models, is_reml))
  if (!refit) {
    return(models)
  }
  ml <- tryCatch(lapply(models, ml_refit_mixed), error = function(e) e)
  if (inherits(ml, "error")) {
    cli::cli_warn(
      c(
        "The likelihood ratio tests are left out, because a model could not be refit by maximum likelihood.",
        x = "{conditionMessage(ml)}",
        i = "Fit the models by maximum likelihood (e.g., {.code method = \"ML\"} or {.code REML = FALSE})."
      ),
      call = call
    )
    return(NULL)
  }
  ml
}

#' The estimator argument of performance::test_likelihoodratio() for a list
#' of models
#'
#' performance treats parametric survival models with a normal distribution
#' (e.g., Tobit models) as linear models and compares them by their residual
#' sums of squares ("OLS"), not by their log-likelihoods.
#' @keywords internal
#' @noRd
lrt_estimator <- function(models) {
  if (length(models) > 0 && all(purrr::map_lgl(models, \(m) inherits(m, "survreg")))) {
    return(list(estimator = "ML"))
  }
  list()
}

# Tests of generalized linear models ----

#' Is a model a `glm` whose dispersion is estimated (e.g., Gamma, quasi)?
#' @keywords internal
#' @noRd
has_estimated_dispersion <- function(fit) {
  class(fit)[1] == "glm" && !has_fixed_dispersion(fit)
}

#' Are these GLMs that performance does not test as anova() does?
#'
#' With an estimated dispersion, performance::test_wald() (0.20.0) divides by
#' the deviance of the largest model over its df instead of the Pearson
#' estimate that summary() and anova() use, and gives no F tests of
#' quasi-binomial models. With a fixed dispersion, insight (1.8.0) gets the
#' likelihood wrong when the outcome is computed in the formula (e.g.,
#' `status == 2`, `factor(status)`, `I(k + 1)`, or `cbind(k, 8 - k)`), because
#' it reads the variable instead of the outcome.
#' @keywords internal
#' @noRd
is_glm_test_list <- function(models) {
  if (length(models) < 2) {
    return(FALSE)
  }
  if (!all(purrr::map_lgl(models, \(m) class(m)[1] == "glm"))) {
    return(FALSE)
  }
  # All with a fixed dispersion, or all with an estimated one
  length(unique(purrr::map_lgl(models, has_fixed_dispersion))) == 1 &&
    length(unique(purrr::map_chr(models, \(m) stats::family(m)$family))) == 1
}

#' Tests of nested GLMs, as stats::anova() computes them
#'
#' performance tests the models first, because it stops with an error when
#' they are not nested or have different data.
#' @param models models for which `is_glm_test_list()` is `TRUE`
#' @returns tibble like that of `likelihood_tests()`, or with `F` in place of
#'   `Chi2` for models with an estimated dispersion
#' @keywords internal
#' @noRd
glm_change_tests <- function(models) {
  models <- unname(models)
  if (has_fixed_dispersion(models[[1]])) {
    suppressMessages(muffle_backtick_warning(
      do.call(performance::test_likelihoodratio, models)
    ))
    return(likelihood_tests(models))
  }
  suppressMessages(muffle_backtick_warning(
    do.call(performance::test_wald, models)
  ))
  df <- purrr::map_dbl(models, stats::df.residual)
  largest <- which.min(df)
  df_diff <- c(NA_real_, -diff(df))
  df_diff[!is.na(df_diff) & df_diff == 0] <- NA_real_
  change <- c(NA_real_, -diff(purrr::map_dbl(models, stats::deviance)))
  f <- change / df_diff / summary(models[[largest]])$dispersion
  tibble::tibble(
    df = df[largest],
    df_diff = df_diff,
    F = f,
    p = stats::pf(f, abs(df_diff), df[largest], lower.tail = FALSE)
  )
}

#' Marginal and conditional *R*^2^ and *ICC* of a mixed model
#'
#' insight (1.8.0) treats a model as singular when the determinant of the
#' covariance matrix of its random effects is below a tolerance, and then
#' performance (0.20.0) leaves all the random effects out of the marginal
#' *R*^2^, which is too large, and has no conditional *R*^2^ or *ICC*. This
#' happens if one of several variances is 0 or a correlation is 1 or -1, and
#' for models that are not singular if the outcome has small units (e.g.,
#' seconds instead of milliseconds). No determinant is below a negative
#' tolerance. (With a tolerance of 0, those that rounding makes negative
#' are.)
#' @returns list with `R2_marginal`, `R2_conditional`, and `ICC`, which are
#'   missing if they cannot be computed
#' @keywords internal
#' @noRd
mixed_r2 <- function(fit) {
  compute <- function(f) {
    tryCatch(
      quiet_output(suppressMessages(suppressWarnings(
        as.list(f(fit, tolerance = -1, verbose = FALSE))
      ))),
      error = function(e) NULL
    )
  }
  value <- \(x) if (is.numeric(x) && length(x) == 1) as.numeric(x) else NA_real_
  r2 <- compute(performance::r2)
  icc <- compute(performance::icc)
  list(
    R2_marginal = value(r2$R2_marginal),
    R2_conditional = value(r2$R2_conditional),
    ICC = value(icc$ICC_adjusted)
  )
}

#' Replace the *R*^2^ and *ICC* of mixed models that performance computed
#' without their random effects (see `mixed_r2()`)
#'
#' Those have no conditional *R*^2^. The others are not computed again,
#' because that can be slow (it refits the null model of `glmer()` models).
#' @param d data frame with one row per model
#' @keywords internal
#' @noRd
correct_mixed_r2 <- function(d, models) {
  for (i in which(purrr::map_lgl(models, \(m) is_mixed_model(m) || inherits(m, "clmm")))) {
    if ("R2_conditional" %in% colnames(d) && !is.na(d$R2_conditional[i])) {
      next
    }
    values <- mixed_r2(models[[i]])
    # (e.g., glmmTMB models without random effects)
    if (is.na(values$R2_conditional)) {
      next
    }
    for (column in names(values)) {
      if (!column %in% colnames(d)) {
        d[[column]] <- NA_real_
      }
      d[[column]] <- as.numeric(d[[column]])
      d[[column]][i] <- values[[column]]
    }
  }
  d
}

#' Information criteria as stats computes them
#'
#' Replaces the AIC, AICc, and BIC of performance for some models (and the
#' *R*^2^ of Gaussian and inverse Gaussian GLMs, which is wrong when the outcome is computed in the
#' formula):
#'
#' - GLMs and GAMs, for which they are infinite or wrong when the outcome is
#'   computed in the formula (see `is_glm_test_list()`)
#' - `gls` models fit by REML, for which performance uses the maximum
#'   likelihood of one model but the restricted likelihood of mixed models
#' - Cox models, for which BIC (and AICc) use the number of cases rather than
#'   the number of events (Volinsky & Raftery, 2000), as `BIC()` and coxme do
#' - REML models that were refit by maximum likelihood for the tests of a
#'   table, for which performance evaluates the likelihood at the REML
#'   estimates
#' @param d tibble with one row per model
#' @param models list of the models
#' @param fits list of the models that the tests of the table compare
#' @returns `d` with the corrected columns
#' @keywords internal
#' @noRd
correct_criteria <- function(d, models, fits = NULL) {
  d <- correct_mixed_r2(d, models)
  as_stats <- purrr::map_lgl(models, \(m) {
    class(m)[1] %in% c("glm", "gam") || inherits(m, "gls") ||
      (inherits(m, "coxph") && !inherits(m, "svycoxph"))
  })
  if (!is.null(fits)) {
    as_stats[] <- TRUE
  }
  for (i in which(as_stats)) {
    fit <- (fits %||% models)[[i]]
    aic <- stats::AIC(fit)
    k <- attr(stats::logLik(fit), "df")
    n <- stats::nobs(fit)
    values <- list(
      AIC = aic,
      AICc = aic + 2 * k * (k + 1) / (n - k - 1),
      BIC = stats::BIC(fit)
    )
    for (column in intersect(names(values), colnames(d))) {
      d[[column]][i] <- values[[column]]
    }
    if ("R2" %in% colnames(d) && class(fit)[1] == "glm" && stats::family(fit)$family %in% c("gaussian", "inverse.gaussian")) {
      y <- stats::model.response(stats::model.frame(fit))
      w <- stats::weights(fit, "prior") %||% rep(1, length(y))
      d$R2[i] <- 1 - sum(w * (y - stats::fitted(fit))^2) / sum(w * (y - stats::weighted.mean(y, w))^2)
    }
    # performance (0.20.0) ignores the weights in Tjur's R2
    if ("R2_Tjur" %in% colnames(d) && class(fit)[1] == "glm" && !is.na(d$R2_Tjur[i])) {
      w <- stats::weights(fit, "prior")
      if (length(unique(w)) > 1 && all(fit$y %in% c(0, 1))) {
        d$R2_Tjur[i] <- tjur_r2(fit$y, stats::fitted(fit, na.action = NULL), w)
      }
    }
  }
  # The weights of the models follow from the corrected values
  if (any(as_stats)) {
    for (column in intersect(c("AIC", "AICc", "BIC"), colnames(d))) {
      weight <- paste0(column, "_wt")
      if (weight %in% colnames(d)) {
        relative <- exp(-(d[[column]] - min(d[[column]])) / 2)
        d[[weight]] <- relative / sum(relative)
      }
    }
  }
  d
}

#' Tjur's R2: the difference in mean predicted probability between the cases
#' with and without the outcome, each counted by its weight
#' @param y outcome, 0 or 1
#' @keywords internal
#' @noRd
tjur_r2 <- function(y, predicted, weights = NULL) {
  weights <- weights %||% rep(1, length(y))
  mean_of <- \(value) stats::weighted.mean(predicted[y == value], weights[y == value])
  mean_of(1) - mean_of(0)
}

# Models side by side ----

#' The default columns of a model that is beside others
#'
#' Those of the model's own table, without the standardized coefficients and
#' the test statistic and its degrees of freedom, which leave little room.
#' @returns names of columns, or `NULL` if the method has no fixed default
#' @keywords internal
#' @noRd
narrow_parameters <- function(fit) {
  # (is() has the parents of S4 classes, e.g., merMod)
  for (cls in if (isS4(fit)) methods::is(fit) else class(fit)) {
    method <- utils::getS3method("apa_parameters", cls, optional = TRUE, envir = asNamespace("apa7"))
    if (!is.null(method)) {
      own <- eval(formals(method)$predictor_parameters, asNamespace("apa7"))
      return(if (is.null(own)) NULL else setdiff(own, c("Std_Coefficient", "t", "z", "df_error")))
    }
  }
  NULL
}

#' Rows for the tests of change that models side by side can share
#'
#' The labels of tests have their degrees of freedom (e.g., "*F*(1, 29)"). If
#' these differ between models, they go in a row of their own.
#' @param tests output of `test_rows()`
#' @keywords internal
#' @noRd
shared_test_rows <- function(tests) {
  if (length(unique(tests$label)) < 2) {
    return(tests)
  }
  pattern <- "^(.*)[(](.*)[)]$"
  df <- tests
  df$value <- sub(pattern, "\\2", tests$label)
  df$label <- "*df*"
  tests$label <- sub(pattern, "\\1", tests$label)
  dplyr::bind_rows(tests, df)
}

#' Combine the orders of several vectors
#'
#' A value that the earlier vectors lack goes before the next one that they
#' have.
#' @param orders list of character vectors, each without duplicates
#' @returns the values of all the vectors
#' @keywords internal
#' @noRd
merge_orders <- function(orders) {
  out <- character(0)
  for (own in orders) {
    for (k in which(!own %in% out)) {
      following <- intersect(own[-seq_len(k)], out)
      at <- if (length(following) > 0) match(following[1], out) - 1 else length(out)
      out <- append(out, own[k], after = at)
    }
  }
  out
}

#' Names of rows that are the same in the tables of several models
#'
#' Rows under headings have the headings in their names, because a label can be
#' under more than one (e.g., the constant of the fixed effects, and that of
#' the random effects).
#' @param labels row labels, indented with em spaces under their headings
#' @keywords internal
#' @noRd
row_paths <- function(labels) {
  level <- nchar(sub("^(\u2003*).*$", "\\1", labels))
  above <- character(0)
  paths <- character(length(labels))
  for (i in seq_along(labels)) {
    above <- c(above[seq_len(min(level[i], length(above)))], trimws(labels[i], whitespace = "[\\h\\v]"))
    paths[i] <- paste(c(level[i], above), collapse = "\r")
  }
  make.unique(paths, sep = "\n")
}

#' Put stacked tables of models side by side
#'
#' @param d stacked tables, with `Model` first and the labels second, in which
#'   each model's fit statistics follow its parameters
#' @param models names of the models
#' @param n_parameters number of rows of each model's parameters
#' @returns tibble with a row per parameter and statistic, and columns named
#'   by model and statistic (TAB-1)
#' @keywords internal
#' @noRd
models_in_columns <- function(d, models, n_parameters) {
  d <- tibble::as_tibble(d)
  label <- colnames(d)[2]
  statistics <- colnames(d)[-(1:2)]
  blocks <- lapply(models, \(m) d[d$Model == m, ])
  blocks <- purrr::map2(blocks, n_parameters, \(b, n) {
    is_fit <- seq_len(nrow(b)) > n
    b$path <- c(paste0("parameter\r", row_paths(b[[label]][!is_fit])), paste0("fit\r", b[[label]][is_fit]))[seq_len(nrow(b))]
    b
  })
  paths <- lapply(blocks, \(b) b$path)
  # The fit statistics go below the parameters of every model
  rows <- c(
    merge_orders(lapply(paths, \(p) p[startsWith(p, "parameter")])),
    merge_orders(lapply(paths, \(p) p[startsWith(p, "fit")]))
  )
  all <- dplyr::bind_rows(blocks)
  out <- tibble::tibble(all[[label]][match(rows, all$path)], .name_repair = \(x) label)
  for (i in seq_along(blocks)) {
    b <- blocks[[i]]
    at <- match(rows, b$path)
    # (Underscores in names would make more spanners)
    spanner <- gsub("_", " ", models[i], fixed = TRUE)
    for (s in statistics) {
      x <- b[[s]][at]
      x[is.na(x)] <- ""
      filled <- trimws(x) != ""
      # (e.g., z in a list that also has models with t)
      if (!any(filled)) next
      x[filled] <- realign_values(x[filled])
      x[!filled] <- ""
      out[[paste0(spanner, "_", s)]] <- x
    }
  }
  out
}

# Lists of models that cannot be compared ----

#' Can the models of a list be tested against each other?
#'
#' Models of different kinds (e.g., a Cox and a parametric survival model, or
#' an `lm` and an `lmrob` model) are never nested, or have likelihoods that
#' cannot be compared, even where a statistic can be computed. Neither can
#' their *R*^2^ values, so they have no changes in fit (TAB-7). Nor do models
#' of different outcomes, or of different samples.
#' @keywords internal
#' @noRd
are_comparable <- function(models) {
  is.null(why_not_comparable(models))
}

#' Why the models of a list cannot be tested against each other
#' @returns `"kinds"`, `"outcomes"`, `"samples"`, `"cases"`, or `NULL` if they
#'   can be
#' @keywords internal
#' @noRd
why_not_comparable <- function(models) {
  if (test_kinds(models) > 1) {
    return("kinds")
  }
  different_data(models)
}

#' How many families of models does a list have?
#' @keywords internal
#' @noRd
test_kinds <- function(models) {
  length(unique(purrr::map_chr(models, test_family)))
}

#' Do the models of a list have different outcomes or samples?
#'
#' Models with the same outcome have different samples (e.g., one model for
#' men and one for women) if none has all the cases of another, or if they
#' have the same predictors. Models with other predictors, of which one has all
#' the cases of the other, have different cases, usually because of missing
#' values. Their fit cannot be compared until they are fit to the same cases.
#' @returns `"outcomes"`, `"samples"`, `"cases"`, or `NULL`
#' @keywords internal
#' @noRd
different_data <- function(models) {
  # (Meta-analyses are checked by meta_comparison_fits(), and lavaan models
  # have their own comparisons)
  if (length(models) < 2 || any(purrr::map_lgl(models, \(m) inherits(m, c("rma", "lavaan"))))) {
    return(NULL)
  }
  models <- lapply(unname(models), \(m) if (inherits(m, "mira")) m$analyses[[1]] else m)
  formulas <- lapply(models, model_formula)
  if (any(lengths(formulas) < 3)) {
    return(NULL)
  }
  # (Surv() and survival::Surv() are the same)
  side <- function(i) {
    purrr::map_chr(formulas, \(f) gsub("[[:alnum:].]+:::?", "", paste(deparse(f[[i]]), collapse = " ")))
  }
  outcomes <- side(2)
  values <- lapply(models, outcome_values)
  same_values <- purrr::map_lgl(values[-1], identical, values[[1]])
  # (An outcome may be written in two ways, e.g., am and factor(am))
  if (any(outcomes[-1] != outcomes[1] & (!same_values | lengths(values[-1]) == 0))) {
    return("outcomes")
  }
  # The same cases may be in another order
  values <- lapply(values, sort)
  if (length(unique(values)) == 1 || any(lengths(values) == 0)) {
    return(NULL)
  }
  if (length(unique(side(3))) == 1) {
    return("samples")
  }
  counts <- lapply(values, table)
  contains <- function(x, y) all(names(y) %in% names(x)) && all(x[names(y)] >= y)
  nested <- utils::combn(counts, 2, \(x) contains(x[[1]], x[[2]]) || contains(x[[2]], x[[1]]))
  if (all(nested)) "cases" else "samples"
}

#' Warn that nested models of different cases are not compared
#' @param reason from `why_not_comparable()`
#' @keywords internal
#' @noRd
warn_different_cases <- function(reason, call = rlang::caller_env()) {
  if (!identical(reason, "cases")) {
    return(invisible(NULL))
  }
  cli::cli_warn(
    c(
      "Changes in fit are not shown, because the models were fit to different cases.",
      i = "Cases with missing values of a model's variables are left out of that model.",
      i = "To compare the models, fit them to the cases that have no missing values of any model's variables (e.g., with {.fn tidyr::drop_na})."
    ),
    class = "apa7_different_cases",
    call = call
  )
}

#' The formula of a model, or `NULL` if it has none with an outcome
#' @keywords internal
#' @noRd
model_formula <- function(fit) {
  f <- tryCatch(stats::formula(fit), error = \(e) NULL)
  if (inherits(f, "brmsformula")) {
    f <- f$formula
  }
  # (length() of a Formula, e.g., of a plm model, is that of its parts)
  if (inherits(f, "Formula")) {
    class(f) <- "formula"
  }
  if (inherits(f, "formula") && length(f) == 3) f
}

#' The outcome of each case of a model, as text, in order
#' @keywords internal
#' @noRd
outcome_values <- function(fit) {
  y <- tryCatch(
    suppressWarnings(stats::model.response(stats::model.frame(fit))),
    error = \(e) NULL
  )
  if (is.null(y)) {
    y <- tryCatch(quiet_output(suppressWarnings(insight::get_response(fit, verbose = FALSE))), error = \(e) NULL)
  }
  if (is.null(y)) {
    return(NULL)
  }
  as_text <- function(x) {
    # (e.g., 0 and 1 as a factor)
    number <- if (is.factor(x)) suppressWarnings(as.numeric(as.character(x)))
    if (!is.null(number) && !anyNA(number)) {
      x <- number
    }
    if (is.numeric(x)) format(signif(as.numeric(x), 10), digits = 10, trim = TRUE, scientific = TRUE) else as.character(x)
  }
  # (Outcomes with several columns, e.g., those of survival models)
  if (is.matrix(y) || is.data.frame(y)) {
    columns <- lapply(seq_len(ncol(y)), \(i) as_text(if (is.data.frame(y)) y[[i]] else unclass(y)[, i]))
    do.call(paste, columns)
  } else {
    as_text(y)
  }
}

#' The family of models that a model can be tested against
#' @returns a string that is the same for models that can be compared
#' @keywords internal
#' @noRd
test_family <- function(fit) {
  # Most specific classes first (e.g., gam and svyglm models are also glm)
  groups <- list(
    bayes = c("stanreg", "brmsfit"),
    weightit = weightit_classes,
    logistf = "logistf", rlmerMod = "rlmerMod",
    mlm = "mlm", rq = "rq", rlm = "rlm", lmrob = "lmrob", glmrob = "glmrob",
    gam = "gam", gls = "gls", rma = "rma", coxme = "coxme", clmm = "clmm",
    mixed = c("merMod", "glmmTMB", "lme"),
    svycoxph = "svycoxph", clogit = "clogit", coxph = "coxph",
    survreg = "survreg", betareg = "betareg",
    polr = "polr", clm = "clm", multinom = "multinom",
    zeroinfl = "zeroinfl", hurdle = "hurdle", gee = "gee",
    lm_robust = "lm_robust", ivreg = "ivreg", fixest = "fixest", plm = "plm",
    mira = "mira", svyolr = "svyolr", svyglm = "svyglm",
    glm = c("glm", "lm")
  )
  group <- names(groups)[purrr::map_lgl(groups, \(x) inherits(fit, x))][1]
  if (is.na(group)) {
    return(class(fit)[1])
  }
  # Models with different links or distributions are not nested
  detail <- switch(
    group,
    glm = ,
    mixed = if (inherits(fit, "lme") || !inherits(fit, c("glm", "merMod", "glmmTMB"))) {
      "gaussian identity"
    } else {
      f <- stats::family(fit)
      # A Poisson model is a negative binomial model without overdispersion
      name <- if (grepl("^(Negative Binomial|nbinom)", f$family)) "poisson" else f$family
      paste(name, f$link)
    },
    # Pooled models are compared as their analyses are
    mira = test_family(fit$analyses[[1]]),
    weightit = paste(class(fit)[1], fit$family$family, fit$family$link),
    polr = fit$method,
    clm = fit$link,
    survreg = {
      dist <- if (is.character(fit$dist)) fit$dist else "custom"
      # Weibull models with a fixed scale
      if (dist %in% c("exponential", "rayleigh")) "weibull" else dist
    }
  )
  paste(c(group, detail), collapse = " ")
}
