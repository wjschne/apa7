# What each kind of model gets by default in lists of models (TAB-7): one
# entry per kind, used by apa_parameters() lists and
# apa_performance_comparison(). The kinds of tests that the
# entries name are in change_test_kinds (R/list_rows.R).

# Kinds of models ----

#' Kinds of models in lists, and their default statistics (TAB-7)
#'
#' A list of models is of the first kind here that fits *every* model in it
#' (see `model_kind()`), so a class goes before the classes it inherits from
#' (e.g., `gam` and `svyglm` models are also `glm`, and `tobit` models are also
#' `survreg`). Each entry has:
#'
#' - `classes`: the classes of the models
#' - `matches`: a function of one model, for kinds that `classes` alone do not
#'   identify
#' - `rows`: the statistics of the rows layout, a list (or a function of the
#'   list of models that returns one) of `fit` (metrics shown before the test,
#'   e.g., `"R2"` and `"deltaR2"`), `test` (a name of `change_test_kinds`, or
#'   `NULL` for none), and `extra` (metrics after the test, e.g., `"AIC"`)
#' - `columns`: the metrics of the columns layout (or a function of the list of
#'   models that returns them), for kinds without a valid *R*^2^ or without
#'   nested tests to star. Others have the usual *R*^2^ and its change (see
#'   `list_column_defaults()`).
#' - `comparison`: for `apa_performance_comparison()`, a list (or a function of
#'   the list of models that returns one) of the default `metrics`, those of
#'   `metrics = "all"` (`all`), and the `test`, where it is not that of `rows`.
#'   Others have those of `usual_comparison_metrics()`.
#' - `table`: the function that computes the table of
#'   `apa_performance_comparison()` (see R/comparison_tables.R). Others have
#'   `usual_comparison_table()`.
#' - `null_test`: for the first model of a list, a function of the model (and
#'   `test`, `se`, `vcov`, and `vcov_args`) that tests it against its null
#'   model from what it stores or from its coefficients, and returns what
#'   `null_test()` does, or `NULL` if it cannot. Without one, the null model is
#'   fit.
#' - `null_model`: the function that fits the null model, for kinds that
#'   `refit_null_model()` does not suit
#'
#' These are decided for each model of a list (see `kind_value()`), so each is
#' a value, or a function of one model that returns it:
#'
#' - `family`: a string that is the same for models that can be tested against
#'   each other (see `test_family()`). Without one, all models of the kind can.
#' - `vcov_tests`: how the tests use the `vcov` argument (see
#'   `tests_use_vcov()`): `"model"` for Wald tests of the coefficients that a
#'   model adds, `"named"` for the same tests with coefficients matched by name,
#'   if the standard errors use `vcov`, `"own"` for the kind's own tests, and
#'   `"ignored"` for coefficients that use it and tests that do not. Without
#'   one, nothing uses it, or the class's own file says so in the note.
#' - `null_constant`: whether the null model has a constant: `"never"`,
#'   `"always"` (also when the model has none, so it is not tested), or
#'   `"model"` if the model has one. Without one, as `"model"` for a test from
#'   `null_test`, and `"always"` for a null model that is fit.
#' - `by_reml`: whether a model was fit by REML, or another method without a
#'   maximum likelihood
#' - `refit_ml`: the model that likelihood ratio tests against the null model
#'   use, for kinds that can be fit by REML
#' - `loglik`: its log-likelihood, for kinds that `stats::logLik()` does not
#'   suit
#'
#' Functions of other files are called in functions, because files are loaded
#' in alphabetical order.
#' @keywords internal
#' @noRd
model_kinds <- list(
  # Compared by their fit, without tests
  bayes = list(
    classes = c("stanreg", "brmsfit"),
    rows = list(fit = "R2", test = NULL, extra = c("ELPD", "LOOIC")),
    columns = c("R2", "ELPD", "LOOIC"),
    comparison = list(
      metrics = c("R2", "ELPD", "ELPD_diff", "ELPD_diff_SE"),
      all = c("R2", "R2_adjusted", "ELPD", "ELPD_diff", "ELPD_diff_SE", "LOOIC", "WAIC", "RMSE", "Sigma")
    )
  ),
  # Weighted for covariate balance (WeightIt): Wald tests of the added terms,
  # with no fit statistics, because the weights are not part of a likelihood
  weightit = list(
    classes = c("glm_weightit", "ordinal_weightit", "multinom_weightit", "coxph_weightit"),
    rows = list(fit = character(0), test = "weightit", extra = character(0)),
    comparison = list(
      metrics = c("Chi2", "df", "p"),
      all = c("Chi2", "df", "p")
    ),
    table = \(models, opts) test_only_table(models, opts, weightit_wald_tests),
    null_test = \(fit, ...) weightit_null_test(fit),
    family = \(fit) paste(c("weightit", class(fit)[1], fit$family$family, fit$family$link), collapse = " "),
    null_constant = \(fit) if (inherits(fit, "coxph")) "never"
  ),
  # Firth logistic regressions: Tjur's R2 and penalized likelihood ratio
  # tests, without AIC, because the likelihood is penalized
  logistf = list(
    classes = "logistf",
    rows = \(models) list(fit = "R2", test = logistf_test_kind(models), extra = character(0)),
    comparison = list(
      metrics = c("R2", "Chi2", "df", "p"),
      all = c("R2", "Chi2", "df", "p")
    ),
    table = \(models, opts) logistf_comparison_table(models, opts),
    null_test = \(fit, ...) logistf_null_test(fit)
  ),
  # Multivariate models: the approximate F of Pillai's trace for the added
  # terms (stats::anova.mlm()), with no fit statistic (each outcome has its
  # own R2)
  mlm = list(
    classes = "mlm",
    rows = list(fit = character(0), test = "mlm", extra = character(0)),
    columns = "Pillai",
    comparison = list(
      metrics = c("Pillai", "F", "df", "p"),
      all = c("Pillai", "F", "df", "p")
    ),
    table = \(models, opts) test_only_table(models, opts, mlm_change_tests),
    vcov_tests = "ignored"
  ),
  # Quantile regressions: Wald F tests of the added coefficients
  # (quantreg::anova.rq())
  rq = list(
    classes = "rq",
    rows = list(fit = "R1", test = "rq", extra = "AIC"),
    columns = c("R1", "AIC"),
    comparison = list(
      metrics = c("R1", "AIC", "F", "df", "p"),
      all = c("R1", "AIC", "BIC", "F", "df", "p")
    ),
    table = \(models, opts) rq_comparison_table(models, opts),
    # (quantreg warns that the solution may be nonunique, as it did for the
    # model itself)
    null_model = \(fit) suppressWarnings(refit_null_model(fit))
  ),
  # Robust regressions fit with rlm: compared by the robust scale, without
  # tests
  rlm = list(
    classes = "rlm",
    rows = list(fit = "Sigma_robust", test = NULL, extra = character(0)),
    columns = "Sigma_robust",
    comparison = list(metrics = "Sigma_robust", all = "Sigma_robust"),
    table = \(models, opts) robust_comparison_table(models, opts)
  ),
  lmrob = list(
    classes = "lmrob",
    rows = list(fit = c("R2", "deltaR2"), test = "wald", extra = character(0)),
    comparison = list(
      metrics = c("R2", "deltaR2", "Chi2", "df", "p"),
      all = c("R2", "deltaR2", "R2_adjusted", "Sigma_robust", "Chi2", "df", "p")
    ),
    table = \(models, opts) robust_comparison_table(models, opts),
    vcov_tests = "ignored"
  ),
  # Robust GLMs have no likelihood, so no fit statistics: robust Wald tests
  glmrob = list(
    classes = "glmrob",
    rows = list(fit = character(0), test = "wald", extra = character(0)),
    comparison = list(
      metrics = c("Chi2", "df", "p"),
      all = c("Chi2", "df", "p")
    ),
    table = \(models, opts) test_only_table(models, opts, lmrob_wald_tests),
    vcov_tests = "ignored"
  ),
  # Nested tests are not well defined for penalized smooths, so GAMs are
  # compared by R2 and AIC, without p-values or stars
  gam = list(
    classes = "gam",
    rows = list(fit = c("R2", "deltaR2"), test = NULL, extra = "AIC"),
    columns = c("R2", "deltaR2", "AIC"),
    comparison = list(metrics = c("R2", "deltaR2", "AIC"))
  ),
  # Generalized least squares: likelihood ratio tests (refit by ML) and AIC
  gls = list(
    classes = "gls",
    rows = list(fit = character(0), test = "chisq", extra = "AIC"),
    columns = "AIC",
    comparison = list(
      metrics = c("AIC", "BIC", "Chi2", "df", "p"),
      all = c("AIC", "AICc", "BIC", "Sigma", "Chi2", "df", "p")
    ),
    # (By maximum likelihood, with the same correlation and variance structures)
    null_model = \(fit) gls_refit(fit, model = stats::update(stats::formula(fit), . ~ 1)),
    vcov_tests = "named",
    by_reml = \(fit) identical(fit$method, "REML"),
    refit_ml = \(fit) if (identical(fit$method, "REML")) gls_refit(fit) else fit
  ),
  # Meta-analyses: likelihood ratio tests (refit by ML when the moderators
  # differ) and AIC
  rma = list(
    classes = "rma",
    rows = \(models) {
      # (R2 is the proportion of tau2 explained, which rma.mv models do not
      # have)
      mv <- all(purrr::map_lgl(models, \(m) inherits(m, "rma.mv")))
      list(fit = if (mv) character(0) else "R2", test = "chisq", extra = "AIC")
    },
    comparison = \(models) {
      has <- meta_comparison_has(models)
      list(
        metrics = c(if (has$tau2) "tau2", if (has$R2) "R2", "AIC", "BIC", "Chi2", "df", "p"),
        all = c(
          "k", if (has$tau2) c("tau2", "I2"), if (has$R2) "R2",
          "AIC", "AICc", "BIC", "Chi2", "df", "p"
        )
      )
    },
    table = \(models, opts) meta_comparison_table(models, opts),
    null_model = \(fit) meta_null_model(fit),
    by_reml = \(fit) !fit$method %in% c("ML", "FE", "EE", "CE"),
    refit_ml = \(fit) meta_refit(fit)
  ),
  # Mixed-effects Cox models: likelihood ratio tests of the integrated
  # partial likelihoods, and AIC
  coxme = list(
    classes = "coxme",
    rows = list(fit = character(0), test = "chisq", extra = "AIC"),
    comparison = list(
      metrics = c("AIC", "BIC", "Chi2", "df", "p"),
      all = c("AIC", "BIC", "Chi2", "df", "p")
    ),
    table = \(models, opts) coxme_comparison_table(models, opts),
    null_model = \(fit) coxme_null_model(fit),
    loglik = \(fit) coxme_loglik(fit),
    null_constant = "never"
  ),
  mixed = list(
    classes = c("merMod", "glmmTMB", "lme", "clmm"),
    rows = list(fit = c("R2", "R2_conditional"), test = "chisq", extra = "AIC"),
    null_model = \(fit) ml_refit_mixed(mixed_null_model(fit)),
    family = \(fit) if (inherits(fit, "clmm")) "clmm" else paste("mixed", distribution_family(fit)),
    vcov_tests = \(fit) if (inherits(fit, "clmm")) "named" else "ignored",
    by_reml = \(fit) is_mixed_model(fit) && is_reml(fit),
    refit_ml = \(fit) ml_refit_mixed(fit)
  ),
  # Robust mixed models have no likelihood: robust Wald tests of the added
  # fixed effects
  rlmer = list(
    classes = "rlmerMod",
    rows = \(models) {
      list(fit = c("R2", "R2_conditional"), test = rlmer_test_kind(models), extra = character(0))
    },
    comparison = \(models) {
      # (Without the test of the first model, which comparisons do not have)
      test <- rlmer_test_kind(models, null = FALSE)
      r2 <- c("R2", "deltaR2", "R2_conditional", "deltaR2_conditional")
      tests <- c(change_test_kinds[[test]]$statistic, "df", "p")
      list(metrics = c(r2, tests), all = c(r2, "ICC", "Sigma", tests), test = test)
    },
    table = \(models, opts) rlmer_comparison_table(models, opts),
    null_constant = "model"
  ),
  # Survey-weighted Cox models (which inherit from coxph) have no
  # likelihood: the concordance and design-based Wald F tests
  svycoxph = list(
    classes = "svycoxph",
    rows = list(fit = "Concordance", test = "svy", extra = character(0)),
    columns = "Concordance",
    comparison = list(
      metrics = c("Concordance", "F", "df", "p"),
      all = c("Concordance", "F", "df", "p")
    ),
    table = \(models, opts) svy_comparison_table(models, opts),
    null_test = \(fit, ...) svy_null_test(fit),
    null_constant = "never"
  ),
  # Tobit models (which inherit from survreg) have no concordance
  tobit = list(
    classes = "tobit",
    rows = list(fit = "R2", test = "chisq", extra = "AIC"),
    null_test = \(fit, ...) survival_null_test(fit),
    family = \(fit) survival_family(fit),
    vcov_tests = "named",
    null_constant = "always"
  ),
  survival = list(
    classes = c("coxph", "survreg"),
    rows = list(fit = c("R2", "Concordance"), test = "chisq", extra = "AIC"),
    null_test = \(fit, ...) survival_null_test(fit),
    family = \(fit) survival_family(fit),
    vcov_tests = \(fit) if (inherits(fit, "survreg")) "named",
    null_constant = \(fit) if (inherits(fit, "coxph")) "never" else "always"
  ),
  betareg = list(
    classes = "betareg",
    rows = list(fit = "R2", test = "chisq", extra = "AIC")
  ),
  # Ordinal and multinomial
  categorical = list(
    classes = c("polr", "clm", "multinom"),
    rows = list(fit = "R2", test = "chisq", extra = "AIC"),
    family = \(fit) categorical_family(fit),
    vcov_tests = \(fit) if (inherits(fit, c("polr", "clm"))) "named"
  ),
  zero_inflated = list(
    classes = c("zeroinfl", "hurdle"),
    rows = list(fit = character(0), test = "chisq", extra = "AIC"),
    columns = "AIC",
    family = \(fit) if (inherits(fit, "hurdle")) "hurdle" else "zeroinfl",
    vcov_tests = "named"
  ),
  # GEE models have no likelihood: QIC and Wald tests of the added terms
  # (gee::gee and geepack::geeglm models, which are also of class gee; gee
  # models inherit from glm)
  gee = list(
    classes = "gee",
    rows = list(fit = "QIC", test = "gee", extra = character(0)),
    columns = "QIC",
    comparison = list(
      metrics = c("QIC", "Chi2", "df", "p"),
      all = c("QIC", "QICu", "CIC", "Chi2", "df", "p")
    ),
    table = \(models, opts) gee_comparison_table(models, opts),
    null_test = \(fit, se, ...) gee_null_test(fit, se)
  ),
  # Linear models with robust standard errors (estimatr): R2 and its change,
  # tested with robust Wald F tests of the added coefficients
  lm_robust = list(
    classes = "lm_robust",
    rows = list(fit = c("R2", "deltaR2"), test = "coef_wald", extra = character(0)),
    comparison = \(models) econ_comparison_defaults(models),
    table = \(models, opts) econ_comparison_table(models, opts),
    null_test = \(fit, ...) fstatistic_null_test(fit$fstatistic)
  ),
  # Instrumental-variable, fixed-effects, and panel models: Wald F tests of
  # the added coefficients (see econ_row_defaults())
  ivreg = list(
    classes = "ivreg",
    rows = \(models) econ_row_defaults(models),
    columns = \(models) econ_default_metrics(models),
    comparison = \(models) econ_comparison_defaults(models),
    table = \(models, opts) econ_comparison_table(models, opts),
    null_test = \(fit, vcov, vcov_args, ...) ivreg_null_test(fit, vcov, vcov_args),
    vcov_tests = "own"
  ),
  fixest = list(
    classes = "fixest",
    rows = \(models) econ_row_defaults(models),
    columns = \(models) econ_default_metrics(models),
    comparison = \(models) econ_comparison_defaults(models),
    table = \(models, opts) econ_comparison_table(models, opts),
    null_test = \(fit, vcov, vcov_args, ...) fixest_null_test(fit, vcov, vcov_args),
    vcov_tests = "own"
  ),
  plm = list(
    classes = "plm",
    rows = \(models) econ_row_defaults(models),
    columns = \(models) econ_default_metrics(models),
    comparison = \(models) econ_comparison_defaults(models),
    table = \(models, opts) econ_comparison_table(models, opts),
    null_test = \(fit, vcov, vcov_args, ...) plm_null_test(fit, plm_vcov(fit, vcov, vcov_args)),
    vcov_tests = "own"
  ),
  # Survey-weighted GLMs have no likelihood: design-based Wald F tests of the
  # added terms
  svyolr = list(
    classes = "svyolr",
    rows = list(fit = "R2", test = "svy", extra = character(0)),
    comparison = list(
      metrics = c("R2", "F", "df", "p"),
      all = c("R2", "F", "df", "p")
    ),
    table = \(models, opts) svy_comparison_table(models, opts),
    null_test = \(fit, ...) svy_null_test(fit)
  ),
  svyglm = list(
    classes = "svyglm",
    rows = \(models) {
      # Changes in R2 only for Gaussian models (a pseudo-R2 otherwise)
      fit <- if (svy_gaussian(models)) c("R2", "deltaR2") else "R2"
      list(fit = fit, test = "svy", extra = character(0))
    },
    comparison = \(models) {
      r2 <- if (svy_gaussian(models)) c("R2", "deltaR2") else "R2"
      list(metrics = c(r2, "F", "df", "p"), all = c(r2, "AIC", "F", "df", "p"))
    },
    table = \(models, opts) svy_comparison_table(models, opts),
    null_test = \(fit, ...) svy_null_test(fit)
  ),
  # Pooled models after multiple imputation: pooled Wald F tests of the added
  # terms
  mice_mixed = list(
    classes = "mira",
    matches = \(m) is_mice_mixed(m),
    rows = list(fit = c("R2", "R2_conditional"), test = "mice", extra = character(0)),
    comparison = list(
      metrics = c("R2", "deltaR2", "R2_conditional", "deltaR2_conditional", "F", "df", "p"),
      all = c("R2", "deltaR2", "R2_conditional", "deltaR2_conditional", "ICC", "F", "df", "p")
    ),
    table = \(models, opts) mice_comparison_table(models, opts),
    null_test = \(fit, ...) mice_null_test(fit),
    family = \(fit) paste("mira", test_family(fit$analyses[[1]]))
  ),
  mice = list(
    classes = "mira",
    rows = \(models) mice_row_defaults(models),
    comparison = \(models) {
      lm <- mice_lm_analyses(models)
      r2 <- if (lm) c("R2", "deltaR2") else if (only_some_mixed(models)) mixed_list_r2
      list(metrics = c(r2, "F", "df", "p"), all = c(r2, if (length(r2) > 0) "R2_adjusted", "F", "df", "p"))
    },
    table = \(models, opts) mice_comparison_table(models, opts),
    null_test = \(fit, ...) mice_null_test(fit),
    family = \(fit) paste("mira", test_family(fit$analyses[[1]])),
    null_constant = "always"
  ),
  glm = list(
    classes = "glm",
    rows = \(models) {
      if (all(purrr::map_lgl(models, has_fixed_dispersion))) {
        list(fit = "R2", test = "chisq", extra = "AIC")
      } else {
        list(fit = c("R2", "deltaR2"), test = "F", extra = character(0))
      }
    },
    null_test = \(fit, test, ...) glm_null_test(fit, test),
    family = \(fit) paste("linear", distribution_family(fit)),
    vcov_tests = \(fit) if (class(fit)[1] %in% c("glm", "negbin")) "model"
  ),
  # (glm objects inherit from lm, but a list of lm models has no glm in it)
  lm = list(
    classes = "lm",
    matches = \(m) inherits(m, "lm") && !inherits(m, "glm"),
    rows = list(fit = c("R2", "deltaR2"), test = "F", extra = character(0)),
    null_test = \(fit, test, ...) if (test == "F") fstatistic_null_test(summary(fit)$fstatistic),
    family = \(fit) paste("linear", distribution_family(fit)),
    vcov_tests = \(fit) if (class(fit)[1] == "lm") "model"
  )
)

#' The kind of a list of models
#' @param models list of fitted models
#' @returns the first entry of `model_kinds` that fits every model, or `NULL`
#'   when the models are of different kinds or of a kind without an entry
#' @keywords internal
#' @noRd
model_kind <- function(models) {
  name <- model_kind_name(models)
  if (!is.null(name)) model_kinds[[name]]
}

#' @rdname model_kind
#' @returns the name of the entry, or `NULL`
#' @keywords internal
#' @noRd
model_kind_name <- function(models) {
  if (length(models) == 0) {
    return(NULL)
  }
  i <- purrr::detect_index(model_kinds, \(kind) {
    matches <- kind$matches %||% \(m) inherits(m, kind$classes)
    all(purrr::map_lgl(models, matches))
  })
  if (i > 0) names(model_kinds)[i]
}

#' What the kind of a model says about it
#' @param fit fitted model
#' @param field a field of `model_kinds` that is decided for each model (e.g.,
#'   `"family"`)
#' @returns the value for this model, or `NULL` if its kind has none
#' @keywords internal
#' @noRd
kind_value <- function(fit, field) {
  value <- model_kind(list(fit))[[field]]
  if (is.function(value)) value(fit) else value
}

# Families of models that can be compared (`family` in `model_kinds`) ----

#' The distribution and link of a linear or generalized linear (mixed) model
#'
#' Models with different links or distributions are not nested.
#' @keywords internal
#' @noRd
distribution_family <- function(fit) {
  if (inherits(fit, "lme") || !inherits(fit, c("glm", "merMod", "glmmTMB"))) {
    return("gaussian identity")
  }
  f <- stats::family(fit)
  # A Poisson model is a negative binomial model without overdispersion
  name <- if (grepl("^(Negative Binomial|nbinom)", f$family)) "poisson" else f$family
  paste(name, f$link)
}

#' Cox, conditional logistic, and parametric survival models
#' @keywords internal
#' @noRd
survival_family <- function(fit) {
  if (inherits(fit, "coxph")) {
    return(if (inherits(fit, "clogit")) "clogit" else "coxph")
  }
  dist <- if (is.character(fit$dist)) fit$dist else "custom"
  # Weibull models with a fixed scale
  paste("survreg", if (dist %in% c("exponential", "rayleigh")) "weibull" else dist)
}

#' Ordinal models, by their link, and multinomial models
#' @keywords internal
#' @noRd
categorical_family <- function(fit) {
  if (inherits(fit, "polr")) {
    return(paste("polr", fit$method))
  }
  if (inherits(fit, "clm")) paste("clm", fit$link) else "multinom"
}

# Default statistics of lists of models ----

#' Default statistics for the rows of a list of models
#' @param models list of fitted models
#' @returns list of `fit`, `test`, and `extra` (see `model_kinds`), or `NULL`
#'   when the models are of different kinds or of a kind without defaults
#' @keywords internal
#' @noRd
list_row_defaults <- function(models) {
  rows <- model_kind(models)$rows
  if (is.function(rows)) rows(models) else rows
}

#' Default metrics for the columns of a list of models
#' @param models list of fitted models
#' @returns metrics, or `NULL` for kinds that have the usual *R*^2^ and its
#'   change, starred
#' @keywords internal
#' @noRd
list_column_defaults <- function(models) {
  columns <- model_kind(models)$columns
  if (is.function(columns)) columns(models) else columns
}

#' Default metrics and test of `apa_performance_comparison()`
#' @param models list of fitted models
#' @returns list of `metrics`, `all` (the metrics of `metrics = "all"`), and
#'   `test` (a name of `change_test_kinds`, or `NULL` for none)
#' @keywords internal
#' @noRd
comparison_defaults <- function(models) {
  kind <- model_kind(models)
  own <- kind$comparison
  if (is.function(own)) {
    own <- own(models)
  }
  # (Models of different kinds, e.g., an lm and a Gaussian glm, can still be
  # tested)
  test <- if (is.null(kind)) {
    if (all(purrr::map_lgl(models, has_fixed_dispersion))) "chisq" else "F"
  } else {
    own$test %||% list_row_defaults(models)$test
  }
  list(
    metrics = own$metrics %||% usual_comparison_metrics(models),
    all = own$all %||% usual_comparison_metrics(models, all = TRUE),
    test = test
  )
}

#' Metrics of comparisons of the kinds of models without their own
#'
#' *R*^2^ (and the conditional *R*^2^ of mixed models), its change, and
#' likelihood ratio tests for models with a fixed dispersion, or *F* tests.
#' @param all whether to return the metrics of `metrics = "all"`
#' @keywords internal
#' @noRd
usual_comparison_metrics <- function(models, all = FALSE) {
  use_lrt <- base::all(purrr::map_lgl(models, has_fixed_dispersion))
  conditional_r2 <- if (base::all(purrr::map_lgl(models, has_conditional_r2))) {
    c("R2_conditional", "deltaR2_conditional")
  }
  r2 <- if (only_some_mixed(models)) mixed_list_r2 else c("R2", "deltaR2", conditional_r2)
  if (!all) {
    return(c(r2, if (use_lrt) c("Chi2", "df", "p") else c("F", "p")))
  }
  c(
    r2, "R2_adjusted", "RMSE",
    # Sigma is fixed at 1 when dispersion is fixed
    if (!use_lrt) "Sigma",
    "AIC", "AICc", "BIC",
    if (use_lrt) "Chi2" else "F",
    "df", "p"
  )
}

#' Default comparison of instrumental-variable, fixed-effects, panel, and
#' `lm_robust` models: Wald *F* tests of the added coefficients
#' @keywords internal
#' @noRd
econ_comparison_defaults <- function(models) {
  fit <- econ_default_metrics(models)
  list(metrics = c(fit, "F", "df", "p"), all = c(fit, "AIC", "BIC", "F", "df", "p"))
}

#' Which measures of heterogeneity do any of these meta-analyses have?
#'
#' Models with several variance components, and equal-effects models, have no
#' single *&tau;*^2^, and models without moderators have no *R*^2^.
#' @returns list of `tau2` and `R2`, each `TRUE` or `FALSE`
#' @keywords internal
#' @noRd
meta_comparison_has <- function(models) {
  tau2 <- any(purrr::map_lgl(models, \(m) !inherits(m, "rma.mv") && !(m$method %in% c("EE", "FE", "CE"))))
  list(tau2 = tau2, R2 = tau2 && any(purrr::map_lgl(models, \(m) !isTRUE(m$int.only))))
}

#' Default rows of instrumental-variable, fixed-effects, and panel models
#'
#' IV models have no valid *R*^2^, so their residual *SD* is shown; linear
#' fixed-effects models (fixest, and plm within models) show *R*^2^ and the
#' within *R*^2^, and GLMs a pseudo-*R*^2^ and *AIC*.
#' @keywords internal
#' @noRd
econ_row_defaults <- function(models) {
  fit <- econ_default_metrics(models)
  if (identical(fit, c("R2", "AIC"))) {
    return(list(fit = "R2", test = "coef_wald", extra = "AIC"))
  }
  if (!identical(fit, "Sigma")) {
    fit <- setdiff(fit, "Sigma")
  }
  list(fit = fit, test = "coef_wald", extra = character(0))
}

#' Default rows of pooled models other than mixed models
#'
#' Pooled *R*^2^ for `lm` analyses only: mice pools no fit statistics for `glm`
#' analyses. Lists with mixed models also have their marginal and conditional
#' *R*^2^.
#' @keywords internal
#' @noRd
mice_row_defaults <- function(models) {
  # mice::D1() needs mitml; errors in the tests give empty cells, so a
  # missing package is reported here
  rlang::check_installed("mitml", reason = "for pooled Wald tests (mice::D1()).")
  fit <- if (mice_lm_analyses(models)) {
    c("R2", "deltaR2")
  } else if (only_some_mixed(models)) {
    mixed_list_r2
  } else {
    character(0)
  }
  list(fit = fit, test = "mice", extra = character(0))
}
