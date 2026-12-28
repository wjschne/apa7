# Model comparison tables ----

#' format model comparison metrics in APA style
#'
#' @param ... model fit objects, or a list of them. Models are labeled by the list's names (or the argument names), and "Model 1", "Model 2", ... for unnamed models. For several sequences of models, a named list of lists (e.g., `list(Men = list(m1, m2), Women = list(w1, w2))`): each sequence has a heading row, and its models are compared only with each other.
#' @param metrics performance metrics. If `NULL` (default), R2, deltaR2, F, and p for models with an estimated dispersion parameter (e.g., `lm`, Gaussian or quasi-family `glm`), and R2, deltaR2, Chi2, df, and p for GLMs with a fixed dispersion parameter (binomial, Poisson, negative binomial); the defaults of other kinds of models are given in Details. Use "all" for all available metrics.
#' @param starred columns to which significance stars are added (e.g., `"Coefficient"` or `"p"`). `NULL` or `NA` for none.
#' @details
#' Nested models are compared with *F* tests unless every model is a GLM with a fixed dispersion parameter, in which case likelihood ratio tests are used. The *F* tests are those of `anova(test = "F")`, with the residual variance (or the dispersion of GLMs such as Gamma and quasi families) of the largest model. For GLMs, `R2` is the pseudo-*R*^2^ that [performance::r2()] selects for the model family, and the header names it (e.g., *R*^2^~Tjur~).
#'
#' Models of different kinds (e.g., `lm` and `lmrob` models, or `glm` models with different links) are shown without changes in fit or tests, because they are not nested or have likelihoods that cannot be compared. The note says so. So are models of different outcomes, or of different samples (e.g., a model for men and one for women), and models that were fit to different cases, usually because a predictor has missing values (with a warning). A model that is not nested with the one before it (the predictors of neither can produce those of the other; those of `poly(x, 2)` can produce `x`) has no test of the change in fit, and the note says so; the other models keep their tests.
#'
#' Robust regression models fit with `robustbase::lmrob` are compared with robust Wald tests ([robustbase::anova.lmrob()]), and `R2` is the robust *R*^2^; robust GLMs (`robustbase::glmrob`) are compared with robust Wald tests only ([robustbase::anova.glmrob()]), because they have no likelihood, and so are models weighted for covariate balance with WeightIt (e.g., `WeightIt::lm_weightit()`), when they have the same weights, with Wald tests of the added terms; models fit with `MASS::rlm` are compared by the robust residual scale, without tests.
#'
#' Cox proportional hazards models (`survival::coxph`) are compared with likelihood ratio tests, and `R2` is Nagelkerke's pseudo-*R*^2^. So are beta regression models (`betareg::betareg`), with Ferrari and Cribari-Neto's pseudo-*R*^2^. Multivariate regressions (`lm(cbind(y1, y2) ~ x)`, class `mlm`) with the same outcomes are compared by Pillai's trace (*V*) of the added terms and its approximate *F* test ([stats::anova.mlm()]). Quantile regression models (`quantreg::rq`) are compared by the Koenker-Machado *R*^1^, *AIC*, and Wald *F* tests of the added coefficients ([quantreg::anova.rq()]); lists of models with several quantiles give an error.
#'
#' Bayesian regression models (`rstanarm` and `brms`) are compared without tests, by the Bayesian *R*^2^, the expected log pointwise predictive density (ELPD), and each model's difference in ELPD from the best model (`ELPD_diff`, which is 0 for the best model) with its standard error (`ELPD_diff_SE`), from [loo::loo_compare()].
#'
#' Conditional logistic regressions (`survival::clogit`) and penalized Cox models (`coxph.penal`) are compared like Cox models, from their conditional or penalized partial likelihoods. Mixed-effects Cox models (`coxme::coxme`) are compared by *AIC*, *BIC*, and likelihood ratio tests of their integrated partial likelihoods. Parametric survival models (`survival::survreg` and `rms::psm`) are compared like Cox models, and Tobit models (`AER::tobit`) by Nagelkerke's *R*^2^ and likelihood ratio tests. Generalized estimating equations (`geepack::geeglm` and `gee::gee`) have no likelihood, so they are compared by QIC and Wald tests of the added terms (from geepack's `anova()`, or, for `gee` models, from the robust covariance matrix of the larger model). Survey-weighted GLMs (`survey::svyglm`) have no likelihood either, so they are compared by *R*^2^ and its change (Nagelkerke's pseudo-*R*^2^ alone for binomial and Poisson models) and design-based Wald *F* tests of the added terms (from `survey::regTermTest()`); with `"all"`, the design-based *AIC* (Lumley & Scott, 2015) is added; survey-weighted Cox models (`survey::svycoxph`) are compared by the concordance and the same tests. Pooled models after multiple imputation (`mice` `mira` objects) are compared by pooled Wald *F* tests of the added terms (`mice::D1()`, mice's default, or, for one coefficient, the square of its pooled *t* test) and, for `lm` analyses, by *R*^2^ pooled with `mice::pool.r.squared()` (Harel, 2009), or, for `lme4::lmer` and `lme4::glmer` analyses, by the averages of the marginal and conditional *R*^2^. Pooled mixed models whose random effects differ are not tested. Linear models with robust standard errors (`estimatr::lm_robust()`) are compared by *R*^2^ and its change and robust Wald *F* tests of the added coefficients, from each model's covariance matrix (with the number of clusters minus 1 as the denominator degrees of freedom when standard errors are clustered). Instrumental-variable models (`ivreg::ivreg()`, and `fixest` models with instruments) are compared by their residual *SD* and Wald *F* tests of the coefficients each model adds, from its covariance matrix (changes in *R*^2^ are not valid for them), and fixed-effects models (`fixest`) by *R*^2^ and the within *R*^2^ (McFadden's pseudo-*R*^2^ and *AIC* for GLMs) and Wald *F* tests from `fixest::wald()`, when they have the same fixed effects. Panel regressions (`plm::plm()`) are compared by *R*^2^ (and the within *R*^2^ for fixed-effects models) and Wald *F* tests of the coefficients each model adds, from the covariance matrix that `vcov` gives (plm's ordinary one by default), when they have the same estimator and effects. Firth logistic regressions (`logistf::logistf()`) are compared by Tjur's *R*^2^ and penalized likelihood ratio tests of the added terms. Robust mixed models (`robustlmm::rlmer()`) are compared by the marginal and conditional *R*^2^ and robust Wald *F* tests of the added fixed effects (`robustlmm::contrast_test()`), when they have the same cases, random effects, and robustness settings. Models of a class that [apa_performance()] has no table for give an error.
#'
#' Mixed models (`lme4::lmer`, `lme4::glmer`, `glmmTMB::glmmTMB`, `nlme::lme`, and `ordinal::clmm`) are compared with likelihood ratio tests. Models fit by restricted maximum likelihood (REML, the default of `lmer` and `lme`) are refit by maximum likelihood for these tests when their fixed effects differ, because REML likelihoods cannot compare such models. When only the random effects or the residual structure differ, `lme4` models are also refit, and the REML likelihoods of `lme` and `glmmTMB` models are compared, as `anova()` does for each. The information criteria (e.g., `AIC`) are those of the models that the tests compare. `R2` is the marginal *R*^2^ (variance explained by the fixed effects), and by default the conditional *R*^2^ (fixed and random effects) and its change (`R2_conditional`, `deltaR2_conditional`) are shown too, because adding random effects changes the conditional but not the marginal *R*^2^.
#'
#' Meta-analyses (`metafor::rma` and `metafor::rma.mv`) are compared with likelihood ratio tests, as in metafor's `anova()`. When their moderators differ, models fit by REML (metafor's default) or with an estimator that has no likelihood are refit by maximum likelihood for the tests and the information criteria. The default metrics are \eqn{\tau^2}{tau^2} (`"tau2"`) and the proportion of heterogeneity explained by the moderators (`"R2"`), both from the models as they were fit (not for `rma.mv` models), `"AIC"`, `"BIC"`, and the test (`"Chi2"`, `"df"`, and `"p"`). `"k"`, `"I2"`, and `"AICc"` are also available. Models fit to different effect sizes are shown without tests, with a warning.
#'
#' Nested `lavaan` models (e.g., the configural, metric, and scalar models of a measurement invariance analysis) are compared each with the one before it, so they should be listed from the least to the most constrained. Each row shows the fit of the model (any of the metrics of [apa_performance.lavaan()]), followed, under a "Change from previous model" spanner, by the chi-square difference test from [lavaan::lavTestLRT()] (`"deltaChi2"`, `"deltaChi2_df"`, `"p_deltaChi2"`) and the changes in fit indices (`"deltaCFI"`, `"deltaTLI"`, `"deltaRMSEA"`, `"deltaSRMR"`), shown with three decimals. The default metrics are `"Chi2"`, `"Chi2_df"`, `"CFI"`, `"RMSEA"`, `"RMSEA_CI"`, `"SRMR"`, `"deltaChi2"`, `"deltaChi2_df"`, `"p_deltaChi2"`, `"deltaCFI"`, and `"deltaRMSEA"`. With a robust estimator (e.g., MLR or WLSMV), the difference test is scaled (e.g., the Satorra-Bentler scaled difference test), and the changes in fit indices are computed from their robust versions. [apa_note()] names the difference test. `starred` is ignored for `lavaan` models.
#'
#' With `compare_with = "first"`, or with the names of models, each such
#' comparison is made as if the two models were the only ones in the list, so an *F*
#' test has the residual variance of the larger of the two. With names, a "Compared
#' with" column names the model that each one is compared with. Bayesian models are
#' always compared with the best one.
#'
#' Sequences of models (a list of lists) must be of the same kind of model, so that
#' the columns mean the same thing. In `compare_with`, names apply to every
#' sequence that has a model of that name.
#'
#' [apa_note()] gives the sample size (one sentence that names each model's
#' when they differ), defines the abbreviated headers and the test of the
#' change in fit, which compares each model with the one before it (the first
#' model is not tested), and explains the stars when `starred` is used.
#' @param column_formats column_formats object to format columns. If NULL, the default column_formats is used.
#' @param vcov,vcov_args the standard errors of the tests, as in
#'   [apa_parameters()] (e.g., `vcov = "HC3"`), whose Details list the models
#'   that can use them. The tests are then Wald tests. If `NULL` (default), the
#'   tests are those described in Details.
#' @param se for lists of quantile regressions (`quantreg::rq()`) or `gee::gee()`
#'   models, the kind of standard errors of the tests, as in
#'   [apa_parameters()]: `"nid"` (default), `"iid"`, `"ker"`, or `"boot"` for
#'   `rq`, and `"robust"` (default) or `"naive"` for `gee`.
#' @param compare_with the model that each model is compared with:
#'   `"previous"` (default), `"first"`, or a character vector of model names,
#'   named by the models to compare with them (e.g., `c(Strict = "Metric")`).
#'   Models that are not named are compared with the previous one. A model can
#'   only be compared with one that is listed before it.
#' @param labels named character vector of variable labels, named by the
#'   variables, for the variables that the note names, such as the clusters of
#'   mixed models (e.g., `c(school_id = "School")`). They are added to the
#'   default labels set with [apa7_defaults()], and replace them for the
#'   variables they name.
#'
#' @references
#' Harel, O. (2009). The estimation of *R*^2^ and adjusted *R*^2^ in
#' incomplete data sets using multiple imputation. *Journal of Applied
#' Statistics, 36*(10), 1109--1118. \doi{10.1080/02664760802553000}
#'
#' Lumley, T., & Scott, A. (2015). AIC and BIC for modeling with complex
#' survey data. *Journal of Survey Statistics and Methodology, 3*(1), 1--18.
#' \doi{10.1093/jssam/smu021}
#'
#' Nagelkerke, N. J. D. (1991). A note on a general definition of the
#' coefficient of determination. *Biometrika, 78*(3), 691--692.
#' \doi{10.1093/biomet/78.3.691}
#'
#' Tjur, T. (2009). Coefficients of determination in logistic regression
#' models---A new proposal: The coefficient of discrimination. *The American
#' Statistician, 63*(4), 366--372. \doi{10.1198/tast.2009.08210}
#'
#' Satorra, A. (2000). Scaled and adjusted restricted tests in
#' multi-sample analysis of moment structures. In R. D. H. Heijmans, D. S. G.
#' Pollock, & A. Satorra (Eds.), *Innovations in multivariate statistical
#' analysis* (pp. 233--247). Kluwer Academic Publishers.
#' \doi{10.1007/978-1-4615-4603-0_17}
#'
#' Satorra, A., & Bentler, P. M. (2001). A scaled difference chi-square
#' test statistic for moment structure analysis. *Psychometrika, 66*(4),
#' 507--514. \doi{10.1007/BF02296192}
#'
#' Satorra, A., & Bentler, P. M. (2010). Ensuring positiveness of the
#' scaled difference chi-square test statistic. *Psychometrika, 75*(2),
#' 243--248. \doi{10.1007/s11336-009-9135-y}
#' @return `apa7_tbl` (tibble)
#' @export
#'
#' @examples
#' m1 <- lm(mpg ~ cyl, data = mtcars)
#' m2 <- lm(mpg ~ cyl + wt, data = mtcars)
#' apa_performance_comparison(list(Cylinders = m1, `Cylinders and weight` = m2)) |>
#'    apa_flextable()
#'
#' # Two sequences of models, each compared with the first one
#' m3 <- lm(mpg ~ cyl + wt + hp, data = mtcars)
#' h1 <- lm(qsec ~ cyl, data = mtcars)
#' h2 <- lm(qsec ~ cyl + wt, data = mtcars)
#' apa_performance_comparison(
#'   list(
#'     `Fuel economy` = list(m1, m2, m3),
#'     `Quarter-mile time` = list(h1, h2)
#'   ),
#'   compare_with = "first"
#' )
#'
#' # Measurement invariance across schools
#' \donttest{
#' if (requireNamespace("lavaan", quietly = TRUE)) {
#'   model <- "visual =~ x1 + x2 + x3
#'             textual =~ x4 + x5 + x6
#'             speed =~ x7 + x8 + x9"
#'   hs <- lavaan::HolzingerSwineford1939
#'   apa_performance_comparison(
#'     Configural = lavaan::cfa(model, data = hs, group = "school"),
#'     Metric = lavaan::cfa(model, data = hs, group = "school",
#'                          group.equal = "loadings"),
#'     Scalar = lavaan::cfa(model, data = hs, group = "school",
#'                          group.equal = c("loadings", "intercepts"))
#'   )
#' }
#' }
apa_performance_comparison <- function(
  ...,
  metrics = NULL,
  starred = NA,
  column_formats = NULL,
  vcov = NULL,
  vcov_args = NULL,
  se = NULL,
  compare_with = "previous",
  labels = NULL
) {
  R2 <- Model <- pstar <- df <- df_diff <- Name <- NULL

  .dots <- rlang::list2(...)
  check_comparison_arguments(.dots)
  # Models may be passed individually or as a single (unclassed) list
  models <- .dots
  if (length(.dots) == 1 && is.list(.dots[[1]]) && !is.object(.dots[[1]])) {
    models <- .dots[[1]]
  }
  # (gls models do not keep their data)
  is_gls <- purrr::map_lgl(models, inherits, "gls")
  models[is_gls] <- lapply(models[is_gls], nlme_with_data)
  # (Structural equation models have an error of their own)
  if (length(models) > 0 && !inherits(models[[1]], "lavaan")) {
    check_unknown_columns(
      metrics = metrics,
      starred = starred,
      column_formats = column_formats
    )
  }
  # The note names variables, such as the clusters of mixed models (FMT-9)
  local_call_labels(labels, column_formats, if (length(models) > 0) models[[1]])
  if (is.null(column_formats)) {
    column_formats <- the$column_formats
  }
  # Several sequences of models, each under a heading
  if (are_sequences(models)) {
    return(sequences_comparison(
      models,
      metrics = metrics,
      starred = starred,
      column_formats = column_formats,
      vcov = vcov,
      vcov_args = vcov_args,
      se = se,
      compare_with = compare_with,
      labels = labels
    ))
  }
  # Several fixest estimations at once: their models, named
  if (length(models) == 1 && inherits(models[[1]], "fixest_multi")) {
    models <- fixest_multi_models(models[[1]])
  }
  # rms models are refit as the models whose tables apa7 makes
  if (any(purrr::map_lgl(models, \(m) inherits(m, c("ols", "lrm", "orm"))))) {
    return(apa_performance_comparison(
      rms_refits(models),
      metrics = metrics,
      starred = starred,
      column_formats = column_formats,
      vcov = vcov,
      vcov_args = vcov_args,
      se = se,
      compare_with = compare_with,
      labels = labels
    ))
  }
  references <- resolve_compare_with(compare_with, models)
  se <- test_se(models, se)
  clustered <- cluster_vcov(models, vcov, vcov_args)
  if (!is.null(clustered)) {
    vcov <- clustered$vcov
    vcov_args <- clustered$vcov_args
  }
  use_vcov <- tests_use_vcov(models, vcov, vcov_args)
  if (!is.null(vcov) && !use_vcov) {
    cli::cli_warn(c(
      "{.arg vcov} is ignored for these models.",
      i = "Their tests, or their standard errors, cannot use it."
    ))
  }
  purrr::walk(models, stop_glmrob_method)
  for (m in models) stop_flic(m)
  # Classes that would inherit methods that do not fit them
  unsupported <- purrr::keep(models, is_unsupported_model)
  if (length(unsupported) > 0) {
    stop_unsupported(unsupported[[1]])
  }
  # Classes without a fit-statistics table (e.g., ivreg) have unchecked tests
  stop_no_comparison(models)
  stop_multivariate_list(models)
  if (length(models) > 0 && all(purrr::map_lgl(models, \(m) inherits(m, "lavaan")))) {
    return(lavaan_performance_comparison(models, metrics, column_formats, references = references))
  }
  # Lists that cannot be compared give an error
  stop_rqs_list(models)
  stop_tobit_list(models)
  check_mice_comparison(models)

  # The metrics and the test of each kind of model (R/model_kinds.R)
  defaults <- comparison_defaults(models)
  if (is.null(metrics)) {
    metrics <- defaults$metrics
  } else if (any(metrics == "all")) {
    metrics <- defaults$all
  }

  # Models of different kinds, outcomes, or samples have no changes in fit,
  # tested or not (TAB-7)
  unlike <- why_not_comparable(models)
  changes_left_out <- if (any(change_metrics %in% metrics)) unlike
  if (!is.null(unlike)) {
    metrics <- setdiff(metrics, change_metrics)
    warn_different_cases(changes_left_out)
    starred <- NA
    references <- NULL
  }

  # The unformatted table (R/comparison_tables.R)
  opts <- list(
    metrics = metrics,
    column_formats = column_formats,
    test = if (is.null(unlike)) defaults$test,
    compare = is.null(unlike) || unlike == "kinds",
    vcov = if (use_vcov) vcov,
    vcov_args = vcov_args,
    se = se,
    call = rlang::current_env()
  )
  make_table <- model_kind(models)$table
  test_failed <- FALSE
  comparison <- withCallingHandlers(
    if (is.null(make_table)) {
      if (any(is_gls)) {
        # (The models that have their data)
        usual_comparison_table(models, .models = models, .opts = opts)
      } else {
        usual_comparison_table(..., .models = models, .opts = opts)
      }
    } else {
      make_table(models, opts)
    },
    apa7_test_failed = function(w) test_failed <<- TRUE,
    apa7_few_imputations = function(w) test_failed <<- TRUE
  )
  if (is.null(unlike)) {
    comparison$data <- drop_invalid_tests(comparison$data, models)
  }
  if (!is.null(references)) {
    comparison <- compare_with_references(comparison, models, references, make_table, opts)
  }
  cp <- comparison$data
  column_formats <- comparison$column_formats %||% column_formats
  metrics <- comparison$metrics %||% metrics
  # For the note, before the columns are formatted
  tests <- comparison$data
  statistic <- intersect(c("F", "Chi2"), colnames(tests))
  tests <- if (length(statistic) > 0 && "p" %in% colnames(tests)) {
    tibble::tibble(statistic = tests[[statistic[1]]], df1 = tests[["df_diff"]] %||% tests[["df"]])
  }
  # Were the models refit by maximum likelihood for the tests?
  refit <- isTRUE(comparison$refit)

  # Survival models: the concordance index of each model
  if (
    "Concordance" %in% metrics &&
      all(purrr::map_lgl(models, \(m) inherits(m, c("coxph", "survreg"))))
  ) {
    concordance <- purrr::map_dbl(models, survival_concordance, call = rlang::current_env())
    if (!all(is.na(concordance))) {
      cp$Concordance <- concordance
    }
  }

  # For apa_text(), before stars are added
  text_supported <- have_comparison_text(models) || (opts$compare && are_mixed_models(models))
  text <- if (length(models) > 1 && text_supported) {
    # R2 is not valid for instrumental-variable models, so text has none either
    is_iv <- any(purrr::map_lgl(models, \(m) inherits(m, "fixest") && fixest_is_iv(m)))
    # (nor for generalized least squares models)
    no_r2 <- is_iv || inherits(models[[1]], "gls")
    comparison_text(
      if (no_r2) dplyr::select(cp, -dplyr::matches("^(delta)?R2")) else cp,
      column_formats,
      model_names(models)
    )
  }

  starred <- starred[starred %in% colnames(cp)]
  starred <- starred[!is.na(starred) & starred != ""]
  if (length(starred) > 0) {
    p_empty <- is.na(cp$p)
    pstar <- p2stars(cp$p, superscript = TRUE)
    pstar[is.na(pstar)] <- ""
    # Each starred column is formatted, and then the stars are appended
    for (s_col in starred) {
      formatted <- if (is.null(column_formats[[s_col]])) {
        as.character(cp[[s_col]])
      } else {
        column_formats[[s_col]]@formatter(cp[[s_col]])
      }
      cp[[s_col]] <- ifelse(is.na(formatted), pstar, paste0(formatted, pstar))
    }
    cp[p_empty, starred] <- NA
    # Leave every change column blank where there is no test of the change
    delta_columns <- intersect(c("deltaR2", "deltaR2_conditional"), colnames(cp))
    if (any(starred %in% delta_columns)) {
      cp[p_empty, delta_columns] <- NA
    }
  }

  if ("Chi2" %in% colnames(cp) && all(c("df", "df_diff") %in% colnames(cp))) {
    # Chi-square tests report only the df of the difference
    cp$df <- align_chr(abs(cp$df_diff), accuracy = the$accuracy)
    cp$df[is.na(cp$df_diff)] <- NA
    cp$df_diff <- NULL
  } else if (all(c("df", "df_diff") %in% colnames(cp))) {
    cp <- cp |>
      dplyr::mutate(
        dplyr::across(c(df_diff, df), .fns = \(x) {
          xx <- align_chr(abs(x), accuracy = the$accuracy)
          xx[is.na(x)] <- NA
          xx
        })
      ) |>
      dplyr::mutate(df = paste0("(", df_diff, ", ", df, ")"))

    cp$df[is.na(cp$df_diff)] <- NA
    cp$df_diff <- NULL
  }


  # Use the names of a named list (or of named arguments) as model labels
  model_labels <- model_names(models)
  if (length(model_labels) != nrow(cp)) {
    model_labels <- paste("Model", seq_len(nrow(cp))) # nocov
  }

  # Columns with stars are already formatted (formatting ".001**" as a
  # *p*-value would leave it blank)
  unstarred_formats <- column_formats
  for (s_col in starred) {
    if (!is.null(unstarred_formats[[s_col]])) {
      unstarred_formats[[s_col]]@formatter <- \(x, ...) ifelse(is.na(x), "", x)
    }
  }

  shown <- intersect(metrics, colnames(cp))
  out <- cp |>
    dplyr::select(Model = Name, dplyr::any_of(metrics)) |>
    dplyr::mutate(Model = model_labels) |>
    apa_format_columns(unstarred_formats) |>
    add_compared_with(references, model_labels) |>
    as_apa7_tbl()
  # The column formats used (e.g., with the pseudo-R2 named), for the notes of
  # apa_parameters() tables of lists of models
  attr(out, "column_formats") <- column_formats
  attr(out, "apa_note") <- comparison_note_record(
    models,
    model_labels,
    # (RET-2, TAB-7)
    test = if (any(c("F", "Chi2") %in% shown)) defaults$test,
    abbreviations = column_abbreviations(shown, column_formats),
    starred = length(starred) > 0,
    # (Wald tests use the models as they were fit)
    refit = if (refit) intersect(c(if (!use_vcov) "Chi2", "AIC", "AICc", "BIC"), shown),
    vcov = if (use_vcov) vcov,
    vcov_args = vcov_args,
    se = se,
    from = references$from %||% "the previous model"
  )
  attr(out, "apa_note")$changes_left_out <- changes_left_out
  if (any(c("F", "Chi2", "p") %in% shown)) {
    attr(out, "apa_note")$untested <- c(
      random_effects_differ_sentence(models), weights_differ_sentence(models), logistf_untested_sentence(models),
      rlmer_untested_sentence(models)
    )
    if (!is.null(references) && !is.null(attr(out, "apa_note")$untested)) {
      attr(out, "apa_note")$untested <- gsub(
        "the previous model", references$from, attr(out, "apa_note")$untested,
        fixed = TRUE
      )
    }
    if (is.null(attr(out, "apa_note")$untested) && is.null(unlike) && !test_failed && !is.null(tests)) {
      attr(out, "apa_note")$untested <- not_nested_sentence(tests, model_labels, previous = is.null(references))
    }
  }
  attr(out, "apa7_text") <- text
  out
}

# Comparing lists of models ----

#' Record what the note of a comparison of models needs (RET-2)
#'
#' A fit record (as for lavaan comparisons) with the sample size of each
#' model (one sentence when the models share it, NOTE-6), the definitions of
#' the abbreviated headers, the definition of the test of the change (as in
#' the rows of `apa_parameters()` lists, TAB-7, but without a test of the
#' first model), and whether stars were added.
#' @param test the kind of test (as in `test_row_definition()`), or NULL
#'   when no test is shown
#' @param refit names of the shown columns that are from models refit by
#'   maximum likelihood (`"Chi2"`, `"AIC"`, `"AICc"`, `"BIC"`)
#' @param from the model that each is compared with, in words
#' @keywords internal
#' @noRd
comparison_note_record <- function(models, model_labels, test = NULL, abbreviations = character(0), starred = FALSE, refit = NULL, vcov = NULL, vcov_args = NULL, se = NULL, from = "the previous model") {
  by_model <- purrr::map_chr(models, \(m) {
    s <- tryCatch(model_n_sentence(m), error = function(e) NULL)
    if (length(s) == 1) s else NA_character_
  })
  n_text <- if (all(is.na(by_model))) {
    NULL
  } else if (length(unique(by_model)) == 1) {
    by_model[[1]]
  } else {
    combined_n_sentence(by_model, model_labels)
  }
  definition <- if (!is.null(test)) test_row_definition(test, first = FALSE, vcov = !is.null(vcov), from = from)
  # The definition of the test replaces the column's own (if any)
  abbreviations <- abbreviations[!(names(abbreviations) %in% names(definition))]
  record <- fit_note_record(abbreviations = c(abbreviations, definition))
  # N comes last (NOTE-6)
  record$n_text <- c(
    if (!is.null(test) && !is.null(vcov)) vcov_test_sentence(models[[1]], vcov, vcov_args),
    if (!is.null(test) && !is.null(se)) se_test_sentence(models[[1]], se),
    n_text
  )
  record$starred <- isTRUE(starred) && !is.null(test)
  # Which of the test and information criteria are from maximum likelihood
  # refits
  record$refit <- refit
  record
}

#' Does a model have a fixed dispersion parameter?
#'
#' Nested models with fixed dispersion (binomial, Poisson, negative binomial,
#' and ordinal cumulative link models) are compared with likelihood ratio tests
#' rather than F tests.
#' @keywords internal
#' @noRd
has_fixed_dispersion <- function(fit) {
  # GEE models (geeglm, and gee, which inherits from glm) have no likelihood,
  # so they get no likelihood ratio tests
  if (inherits(fit, "gee")) {
    return(FALSE)
  }
  # Nested mixed models are also compared with likelihood ratio tests
  if (inherits(fit, c("polr", "clm", "multinom", "zeroinfl", "hurdle", "merMod", "glmmTMB", "lme", "gls", "clmm", "coxph", "survreg", "betareg"))) {
    return(TRUE)
  }
  if (!inherits(fit, "glm")) {
    return(FALSE)
  }
  family <- stats::family(fit)$family
  family %in% c("binomial", "poisson") ||
    startsWith(family, "Negative Binomial")
}

#' Labels for a list of models
#'
#' Uses the list's names, and "Model 1", "Model 2", ... for unnamed elements.
#' @keywords internal
#' @noRd
model_names <- function(models, call = rlang::caller_env()) {
  default <- paste("Model", seq_along(models))
  labels <- names(models)
  if (is.null(labels)) {
    return(default)
  }
  unnamed <- is.na(labels) | labels == ""
  labels[unnamed] <- default[unnamed]
  repeated <- unique(labels[duplicated(labels)])
  if (length(repeated) > 0) {
    # Rows are matched to their models by name
    cli::cli_abort(
      c(
        "Each model in a list needs its own name.",
        x = "{.val {repeated}} {?names/name} more than one model.",
        i = if (any(unnamed)) "Models without a name are named by their position (e.g., {.val {default[unnamed][1]}})."
      ),
      call = call
    )
  }
  labels
}
