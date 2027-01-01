# Parameter tables of linear and generalized linear models ----

#' format model parameters in APA style
#'
#' @param fit a fitted model: `lm`, `glm` (including `MASS::glm.nb`), `aov`,
#'   `aovlist`, afex (`afex_aov`, `mixed`), ordinal (`MASS::polr`, `ordinal::clm`), mixed
#'   (`lme4::lmer`, `lme4::glmer`, `glmmTMB::glmmTMB`, `nlme::lme`), generalized
#'   least squares (`nlme::gls`), generalized
#'   additive (`mgcv::gam`, `mgcv::bam`), structural equation (`lavaan`),
#'   meta-analysis (`metafor::rma`), multinomial (`nnet::multinom`),
#'   zero-inflated and hurdle (`pscl::zeroinfl`, `pscl::hurdle`), beta
#'   (`betareg::betareg`), quantile (`quantreg::rq`), robust (`MASS::rlm`,
#'   `robustbase::lmrob`, `robustbase::glmrob`), linear with robust standard errors
#'   (`estimatr::lm_robust`), survival (`survival::coxph`, including
#'   penalized Cox models with frailties, `survival::survreg`, `rms::psm`),
#'   mixed-effects Cox (`coxme::coxme`), conditional logistic (`survival::clogit`),
#'   rms (`rms::ols`, `rms::lrm`, `rms::orm`, refit as `lm`, `glm`, or
#'   `ordinal::clm` models),
#'   Tobit (`AER::tobit`, `censReg::censReg`, `VGAM::vglm` with the
#'   `VGAM::tobit` family),
#'   ordinal mixed (`ordinal::clmm`), generalized estimating equations
#'   (`geepack::geeglm`, `gee::gee`), survey-weighted (`survey::svyglm`, `survey::svyolr`, `survey::svycoxph`),
#'   instrumental-variable (`ivreg::ivreg`), fixed-effects (`fixest::feols`,
#'   `fixest::feglm`, and several estimations at once, `fixest_multi`), panel
#'   (`plm::plm`), weighted for covariate balance (WeightIt, e.g.,
#'   `WeightIt::glm_weightit`), Firth logistic (`logistf::logistf`), robust linear mixed (`robustlmm::rlmer`), pooled after multiple imputation (`mice`: `mira` and
#'   `mipo` objects of `lm`, `glm`, `lme4::lmer`, and `lme4::glmer` analyses), or multivariate linear
#'   (`lm(cbind(y1, y2) ~ x)`) models, or a named list of models of the same
#'   kind (see
#'   `performance_parameters`), or a named list of such lists (see **Several
#'   models of each outcome**)
#' @param predictor_parameters columns to display, in order, named as in
#'   [parameters::model_parameters()]: `"Parameter"`, `"Coefficient"`, `"SE"`,
#'   `"Coefficient_SE"` (the coefficient and its standard error in one cell, e.g., 0.06 (0.01)),
#'   `"Coefficient_CI"` (the coefficient and its confidence interval in one cell, e.g., 0.82 \[0.57, 1.07\]),
#'   `"Std_Coefficient_CI"` (the confidence interval of the standardized
#'   coefficient, for models that have `"Std_Coefficient"`: the interval of the
#'   coefficient, rescaled in the same way, with the standard deviations taken
#'   as known),
#'   `"Std_Coefficient"` (standardized coefficient, \eqn{\beta}{beta}), `"CI"`, `"t"`,
#'   `"z"`, `"Chi2"` (Firth logistic regressions), `"df_error"`, `"p"`, and, for models with a log or logit link,
#'   `"Exp_Coefficient"` and `"Exp_CI"`. If named vector, column names will be vector names. Columns not present in the model output (e.g., `t` for a model tested with *z*) are silently dropped. For lists of models, `NULL` (default) uses the default for each model's class. Add `"CI"` to show confidence intervals as \[*LL*, *UL*\] (headed, e.g., "95% CI"), and, for `glm`, `polr`, and `clm` models, `"Exp_CI"` to show confidence intervals of exponentiated coefficients (headed, e.g., "95% CI for *OR*"). Confidence intervals are not shown by default, except for Firth logistic regressions (`logistf`).
#' @param starred columns to which significance stars are added (e.g., `"Coefficient"` or `"p"`). `NULL` or `NA` for none.
#' @param bolded columns whose values are bolded when *p* \eqn{\le}{<=} .05
#'   (e.g., `"Coefficient"`). `NULL` or `NA` (default) for none.
#' @param column_formats [column_formats()] object to format columns. If `NULL` (default), the column formats set with [apa7_defaults()].
#' @param labels named character vector of variable labels, named by the
#'   variables (e.g., `c(ses = "Socioeconomic status")`). Each variable is
#'   named by its label, as written, in the terms (e.g., `ses [High]` becomes
#'   "Socioeconomic status–High", and an interaction with `grade` becomes
#'   "Socioeconomic status × Grade"), headings, and note. Factor levels are
#'   not labeled. They are added to the default labels set with
#'   [apa7_defaults()] (`labels`, or the `labels` of `column_formats`), and
#'   replace them for the variables they name.
#' @param t_with_df if `TRUE` (default), the *t* column header includes the degrees of freedom (e.g., *t*(29)), and the *df* column is dropped, when all rows have the same *df*. If `FALSE`, *t* and *df* are separate columns, as they always are for lists of models.
#' @param equivalence equivalence bounds of coefficients, named by the
#'   predictors: a single number *x* for \eqn{-x} and \eqn{x}, or two numbers
#'   for the lower and upper bounds (e.g.,
#'   `list(age = .5, group = c(-1, 3))`). When the table shows exponentiated
#'   coefficients (e.g., odds ratios), the bounds are ratios. `NULL` (default)
#'   means no equivalence tests. Not for lists of models. See **Equivalence
#'   tests**.
#' @param ... arguments passed to methods. For `lm`, `glm`, `polr`, `clm`, `stanreg`, and `brmsfit` models, further arguments are passed to [parameters::model_parameters()]. For example, `vcov = "HC3"` gives heteroskedasticity-consistent (robust) standard errors, and the test statistics, *p*-values, and confidence intervals are based on them. In lists of most models, so are the tests of the change in fit (see Details). `vcov = ~school` gives standard errors clustered by school (see Details). `ci = .90` sets the confidence level.
#' @param performance_parameters for lists of models, model comparison metrics passed to [apa_performance_comparison()]. If `NULL`, no metrics are added. By default, they depend on the kind of model and the layout (see Details): in rows (`performance_layout = "rows"`), each model's fit, its change, the test of the change (with its degrees of freedom in the label and its stars), and an information criterion; in columns, `R2` and `deltaR2` (and, for mixed models, `R2_conditional` and `deltaR2_conditional`, with `R2` the marginal *R*^2^), except for models without a valid *R*^2^ or nested tests: `R2`, `deltaR2`, and `AIC` for GAMs, `R1` and `AIC` for quantile regressions, `Pillai` for multivariate regressions, `Sigma_robust` for `rlm`, `QIC` for generalized estimating equations, `AIC` for `gls`, `zeroinfl`, and `hurdle` models, `R2`, `ELPD`, and `LOOIC` for Bayesian models, `Concordance` for survey-weighted Cox models, and, for instrumental-variable and `fixest` models, the residual *SD* (IV models) or *R*^2^ and the within *R*^2^ (linear `fixest` models) or McFadden's pseudo-*R*^2^ and *AIC* (`fixest` GLMs), and, for panel regressions (`plm`), *R*^2^ (and the within *R*^2^ for within models).
#' @details
#' For lists of models in rows (the default layout), each model's statistics
#' follow its parameters, and the first model is tested against a model with
#' only a constant (and the random effects of mixed models). The test row is
#' starred, and the note defines it. The defaults by kind of model are:
#'
#' | Models | Fit | Test of the change | Also |
#' |---|---|---|---|
#' | `lm`; `glm` with an estimated dispersion | *R*^2^ and \eqn{\Delta R^2}{Delta R^2} | *F* | |
#' | `glm` with a fixed dispersion (e.g., binomial, Poisson) | pseudo-*R*^2^ | likelihood ratio \eqn{\chi^2}{chi^2} | *AIC* |
#' | `polr`, `clm`, `multinom`, `betareg` | pseudo-*R*^2^ | likelihood ratio \eqn{\chi^2}{chi^2} | *AIC* |
#' | `zeroinfl`, `hurdle` | | likelihood ratio \eqn{\chi^2}{chi^2} | *AIC* |
#' | Mixed models (`lme4`, `glmmTMB`, `nlme`, `clmm`) | marginal and conditional *R*^2^ | likelihood ratio \eqn{\chi^2}{chi^2} | *AIC* |
#' | `coxph`, `clogit`, `survreg`, `psm` | Nagelkerke's *R*^2^ and *C* | likelihood ratio \eqn{\chi^2}{chi^2} (Cox models: the first model against a model with no predictors) | *AIC* |
#' | Meta-analyses (`metafor::rma` and `rma.mv`) | \eqn{R^2}{R^2}, the proportion of heterogeneity explained by the moderators (not for `rma.mv`) | likelihood ratio \eqn{\chi^2}{chi^2} (models with different moderators are refit by maximum likelihood) | *AIC* |
#' | Robust mixed models (`rlmer`) | marginal and conditional *R*^2^ | robust Wald *F* of the added fixed effects | |
#' | Mixed-effects Cox models (`coxme`) | | likelihood ratio \eqn{\chi^2}{chi^2} of the integrated partial likelihoods (the first model against a model with only the random effects) | *AIC* |
#' | `tobit` | Nagelkerke's *R*^2^ | likelihood ratio \eqn{\chi^2}{chi^2} | *AIC* |
#' | `lmrob` | robust *R*^2^ and its change | robust Wald \eqn{\chi^2}{chi^2} | |
#' | `glmrob` | | robust Wald \eqn{\chi^2}{chi^2} | |
#' | WeightIt models (e.g., `lm_weightit`) | | Wald \eqn{\chi^2}{chi^2} of the added terms, for models with the same weights | |
#' | Firth logistic regressions (`logistf`) | Tjur's *R*^2^ | penalized likelihood ratio \eqn{\chi^2}{chi^2} | |
#' | `lm_robust` | *R*^2^ and \eqn{\Delta R^2}{Delta R^2} | robust Wald *F* of the added coefficients | |
#' | `rlm` | robust residual scale | none | |
#' | `rq` | *R*^1^ | Wald *F* of the added coefficients ([quantreg::anova.rq()]) | *AIC* |
#' | GEE (`geeglm`, `gee`) | QIC | Wald \eqn{\chi^2}{chi^2} of the added terms | |
#' | Survey-weighted Gaussian GLMs (`svyglm`) | *R*^2^ and \eqn{\Delta R^2}{Delta R^2} | design-based Wald *F* of the added terms | |
#' | Other survey-weighted GLMs (e.g., binomial, Poisson) | Nagelkerke's pseudo-*R*^2^ | design-based Wald *F* of the added terms | |
#' | Survey-weighted ordinal models (`svyolr`) | McFadden's pseudo-*R*^2^ | design-based Wald *F* of the added terms | |
#' | Survey-weighted Cox models (`svycoxph`) | *C* | design-based Wald *F* of the added terms | |
#' | Pooled models after multiple imputation (`mira`) | pooled *R*^2^ and \eqn{\Delta R^2}{Delta R^2} (`lm` analyses only) | pooled Wald *F* of the added terms (`mice::D1()`; for one coefficient, the square of its pooled *t* test) | |
#' | Pooled mixed models (`mira` of `lmer` and `glmer`) | marginal and conditional *R*^2^, averaged | pooled Wald *F* of the added fixed effects | |
#' | Instrumental-variable models (`ivreg`, and `fixest` models with instruments) | residual *SD* | Wald *F* of the added coefficients | |
#' | Linear fixed-effects models (`fixest::feols`) | *R*^2^ and the within *R*^2^ | Wald *F* of the added coefficients (the first model against a model with only the fixed effects) | |
#' | Panel regressions (`plm`) | *R*^2^, and the within *R*^2^ for fixed-effects (within) models | Wald *F* of the added coefficients, from the covariance matrix of `vcov` (the first model against a model with only the fixed effects for within models) | |
#' | Fixed-effects GLMs (`fixest::feglm`, `fixest::fepois`) | McFadden's pseudo-*R*^2^ | Wald *F* of the added coefficients | *AIC* |
#' | Multivariate regressions (`mlm`) | | approximate *F* of Pillai's trace for the added terms ([stats::anova.mlm()]) | |
#' | GAMs (`mgcv`) | *R*^2^ and \eqn{\Delta R^2}{Delta R^2} | none | *AIC* |
#' | Generalized least squares (`gls`) | | likelihood ratio \eqn{\chi^2}{chi^2} (refit by ML) | *AIC* |
#' | Bayesian models (`stanreg`, `brmsfit`) | Bayesian *R*^2^ | none | ELPD and LOOIC |
#'
#' With other standard errors (`vcov`), lists of models have Wald tests instead
#' of the tests above, from the same covariance matrix as the standard errors
#' of the coefficients: *F* for `lm`, `ivreg`, `fixest`, and `plm` models and
#' for `glm` models with an estimated dispersion, and
#' \eqn{\chi^2}{chi^2} for other `glm` models and for ordinal, parametric
#' survival, Tobit, `gls`, zero-inflated, and hurdle models. The tests of
#' multivariate, `lmrob`, `glmrob`, and mixed models (except `clmm`) do not use
#' `vcov`, as the note says.
#'
#' Which values of `vcov` a model can use depends on the model. Names such as
#' `"HC3"` need a model that the sandwich package supports: `lm`, `glm`,
#' `ivreg`, and multivariate models (and `fixest` and `plm` models, with their
#' own packages). A formula (e.g., `vcov = ~school`) gives cluster-robust
#' standard errors, from `sandwich::vcovCL()`, for these models and for `polr`,
#' `clm`, zero-inflated, and hurdle models. (For `plm` models, which are
#' clustered by unit, use a name such as `"HC1"`.) Other models that use
#' `vcov`, such as `clmm`, `survreg`, Tobit, and `gls` models, need a
#' covariance matrix or, in lists, a function that computes one from a model.
#'
#' Lists of models of different outcomes (e.g., the same predictors of several
#' outcomes) or of different samples (e.g., a model for men and one for women)
#' show the fit of each model, without changes in fit or tests, as the note
#' says. Name the list to label the models (e.g.,
#' `list(Reading = m1, Math = m2)`). So do lists of models that were fit to
#' different cases, usually because a predictor has missing values, with a
#' warning. To compare them, fit them to the same cases.
#'
#' Lists of different kinds of models also show the fit of each model, without changes
#' in fit or tests. Such models are not nested, or have
#' likelihoods that cannot be compared (e.g., a Cox model and a parametric
#' survival model, `lm` and `lmrob` models, a model with and one without random
#' effects, or `glm` models with different links). Poisson and negative
#' binomial models can be tested against each other. Give
#' `performance_parameters` to choose the statistics yourself.
#' @param performance_layout for lists of models, where the model comparison metrics go: `"rows"` (default) adds a row for each metric below the model's parameters (and random effects), labeled in the variable column (e.g., *R*^2^ and \eqn{\Delta R^2}{Delta R^2}) with its value in the first value column, as in many hierarchical regression tables, and metrics without a value (e.g., the change in *R*^2^ of the first model) are left out; `"columns"` (the default before apa7 0.3.0) adds a column for each metric, with its value on the model's heading row.
#' @param models for lists of models, where each model goes: `"rows"` (default), under a heading row, or `"columns"`, side by side under a column spanner, e.g., for the same predictors of several outcomes. Side by side, each parameter has one row for all the models (beside a mixed model, the predictors of other models are among its fixed effects), the fit statistics are in rows below, and the degrees of freedom of the tests of change have a row of their own if they differ. To leave room for several models, standardized coefficients, *t* or *z*, and their degrees of freedom are left out unless `predictor_parameters` includes them. For an even narrower table, use `predictor_parameters = "Coefficient_SE"` with `starred = "Coefficient"`.
#' @param predictor_headings named list that puts predictors under headings,
#'   e.g., `list(Controls = c("age", "sex"), "Level 2" = "team_size")`. `NULL`
#'   (default) for no headings. See **Predictors under headings**.
#'
#' @return `apa7_tbl` (tibble)
#' @export
#'
#' @examples
#' lm(mpg ~ cyl + wt, data = mtcars) |>
#'    apa_parameters() |>
#'    apa_flextable()
#'
#' # Predictors under headings
#' lm(mpg ~ cyl + wt + hp + qsec, data = mtcars) |>
#'   apa_parameters(
#'     predictor_headings = list(
#'       Engine = c("cyl", "hp"),
#'       `Other Features` = c("wt", "qsec")
#'     )
#'   )
#'
#' # Confidence intervals with robust (HC3) standard errors
#' \donttest{
#' if (requireNamespace("sandwich", quietly = TRUE)) {
#'   lm(mpg ~ cyl + wt, data = mtcars) |>
#'     apa_parameters(
#'       predictor_parameters = c("Parameter", "Coefficient", "SE", "CI", "t", "df_error", "p"),
#'       vcov = "HC3"
#'     ) |>
#'     apa_flextable()
#' }
#' }
#'
#' # Hierarchical regression: a list of models, with R-squared and its
#' # change in rows below each model's parameters
#' models <- list(
#'   `Model 1` = lm(mpg ~ cyl, data = mtcars),
#'   `Model 2` = lm(mpg ~ cyl + wt, data = mtcars)
#' )
#' apa_parameters(models)
#'
#' # The models side by side, with *SE*s in parentheses
#' apa_parameters(
#'   models,
#'   models = "columns",
#'   predictor_parameters = "Coefficient_SE",
#'   starred = "Coefficient"
#' )
#'
#' # Two models of each of two outcomes
#' \donttest{
#' list(
#'   Mileage = models,
#'   Speed = list(lm(qsec ~ cyl, data = mtcars), lm(qsec ~ cyl + wt, data = mtcars))
#' ) |>
#'   apa_parameters(
#'     models = "columns",
#'     predictor_parameters = "Coefficient_SE",
#'     starred = "Coefficient"
#'   )
#' }
#'
#' # The same statistics in columns
#' \donttest{
#' apa_parameters(models, performance_layout = "columns")
#' }
#' @section Other models:
#' Each method was built and tested for particular kinds of models. A model
#' of another class that inherits a method (e.g., a model that is also a
#' `glm`) gets that method's table with a warning, once per session, because
#' its labels, tests, or note may not fit the model; check the table before
#' reporting it. Objects that no method handles give an error. When the
#' easystats packages support the model, the error suggests a basic table
#' without an apa7 note (`parameters::model_parameters(fit) |> apa_format_columns() |>
#' apa_flextable()`). To ask for support of a model, open an issue at
#' <https://github.com/wjschne/apa7/issues>.
#' @section Several models of each outcome:
#' A named list of lists of models, such as
#' `list(Reading = list(r1, r2), Math = list(m1, m2))`, makes one table with a
#' heading for each list. With `models = "columns"`, each name is a spanner
#' over its models, and with `models = "rows"`, a heading above them. Each model
#' is compared only with the models of its own list. The lists can also be of
#' different samples.
#'
#' Four models side by side fit on a portrait page if each has one column, with
#' `predictor_parameters = "Coefficient_SE"` (or `"Coefficient_CI"`, which needs
#' more room) and `starred = "Coefficient"`. Use
#' a landscape page for more. For [apa_text()], name the list, the model, and
#' the predictor (e.g., `c("Reading", "Model 2", "age")`).
#' @section Predictors under headings:
#' `predictor_headings` is a list named by the headings, which are shown as
#' written. Each element has the names of its predictors: a variable or term of
#' the model's formula (which covers all levels of a factor), an interaction
#' (e.g., `"age:sex"`), or one coefficient (e.g., `"sexMale"`). A variable in
#' only one term can stand for it (e.g., `"income"` for `log(income)`).
#'
#' Headings and their predictors are in the order of the list. The constant and
#' predictors that are not in the list go first, without a heading. In models
#' with several parts (e.g., the count and zero-inflation models of
#' `pscl::zeroinfl()`), each part has the headings of its predictors. Random
#' effects do not go under these headings.
#'
#' For lists of models, a predictor needs to be in only one of the models. With
#' models in rows, each model has the headings of its own predictors.
#' @section Equivalence tests:
#' With `equivalence`, the table of an `lm()`, `glm()`, `MASS::glm.nb()`,
#' `lme4::lmer()`, or `lme4::glmer()` model adds a test of whether a
#' coefficient is too small to matter: two one-sided tests (Schuirmann, 1987;
#' Lakens, 2017) of whether it is above the lower bound and below the upper
#' bound. The column *p*~equiv~ has the larger of their two *p*-values, so a
#' small value supports equivalence. Choose the bounds before seeing the data.
#'
#' Coefficients can be in different units, so `equivalence` is a list named by
#' the predictors (e.g., `list(age = .5, group = 2)`), and only the predictors
#' that it names are tested. A name is a variable or term of the model's formula (which
#' covers all levels of a factor), or one coefficient (e.g., `"groupB"`),
#' whose bounds replace those of its term. Models with one predictor do not
#' need the name.
#'
#' When the table shows exponentiated coefficients (e.g., odds ratios), the
#' bounds are ratios: `1.25` means ratios between 1/1.25 = 0.80 and 1.25. The
#' test is on the log scale. With `exponentiate = FALSE`, the bounds are on
#' the scale of *B*.
#'
#' The table also gets a confidence interval of each coefficient, by default a
#' 90% interval (change it with `ci`), which is inside the bounds exactly when
#' *p*~equiv~ is less than .05. The tests use the standard errors and degrees
#' of freedom of the table, including robust standard errors (`vcov`). For
#' `glm()` models, the intervals are Wald intervals, because the profile
#' likelihood intervals that are shown otherwise can disagree with the test.
#' @references
#' Lakens, D. (2017). Equivalence tests: A practical primer for *t* tests,
#' correlations, and meta-analyses. *Social Psychological and Personality
#' Science, 8*(4), 355--362. \doi{10.1177/1948550617697177}
#'
#' Schuirmann, D. J. (1987). A comparison of the two one-sided tests procedure
#' and the power approach for assessing the equivalence of average
#' bioavailability. *Journal of Pharmacokinetics and Biopharmaceutics, 15*(6),
#' 657--680. \doi{10.1007/BF01068419}
#' @order 1
apa_parameters <- function(
  fit,
  predictor_parameters = c(
    "Coefficient",
    "SE",
    "Std_Coefficient",
    "t",
    "df_error",
    "p"
  ),
  starred = NA,
  bolded = NA,
  column_formats = NULL,
  t_with_df = TRUE,
  ...,
  labels = NULL
) {
  vcov <- list(...)[["vcov"]]
  is_list <- is.list(fit) && !is.object(fit)
  # (Of several lists of models, the table of each list reads the formula)
  if (!is.null(vcov) && !(is_list && are_sequences(fit))) {
    check_vcov(vcov)
    if (!is_list) {
      warn_vcov_ignored(fit, vcov)
    }
    clustered <- cluster_vcov(if (is_list) fit else list(fit), vcov, list(...)[["vcov_args"]])
    if (!is.null(clustered)) {
      # The same call, so that methods see which arguments were given
      new_call <- match.call()
      new_call[[1]] <- quote(apa7::apa_parameters)
      new_call$fit <- fit
      new_call$vcov <- clustered$vcov
      new_call$vcov_args <- clustered$vcov_args
      return(eval(new_call, parent.frame()))
    }
  }
  if (!is.null(list(...)[["standardize"]]) && inherits(fit, c("mira", "mipo"))) {
    cli::cli_warn(c(
      "{.arg standardize} is ignored for pooled models.",
      i = "Standardize the variables of each imputed data set before the analyses."
    ))
  }
  ci <- list(...)[["ci"]]
  if (!is.null(ci) && !(is.numeric(ci) && length(ci) == 1 && !is.na(ci) && ci > 0 && ci < 1)) {
    cli::cli_abort("{.arg ci} must be a single number between 0 and 1.")
  }
  if (!is.null(list(...)[["equivalence"]])) {
    check_equivalence_model(fit)
  }
  # Headings are added to the finished table, whatever the model's class
  # (lists of models, and fixest_multi objects, which become lists, add them
  # to the table of each model)
  predictor_headings <- list(...)[["predictor_headings"]]
  if (!is.null(predictor_headings) && !(is.list(fit) && !is.object(fit)) && !inherits(fit, "fixest_multi")) {
    check_predictor_headings(predictor_headings)
    new_call <- match.call()
    new_call[[1]] <- quote(apa7::apa_parameters)
    new_call$fit <- fit
    new_call$predictor_headings <- NULL
    tbl <- eval(new_call, parent.frame())
    return(with_predictor_headings(tbl, fit, predictor_headings, labels, column_formats))
  }
  if (!has_outside_method(fit, "apa_parameters")) {
    check_unknown_arguments(...names(), "apa_parameters")
  }
  check_unknown_columns(
    predictor_parameters = if (!missing(predictor_parameters)) predictor_parameters,
    performance_parameters = list(...)[["performance_parameters"]],
    starred = starred,
    bolded = bolded,
    column_formats = column_formats
  )
  UseMethod("apa_parameters")
}

#' @export apa_parameters.lm
#' @export
#' @rdname apa_parameters
apa_parameters.lm <- function(
  fit,
  predictor_parameters = c(
    "Parameter",
    "Coefficient",
    "SE",
    "Std_Coefficient",
    "t",
    "df_error",
    "p"
  ),
  starred = NA,
  bolded = NA,
  column_formats = NULL,
  t_with_df = TRUE,
  equivalence = NULL,
  ...,
  labels = NULL
) {
  local_call_labels(labels, column_formats, fit)
  check_model_class(fit, "apa_parameters", "lm")
  # Prevent warnings
  Parameter <- Std_Coefficient <- NULL

  names(predictor_parameters) <- NULL

  # Get and format parameters
  d_b <- model_parameters(fit, ...) |>
    tibble::as_tibble()
  coefficients <- d_b$Parameter
  d_b <- dplyr::mutate(d_b, Parameter = format_model_terms(fit, Parameter))
  equivalence_note <- NULL
  if (!is.null(equivalence)) {
    added <- add_coefficient_equivalence(
      d_b,
      fit,
      coefficients,
      equivalence,
      predictor_parameters = predictor_parameters,
      column_formats = column_formats %||% the$column_formats,
      df = d_b$df_error,
      ci = list(...)[["ci"]]
    )
    d_b <- added$d_b
    predictor_parameters <- added$predictor_parameters
    equivalence_note <- added$note
  }

  # Get standardized parameters and merge them into other parameters
  if (wants_standardized(predictor_parameters)) {
    d_std <- basic_standardized(fit) |>
      # The constant's beta is 0 by construction, so it is left blank (FMT-10)
      dplyr::mutate(Std_Coefficient = dplyr::if_else(
        Parameter == "(Intercept)", NA_real_, Std_Coefficient
      )) |>
      dplyr::mutate(Parameter = format_model_terms(fit, Parameter)) |>
      dplyr::select(Parameter, Std_Coefficient)

    d_b <- d_b |>
      dplyr::left_join(d_std, by = dplyr::join_by(Parameter))
  }

  format_apa_parameters(
    d_b,
    predictor_parameters = predictor_parameters,
    starred = starred,
    bolded = bolded,
    column_formats = column_formats,
    t_with_df = t_with_df,
    note = list(
      n = model_n_sentence(fit),
      vcov = describe_vcov(list(...)[["vcov"]], list(...)[["vcov_args"]]),
      equivalence = equivalence_note
    ),
    text = list(kind = "coefficients")
  )
}

#' @param exponentiate if `NULL` (default), exponentiated coefficients are added when the model's link function is logit or log (i.e., odds ratios, risk ratios, or incidence rate ratios); for beta regression models, only for a logit link of the mean; for parametric survival models (`survival::survreg`, `rms::psm`), when the distribution models log time (time ratios). Cox models (`survival::coxph`) default to `TRUE` (hazard ratios), as do conditional logistic regressions (`survival::clogit`, odds ratios), Firth logistic regressions (`logistf`), and the multinomial and Cox models of WeightIt. Pooled estimates from `mice::pool()` (`mipo`) default to `FALSE`, because the link function of their analyses is not stored. If `TRUE`, exponentiated coefficients are always added. If `FALSE`, they are never added.
#' @details
#' For `glm` objects (including `MASS::glm.nb`), the test statistic is *z* for families with a fixed dispersion parameter (binomial, Poisson, negative binomial) and *t* for families with an estimated dispersion parameter (Gaussian, Gamma, inverse Gaussian, quasi families). Whichever statistic applies is displayed. The exponentiated coefficient column (`Exp_Coefficient`) is labeled *OR* for logit links, *IRR* for log links in count models (Poisson, quasi-Poisson, negative binomial), *RR* for log links in binomial models, and Exp(*B*) otherwise.
#' @export apa_parameters.glm
#' @export
#' @rdname apa_parameters
#' @order 2
#' @examples
#' # Equivalence test: Is the coefficient of horsepower between -0.05 and 0.05?
#' lm(mpg ~ wt + hp, data = mtcars) |>
#'    apa_parameters(equivalence = list(hp = .05))
#' # Logistic regression, with odds ratios
#' glm(am ~ wt + hp, data = mtcars, family = binomial) |>
#'    apa_parameters()
apa_parameters.glm <- function(
  fit,
  predictor_parameters = c(
    "Parameter",
    "Coefficient",
    "SE",
    "Exp_Coefficient",
    "t",
    "z",
    "df_error",
    "p"
  ),
  starred = NA,
  bolded = NA,
  column_formats = NULL,
  t_with_df = TRUE,
  exponentiate = NULL,
  equivalence = NULL,
  ...,
  labels = NULL
) {
  local_call_labels(labels, column_formats, fit)
  check_model_class(fit, "apa_parameters", "glm")
  glm_parameters_table(
    fit,
    predictor_parameters = predictor_parameters,
    starred = starred,
    bolded = bolded,
    column_formats = column_formats,
    t_with_df = t_with_df,
    exponentiate = exponentiate,
    equivalence = equivalence,
    ...
  )
}

#' The table of a glm (also of glmrob models, whose note replaces its own)
#' @keywords internal
#' @noRd
glm_parameters_table <- function(
  fit,
  predictor_parameters,
  starred,
  bolded,
  column_formats,
  t_with_df,
  exponentiate,
  ...,
  equivalence = NULL,
  call = rlang::caller_env()
) {
  # Prevent warnings
  Parameter <- Std_Coefficient <- Coefficient <- NULL

  if (is.null(column_formats)) {
    column_formats <- the$column_formats
  }

  names(predictor_parameters) <- NULL

  link <- stats::family(fit)$link
  if (is.null(exponentiate)) {
    exponentiate <- link %in% c("logit", "log")
  }

  parameter_args <- list(...)
  if (!is.null(equivalence)) {
    # Equivalence tests have their own (Wald) intervals
    parameter_args <- parameter_args[setdiff(names(parameter_args), "ci")]
    parameter_args["ci"] <- list(NULL)
  }
  d_b <- rlang::inject(model_parameters(fit, !!!parameter_args)) |>
    tibble::as_tibble()
  coefficients <- d_b$Parameter
  d_b <- dplyr::mutate(d_b, Parameter = format_model_terms(fit, Parameter))

  # With an estimated dispersion, the statistic is t, but with its default
  # profile intervals parameters takes p from the normal distribution
  dots <- list(...)
  if (has_estimated_dispersion(fit) && is.null(dots$ci_method)) {
    dots$ci <- NULL
    d_b$p <- rlang::inject(parameters::model_parameters(
      fit,
      !!!dots,
      ci = NULL,
      ci_method = "residual"
    ))$p
  }

  equivalence_note <- NULL
  text <- list(kind = "coefficients")
  if (!is.null(equivalence)) {
    ratio <- if (exponentiate && any(c("Exp_Coefficient", "Exp_CI") %in% predictor_parameters)) ratio_name(fit)
    added <- add_coefficient_equivalence(
      d_b,
      fit,
      coefficients,
      equivalence,
      predictor_parameters = predictor_parameters,
      column_formats = column_formats,
      df = if (has_estimated_dispersion(fit)) stats::df.residual(fit) else Inf,
      ci = list(...)[["ci"]],
      ratio = ratio,
      wald = TRUE,
      call = call
    )
    d_b <- added$d_b
    predictor_parameters <- added$predictor_parameters
    equivalence_note <- added$note
    if (!is.null(ratio)) text$default <- ratio_text_statistics
  }

  if (exponentiate) {
    d_b <- add_exp_columns(d_b, predictor_parameters)
    # Label exponentiated coefficients by link
    column_formats <- label_exp_columns(
      column_formats,
      exp_coefficient_label(fit)
    )
  }

  if (wants_standardized(predictor_parameters)) {
    d_std <- basic_standardized(fit) |>
      # The constant's beta is 0 by construction, so it is left blank (FMT-10)
      dplyr::mutate(Std_Coefficient = dplyr::if_else(
        Parameter == "(Intercept)", NA_real_, Std_Coefficient
      )) |>
      dplyr::mutate(Parameter = format_model_terms(fit, Parameter)) |>
      dplyr::select(Parameter, Std_Coefficient)

    d_b <- d_b |>
      dplyr::left_join(d_std, by = dplyr::join_by(Parameter))
  }

  # z tests have infinite df, which should not be displayed
  if ("df_error" %in% colnames(d_b) && all(is.infinite(d_b$df_error))) {
    d_b$df_error <- NULL
  }

  format_apa_parameters(
    d_b,
    predictor_parameters = predictor_parameters,
    starred = starred,
    bolded = bolded,
    column_formats = column_formats,
    t_with_df = t_with_df,
    note = list(
      n = model_n_sentence(fit),
      vcov = describe_vcov(list(...)[["vcov"]], list(...)[["vcov_args"]]),
      equivalence = equivalence_note
    ),
    text = text
  )
}

# Statistics of apa_text() when the equivalence bounds are ratios
ratio_text_statistics <- c("Exp_Coefficient", "Exp_CI", "t", "z", "p", "p_equivalence")

# Formatting parameter tables ----

#' Format a model parameter tibble in APA style
#'
#' Shared by `apa_parameters` methods. `d_b` holds unformatted parameters with
#' `Parameter` and `p` columns. `text` (see `text_record()`) stores the values
#' that `apa_text()` reads (RET-3); without it, `apa_text()` does not support
#' the table. `estimate` is the column that `SE` and `CI` belong to.
#' @keywords internal
#' @noRd
format_apa_parameters <- function(
  d_b,
  predictor_parameters,
  starred = NA,
  bolded = NA,
  column_formats = NULL,
  t_with_df = TRUE,
  note = list(),
  text = NULL,
  estimate = if ("Coefficient" %in% colnames(d_b)) "Coefficient" else "Median"
) {
  # Prevent warnings
  pstar <- df_error <- header <- name <- NULL

  # Get column formats
  if (is.null(column_formats)) {
    column_formats <- the$column_formats
  }

  # Make sure Parameter is in the predictor_parameters
  if (!("Parameter" %in% predictor_parameters)) {
    predictor_parameters <- c("Parameter", predictor_parameters) # nocov
  }

  names(predictor_parameters) <- NULL

  # Before the headers get the degrees of freedom and the confidence level
  text_formats <- column_formats

  # Rescaled as the coefficients are, so that they match the table's intervals
  # (e.g., with `vcov`), unless the model has standardized intervals of its own
  if (all(c("Std_Coefficient_CI_low", "Std_Coefficient_CI_high") %in% colnames(d_b))) {
    # (lavaan)
  } else if (all(c("Std_Coefficient", "Coefficient", "CI_low", "CI_high") %in% colnames(d_b))) {
    scale <- d_b$Std_Coefficient / d_b$Coefficient
    d_b$Std_Coefficient_CI_low <- d_b$CI_low * scale
    d_b$Std_Coefficient_CI_high <- d_b$CI_high * scale
  } else if ("Std_Coefficient_CI" %in% predictor_parameters) {
    cli::cli_warn(c(
      "Confidence intervals of standardized coefficients ({.val Std_Coefficient_CI}) are not available for this kind of model, so the column is left out.",
      i = "Standardize the variables before fitting the model, and show {.val CI}."
    ), call = NULL)
  }

  d_b_new <- d_b

  # Put df into t column name, if all parameters have the same df
  if (t_with_df) {
    if (
      all(c("t", "df_error") %in% colnames(d_b)) &&
        !is.null(column_formats$CI) &&
        ("t" %in% predictor_parameters) &&
        length(unique(round(stats::na.omit(d_b$df_error), 2))) == 1
    ) {
      # e.g., t(29), or t(17.03) for fractional (e.g., Kenward-Roger) df
      df <- paste0(
        "(",
        align_chr(
          max(d_b$df_error, na.rm = TRUE),
          accuracy = the$accuracy,
          drop0trailing = TRUE
        ),
        ")"
      )
      column_formats$t@header <- paste0(column_formats$t@header, df)

      if (stringr::str_detect(column_formats$t@latex, "\\$")) {
        column_formats$t@latex <- stringr::str_replace(
          column_formats$t@latex,
          "\\$$",
          paste0(df, "$")
        )
      } else {
        column_formats$t@latex <- paste0(column_formats$t@latex, df) # nocov
      }

      d_b_new <- d_b_new |>
        dplyr::select(-df_error)
    }
  }

  # Combine lower and upper bounds into one interval column. The CI level
  # (e.g., .95) fills in the header template.
  ci_columns <- c("CI", "Exp_CI", "Std_Coefficient_CI")
  ci_level <- 0.95
  if ("CI" %in% colnames(d_b) && is.numeric(d_b$CI) && !all(is.na(d_b$CI))) {
    ci_level <- d_b$CI[!is.na(d_b$CI)][1]
  }
  for (ci_col in ci_columns) {
    bounds <- paste0(ci_col, c("_low", "_high"))
    if (
      ci_col %in% predictor_parameters &&
        all(bounds %in% colnames(d_b)) &&
        !is.null(column_formats[[ci_col]])
    ) {
      d_b_new[[ci_col]] <- column_formats[[ci_col]]@formatter(
        d_b[[bounds[1]]],
        d_b[[bounds[2]]]
      )
      column_formats[[ci_col]]@header <- as.character(
        glue::glue(column_formats[[ci_col]]@header, ci = ci_level)
      )
      column_formats[[ci_col]]@latex <- as.character(
        glue::glue(column_formats[[ci_col]]@latex, ci = ci_level)
      )
    } else {
      # The CI column from parameters holds the CI level, not an interval
      d_b_new[[ci_col]] <- NULL
    }
  }

  # Format columns
  for (pr in setdiff(predictor_parameters, ci_columns)) {
    if (!is.null(column_formats[[pr]])) {
      d_b_new <- dplyr::mutate(
        d_b_new,
        dplyr::across(
          dplyr::any_of(pr),
          column_formats[[pr]]@formatter
        )
      )
    }
  }

  # Before stars and bold
  formatted <- d_b_new[intersect(predictor_parameters, colnames(d_b_new))]

  # The estimate and its standard error or interval in one column, headed as
  # the two are (stars of either column go after the estimate)
  combined <- intersect(
    c(
      if (all(c(estimate, "CI_low", "CI_high") %in% colnames(d_b)) && !is.null(column_formats$CI)) {
        "Coefficient_CI"
      },
      if (all(c(estimate, "SE") %in% colnames(d_b))) "Coefficient_SE"
    ),
    predictor_parameters
  )
  for (column in combined) {
    as_shown <- \(name) {
      f <- column_formats[[name]]
      if (is.null(f)) as.character(d_b[[name]]) else f@formatter(d_b[[name]])
    }
    header_of <- \(name, slot) if (is.null(column_formats[[name]])) name else S7::prop(column_formats[[name]], slot)
    pstar <- if (any(c("Coefficient", estimate, column) %in% starred)) {
      dplyr::coalesce(p2stars(d_b$p, superscript = TRUE), "")
    } else {
      ""
    }
    if (column == "Coefficient_SE") {
      d_b_new[[column]] <- estimate_se(as_shown(estimate), as_shown("SE"), pstar)
      heading <- \(slot) paste0(header_of(estimate, slot), " (", header_of("SE", slot), ")")
    } else {
      interval <- column_formats$CI@formatter(d_b$CI_low, d_b$CI_high)
      d_b_new[[column]] <- estimate_ci(as_shown(estimate), interval, pstar)
      heading <- \(slot) {
        paste0(header_of(estimate, slot), " [", glue::glue(header_of("CI", slot), ci = ci_level), "]")
      }
    }
    if (!is.null(column_formats[[column]]) &&
      identical(column_formats[[column]]@header, the$columns[[column]]@header)) {
      column_formats[[column]]@header <- heading("header")
      column_formats[[column]]@latex <- heading("latex")
    }
  }

  # add starred column
  combined_stars <- length(combined) > 0 && any(c("Coefficient", estimate, combined) %in% starred)
  starred <- setdiff(starred[starred %in% colnames(d_b_new)], combined)
  is_starred <- length(starred) > 0 && !anyNA(starred) && all(starred != "")
  if (is_starred) {
    pstar <- p2stars(d_b$p, superscript = TRUE)
    pstar[is.na(pstar)] <- ""
    d_b_new <- d_b_new |>
      dplyr::mutate(
        dplyr::across(
          dplyr::all_of(starred),
          \(x) align_chr(paste0(ifelse(is.na(x), "", x), pstar))
        )
      )
  }

  # bold star
  if (any(c("Coefficient", estimate) %in% bolded)) {
    bolded <- c(bolded, combined)
  }
  is_bolded <- length(bolded) > 0 && !anyNA(bolded) && !all(bolded == "") &&
    any(bolded %in% colnames(d_b_new))
  if (is_bolded) {
    # (Estimates that are not tested have no p-value)
    my_bold <- ifelse(!is.na(d_b$p) & d_b$p <= 0.05, "**", "")
    d_b_new <- d_b_new |>
      dplyr::mutate(
        dplyr::across(
          dplyr::any_of(bolded),
          \(x) tagger(x, my_bold)
        )
      )
  }

  prs <- column_formats@get_tibble

  pr_selector <- tibble::tibble(name = predictor_parameters) |>
    dplyr::left_join(prs, by = "name") |>
    dplyr::select(header, name) |>
    dplyr::mutate(header = ifelse(is.na(header), name, header)) |>
    tibble::deframe()

  shown <- pr_selector[pr_selector %in% colnames(d_b_new)]
  # (Lists of models are checked as a whole)
  if (length(shown) < 2 && !isTRUE(the$in_model_list)) {
    warn_no_columns(predictor_parameters)
  }
  d_b_new <- dplyr::select(d_b_new, dplyr::any_of(pr_selector))
  # (Formatting labels again would change those that were given)
  attr(d_b_new, "no_format_columns") <- names(shown)[shown == "Parameter"]
  attr(d_b_new, "apa_note") <- parameters_note_record(
    note,
    headers = stats::setNames(names(shown), shown),
    abbreviations = column_abbreviations(
      # (The combined column has the abbreviations of its parts)
      unlist(lapply(unname(shown), \(x) {
        switch(
          x,
          Coefficient_SE = c(estimate, "SE"),
          Coefficient_CI = c(estimate, "CI"),
          Std_Coefficient_CI = c("Std_Coefficient", "Std_Coefficient_CI"),
          x
        )
      })),
      column_formats
    ),
    starred = is_starred || combined_stars,
    bolded = is_bolded
  )
  if (!is.null(text)) {
    attr(d_b_new, "apa7_text") <- text_record(
      d_b,
      text_formats,
      text,
      labels = d_b_new[[1]],
      formatted = formatted
    )
  }
  as_apa7_tbl(d_b_new)
}

#' Are any of the columns starred or bolded? (Stars and bold of the coefficients
#' also mark the cells that show them with a standard error or interval.)
#' @keywords internal
#' @noRd
parameters_marked <- function(marked, predictor_parameters) {
  if (any(c("Coefficient_SE", "Coefficient_CI") %in% predictor_parameters)) {
    predictor_parameters <- c(predictor_parameters, "Coefficient", "Std_Coefficient")
  }
  anova_marked(marked, predictor_parameters)
}

#' Do the columns show standardized coefficients or their intervals?
#' @keywords internal
#' @noRd
wants_standardized <- function(predictor_parameters) {
  any(c("Std_Coefficient", "Std_Coefficient_CI") %in% predictor_parameters)
}

#' Do the columns show confidence intervals of the coefficients?
#' @param exponentiated also count intervals of exponentiated coefficients?
#' @keywords internal
#' @noRd
shows_ci <- function(predictor_parameters, exponentiated = FALSE) {
  any(c("CI", "Coefficient_CI", "Std_Coefficient_CI", if (exponentiated) "Exp_CI") %in% predictor_parameters)
}

# Exponentiated coefficients ----

#' Add exponentiated coefficients and confidence limits
#' @keywords internal
#' @noRd
add_exp_columns <- function(d_b, predictor_parameters) {
  if ("Exp_Coefficient" %in% predictor_parameters) {
    d_b$Exp_Coefficient <- exp(d_b$Coefficient)
  }
  if (
    "Exp_CI" %in% predictor_parameters &&
      all(c("CI_low", "CI_high") %in% colnames(d_b))
  ) {
    d_b$Exp_CI_low <- exp(d_b$CI_low)
    d_b$Exp_CI_high <- exp(d_b$CI_high)
  }
  d_b
}

#' Label exponentiated columns (e.g., *OR*), unless the user customized them
#' @param label named character vector with `header`, `latex`, and
#'   (optionally) `abbreviation`
#' @keywords internal
#' @noRd
label_exp_columns <- function(column_formats, label) {
  if (
    !is.null(column_formats$Exp_Coefficient) &&
      identical(
        column_formats$Exp_Coefficient@header,
        the$columns$Exp_Coefficient@header
      )
  ) {
    column_formats$Exp_Coefficient@header <- label[["header"]]
    column_formats$Exp_Coefficient@latex <- label[["latex"]]
    if ("abbreviation" %in% names(label)) {
      column_formats$Exp_Coefficient@abbreviation <- label[["abbreviation"]]
    }
  }
  if (
    !is.null(column_formats$Exp_CI) &&
      identical(column_formats$Exp_CI@header, the$columns$Exp_CI@header)
  ) {
    column_formats$Exp_CI@header <- paste0(
      "{round(ci * 100, 2)}% CI for ",
      label[["header"]]
    )
    column_formats$Exp_CI@latex <- paste0(
      "{round(ci * 100, 2)}\\% CI for ",
      label[["latex"]]
    )
  }
  column_formats
}

#' @keywords internal
#' @noRd
exp_coefficient_label <- function(fit, fam = stats::family(fit)) {
  family <- tolower(fam$family)
  if (fam$link == "logit") {
    return(c(header = "*OR*", latex = "$OR$", abbreviation = "odds ratio"))
  }
  if (fam$link == "log") {
    if (grepl("poisson|negative binomial|neg_?binomial|nbinom|genpois|compois", family)) {
      return(c(
        header = "*IRR*",
        latex = "$IRR$",
        abbreviation = "incidence rate ratio"
      ))
    }
    if (grepl("binomial", family)) {
      return(c(header = "*RR*", latex = "$RR$", abbreviation = "risk ratio"))
    }
  }
  c(
    header = the$columns$Exp_Coefficient@header,
    latex = the$columns$Exp_Coefficient@latex
  )
}

# Marking formatted labels ----

#' Mark the first (label) column as already formatted
#'
#' Row labels such as "Subject: *SD* (Constant)" or headings such as
#' "Zero-inflation model" are formatted when the table is made. Formatting them
#' again in apa_flextable() would drop their punctuation and indentation.
#' @keywords internal
#' @noRd
labels_formatted <- function(d) {
  attr(d, "no_format_columns") <- union(
    attr(d, "no_format_columns", exact = TRUE),
    colnames(d)[1]
  )
  d
}
