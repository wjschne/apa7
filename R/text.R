#' Statistics for running text
#'
#' Writes one result of an apa7 table as APA-style text (e.g.,
#' "*t*(26) = -4.15, *p* < .001"), to use in a sentence of a Quarto or
#' R Markdown document. The numbers are those of the table, with the same
#' rounding, so the text and the table agree.
#'
#' @param x a table made by [apa_parameters()], [apa_performance()], or
#'   [apa_performance_comparison()] from linear, generalized linear, mixed,
#'   and other regression models and meta-analyses (see Details for the
#'   functions), by [apa_performance()] from `lavaan` models, or by [apa_anova()], [apa_htest()], [apa_means()],
#'   [apa_contrasts()], [apa_slopes()], [apa_pairwise()], [apa_agreement()],
#'   [apa_chisq()], [apa_cor()], [apa_reliability()], or [apa_loadings()]
#' @param row the result to report: the name of a variable, model term, or
#'   comparison, either as in the model (e.g., `"wt"`, `"cyl6"`, or
#'   `"wt:cyl6"`) or as shown in the table (e.g., `"Weight"` or `"4 - 6"`).
#'   Not needed when the table has only one result. When the same label
#'   appears under several headings, give the heading first (e.g.,
#'   `c("mpg", "4 - 6")`). For [apa_performance_comparison()], the name of a
#'   model, which is tested against the one before it (e.g., `"Model 2"`). For
#'   [apa_cor()], the names of two variables (e.g., `c("mpg", "wt")`), in
#'   either order. For tables of several models or several kinds of tests, see
#'   Details.
#' @param statistics names of the statistics to include, in order (e.g.,
#'   `c("t", "p")`). If `NULL` (default), the usual ones for the kind of table
#'   (see Details).
#' @details
#' The default statistics are:
#'
#' | Table | Statistics |
#' |---|---|
#' | `apa_parameters()` | `"Coefficient"`, `"CI"`, `"t"` or `"z"` (or `"Chi2"`), `"p"` |
#' | `apa_parameters()` with ratios (e.g., odds ratios) | `"Exp_Coefficient"`, `"Exp_CI"`, `"z"`, `"p"` (`"Coefficient"` and `"CI"` for the constant) |
#' | `apa_performance()` | `"R2"` (or its counterpart, e.g., `"R1"` or `"R2_adjusted"`), `"F"` or `"Chi2"`, `"p"` |
#' | `apa_performance_comparison()` | `"deltaR2"`, `"F"` or `"Chi2"`, `"p"` (`"R2"` for the first model) |
#' | Bayesian models | `"Median"`, `"CI"`, `"pd"` (coefficients); `"R2"` (fit); `"ELPD_diff"`, `"ELPD_diff_SE"` (comparisons) |
#' | `apa_cor()` | the correlation (`"r"`, `"rho"`, or `"tau"`), `"p"`, `"CI"` |
#' | `apa_anova()` | `"F"` (or `"Chi2"`), `"p"`, `"Effect_Size"`, `"CI"` |
#' | `apa_htest()` | the test statistic (e.g., `"t"`, `"Chi2"`, `"W"`), `"p"`, `"Effect_Size"`, `"CI"` |
#' | `apa_chisq()` | `"Chi2"`, `"p"`, `"Effect_Size"` |
#' | `apa_htest(test = "cor")` | the correlation (e.g., `"r"`), `"p"`, `"CI"` |
#' | `apa_means()` | `"Estimate"`, `"CI"` |
#' | `apa_performance()` of `lavaan` models | the statistics in the table (e.g., `"Chi2"`, `"p_Chi2"`, `"CFI"`) |
#' | `apa_reliability()` | `"alpha"`, `"CI"` |
#' | `apa_loadings()` | `"Std_Loading"` |
#' | `apa_contrasts()`, `apa_slopes()`, `apa_pairwise()` | `"Estimate"`, `"CI"`, `"t"` or `"z"` (or `"W"` or `"V"`), `"p"`, `"Effect_Size"`, `"Effect_Size_CI"` |
#'
#' Statistics that the table's results do not have are left out. Others can
#' be requested by the names used in [column_formats()] (e.g., `"SE"`,
#' `"Std_Coefficient"`, or `"Exp_Coefficient"` for odds ratios), even when
#' the table does not show them. An error lists the statistics available.
#' Standardized coefficients (and `"Std_Coefficient_CI"`), exponentiated coefficients, and the intervals of
#' ANOVA effect sizes are available only when the table was made with them.
#' Intervals of exponentiated coefficients (`"Exp_CI"`) are available whenever
#' the table shows the coefficients.
#'
#' An interval that does not follow its own estimate says what it is for. For
#' example, `"CI"` after `"Std_Coefficient"` is "95% CI for *B*", because the
#' interval is that of the unstandardized coefficient.
#'
#' Degrees of freedom are part of the test statistic (e.g., *F*(2, 26)), and
#' the statistic of a chi-squared test of a contingency table includes the
#' sample size (e.g., \eqn{\chi^2}{chi-squared}(2, *N* = 32)).
#'
#' Regression models are supported if they are fit with `lm()`, `glm()`, or
#' `MASS::glm.nb()`; `lme4::lmer()`, `lme4::glmer()`, `glmmTMB::glmmTMB()`, or
#' `nlme::lme()`; `MASS::polr()` or `ordinal::clm()`; `nnet::multinom()`;
#' `survival::coxph()`, `survival::clogit()`, or `survival::survreg()`;
#' `MASS::rlm()`, `robustbase::lmrob()`, `robustbase::glmrob()`, or
#' `estimatr::lm_robust()`; `survey::svyglm()`, `survey::svyolr()`, or
#' `survey::svycoxph()`; `geepack::geeglm()` or `gee::gee()`; `plm::plm()`,
#' fixest (e.g., `fixest::feols()`), or `ivreg::ivreg()`; `pscl::zeroinfl()` or
#' `pscl::hurdle()`; `logistf::logistf()`; `robustlmm::rlmer()`; WeightIt (e.g.,
#' `WeightIt::glm_weightit()`); mice (with `lm()`,
#' `glm()`, `lme4::lmer()`, or `lme4::glmer()` analyses); `mgcv::gam()` or
#' `mgcv::bam()`; `quantreg::rq()`; `betareg::betareg()`; `nlme::gls()`;
#' `ordinal::clmm()` or `coxme::coxme()`; `AER::tobit()`, `censReg::censReg()`,
#' or `VGAM::vglm()` with the `VGAM::tobit()` family; `lm()` with several
#' outcomes; `metafor::rma()` or `metafor::rma.mv()`; rstanarm or brms; or the
#' rms package.
#'
#' With `apa_performance()` of models without random effects, the test is that of the whole model against a model
#' with only a constant: the overall *F* test of linear models (and of GLMs with
#' an estimated dispersion), or the likelihood ratio \eqn{\chi^2}{chi-squared} test of GLMs
#' with a fixed dispersion (e.g., logistic regression) and of ordinal,
#' multinomial, survival, zero-inflated, hurdle, beta, and Tobit models, and of
#' `gls()` models (refit by maximum likelihood). Pooled models after multiple
#' imputation and quantile regressions have a Wald *F* test, and additive models
#' have no test. `robustbase::lmrob()`
#' and `estimatr::lm_robust()` models have a robust Wald test, survey-weighted
#' models a design-based Wald test, and generalized estimating equations a Wald
#' test. Panel and fixed-effects models have a Wald test against a model with
#' only the fixed effects, if there are any, and the within *R*^2^ after
#' *R*^2^. These tests use the model's own standard errors, but in
#' lists of models given `vcov`, they use those of `vcov`. `MASS::rlm()` models have neither a test nor *R*^2^, so their text
#' is the robust residual standard deviation (`"Sigma_robust"`). The table does
#' not show the test.
#'
#' The [apa_performance()] table of an instrumental-variable model tests its
#' instruments, so its text does, too. Tests are named `"Weak_instruments"`,
#' `"Wu_Hausman"`, and `"Sargan"`, or as in the table. With several
#' instrumented predictors, add the predictor (e.g.,
#' `c("Weak_instruments", "educ")`). In lists of these models, the name of a
#' model gives its Wald test, without *R*^2^, which is not valid for them.
#'
#' A coefficient of a zero-inflated or hurdle model is named by its part and its
#' variable, with the part as in pscl or in the table (e.g.,
#' `c("zero", "ment")` or `c("Zero-inflation model", "Ment")`). The working
#' correlation of generalized estimating equations is not available, because it
#' is not a coefficient.
#'
#' The smooth terms of additive models are named as in mgcv or in the table
#' (e.g., `"s(wt)"`), and their text has the effective degrees of freedom
#' (`"edf"`), *F* or \eqn{\chi^2}{chi-squared}, and *p*. The *F* has no degrees
#' of freedom in parentheses, because the reference degrees of freedom that mgcv
#' uses are not in the table.
#'
#' A coefficient of a model with several quantiles, several outcomes, or a
#' precision part, or of a first-stage table, is named by that part and its
#' variable (e.g., `c(".25", "wt")`, `c("mpg", "wt")`, or
#' `c("precision", "wt")`). So is a row of the [apa_performance()] table of the
#' first two (e.g., `".25"` or `"mpg"`).
#'
#' In tables of meta-analyses, `"Pooled estimate"` is the pooled effect, and a
#' study is named by its label. [apa_performance()] gives the omnibus test of the
#' moderators and *R*^2^ (`"QM"`, or `"F"` with Knapp-Hartung tests, and `"R2"`),
#' or, without moderators, the test of heterogeneity and \eqn{I^2}{I^2}
#' (`"QE"` and `"I2"`).
#'
#' A coefficient of a multinomial model is named by its outcome category and its
#' variable, with the category alone or as in the table (e.g., `c("4", "wt")` or
#' `c("4 vs. 3", "wt")`). In a list of models, the model comes first (e.g.,
#' `c("Model 2", "4", "wt")`). Odds, hazard, and time ratios are
#' `"Exp_Coefficient"`. The thresholds of ordinal models have no tests.
#'
#' In an [apa_parameters()] table of a list of models, a coefficient is named
#' by its model and its variable (e.g., `c("Model 2", "wt")`), or by its
#' variable alone if only one model has it. The name of a model alone (e.g.,
#' `"Model 2"`) gives its fit, with the statistics of
#' `apa_performance_comparison()`: the change from the model before it, or, for
#' the first model, *R*^2^ and the test against a model with only a constant.
#' A name that is both a model's and a variable's is taken as the model's. In
#' an [apa_performance()] table of a list of models, the name of a model gives
#' the test of that whole model, not its change. The fit of models of different
#' kinds in one list (e.g., a Cox model and a parametric survival model) is not
#' available.
#'
#' Bayesian models (`rstanarm` and `brms`) have no tests or *p*-values, so the
#' text of a coefficient is its posterior median, its credible interval, and
#' its probability of direction. The random effects have credible intervals
#' too. In [apa_performance_comparison()] tables, the text of a model is its
#' difference in ELPD from the best model, with the standard error of the
#' difference. In lists of models, the name of a model gives its Bayesian
#' *R*^2^, unless `performance_parameters` include `"ELPD_diff"`.
#'
#' For mixed models (and `gls()` models), the results are the fixed effects, with the degrees of
#' freedom of the table (e.g., Kenward-Roger). When a `glmmTMB` model has several parts, a variable in
#' more than one is named after its part, as in the table or in glmmTMB (e.g.,
#' `c("Zero-inflation model", "mined")` or `c("zero_inflated", "minedno")`), and
#' in a list of models, after the model and the part. The fit of a mixed model
#' is its marginal and conditional *R*^2^ (`"R2_marginal"` and
#' `"R2_conditional"`), without a test. In lists of mixed models, the change in
#' fit has a likelihood ratio test, and the changes in *R*^2^ if the table shows
#' them.
#'
#' Random effects have no tests, so their text is the value in the table: a
#' standard deviation (`"SD"`) or a correlation (`"r"`), or, with
#' `random_scale = "variance"`, a variance (`"Var"`) or a covariance (`"Cov"`).
#' They are named by their cluster and term (e.g., `c("Subject", "Days")`,
#' `c("Subject", "(Intercept)")`, or, for a correlation,
#' `c("Subject", "(Intercept)~Days")`), because the name of a term alone is its
#' fixed effect. The cluster alone is enough if it has one random effect, and
#' `"Residual"` is the residual. The part of a `glmmTMB` model, if needed, comes
#' before the cluster, and the name of a model in a list comes first (e.g.,
#' `c("Model 2", "Subject", "Days")`). The residual correlations and variance
#' functions of `nlme::lme()` models are not available.
#'
#' In an [apa_htest()] table of several kinds of tests, a variable with more
#' than one test is named after its test, either as in the `test` argument
#' (e.g., `c("chisq", "cyl")`) or as shown in the table.
#'
#' In [apa_agreement()] tables, a rated variable is named as in `ratings` or in
#' the table. Its results are \eqn{\kappa}{kappa} (`"kappa"`) or the ICC
#' (`"ICC"`) and `"CI"`, and `"Agreement"` is the percentage of agreement.
#'
#' In [apa_reliability()] tables, the results are those of the scales, not of
#' the items. A scale is named as in `scales` or in the table, and it also has
#' `"M"`, `"SD"`, `"k"` (the number of items), `"omega"`, and `"mean_r"` (the
#' mean inter-item correlation).
#'
#' In [apa_loadings()] tables, a loading is named by its factor and its item
#' (e.g., `c("MR1", "A2")`), in either order. The item alone is enough if it
#' loads on one factor in a confirmatory model. In multiple-group models, the
#' group comes first (e.g., `c("Pasteur", "visual", "x1")`). Loadings that the
#' table leaves blank because they are small are available, too.
#'
#' The values are stored when the table is made. Filtering rows or removing
#' columns does not change them, and neither do edits of the table's cells.
#' Tables of other models and tables with added rows are not supported and give
#' an error.
#' @returns a character string of markdown. In PDF documents, Greek letters are
#'   written as math symbols, because the default font of LaTeX lacks them.
#' @export
#' @examples
#' fit <- lm(mpg ~ wt * factor(cyl), data = mtcars)
#' tbl <- apa_parameters(fit)
#' apa_text(tbl, "wt")
#' apa_text(tbl, "wt", statistics = c("Std_Coefficient", "p"))
#'
#' # In the text of a Quarto or R Markdown document:
#' # Heavier cars had lower mileage, `r apa_text(tbl, "wt")`.
#'
#' apa_anova(fit) |>
#'   apa_text("wt")
#'
#' # A table with one result does not need a row
#' apa_htest(mtcars, mpg ~ am) |>
#'   apa_text()
#'
#' apa_pairwise(mtcars, mpg ~ cyl) |>
#'   apa_text("4 - 6")
#'
#' # Model fit, and its change from the previous model
#' apa_text(apa_performance(fit))
#' apa_performance_comparison(lm(mpg ~ wt, data = mtcars), fit) |>
#'   apa_text()
#'
#' # A coefficient and the change in fit, from a table of several models
#' steps <- list(lm(mpg ~ wt, data = mtcars), lm(mpg ~ wt + hp, data = mtcars))
#' tbl_steps <- apa_parameters(steps)
#' apa_text(tbl_steps, c("Model 2", "wt"))
#' apa_text(tbl_steps, "Model 2")
#'
#' # An outcome category and a variable, from a multinomial model
#' nnet::multinom(gear ~ wt, data = mtcars, trace = FALSE) |>
#'   apa_parameters() |>
#'   apa_text(c("4", "wt"), statistics = c("Exp_Coefficient", "z", "p"))
#'
#' # A smooth term of an additive model
#' mgcv::gam(mpg ~ s(wt) + hp, data = mtcars) |>
#'   apa_parameters() |>
#'   apa_text("s(wt)")
#'
#' # A random effect, named by its cluster and term
#' \donttest{
#' if (requireNamespace("lme4", quietly = TRUE) &&
#'     requireNamespace("pbkrtest", quietly = TRUE)) {
#'   lme4::lmer(Reaction ~ Days + (Days | Subject), data = lme4::sleepstudy) |>
#'     apa_parameters() |>
#'     apa_text(c("Subject", "Days"))
#' }
#' }
#'
#' # The reliability of a scale
#' apa_reliability(psych::bfi, scales = list(Neuroticism = N1:N5)) |>
#'   apa_text("Neuroticism")
#'
#' # The correlation of two variables
#' apa_cor(mtcars[, c("mpg", "wt", "hp")]) |>
#'   apa_text(c("mpg", "wt"))
apa_text <- function(x, row = NULL, statistics = NULL) {
  text <- if (inherits(x, "apa7_tbl")) attr(x, "apa7_text", exact = TRUE)
  if (is.null(text)) {
    cli::cli_abort(c(
      "{.arg x} is not a table that {.fn apa_text} supports.",
      i = "Use a table made by {.fn apa_parameters}, {.fn apa_performance}, or {.fn apa_performance_comparison} (from one of the regression models listed in {.code ?apa_text}), {.fn apa_anova}, {.fn apa_htest}, {.fn apa_means}, {.fn apa_contrasts}, {.fn apa_slopes}, {.fn apa_pairwise}, {.fn apa_agreement}, {.fn apa_chisq}, {.fn apa_cor}, {.fn apa_reliability}, or {.fn apa_loadings}."
    ))
  }
  if (nrow(x) > text$n_rows) {
    cli::cli_abort(c(
      "{.arg x} has more rows than when it was made, so its results cannot be told apart.",
      i = "Use {.fn apa_text} with each table before combining them."
    ))
  }
  if (!is.null(statistics) && (!is.character(statistics) || length(statistics) == 0 || anyNA(statistics))) {
    cli::cli_abort("{.arg statistics} must be {.code NULL} or a character vector of names.")
  }
  if (!is.null(text$headings)) {
    found <- text_in_parts(text, row)
    text <- found$text
    i <- found$i
  } else {
    random <- text_random(text, row)
    if (!is.null(random)) {
      text <- random$text
      i <- random$i
    } else {
      i <- if (is.null(text$pairs)) text_row(text, row) else text_pair(text, row)
    }
  }
  out <- text_statistics(text, i, statistics)
  if (knitr::is_latex_output()) text_greek_math(out) else out
}

# Values stored in tables ----

#' The values that `apa_text()` reads, already formatted
#'
#' Values are formatted by the table's column formats and stored as text, so
#' that they match the table and later changes of the settings do not matter.
#' @param d unformatted table (see `format_apa_parameters()`)
#' @param column_formats formats of the table's columns
#' @param text list with `kind` (`"coefficients"`, `"anova"`, `"htest"`,
#'   `"correlation"`, `"estimates"`, or `"agreement"`) and, optionally, `effect_size` (the
#'   column of the effect size), `df_error` (error degrees of freedom that
#'   are not in a column), `names` (original names of the rows), `heading`
#'   (the heading above each row), `heading_names` (their original names),
#'   `default` (the statistics reported unless others are asked for), and
#'   `interval` (`"CrI"` for credible intervals)
#' @param labels row labels as shown
#' @param formatted the table's columns that are already formatted, named as
#'   in `d`, so that only the others are formatted here
#' @keywords internal
#' @noRd
text_record <- function(d, column_formats, text, labels, formatted = NULL) {
  # Intervals of ratios are those of the coefficients, exponentiated
  if (is.null(d[["Exp_CI_low"]]) && !is.null(d[["CI_low"]]) && is.numeric(d[["Exp_Coefficient"]])) {
    estimate <- d[["Coefficient"]] %||% d[["Median"]]
    is_ratio <- !is.null(estimate) & !is.na(d$Exp_Coefficient)
    is_ratio[is_ratio] <- abs(log(d$Exp_Coefficient[is_ratio]) - estimate[is_ratio]) < 1e-6
    # (Models without predictors have no ratios)
    if (any(is_ratio, na.rm = TRUE)) {
      d$Exp_CI_low <- ifelse(is_ratio, exp(d$CI_low), NA_real_)
      d$Exp_CI_high <- ifelse(is_ratio, exp(d$CI_high), NA_real_)
    }
  }
  shown <- setdiff(
    colnames(d),
    c("Parameter", "CI", "CI_low", "CI_high", "Exp_CI", "Exp_CI_low", "Exp_CI_high", "Std_Coefficient_CI", "df", "df_error", "n", "N")
  )
  shown <- shown[vapply(shown, \(v) is.numeric(d[[v]]) && !is.null(column_formats[[v]]), logical(1))]
  # Descriptive statistics of groups are not part of the results
  shown <- shown[!grepl("^(M|SD|Mdn|Mt)_[0-9]+$", shown)]
  values <- lapply(stats::setNames(shown, shown), \(v) {
    value <- formatted[[v]] %||% column_formats[[v]]@formatter(d[[v]])
    text_clean(value, missing = is.na(d[[v]]))
  })
  headers <- vapply(shown, \(v) column_formats[[v]]@header, character(1))

  # (`[[`, because `$` warns when a tibble has no such column)
  level <- if (is.numeric(d[["CI"]])) stats::na.omit(d[["CI"]])[1] else NA
  level <- if (is.na(level)) 0.95 else level
  for (ci in c("CI", "Exp_CI", "Std_Coefficient_CI")) {
    low <- d[[paste0(ci, "_low")]]
    high <- d[[paste0(ci, "_high")]]
    if (!is.null(low) && !is.null(high) && !is.null(column_formats[[ci]])) {
      values[[ci]] <- text_clean(
        formatted[[ci]] %||% column_formats[[ci]]@formatter(low, high),
        missing = is.na(low) | is.na(high)
      )
      headers[[ci]] <- text_ci_header(level, text$interval %||% "CI")
    }
  }

  # Words (e.g., "Difference") are in lowercase in a sentence
  if ("Estimate" %in% shown && grepl("^[A-Z][a-z]", headers[["Estimate"]])) {
    headers[["Estimate"]] <- tolower(headers[["Estimate"]])
  }

  term_names <- text$names %||% names(d$Parameter)
  list(
    kind = text$kind,
    # Statistics reported unless others are asked for, if not those of `kind`
    default = text$default,
    values = values,
    headers = headers,
    effect_size = text$effect_size %||% intersect(anova_es_columns, shown)[1],
    df = text_df(d[["df"]]),
    df_error = text_df(text$df_error %||% d[["df_error"]]),
    n = if (text$kind == "htest") text_df(d[["N"]]),
    parameters = unname(as.character(d$Parameter)),
    names = unname(term_names),
    labels = text_clean(labels),
    heading = text$heading,
    heading_names = text$heading_names,
    n_rows = nrow(d)
  )
}

#' Values of the fixed effects of a mixed model
#'
#' The table also has headings and random effects, which have no tests, so the
#' record is made from the fixed effects alone.
#' @param d fixed effects, before the other rows are added
#' @param names original names of the coefficients
#' @param headings for models with several parts, the headings of the parts,
#'   named by the values of the `Component` column
#' @keywords internal
#' @noRd
fixed_effects_text <- function(d, names, column_formats, headings = NULL) {
  text <- list(kind = "coefficients", names = names)
  if (length(unique(d[["Component"]])) > 1 && !is.null(headings)) {
    text$heading <- unname(headings[d$Component])
    text$heading_names <- d$Component
  }
  text_record(d, column_formats %||% the$column_formats, text, labels = d$Parameter)
}

#' Values of the random effects of a mixed model
#'
#' They have an estimate but no test. They are kept in their own record (in
#' `random`), named by cluster and term, so that a name alone is that of a
#' fixed effect.
#' @param values formatted values
#' @param is_cor whether each is a correlation (or covariance)
#' @param symbols symbols of the values (see `random_effect_symbols()`)
#' @param cluster,group clusters as shown and as in the model (`cluster` is
#'   `NA` for the residual)
#' @param term,name terms as shown and as in the model
#' @keywords internal
#' @noRd
random_effects_text <- function(values, is_cor, symbols, cluster, group, term, name) {
  statistics <- gsub("*", "", symbols, fixed = TRUE)
  values <- text_clean(values, missing = is.na(values) | grepl("NA|NaN", values))
  list(
    kind = "random",
    values = stats::setNames(
      list(replace(values, is_cor, NA_character_), replace(values, !is_cor, NA_character_)),
      statistics
    ),
    headers = stats::setNames(symbols, statistics),
    default = unname(statistics),
    # (Labels are "Residual *SD*" when there are no headings)
    parameters = ifelse(is.na(cluster), "Residual", unname(term)),
    names = name,
    heading = cluster,
    heading_names = ifelse(is.na(cluster), NA, group),
    labels = ifelse(is.na(cluster), unname(term), paste0(cluster, ": ", term))
  )
}

#' Random effects of a model in parts (glmmTMB)
#' @param records list of records from `random_effects_text()`
#' @param component,headings names of the parts, in glmmTMB and as shown
#' @keywords internal
#' @noRd
random_parts_text <- function(records, component, headings) {
  if (length(records) < 2) {
    return(records[[1]])
  }
  out <- records[[1]]
  n <- lengths(lapply(records, \(r) r$labels))
  join <- function(name) unlist(lapply(records, \(r) r[[name]]))
  for (name in c("parameters", "names", "heading", "heading_names", "labels")) {
    out[[name]] <- join(name)
  }
  out$values <- lapply(
    stats::setNames(out$default, out$default),
    \(v) unlist(lapply(records, \(r) r$values[[v]]))
  )
  out$component <- rep(component, n)
  out$component_heading <- unname(headings[out$component])
  out$labels <- paste0(out$component_heading, ": ", out$labels)
  out
}

#' Values of the coefficients of a table in parts, each with a heading (e.g.,
#' the outcomes of a multivariate model)
#' @param d coefficients of all the parts, with formatted names in
#'   `Parameter`, original ones in `raw`, and the number of the part in `part`
#' @param headings,heading_names names of the parts, as shown and as in the
#'   model
#' @keywords internal
#' @noRd
parts_text <- function(d, column_formats, headings, heading_names) {
  text_record(
    d[setdiff(colnames(d), c("raw", "part"))],
    column_formats %||% the$column_formats,
    list(
      kind = "coefficients",
      names = d$raw,
      heading = unname(headings[d$part]),
      heading_names = heading_names[d$part]
    ),
    labels = d$Parameter
  )
}

#' Values of a fit table with a row for each outcome or quantile
#' @keywords internal
#' @noRd
fit_rows_text <- function(d, column_formats, labels, names = labels) {
  d <- tibble::as_tibble(d)
  d$Parameter <- labels
  text_record(d, column_formats, list(kind = "fit", names = names), labels = labels)
}

#' Values of a fit table of one model whose cells are formatted one by one
#' @param values,headers named character vectors
#' @param default statistics reported by default
#' @keywords internal
#' @noRd
fit_values_text <- function(values, headers, default, df = NULL, df_error = NULL) {
  values <- values[!is.na(values)]
  list(
    kind = "fit",
    values = lapply(values, text_clean),
    headers = headers[names(values)],
    effect_size = NA_character_,
    df = if (!is.null(df)) text_df(df),
    df_error = if (!is.null(df_error)) text_df(df_error),
    parameters = "Model",
    names = "Model",
    labels = "Model",
    default = default
  )
}

#' Store a record in a finished table, with the number of its rows
#' @keywords internal
#' @noRd
set_text <- function(tbl, text) {
  text$n_rows <- nrow(tbl)
  attr(tbl, "apa7_text") <- text
  tbl
}

#' Add the effect size columns that some tables get after they are formatted
#' @param values,intervals formatted columns of the table
#' @param ci confidence level
#' @param header header of the effect size
#' @param name column format name of the effect size
#' @keywords internal
#' @noRd
text_effect_size <- function(text, values, intervals, ci, header, name) {
  text$values[[name]] <- text_clean(values)
  text$headers[[name]] <- header
  text$values$Effect_Size_CI <- text_clean(intervals)
  text$headers[["Effect_Size_CI"]] <- text_ci_header(ci)
  text$effect_size <- name
  text
}

#' @keywords internal
#' @noRd
text_ci_header <- function(ci, interval = "CI") paste0(round(ci * 100, 2), "% ", interval)

#' Formatted values without the spaces that align them, and NA for blanks
#' @keywords internal
#' @noRd
text_clean <- function(x, missing = FALSE) {
  x <- gsub("[\u2000-\u200B\u202F\u205F\u2060]", "", as.character(x))
  x <- trimws(x)
  x[missing | is.na(x) | x %in% c("", "[]")] <- NA_character_
  x
}

#' Degrees of freedom and sample sizes: whole numbers without decimals
#' @keywords internal
#' @noRd
text_df <- function(x) {
  if (is.null(x)) {
    return(NULL)
  }
  # Each value by itself, because decimals depend on the others in a column
  values <- unique(x)
  formatted <- vapply(
    values,
    \(v) text_clean(align_chr(v, accuracy = the$accuracy, drop0trailing = TRUE), missing = is.na(v)),
    character(1)
  )
  formatted[match(x, values)]
}

#' Values of a fit table of one model, with the test of the whole model
#'
#' The test (e.g., *F* for linear models, or the likelihood ratio *&chi;*^2^ of
#' GLMs with a fixed dispersion) is not a column of the table, but is reported
#' with *R*^2^ in text. It is the test of the first model in a list of models
#' (`null_test()`), of the kind that lists of such models have (TAB-7).
#' @param d fit statistics
#' @param test test of the whole model, as from `null_test()`, if it is known
#' @keywords internal
#' @noRd
fit_text <- function(fit, d, column_formats, test = NULL) {
  # Bayesian models have no test
  if (inherits(fit, c("stanreg", "brmsfit"))) {
    d <- tibble::add_column(d, Parameter = "Model", .before = 1)
    return(text_record(d, column_formats, list(kind = "fit", default = "R2"), labels = d$Parameter))
  }
  # Tables of generalized least squares models have no R2 by default
  if (inherits(fit, "gls")) {
    d <- dplyr::select(d, -dplyr::matches("^R2"))
  }
  pr2 <- use_pseudo_r2(d, column_formats)
  d <- tibble::add_column(pr2$data, Parameter = "Model", .before = 1)
  # The test of a mixed model needs a refit null model, so only the rows of
  # lists of models have it (see list_fit_text())
  if (has_random_effects(fit)) {
    return(text_record(d, pr2$column_formats, list(kind = "fit"), labels = d$Parameter))
  }
  kind <- list_row_defaults(list(fit))$test
  test <- test %||% if (!is.null(kind)) null_test(fit, kind)
  statistic <- if (is_f_test(kind)) "F" else "Chi2"
  # A model with only a constant has no test
  if (!is.null(test) && isTRUE(test$df1 > 0)) {
    d[[statistic]] <- test$statistic
    d$df <- test$df1
    d$df_error <- test$df2
    d$p <- test$p
  }
  text_record(d, pr2$column_formats, list(kind = "fit"), labels = d$Parameter)
}

#' Store the values of a fit table, if its text was checked
#' @keywords internal
#' @noRd
add_fit_text <- function(tbl, fit, d, column_formats) {
  if (has_fit_text(fit) || has_random_effects(fit)) {
    attr(tbl, "apa7_text") <- fit_text(fit, d, column_formats)
  }
  tbl
}

#' Values of a comparison of nested models
#' @param d fit statistics and tests of the models, before they are formatted
#' @keywords internal
#' @noRd
comparison_text <- function(d, column_formats, labels) {
  tested <- "df_diff" %in% colnames(d)
  if (tested) {
    if ("F" %in% colnames(d)) {
      d$df_error <- ifelse(is.na(d$df_diff), NA, d$df)
    }
    d$df <- abs(d$df_diff)
    d$df_diff <- NULL
  }
  # The table shows the first model's R2 as its change
  for (change in intersect(c("deltaR2", "deltaR2_conditional"), colnames(d))) {
    d[[change]][1] <- NA
  }
  if (length(labels) != nrow(d)) {
    labels <- paste("Model", seq_len(nrow(d)))
  }
  d$Parameter <- labels
  out <- text_record(d, column_formats, list(kind = "comparison"), labels = labels)
  # Bayesian models are compared by their differences in ELPD, without tests
  if ("ELPD" %in% names(out$values)) {
    out$default <- if ("ELPD_diff" %in% names(out$values)) {
      c("ELPD_diff", "ELPD_diff_SE")
    } else {
      intersect(c("R2", "ELPD"), names(out$values))[1]
    }
    # (It follows the difference)
    if ("ELPD_diff_SE" %in% names(out$values)) out$headers[["ELPD_diff_SE"]] <- "*SE*"
  }
  out
}

#' Values of a table with parts: several models, or several kinds of tests
#'
#' Each part keeps its own record, because the parts can differ in their
#' statistics and headers.
#' @param headings names of the parts, as shown
#' @param parts records of the parts (or NULL, when only fit is reported)
#' @param n_rows rows of the table
#' @param names other names of the parts (e.g., `"chisq"`)
#' @param fit for models, a list of `text` (a record) and `i` (its row), which
#'   is reported when only the model is named
#' @returns the record, or NULL when a part has none
#' @keywords internal
#' @noRd
text_parts <- function(headings, parts, n_rows, names = NULL, fit = NULL) {
  if (any(vapply(parts, is.null, logical(1)))) {
    return(NULL)
  }
  list(
    headings = unname(as.character(headings)),
    heading_names = names,
    parts = unname(parts),
    fit = fit,
    n_rows = n_rows
  )
}

#' Fit of each model in a list: the first model's test against a model with
#' only a constant, and then the changes, as in the rows of the table (TAB-7)
#' @param comparison table of `apa_performance_comparison()`
#' @param tests tests in the rows of the table (from `change_tests()`), if any
#' @keywords internal
#' @noRd
list_fit_text <- function(models, comparison, column_formats, tests = NULL, test = NULL) {
  # Models of different outcomes or samples have the fit of their own tables
  # (which takes long to compute again for Bayesian models)
  bayes <- purrr::map_lgl(models, inherits, c("stanreg", "brmsfit"))
  if (!are_comparable(models) && test_kinds(models) == 1 && !any(bayes)) {
    own <- lapply(seq_along(models), \(i) {
      table <- tryCatch(
        suppressWarnings(suppressMessages(apa_performance(models[[i]], column_formats = column_formats))),
        error = \(e) NULL
      )
      text <- attr(table, "apa7_text", exact = TRUE)
      if (identical(text$kind, "fit")) list(text = text, i = 1L)
    })
    # (The models are found by their places in the list)
    return(if (all(lengths(own) > 0)) own)
  }
  if (!are_mixed_models(models) && !have_comparison_text(models)) {
    return(NULL)
  }
  changes <- attr(comparison, "apa7_text", exact = TRUE)
  if (length(models) > 1 && is.null(changes)) {
    return(NULL)
  }
  # Robust GLMs and pooled glm analyses have no fit statistics, and
  # multivariate models have those of each outcome. The rows of lists of GAMs
  # and meta-regressions have other statistics than the tables of one model.
  no_fit <- inherits(models[[1]], c("glmrob", "mlm", weightit_classes)) ||
    (inherits(models[[1]], "mira") && inherits(models[[1]]$analyses[[1]], "glm")) ||
    # (nor are there instruments to test in a model with only a constant)
    (inherits(models[[1]], "ivreg") && isTRUE(constant_only(models[[1]]))) ||
    # (and the fit of Bayesian models takes long to compute again)
    (inherits(models[[1]], c("gam", "rma", "stanreg", "brmsfit")) && !is.null(changes))
  first <- if (!no_fit) {
    # (The comparison already warned of fit that could not be pooled)
    withCallingHandlers(
      attr(apa_performance(models[[1]], column_formats = column_formats), "apa7_text", exact = TRUE),
      apa7_mixed_performance = function(w) rlang::cnd_muffle(w)
    )
  }
  # The table of an instrumental-variable model tests its instruments
  if (!identical(first$kind, "fit")) {
    first <- changes %||% text_record(
      tibble::tibble(Parameter = "Model"),
      column_formats %||% the$column_formats,
      list(kind = "fit"),
      labels = "Model"
    )
    first$kind <- "fit"
  }
  # As in the table, whose columns are formatted for all the models together
  for (v in grep("^(R2|Sigma_robust)", intersect(names(first$values), names(changes$values)), value = TRUE)) {
    first$values[[v]] <- changes$values[[v]][1]
  }
  # The tests are those of the table's rows, which may use other standard
  # errors than the comparison (e.g., those of `vcov`)
  if (!is.null(tests)) {
    shown <- list_tests_text(tests, test, column_formats)
    use_tests <- function(text) {
      text$values[names(shown$values)] <- shown$values
      text$headers[names(shown$headers)] <- shown$headers
      text[c("df", "df_error")] <- shown[c("df", "df_error")]
      text
    }
    # A first model with only a constant has no test
    if (isTRUE(tests$df1[1] > 0) && !is.na(tests$statistic[1])) {
      first <- use_tests(first)
    }
    if (!is.null(changes)) {
      changes <- use_tests(changes)
    }
  }
  c(
    list(list(text = first, i = 1L)),
    lapply(seq_along(models)[-1], \(i) list(text = changes, i = i))
  )
}

#' Values of the test rows of a list of models
#' @param tests tests from `change_tests()`
#' @param test kind of test (see `list_row_defaults()`)
#' @keywords internal
#' @noRd
list_tests_text <- function(tests, test, column_formats) {
  d <- tibble::tibble(
    Parameter = as.character(seq_len(nrow(tests))),
    statistic = tests$statistic,
    df = tests$df1,
    df_error = tests$df2,
    p = tests$p
  )
  names(d)[2] <- if (is_f_test(test)) "F" else "Chi2"
  text_record(d, column_formats %||% the$column_formats, list(kind = "comparison"), labels = d$Parameter)
}

#' Is x of a class whose fit statistics and tests `apa_text()` was checked for?
#'
#' Mixed models are checked with `is_mixed_model()`.
#' @keywords internal
#' @noRd
has_fit_text <- function(x) {
  class(x)[1] %in% c(
    "lm", "aov", "glm", "negbin",
    # Ordinal and multinomial
    "polr", "clm", "multinom",
    # Survival
    "coxph", "clogit", "coxph.penal", "survreg", "psm",
    # Robust
    "rlm", "lmrob", "glmrob", "lm_robust",
    # Survey-weighted
    "svyglm", "svyolr", "svycoxph",
    # Generalized estimating equations
    "geeglm", "gee",
    # Panel, fixed-effects, and instrumental-variable
    "plm", "fixest", "ivreg",
    # Zero-inflated and hurdle
    "zeroinfl", "hurdle",
    # Pooled after multiple imputation
    "mira",
    # Additive, quantile, beta, generalized least squares, and Tobit
    "gam", "bam", "rq", "betareg", "gls", "tobit", "censReg", "vglm",
    # Weighted for covariate balance
    "glm_weightit", "ordinal_weightit", "multinom_weightit", "coxph_weightit",
    # Firth logistic
    "logistf",
    # Multivariate, and meta-regressions
    "mlm", "rma.uni", "rma.mv",
    # Bayesian
    "stanreg", "brmsfit"
  )
}

#' Can `apa_text()` report the changes in fit of a list of models?
#' @keywords internal
#' @noRd
have_comparison_text <- function(models) {
  all(vapply(models, has_fit_text, logical(1))) && are_comparable(models)
}

#' Mixed models of one kind (linear and generalized linear ones count as one)
#' @keywords internal
#' @noRd
are_mixed_models <- function(models) {
  all(vapply(models, is_mixed_model, logical(1))) ||
    all(vapply(models, inherits, logical(1), "clmm")) ||
    all(vapply(models, inherits, logical(1), "rlmerMod")) ||
    all(vapply(models, inherits, logical(1), "coxme"))
}

#' Values of a correlation table, one per pair of variables
#' @param pairs from `correlation_parts()`
#' @param names,labels variables, as in the data and as shown
#' @keywords internal
#' @noRd
correlation_text <- function(pairs, names, labels, digits, column_formats) {
  if (is.null(column_formats[[pairs$estimate]])) {
    return(NULL)
  }
  d <- pairs$d
  estimate <- pairs$estimate
  d$Parameter <- paste(d$Parameter1, "and", d$Parameter2)
  d$CI <- pairs$ci %||% 0.95
  # Degrees of freedom that ignore the control variables are not reported
  if (pairs$uncorrected) {
    d$df_error <- NULL
  }
  # Rounded like the table's correlations
  bounded <- \(x, ...) {
    align_chr(x, accuracy = .1^digits, trim_leading_zeros = TRUE, format_integers = TRUE)
  }
  column_formats[[estimate]]@formatter <- bounded
  if (!is.null(column_formats$CI)) {
    column_formats$CI@formatter <- \(l, u, ...) ci_md(bounded(l), bounded(u), missing = is.na(l) | is.na(u))
  }
  text <- text_record(
    d[intersect(
      c("Parameter", estimate, "CI", "CI_low", "CI_high", "t", "z", "df_error", "p"),
      colnames(d)
    )],
    column_formats,
    list(kind = "correlation", effect_size = estimate),
    labels = d$Parameter
  )
  text$pairs <- cbind(match(d$Parameter1, names), match(d$Parameter2, names))
  # (For the note of two samples)
  text$n <- d$n_Obs
  text$variables <- list(names = names, labels = text_clean(labels))
  text$n_rows <- length(names)
  text
}

# Finding the row ----

#' Position of the result that `row` names
#' @keywords internal
#' @noRd
text_row <- function(text, row, call = rlang::caller_env()) {
  rows <- text_results(text)
  # A fit table has one model, and a comparison of two models has one test,
  # but the fit of the first model can be asked for by name
  if (text$kind == "comparison" && !is.null(row)) {
    rows <- seq_along(text$parameters)
  }
  # (Multivariate models and models of several quantiles have several rows)
  if (text$kind == "fit" && length(text$parameters) == 1) {
    if (is.null(row)) {
      return(1L)
    }
    cli::cli_abort("{.arg row} is not used, because the table has the fit of one model.", call = call)
  }
  describe <- function(i) {
    text_result_label(text, i)
  }
  if (is.null(row)) {
    if (length(rows) == 1) {
      return(rows)
    }
    if (length(rows) == 0) {
      cli::cli_abort("The table has no tests to report.", call = call)
    }
    cli::cli_abort(c(
      "{.arg row} is needed, because the table has {length(rows) + length(text$random$labels)} results.",
      i = "Choose one of {.val {c(describe(rows), text$random$labels)}}."
    ), call = call)
  }
  if (!is.character(row) || !(length(row) %in% 1:2) || anyNA(row)) {
    cli::cli_abort(
      "{.arg row} must be the name of one result, or a heading and a name (e.g., {.code c(\"mpg\", \"4 - 6\")}).",
      call = call
    )
  }
  candidates <- rows
  if (length(row) == 2) {
    if (is.null(text$heading) && !is.null(text$random)) {
      cli::cli_abort(c(
        "The table has no cluster {.val {row[1]}}.",
        i = "Name a fixed effect by itself, and a random effect after its cluster: {.val {text$random$labels}}."
      ), call = call)
    }
    if (is.null(text$heading)) {
      cli::cli_abort("{.arg row} must be one name, because the table has no headings.", call = call)
    }
    headings <- list(text$heading_names, text$heading, sub("^[^:]*: ", "", text$heading))
    candidates <- text_match(row[1], headings, rows)
    if (length(candidates) == 0 && identical(text$kind, "loadings")) {
      # An item and its factor can be in either order
      reversed <- text_match(row[2], headings, rows)
      if (length(reversed) > 0) {
        candidates <- reversed
        row <- rev(row)
      }
    }
    if (length(candidates) == 0) {
      cli::cli_abort(c(
        "The table has no heading {.val {row[1]}}.",
        i = "Its headings are {.val {unique(stats::na.omit(text$heading[rows]))}}."
      ), call = call)
    }
  }
  found <- text_match(row[length(row)], text[c("parameters", "names", "labels")], candidates)
  if (length(found) == 0) {
    cli::cli_abort(c(
      "The table has no result named {.val {row[length(row)]}}.",
      i = "Choose one of {.val {c(describe(candidates), if (length(row) == 1) text$random$labels)}}."
    ), call = call)
  }
  if (length(found) > 1) {
    cli::cli_abort(c(
      "{.val {row[length(row)]}} names {length(found)} results: {.val {describe(found)}}.",
      i = if (!is.null(text$heading)) "Give the heading first (e.g., {.code row = c(\"heading\", \"name\")})."
    ), call = call)
  }
  found
}

#' The random effect that `row` names, if it names one
#'
#' `row` is a cluster and a term (e.g., `c("Subject", "Days")`), after the part
#' of the model if there are several. One name is a fixed effect if there is
#' one, and otherwise a term, a cluster with one random effect, or the
#' residual.
#' @param model the model that `row` names, in a list of models
#' @returns list of `text` (the record of the random effects) and `i`, or `NULL`
#' @keywords internal
#' @noRd
text_random <- function(text, row, model = NULL, call = rlang::caller_env()) {
  random <- text$random
  if (is.null(random) || !is.character(row) || !(length(row) %in% 1:3) || anyNA(row)) {
    return(NULL)
  }
  terms <- random[c("parameters", "names", "labels")]
  clusters <- random[c("heading_names", "heading")]
  rows <- seq_along(random$labels)
  name <- row[length(row)]

  fixed <- text_results(text)
  if (length(row) == 2) {
    fixed <- text_match(row[1], text[c("heading_names", "heading")], fixed)
  }
  if (length(row) < 3 && length(text_match(name, text[c("parameters", "names", "labels")], fixed)) > 0) {
    return(NULL)
  }

  # The part of a model (glmmTMB) and one name
  part <- if (length(row) == 2 && length(text_match(row[1], clusters, rows)) == 0) {
    text_match(row[1], random[c("component", "component_heading")], rows)
  }
  if (length(row) == 1 || length(part) > 0) {
    rows <- if (length(part) > 0) part else rows
    found <- text_match(name, terms, rows)
    if (length(found) == 0) {
      found <- text_match(name, clusters, rows)
    }
  } else {
    if (length(row) == 3) {
      rows <- text_match(row[1], random[c("component", "component_heading")], rows)
    }
    rows <- text_match(row[length(row) - 1], clusters, rows)
    found <- text_match(name, terms, rows)
    if (length(rows) > 0 && length(found) == 0) {
      cli::cli_abort(c(
        "The table has no random effect of {.val {row[length(row) - 1]}} named {.val {name}}.",
        i = "Choose one of {.val {random$labels[rows]}}."
      ), call = call)
    }
  }
  if (length(found) == 0) {
    return(NULL)
  }
  if (length(found) > 1) {
    example <- c(
      model,
      random$component[found[1]],
      random$heading_names[found[1]],
      random$names[found[1]]
    )
    cli::cli_abort(c(
      "{.val {name}} names {length(found)} random effects: {.val {random$labels[found]}}.",
      i = "Give the {if (!is.null(random$component)) 'part of the model, the '}cluster{if (!is.null(random$component)) ','} and the term (e.g., {.code row = c({paste0('\"', example, '\"', collapse = ', ')})})."
    ), call = call)
  }
  if (all(vapply(random$values, \(v) is.na(v[found]), logical(1)))) {
    cli::cli_abort(
      "{.val {random$labels[found]}} has no estimate, because the model could not estimate it.",
      call = call
    )
  }
  list(text = random, i = found)
}

#' Rows that are results
#' @keywords internal
#' @noRd
text_results <- function(text) {
  # Rows without a test (e.g., the error row of an ANOVA) are not results
  if (text$kind %in% c("anova", "comparison")) {
    # Robust linear models (rlm) are compared without tests
    if (text$kind == "comparison" && !any(c("F", "Chi2") %in% names(text$values))) {
      # (nor are Bayesian models, whose best model has no difference)
      if (!is.null(text$values$ELPD_diff_SE)) {
        return(which(!is.na(text$values$ELPD_diff_SE)))
      }
      # (nor are additive models, whose first model has no change)
      change <- text$values$deltaR2
      return(if (is.null(change)) seq_along(text$parameters) else which(!is.na(change)))
    }
    return(which(!is.na((text$values$F %||% text$values$Chi2))))
  }
  default <- text_default(text)
  # Some tables have only statistics that are not reported by default
  if (length(default) == 0) {
    return(seq_along(text$parameters))
  }
  which(Reduce(`|`, lapply(text$values[default], \(v) !is.na(v))))
}

#' The part of a table (a model or a kind of test) and the row that `row` names
#' @returns list of `text` (the part's record) and `i` (the row in it)
#' @keywords internal
#' @noRd
text_in_parts <- function(text, row, call = rlang::caller_env()) {
  # Several lists of models: the list comes first, and then the model
  if (!is.null(text$parts[[1]]$headings)) {
    k <- if (is.character(row) && length(row) > 0) text_match(row[1], list(text$headings), seq_along(text$headings))
    if (length(k) != 1) {
      cli::cli_abort(c(
        "{.arg row} must name one of the lists of models first: {.val {text$headings}}.",
        i = "For example, {.code row = c(\"{text$headings[1]}\", \"{text$parts[[1]]$headings[1]}\", \"name\")}."
      ), call = call)
    }
    return(text_in_parts(text$parts[[k]], if (length(row) > 1) row[-1], call = call))
  }
  if (!is.null(text$parts[[1]]$pairs)) {
    return(text_pair_in_samples(text, row, call = call))
  }
  part_kind <- text$part_kind %||% if (is.null(text$heading_names)) "model" else "test"
  models <- !is.null(text$fit)
  if (!is.null(row) && (!is.character(row) || !(length(row) %in% 1:4) || anyNA(row))) {
    cli::cli_abort(
      "{.arg row} must be the name of one result, or a model or test and a name (e.g., {.code c(\"{text$headings[1]}\", \"name\")}).",
      call = call
    )
  }
  # Every result, one row each
  results <- dplyr::bind_rows(lapply(seq_along(text$parts), \(k) {
    i <- text_results(text$parts[[k]])
    tibble::tibble(part = rep(k, length(i)), i = i, label = text$parts[[k]]$labels[i])
  }))
  describe <- function(k, i) {
    paste0(text$headings[k], ": ", vapply(seq_along(k), \(j) {
      text_result_label(text$parts[[k[j]]], i[j])
    }, character(1)))
  }
  headings <- list(text$headings, text$heading_names)

  # A model by itself is its fit
  if (is.null(text$parts) || (models && length(row) == 1)) {
    if (length(row) > 1) {
      cli::cli_abort("{.arg row} must be the name of one model, because the table has only their fit.", call = call)
    }
    k <- if (is.null(row)) seq_along(text$headings) else text_match(row, headings, seq_along(text$headings))
    if (length(k) == 1) {
      return(text$fit[[k]])
    }
    if (length(k) > 1 && !is.null(row)) {
      cli::cli_abort("{.val {row}} names {length(k)} models. Give each model its own name.", call = call)
    }
    if (is.null(text$parts)) {
      cli::cli_abort(c(
        if (is.null(row)) {
          "{.arg row} is needed, because the table has {length(k)} models."
        } else {
          "The table has no model named {.val {row}}."
        },
        i = "Choose one of {.val {text$headings}}."
      ), call = call)
    }
  }
  if (is.null(row)) {
    if (nrow(results) == 1 && !models) {
      return(list(text = text$parts[[results$part]], i = results$i))
    }
    cli::cli_abort(c(
      "{.arg row} is needed, because the table has {nrow(results)} results.",
      i = "Choose one of {.val {describe(results$part, results$i)}}, with the {part_kind} first (e.g., {.code row = c(\"{text$headings[1]}\", \"{results$label[1]}\")})."
    ), call = call)
  }

  parts <- seq_along(text$parts)
  if (length(row) > 1) {
    parts <- text_match(row[1], headings, parts)
    if (length(parts) == 0) {
      cli::cli_abort(c(
        "The table has no {part_kind} named {.val {row[1]}}.",
        i = "Choose one of {.val {unique(text$headings)}}."
      ), call = call)
    }
  }
  # Random effects, after the model
  if (length(row) > 1 && length(parts) == 1) {
    random <- text_random(text$parts[[parts]], row[-1], model = row[1], call = call)
    if (!is.null(random)) {
      return(random)
    }
  }
  name <- row[length(row)]
  found <- lapply(parts, \(k) {
    part <- text$parts[[k]]
    rows <- text_results(part)
    if (length(row) == 4) {
      return(integer(0))
    }
    if (length(row) == 3) {
      rows <- text_match(row[2], list(part$heading_names, part$heading), rows)
    }
    text_match(name, part[c("parameters", "names", "labels")], rows)
  })
  part <- rep(parts, lengths(found))
  i <- unlist(found)
  if (length(i) == 0) {
    in_random <- vapply(text$parts, \(part) {
      length(text_match(name, part$random[c("parameters", "names", "labels", "heading_names", "heading")], seq_along(part$random$labels))) > 0
    }, logical(1))
    if (length(row) == 1 && any(in_random)) {
      cli::cli_abort(c(
        "{.val {name}} is a random effect, which needs the name of its model.",
        i = "Give the model first (e.g., {.code row = c(\"{text$headings[which(in_random)[1]]}\", \"{name}\")})."
      ), call = call)
    }
    choices <- results[results$part %in% parts, ]
    random <- unlist(lapply(parts, \(k) {
      labels <- text$parts[[k]]$random$labels
      if (!is.null(labels)) paste0(text$headings[k], ": ", labels)
    }))
    # The tables of models without fit statistics have no changes to report
    no_fit <- !models && is.null(text$heading_names) && length(row) == 1 && name %in% text$headings
    cli::cli_abort(c(
      if (no_fit) {
        "The table has no fit statistics of {.val {name}}."
      } else {
        "The table has no result named {.val {name}}."
      },
      i = "Choose one of {.val {c(describe(choices$part, choices$i), random)}}."
    ), call = call)
  }
  if (length(i) > 1) {
    cli::cli_abort(c(
      "{.val {name}} names {length(i)} results: {.val {describe(part, i)}}.",
      i = if (length(row) > 1 && !is.null(text$parts[[part[1]]]$heading)) {
        "Give the model, the heading, and the name (e.g., {.code row = c(\"{text$headings[part[1]]}\", \"{text$parts[[part[1]]]$heading[i[1]]}\", \"{name}\")})."
      } else {
        "Give the {part_kind} first (e.g., {.code row = c(\"{text$headings[part[1]]}\", \"{name}\")})."
      }
    ), call = call)
  }
  list(text = text$parts[[part]], i = i)
}

#' Position of the correlation of the two variables that `row` names
#' @keywords internal
#' @noRd
text_pair_in_samples <- function(text, row, call = rlang::caller_env()) {
  part <- if (is.character(row) && length(row) > 0) {
    text_match(row[1], list(text$headings), seq_along(text$parts))
  }
  if (length(part) != 1) {
    variables <- text$parts[[1]]$variables$labels
    cli::cli_abort(c(
      "For correlations of several samples, {.arg row} must be the name of a sample and the names of two variables (e.g., {.code c(\"{text$headings[1]}\", \"{variables[1]}\", \"{variables[2]}\")}).",
      i = "The samples are {.val {text$headings}}."
    ), call = call)
  }
  text <- text$parts[[part]]
  variables <- if (length(row) > 1) row[-1]
  list(text = text, i = text_pair(text, variables, call = call))
}

#' Row of the correlation of two variables
#' @keywords internal
#' @noRd
text_pair <- function(text, row, call = rlang::caller_env()) {
  if (is.null(row) && nrow(text$pairs) == 1) {
    return(1L)
  }
  if (!is.character(row) || length(row) != 2 || anyNA(row)) {
    cli::cli_abort(c(
      "For correlations, {.arg row} must be the names of two variables.",
      i = "The variables are {.val {text$variables$labels}}."
    ), call = call)
  }
  found <- vapply(
    row,
    \(name) {
      i <- text_match(name, text$variables, seq_along(text$variables$names))
      if (length(i) == 0) {
        cli::cli_abort(c(
          "The table has no variable named {.val {name}}.",
          i = "The variables are {.val {text$variables$labels}}."
        ), call = call)
      }
      if (length(i) > 1) {
        cli::cli_abort("{.val {name}} names {length(i)} variables. Use their original names.", call = call)
      }
      i
    },
    integer(1)
  )
  if (found[1] == found[2]) {
    cli::cli_abort("{.arg row} must name two different variables.", call = call)
  }
  i <- which(
    text$pairs[, 1] == found[1] & text$pairs[, 2] == found[2] |
      text$pairs[, 1] == found[2] & text$pairs[, 2] == found[1]
  )
  if (length(i) == 0) {
    # (Two sets of variables)
    cli::cli_abort("The table does not have the correlation of {.val {row[1]}} and {.val {row[2]}}, because they are in the same set of variables.", call = call)
  }
  i
}

#' Labels of results, after their headings (e.g., the part of a model)
#' @keywords internal
#' @noRd
text_result_label <- function(text, i) {
  heading <- text$heading[i]
  if (is.null(heading)) {
    return(text$labels[i])
  }
  ifelse(is.na(heading), text$labels[i], paste0(heading, ": ", text$labels[i]))
}

#' Rows whose names match, exactly if any do, and otherwise apart from
#' spacing, markdown, and the kind of dash or multiplication sign
#' @param name one name
#' @param keys list of vectors of names, in order of preference (or NULL)
#' @param rows rows to search
#' @keywords internal
#' @noRd
text_match <- function(name, keys, rows) {
  for (simplify in list(identity, text_simplify)) {
    for (key in keys) {
      found <- rows[simplify(key[rows]) %in% simplify(name)]
      if (length(found) > 0) {
        return(found)
      }
    }
  }
  integer(0)
}

#' @keywords internal
#' @noRd
text_simplify <- function(x) {
  x <- gsub("[\u2212\u2013\u2014]", "-", x)
  x <- gsub("\u00D7", ":", x)
  gsub("[[:space:]\u00A0\u2000-\u200B*]", "", x)
}

# Writing the statistics ----

#' Default statistics of each kind of table, in order
#' @keywords internal
#' @noRd
text_default <- function(text, i = NULL) {
  ratio <- text$values[["Exp_Coefficient"]]
  if (!is.null(i) && identical(text$kind, "coefficients") && !is.null(ratio)) {
    # Tables of ratios report them, except for the constant, which is not one
    is_ratio <- !is.na(ratio[i]) && !text$parameters[i] %in% c("(Intercept)", "Intercept") &&
      !text$names[i] %in% c("(Intercept)", "Intercept")
    statistics <- text_default(text)
    if (is_ratio) {
      statistics[statistics %in% c("Coefficient", "Median")] <- "Exp_Coefficient"
      statistics[statistics == "CI"] <- "Exp_CI"
    }
    return(intersect(statistics, names(text$values)))
  }
  tests <- c("t", "z", "W", "V", "F", "Chi2")
  es <- if (is.null(text$effect_size) || is.na(text$effect_size)) NULL else text$effect_size
  # Tables whose statistics differ from those of other models
  if (!is.null(text$default)) {
    return(intersect(text$default, names(text$values)))
  }
  # Mixed models have two kinds of R2, of which R2 is the marginal one
  r2 <- if ("R2_conditional" %in% names(text$values)) c("R2_marginal", "R2_conditional") else "R2"
  statistics <- switch(
    text$kind,
    # (edf is that of the smooth terms of additive models)
    coefficients = c("Coefficient", "CI", "edf", tests, "p", "p_equivalence"),
    anova = c("F", "Chi2", "p", es, "CI"),
    htest = c(tests, "p", es, "CI", "p_equivalence"),
    correlation = c(es, "p", "CI", "p_equivalence"),
    fit = c(r2, "R1", "R2_within", "F", "Chi2", "p"),
    comparison = c("deltaR2", "deltaR2_conditional", "Pillai", "F", "Chi2", "p"),
    reliability = c("alpha", "CI"),
    loadings = "Std_Loading",
    estimates = c("Estimate", "CI", tests, "p", "p_equivalence", es, "Effect_Size_CI")
  )
  statistics <- intersect(statistics, names(text$values))
  # Robust linear models (rlm) have neither an R2 nor a test
  if (length(statistics) == 0) intersect("Sigma_robust", names(text$values)) else statistics
}

#' The statistics of one row, separated by commas
#' @keywords internal
#' @noRd
text_statistics <- function(text, i, statistics = NULL, call = rlang::caller_env()) {
  value <- vapply(text$values, \(v) v[i], character(1))
  available <- names(value)[!is.na(value)]
  if (is.null(statistics)) {
    statistics <- intersect(text_default(text, i), available)
    # The first model of a comparison has no change to report
    if (length(statistics) == 0) {
      statistics <- intersect(c("R2", "R1"), available)
    }
  } else {
    if (!is.null(text$effect_size) && !is.na(text$effect_size)) {
      statistics[statistics == "Effect_Size"] <- text$effect_size
    }
    unknown <- setdiff(statistics, available)
    if (length(unknown) > 0) {
      cli::cli_abort(c(
        "The result has no statistic{?s} named {.val {unknown}}.",
        i = "It has {.val {available}}."
      ), call = call)
    }
  }
  if (length(statistics) == 0) {
    cli::cli_abort(c(
      "The result has no test or {.emph R}{.emph \u00b2} to report.",
      i = if (length(available) > 0) "Choose from its {.arg statistics}: {.val {available}}."
    ), call = call)
  }
  # In tables of rater agreement, the interval is that of the row's statistic
  if (text$kind == "agreement") {
    text$effect_size <- intersect(c("kappa", "ICC"), available)[1]
  }
  pieces <- vapply(
    seq_along(statistics),
    \(k) {
      s <- statistics[k]
      of <- text_interval_of(text, s, statistics[seq_len(k - 1)])
      text_statistic(text, s, value[[s]], i, of = of, call = call)
    },
    character(1)
  )
  paste(pieces, collapse = ", ")
}

#' Symbol of the estimate that an interval is for, when the estimate before it
#' is another one (or there is none), so that the interval is not misread
#' @param before statistics reported before the interval
#' @returns the symbol, or NULL when the interval follows its own estimate
#' @keywords internal
#' @noRd
text_interval_of <- function(text, statistic, before) {
  estimate <- switch(
    statistic,
    CI = switch(
      text$kind,
      # (Bayesian models have posterior medians, and random effects their own
      # intervals)
      coefficients = if ("Median" %in% names(text$values)) "Median" else "Coefficient",
      estimates = "Estimate",
      random = NULL,
      text$effect_size
    ),
    Exp_CI = "Exp_Coefficient",
    Std_Coefficient_CI = "Std_Coefficient",
    RMSEA_CI = "RMSEA",
    Effect_Size_CI = text$effect_size
  )
  if (is.null(estimate)) {
    return(NULL)
  }
  estimates <- c("Coefficient", "Median", "Std_Coefficient", "Exp_Coefficient", "Estimate", "RMSEA", text$effect_size)
  if (identical(utils::tail(before[before %in% estimates], 1), estimate)) {
    return(NULL)
  }
  text$headers[[estimate]]
}

#' Greek letters as LaTeX math (e.g., `$\\chi$`)
#'
#' The default text font of LaTeX has no Greek letters, and leaves them out of the
#' PDF without an error.
#' @keywords internal
#' @noRd
text_greek_math <- function(x) {
  letters <- c(
    "alpha", "beta", "gamma", "delta", "epsilon", "zeta", "eta", "theta",
    "kappa", "lambda", "mu", "nu", "xi", "pi", "rho", "sigma", "tau", "phi",
    "chi", "psi", "omega"
  )
  gsub(
    paste0("(\\*?)&(", paste(letters, collapse = "|"), ");\\1"),
    "$\\\\\\2$",
    x,
    ignore.case = TRUE
  )
}

#' One statistic with its symbol, degrees of freedom, and value
#' @keywords internal
#' @noRd
text_statistic <- function(text, statistic, value, i, of = NULL, call = rlang::caller_env()) {
  space <- "\u00A0"
  symbol <- text$headers[[statistic]]
  if (statistic %in% c("CI", "Exp_CI", "Std_Coefficient_CI", "RMSEA_CI", "Effect_Size_CI")) {
    symbol <- sub(" ", space, symbol, fixed = TRUE)
    return(paste0(symbol, if (!is.null(of)) paste0(" for ", of), space, value))
  }
  at_row <- function(x) if (is.null(x) || is.na(x[i])) NULL else x[i]
  df <- at_row(text$df)
  df_error <- at_row(text$df_error)
  n <- at_row(text$n)
  # The F of a smooth term has its edf instead, because the reference degrees
  # of freedom that mgcv uses are not in the table
  smooth <- !is.null(text$values$edf) && !is.na(text$values$edf[i])
  if (statistic == "F" && !smooth && (is.null(df) || is.null(df_error))) {
    cli::cli_abort(
      "The degrees of freedom of the {.emph F} test are not in the table, so it cannot be reported.",
      call = call
    )
  }
  inside <- switch(
    statistic,
    F = c(df, df_error),
    Chi2 = c(df, if (!is.null(n)) paste0("*N*", space, "=", space, n)),
    t = df_error,
    r = if (text$kind == "correlation") df_error
  )
  if (length(inside) > 0) {
    symbol <- paste0(symbol, "(", paste(inside, collapse = ", "), ")")
  }
  # Values past a limit (e.g., "<.001") have their own sign
  limit <- grepl("^\\\\?[<>]", value)
  if (limit) {
    sign <- sub("^(\\\\?[<>]).*$", "\\1", value)
    value <- trimws(sub("^\\\\?[<>]", "", value))
  } else {
    sign <- "="
  }
  paste0(symbol, space, sign, space, value)
}
