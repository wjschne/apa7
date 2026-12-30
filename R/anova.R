# ANOVA tables of linear models ----

#' Format ANOVA tables in APA style
#'
#' Makes an analysis of variance source table with sums of squares, degrees of freedom, mean squares, *F* tests, *p*-values, and effect sizes. Values come from [parameters::model_parameters()], and effect sizes come from the `effectsize` package (e.g., [effectsize::eta_squared()]).
#'
#' @param fit an `aov` or `lm` model, a repeated-measures `aov` model with an `Error()` term (class `aovlist`), an `afex` model (class `afex_aov`, or `mixed` from `afex::mixed()`), a linear mixed model from `lme4::lmer()` or `lmerTest::lmer()`, a multivariate model from [stats::manova()] or from [stats::lm()] with several outcomes (class `mlm`), a survey-weighted model from `survey::svyglm()` or `survey::svyolr()`, or an ANOVA table from [stats::anova()], `car::Anova()`, or lmerTest's `anova()`.
#' @param anova_parameters columns to display. `"Effect_Size"` stands for whichever effect size `effect_size`, `partial`, and `generalized` select, and `"CI"` adds its confidence interval as \[*LL*, *UL*\]. Columns not in the ANOVA table are silently dropped.
#' @param effect_size effect size to display: `"eta"` (\eqn{\eta^2}{eta^2}, default), `"omega"` (\eqn{\omega^2}{omega^2}), or `"epsilon"` (\eqn{\epsilon^2}{epsilon^2}). If `NULL`, no effect size is computed. For linear mixed models (from lme4, lmerTest, or `afex::mixed()`), the default is `NULL`, and partial effect sizes are computed from *F* and its degrees of freedom on request; survey-weighted models have none.
#' @param partial if `TRUE` (default), partial effect sizes (e.g., \eqn{\eta^2_p}{eta^2_p}) are displayed. For one-way designs, partial and non-partial effect sizes are the same.
#' @param generalized if `TRUE`, generalized \eqn{\eta^2}{eta^2} (\eqn{\eta^2_G}{eta^2_G}) is displayed instead, which is comparable across between- and within-subjects designs. Only for `effect_size = "eta"`.
#' @param type type of sums of squares for `aov` and `lm` models: `1` (sequential, default, as in [stats::anova()]), `2`, or `3`. Types 2 and 3 are computed with `car::Anova()`. Type 3 tests are interpretable only when factors have sum-to-zero contrasts (e.g., `contr.sum`) and covariates are centered. For linear mixed models, the type of hypothesis tests: `3` (default, as in lmerTest), `2`, or `1`. For survey-weighted models, `2` (default) or `3`. Ignored for ANOVA tables and `afex` models, which already have a type.
#' @param ci confidence level for the effect size interval, shown if `anova_parameters` includes `"CI"`. Intervals are two-sided, so a 90% interval excludes 0 when the *F* test is significant at \eqn{\alpha}{alpha} = .05, and its lower bound is 0 otherwise. Intervals of \eqn{\omega^2}{omega^2} and \eqn{\epsilon^2}{epsilon^2} are computed from the observed *F* (Steiger, 2004). Intervals are not shown for generalized \eqn{\eta^2}{eta^2}, because those computed by `effectsize` can exclude the point estimate. Nor are they shown for non-partial effect sizes (`partial = FALSE`) in designs with more than one effect or with repeated measures, because `effectsize` counts the other effects (or the differences between subjects) as error, which makes the intervals too wide. Nor are they shown for \eqn{\omega^2}{omega^2} in designs with repeated measures, because its denominator includes the differences between subjects, which *F* does not reflect.
#' @param residual_label label for residual (error) rows
#' @param starred columns to star with significant *p*-values (e.g., `"F"`)
#' @param bolded columns to bold, if significant
#' @param column_formats column_formats object to format columns. If NULL, the default column_formats is used.
#' @param labels named character vector of variable labels, named by the
#'   variables (e.g., `c(ses = "Socioeconomic status")`). Each variable is
#'   named by its label, as written, in the sources (e.g., an interaction of
#'   `ses` with `grade` becomes "Socioeconomic status × Grade"), headings,
#'   and note. Factor levels are not labeled. They are added to the default
#'   labels set with [apa7_defaults()] (`labels`, or the `labels` of
#'   `column_formats`), and replace them for the variables they name.
#' @param ... further arguments passed to [parameters::model_parameters()]
#'
#' @details
#' For repeated-measures models fit with `aov(y ~ a * b + Error(id / b))`, each error stratum is introduced by a heading row ("Between subjects" or "Within subjects"), and each stratum's error term follows its effects.
#'
#' The note gives the sample size (*N*). For repeated-measures and mixed
#' models, it gives the number of observations and of subjects or clusters
#' (e.g., "*N* = 48 observations (Id: 16 clusters)."; afex ANOVAs count each
#' subject's mean in each cell of the within-subjects design). ANOVA tables
#' passed directly (from `anova()` or `car::Anova()`) have no data, so their
#' notes give no *N*.
#'
#' Model comparisons (e.g., `anova(m1, m2)`) are not ANOVA source tables. Use [apa_performance_comparison()] for them.
#'
#' @references
#' Greenhouse, S. W., & Geisser, S. (1959). On methods in the analysis of
#' profile data. *Psychometrika, 24*(2), 95--112. \doi{10.1007/BF02289823}
#'
#' Halekoh, U., & Højsgaard, S. (2014). A Kenward-Roger approximation and
#' parametric bootstrap methods for tests in linear mixed models: The R package
#' pbkrtest. *Journal of Statistical Software, 59*(9), 1--32.
#' \doi{10.18637/jss.v059.i09}
#'
#' Huynh, H., & Feldt, L. S. (1976). Estimation of the Box correction for
#' degrees of freedom from sample data in randomized block and split-plot
#' designs. *Journal of Educational Statistics, 1*(1), 69--82.
#' \doi{10.3102/10769986001001069}
#'
#' Kenward, M. G., & Roger, J. H. (1997). Small sample inference for fixed
#' effects from restricted maximum likelihood. *Biometrics, 53*(3), 983--997.
#' \doi{10.2307/2533558}
#'
#' Olejnik, S., & Algina, J. (2003). Generalized eta and omega squared
#' statistics: Measures of effect size for some common research designs.
#' *Psychological Methods, 8*(4), 434--447. \doi{10.1037/1082-989X.8.4.434}
#'
#' Satterthwaite, F. E. (1946). An approximate distribution of estimates
#' of variance components. *Biometrics Bulletin, 2*(6), 110--114.
#' \doi{10.2307/3002019}
#'
#' Steiger, J. H. (2004). Beyond the *F* test: Effect size confidence
#' intervals and tests of close fit in the analysis of variance and contrast
#' analysis. *Psychological Methods, 9*(2), 164--182.
#' \doi{10.1037/1082-989X.9.2.164}
#' @return `apa7_tbl` (tibble)
#' @export
#'
#' @examples
#' d <- mtcars
#' d$cyl <- factor(d$cyl)
#' d$am <- factor(d$am)
#' fit <- aov(mpg ~ cyl * am, data = d)
#' apa_anova(fit)
#'
#' # Omega squared with a 90% confidence interval
#' apa_anova(
#'   fit,
#'   anova_parameters = c(
#'     "Parameter", "Sum_Squares", "df", "Mean_Square", "F", "p",
#'     "Effect_Size", "CI"
#'   ),
#'   effect_size = "omega",
#'   ci = .90
#' )
#'
#' # Type 2 sums of squares (requires the car package)
#' if (requireNamespace("car", quietly = TRUE)) {
#'   apa_anova(fit, type = 2)
#' }
apa_anova <- function(
  fit,
  anova_parameters = c(
    "Parameter",
    "Sum_Squares",
    "df",
    "Mean_Square",
    "F",
    "p",
    "Effect_Size"
  ),
  effect_size = c("eta", "omega", "epsilon"),
  partial = TRUE,
  generalized = FALSE,
  type = NULL,
  ci = getOption("apa7.ci", .95),
  residual_label = "Error",
  starred = NA,
  bolded = NA,
  column_formats = NULL,
  ...,
  labels = NULL
) {
  check_unknown_columns(
    anova_parameters = if (!missing(anova_parameters)) anova_parameters,
    starred = starred,
    bolded = bolded,
    column_formats = column_formats
  )
  UseMethod("apa_anova")
}

#' @export
#' @rdname apa_anova
apa_anova.lm <- function(
  fit,
  anova_parameters = c(
    "Parameter",
    "Sum_Squares",
    "df",
    "Mean_Square",
    "F",
    "p",
    "Effect_Size"
  ),
  effect_size = c("eta", "omega", "epsilon"),
  partial = TRUE,
  generalized = FALSE,
  type = NULL,
  ci = getOption("apa7.ci", .95),
  residual_label = "Error",
  starred = NA,
  bolded = NA,
  column_formats = NULL,
  ...,
  labels = NULL
) {
  local_call_labels(labels, column_formats, fit)
  check_model_class(fit, "apa_anova", "lm")
  if (inherits(fit, "glm")) {
    cli::cli_abort(c(
      "{.fn apa_anova} makes tables of {.emph F} tests for linear models.",
      i = "For generalized linear models, use {.fn apa_parameters} or {.fn apa_performance_comparison}."
    ))
  }
  type <- anova_ss_type(type)
  if (type == 1) {
    tab <- if (inherits(fit, "aov")) fit else stats::anova(fit)
  } else {
    rlang::check_installed("car", reason = "for Type 2 and 3 sums of squares.")
    tab <- car::Anova(fit, type = type)
  }

  apa_anova_table(
    tab,
    anova_parameters = anova_parameters,
    effect_size = effect_size,
    partial = partial,
    generalized = generalized,
    ci = ci,
    residual_label = residual_label,
    starred = starred,
    bolded = bolded,
    column_formats = column_formats,
    note = list(
      ss_type = type,
      n = model_n_sentence(fit),
      contrasts = type3_contrasts_sentence(fit, type)
    ),
    ...
  )
}

#' @export
#' @rdname apa_anova
apa_anova.aovlist <- function(
  fit,
  anova_parameters = c(
    "Parameter",
    "Sum_Squares",
    "df",
    "Mean_Square",
    "F",
    "p",
    "Effect_Size"
  ),
  effect_size = c("eta", "omega", "epsilon"),
  partial = TRUE,
  generalized = FALSE,
  type = NULL,
  ci = getOption("apa7.ci", .95),
  residual_label = "Error",
  starred = NA,
  bolded = NA,
  column_formats = NULL,
  ...,
  labels = NULL
) {
  local_call_labels(labels, column_formats, fit)
  check_model_class(fit, "apa_anova", "aovlist")
  if (anova_ss_type(type) != 1) {
    cli::cli_abort(c(
      "Repeated-measures {.cls aov} models use sequential (Type 1) sums of squares.",
      i = "For Type 2 or 3 tests, fit the model with {.fn afex::aov_car} or {.fn car::Anova}."
    ))
  }
  apa_anova_table(
    fit,
    anova_parameters = anova_parameters,
    effect_size = effect_size,
    partial = partial,
    generalized = generalized,
    ci = ci,
    residual_label = residual_label,
    starred = starred,
    bolded = bolded,
    column_formats = column_formats,
    note = list(ss_type = 1L, n = aovlist_n_sentence(fit)),
    ...
  )
}

#' @export
#' @rdname apa_anova
apa_anova.anova <- function(
  fit,
  anova_parameters = c(
    "Parameter",
    "Sum_Squares",
    "df",
    "Mean_Square",
    "F",
    "p",
    "Effect_Size"
  ),
  effect_size = c("eta", "omega", "epsilon"),
  partial = TRUE,
  generalized = FALSE,
  type = NULL,
  ci = getOption("apa7.ci", .95),
  residual_label = "Error",
  starred = NA,
  bolded = NA,
  column_formats = NULL,
  ...,
  labels = NULL
) {
  local_call_labels(labels, column_formats, fit)
  check_model_class(fit, "apa_anova", "anova")
  if ("RSS" %in% colnames(fit)) {
    cli::cli_abort(c(
      "This looks like a model comparison (e.g., {.code anova(m1, m2)}).",
      i = "Use {.fn apa_performance_comparison} for model comparisons."
    ))
  }
  if (!any(grepl("^F", colnames(fit)))) {
    cli::cli_abort(
      "{.fn apa_anova} makes tables of {.emph F} tests, but this ANOVA table has none (e.g., a deviance table from a generalized linear model)."
    )
  }
  if (!is.null(type)) {
    cli::cli_warn("{.arg type} is ignored for ANOVA tables, which already have a type of sums of squares.")
  }
  # lmerTest tables of linear mixed models
  if (all(c("NumDF", "DenDF") %in% colnames(fit))) {
    if (missing(anova_parameters)) {
      anova_parameters <- mixed_anova_parameters
    }
    if (missing(effect_size)) {
      effect_size <- NULL
    }
    return(apa_anova_mixed(
      fit,
      anova_parameters = anova_parameters,
      effect_size = effect_size,
      partial = partial,
      generalized = generalized,
      ci = ci,
      starred = starred,
      bolded = bolded,
      column_formats = column_formats,
      ss_type = anova_heading_type(fit),
      df_method = mixed_df_method(fit)
    ))
  }
  apa_anova_table(
    fit,
    anova_parameters = anova_parameters,
    effect_size = effect_size,
    partial = partial,
    generalized = generalized,
    ci = ci,
    residual_label = residual_label,
    starred = starred,
    bolded = bolded,
    column_formats = column_formats,
    note = list(ss_type = anova_heading_type(fit)),
    ...
  )
}

# ANOVA tables of afex models ----

#' @details
#' For `afex` models (`afex::aov_car()`, `afex::aov_ez()`, `afex::aov_4()`), each effect has its own error term, so the table shows each effect's degrees of freedom (*df*~effect~, *df*~error~), mean squared error (*MSE*), *F*, *p*, and effect size, as in `afex`'s own `nice()` tables. Degrees of freedom and *p*-values reflect the sphericity correction set in `afex` (Greenhouse-Geisser by default), and generalized \eqn{\eta^2}{eta^2} is the default effect size, as in `afex`.
#' @export
#' @rdname apa_anova
#' @examples
#' if (requireNamespace("afex", quietly = TRUE)) {
#'   data(obk.long, package = "afex")
#'   fit_afex <- afex::aov_ez(
#'     "id", "value", obk.long,
#'     between = "treatment", within = "phase", fun_aggregate = mean
#'   )
#'   apa_anova(fit_afex)
#' }
apa_anova.afex_aov <- function(
  fit,
  anova_parameters = c(
    "Parameter",
    "df",
    "df_error",
    "Mean_Square",
    "F",
    "p",
    "Effect_Size"
  ),
  effect_size = c("eta", "omega", "epsilon"),
  partial = TRUE,
  generalized = TRUE,
  type = NULL,
  ci = getOption("apa7.ci", .95),
  residual_label = "Error",
  starred = NA,
  bolded = NA,
  column_formats = NULL,
  ...,
  labels = NULL
) {
  local_call_labels(labels, column_formats, fit)
  check_model_class(fit, "apa_anova", "afex_aov")
  check_unknown_arguments(...names(), "apa_anova")
  # Prevent warnings
  Parameter <- NULL

  if (!is.null(type)) {
    cli::cli_warn(c(
      "{.arg type} is ignored for afex models.",
      i = "Set it when fitting the model (e.g., {.code afex::aov_car(type = 2)})."
    ))
  }
  if (is.null(column_formats)) {
    column_formats <- the$column_formats
  }

  if (!is.null(effect_size)) {
    effect_size <- match.arg(effect_size)
  }
  if (!identical(effect_size, "eta")) {
    generalized <- FALSE
  }
  anova_parameters <- drop_generalized_ci(anova_parameters, generalized)
  column_formats <- es_ci_format(column_formats)
  show_ci <- "CI" %in% anova_parameters && !is.null(effect_size)

  d <- parameters::model_parameters(fit, ...) |>
    lapply(identity) |>
    tibble::as_tibble() # lapply() drops parameters attributes

  # model_parameters() fixes one-sided intervals for afex models, so effect
  # sizes come from effectsize directly
  if (!is.null(effect_size)) {
    es_fun <- switch(
      effect_size,
      eta = effectsize::eta_squared,
      omega = effectsize::omega_squared,
      epsilon = effectsize::epsilon_squared
    )
    es_args <- list(
      fit,
      partial = partial,
      ci = if (show_ci) ci else NULL,
      alternative = "two.sided",
      verbose = FALSE
    )
    if (isTRUE(generalized)) {
      es_args$generalized <- TRUE
    }
    d_es <- do.call(es_fun, es_args) |>
      tibble::as_tibble()
    es_col <- intersect(colnames(d_es), anova_es_columns)[1]
    keep <- intersect(c("Parameter", es_col, "CI_low", "CI_high"), colnames(d_es))
    d_es <- d_es[keep]
    if (show_ci && all(c("CI_low", "CI_high") %in% colnames(d_es))) {
      d_es$CI <- ci
    }
    d <- dplyr::left_join(d, d_es, by = dplyr::join_by(Parameter))
  }

  repeated <- length(attr(fit, "within")) > 0
  if (show_ci && effect_size != "eta") {
    if (effect_size == "omega" && isTRUE(partial)) {
      anova_parameters <- drop_repeated_omega_ci(anova_parameters, repeated)
    }
    eta <- effectsize::eta_squared(fit, partial = TRUE, ci = ci, alternative = "two.sided", verbose = FALSE)
    rows <- match(d$Parameter, eta$Parameter)
    d[c("CI_low", "CI_high")] <- unbiased_es_ci(
      effect_size,
      eta$CI_low[rows],
      eta$CI_high[rows],
      d$df,
      d[["df_error"]] %||% d$df[d$Parameter == "Residuals"],
      n = if (!repeated) sum(d$df[d$Parameter != "(Intercept)"]) + 1
    )
  }

  if (show_ci && !isTRUE(partial)) {
    anova_parameters <- drop_nonpartial_ci(
      anova_parameters,
      d$Parameter,
      repeated = repeated
    )
  }

  es_col <- intersect(colnames(d), anova_es_columns)[1]
  if (is.na(es_col)) {
    anova_parameters <- setdiff(anova_parameters, c("Effect_Size", "CI"))
  } else {
    anova_parameters[anova_parameters == "Effect_Size"] <- es_col
    if (!show_ci || !("CI_low" %in% colnames(d))) {
      anova_parameters <- setdiff(anova_parameters, "CI")
    }
  }

  d$Parameter <- gsub(":", " \u00D7 ", d$Parameter, fixed = TRUE)

  # Each effect has its own error term
  if (column_formats$Parameter@header == "Variable") {
    column_formats$Parameter@header <- "Effect"
    column_formats$Parameter@latex <- "Effect"
  }
  if (!is.null(column_formats$df)) {
    column_formats$df@header <- "*df*~effect~"
    column_formats$df@latex <- "$df_{\\text{effect}}$"
  }
  if (!is.null(column_formats$df_error)) {
    column_formats$df_error@header <- "*df*~error~"
    column_formats$df_error@latex <- "$df_{\\text{error}}$"
  }
  if (!is.null(column_formats$Mean_Square)) {
    column_formats$Mean_Square@header <- "*MSE*"
    column_formats$Mean_Square@latex <- "$MSE$"
    column_formats$Mean_Square@abbreviation <- "mean square error"
  }

  d_new <- format_apa_parameters(
    d,
    predictor_parameters = anova_parameters,
    starred = starred,
    bolded = bolded,
    column_formats = column_formats,
    t_with_df = FALSE,
    text = list(kind = "anova")
  )

  attr(d_new, "apa_note") <- anova_note_record(
    ss_type = afex_ss_type(fit),
    abbreviations = attr(d_new, "apa_note", exact = TRUE)$abbreviations,
    starred = anova_marked(starred, anova_parameters),
    bolded = anova_marked(bolded, anova_parameters),
    correction = attr(fit$anova_table, "correction"),
    corrected_factors = afex_corrected_factors(
      fit,
      column_formats$Parameter@formatter
    ),
    n = afex_n_sentence(fit)
  )

  as_apa7_tbl(d_new)
}

# ANOVA tables of linear mixed models ----

#' @details
#' For linear mixed models fit with `lme4::lmer()` or `lmerTest::lmer()`, *F* tests of the fixed effects come from the lmerTest package, which approximates the denominator degrees of freedom with Kenward-Roger's method (default, as in [apa_parameters()], which requires the pbkrtest package) or Satterthwaite's method (`ddf = "Satterthwaite"`). Tests are Type III by default, as in lmerTest, whose Type III tests do not depend on how factors are coded. The table shows each effect's degrees of freedom (*df*~effect~, *df*~error~), *F*, and *p*. Sums of squares and effect sizes have no agreed-upon definition in mixed models, so they are not shown by default. With `effect_size = "eta"` (or `"omega"` or `"epsilon"`), partial effect sizes are computed from *F* and its degrees of freedom (e.g., [effectsize::F_to_eta2()]), which only approximates them. ANOVA tables made by lmerTest's `anova()` are displayed the same way. Generalized linear mixed models (`lme4::glmer()`) have no *F* tests; use [apa_parameters()] for them.
#' @param ddf for linear mixed models, method of approximating the denominator degrees of freedom: `"Kenward-Roger"` (default) or `"Satterthwaite"` (default with more than 2,000 rows of data, for which Kenward-Roger is slow)
#' @export
#' @rdname apa_anova
#' @examples
#' if (requireNamespace("lme4", quietly = TRUE) &&
#'   requireNamespace("lmerTest", quietly = TRUE) &&
#'   requireNamespace("pbkrtest", quietly = TRUE)) {
#'   fit_lmer <- lme4::lmer(
#'     Reaction ~ Days + (Days | Subject),
#'     data = lme4::sleepstudy
#'   )
#'   apa_anova(fit_lmer)
#' }
apa_anova.merMod <- function(
  fit,
  anova_parameters = mixed_anova_parameters,
  effect_size = NULL,
  partial = TRUE,
  generalized = FALSE,
  type = NULL,
  ci = getOption("apa7.ci", .95),
  residual_label = "Error",
  starred = NA,
  bolded = NA,
  column_formats = NULL,
  ddf = c("Kenward-Roger", "Satterthwaite"),
  ...,
  labels = NULL
) {
  local_call_labels(labels, column_formats, fit)
  check_model_class(fit, "apa_anova", "merMod")
  check_unknown_arguments(...names(), "apa_anova")
  if (inherits(fit, "glmerMod")) {
    cli::cli_abort(c(
      "{.fn apa_anova} makes tables of {.emph F} tests for linear mixed models.",
      i = "For generalized linear mixed models, use {.fn apa_parameters}."
    ))
  }
  rlang::check_installed("lmerTest", reason = "for F tests of mixed models.")
  if (missing(ddf) && default_mixed_df_method(stats::nobs(fit), "ddf = \"Kenward-Roger\"") == "satterthwaite") {
    ddf <- "Satterthwaite"
  }
  ddf <- match.arg(ddf)
  if (ddf == "Kenward-Roger") {
    rlang::check_installed(
      "pbkrtest",
      reason = "for Kenward-Roger degrees of freedom (or use `ddf = \"Satterthwaite\"`)."
    )
  }
  type <- if (is.null(type)) 3L else anova_ss_type(type)
  if (!inherits(fit, "lmerModLmerTest")) {
    fit <- lmerTest::as_lmerModLmerTest(fit)
  }
  tab <- stats::anova(fit, type = type, ddf = ddf)

  apa_anova_mixed(
    tab,
    anova_parameters = anova_parameters,
    effect_size = effect_size,
    partial = partial,
    generalized = generalized,
    ci = ci,
    starred = starred,
    bolded = bolded,
    column_formats = column_formats,
    ss_type = type,
    df_method = mixed_df_method(tab),
    n = model_n_sentence(fit)
  )
}

# ANOVA tables of afex mixed models ----

#' @details
#' For mixed models fit with `afex::mixed()`, the table shows afex's tests of the fixed effects, whose type and method are set when fitting the model (`type` is ignored). With `method = "S"` (default in afex), `"KR"`, or `"nested-KR"`, the table is the same as for `lmerTest` models: *F* tests with Kenward-Roger or Satterthwaite denominator degrees of freedom, and optional partial effect sizes computed from *F*. With `method = "LRT"` or `"PB"` (the methods available for generalized linear mixed models), the table shows each likelihood ratio test's \eqn{\chi^2}{chi-squared}, *df*, and *p*. With `"PB"`, *p* comes from a parametric bootstrap, and the note gives the number of bootstrap samples. Effect sizes are not available for these tests. The default `anova_parameters` include `"F"` and `"Chi2"`, and the table keeps those its tests have. In tables of likelihood ratio tests, `"F"` stands for `"Chi2"`.
#' @export
#' @rdname apa_anova
#' @examples
#' if (requireNamespace("afex", quietly = TRUE)) {
#'   fit_mixed <- afex::mixed(
#'     Reaction ~ Days + (Days | Subject),
#'     data = lme4::sleepstudy,
#'     progress = FALSE
#'   )
#'   apa_anova(fit_mixed)
#' }
apa_anova.mixed <- function(
  fit,
  anova_parameters = c(
    "Parameter",
    "df",
    "df_error",
    "F",
    "Chi2",
    "p",
    "Effect_Size"
  ),
  effect_size = NULL,
  partial = TRUE,
  generalized = FALSE,
  type = NULL,
  ci = getOption("apa7.ci", .95),
  residual_label = "Error",
  starred = NA,
  bolded = NA,
  column_formats = NULL,
  ...,
  labels = NULL
) {
  local_call_labels(labels, column_formats, fit)
  check_model_class(fit, "apa_anova", "mixed")
  check_unknown_arguments(...names(), "apa_anova")
  if (!is.null(type)) {
    cli::cli_warn(c(
      "{.arg type} is ignored for afex models.",
      i = "Set it when fitting the model (e.g., {.code afex::mixed(type = 2)})."
    ))
  }
  tab <- fit$anova_table
  method <- attr(fit, "method")
  ss_type <- anova_ss_type(attr(fit, "type"))

  if (method %in% c("KR", "nested-KR", "S")) {
    tab_f <- data.frame(
      NumDF = tab[["num Df"]],
      DenDF = tab[["den Df"]],
      `F value` = tab[["F"]],
      `Pr(>F)` = tab[["Pr(>F)"]],
      row.names = rownames(tab),
      check.names = FALSE
    )
    return(apa_anova_mixed(
      tab_f,
      anova_parameters = setdiff(anova_parameters, "Chi2"),
      effect_size = effect_size,
      partial = partial,
      generalized = generalized,
      ci = ci,
      starred = starred,
      bolded = bolded,
      column_formats = column_formats,
      ss_type = ss_type,
      df_method = if (method == "S") "satterthwaite" else "kenward",
      n = mixed_n_sentence(fit)
    ))
  }

  if (!is.null(effect_size)) {
    cli::cli_abort(c(
      "Effect sizes are computed from {.emph F} tests, which this model does not have.",
      i = "Refit it with {.code afex::mixed(method = \"S\")} or {.code method = \"KR\"}, or set {.code effect_size = NULL}."
    ))
  }
  mixed_lrt_table(
    fit,
    anova_parameters = setdiff(
      unique(replace(anova_parameters, anova_parameters == "F", "Chi2")),
      c("df_error", "Effect_Size", "CI")
    ),
    starred = starred,
    bolded = bolded,
    column_formats = column_formats,
    ss_type = ss_type,
    bootstrap = identical(method, "PB"),
    n = mixed_n_sentence(fit)
  )
}

#' ANOVA table of the likelihood ratio (or parametric bootstrap) tests of an
#' afex mixed model
#' @keywords internal
#' @noRd
mixed_lrt_table <- function(
  fit,
  anova_parameters,
  starred,
  bolded,
  column_formats,
  ss_type,
  bootstrap = FALSE,
  n = NULL
) {
  if (is.null(column_formats)) {
    column_formats <- the$column_formats
  }
  names(anova_parameters) <- NULL
  tab <- fit$anova_table
  d <- tibble::tibble(
    Parameter = gsub(":", " \u00D7 ", rownames(tab), fixed = TRUE),
    df = tab[["Chi Df"]],
    Chi2 = tab[["Chisq"]],
    p = if (bootstrap) tab[["Pr(>PB)"]] else tab[["Pr(>Chisq)"]]
  )
  if (column_formats$Parameter@header == "Variable") {
    column_formats$Parameter@header <- "Effect"
    column_formats$Parameter@latex <- "Effect"
  }

  d_new <- format_apa_parameters(
    d,
    predictor_parameters = anova_parameters,
    starred = starred,
    bolded = bolded,
    column_formats = column_formats,
    t_with_df = FALSE,
    text = list(kind = "anova")
  )

  test_sentence <- paste0(
    "Fixed effects are tested with Type ",
    c("I", "II", "III")[ss_type],
    " likelihood ratio tests"
  )
  if (bootstrap) {
    samples <- mixed_bootstrap_samples(fit)
    test_sentence <- paste0(
      test_sentence,
      ", with *p*-values from parametric bootstraps",
      if (!is.na(samples)) {
        paste0(" of ", format(samples, big.mark = ","), " samples")
      },
      " ",
      cite("halekohKenwardRogerApproximationParametric2014")
    )
  }

  attr(d_new, "apa_note") <- anova_note_record(
    abbreviations = attr(d_new, "apa_note", exact = TRUE)$abbreviations,
    starred = anova_marked(starred, anova_parameters),
    bolded = anova_marked(bolded, anova_parameters),
    model_sentences = paste0(test_sentence, "."),
    n = n
  )

  as_apa7_tbl(d_new)
}

#' Number of parametric bootstrap samples of an afex mixed model (the
#' smallest over its tests), or NA
#' @keywords internal
#' @noRd
mixed_bootstrap_samples <- function(fit) {
  samples <- vapply(
    fit$tests,
    function(test) {
      n <- test$samples[["nsim"]]
      if (is.null(n)) NA_real_ else as.numeric(n)
    },
    numeric(1)
  )
  if (length(samples) == 0 || all(is.na(samples))) {
    return(NA_real_)
  }
  min(samples, na.rm = TRUE)
}

# Models without an ANOVA method ----

#' @export
#' @rdname apa_anova
apa_anova.default <- function(fit, ...) {
  cli::cli_abort(c(
    "{.fn apa_anova} does not support objects of class {.cls {class(fit)}}.",
    i = "Supported objects are {.cls aov} and {.cls lm} models, repeated-measures {.cls aov} models, afex models (including {.fn afex::mixed}), linear mixed models (lme4 and lmerTest), survey-weighted models ({.cls svyglm}), multivariate models ({.cls manova} and {.cls mlm}), and ANOVA tables from {.fn stats::anova}, {.fn car::Anova}, or lmerTest."
  ))
}

# Parameter tables of aov models ----

#' @details
#' For `aov` models (including repeated-measures models with an `Error()` term) and `afex` models, `apa_parameters()` returns the ANOVA table from [apa_anova()]. `predictor_parameters` and `t_with_df` are ignored, and other arguments in `...` (e.g., `effect_size`, `type`) are passed to [apa_anova()]. To display regression coefficients instead, refit the model with [stats::lm()].
#' @export
#' @rdname apa_parameters
apa_parameters.aov <- function(
  fit,
  predictor_parameters = NULL,
  starred = NA,
  bolded = NA,
  column_formats = NULL,
  t_with_df = TRUE,
  ...,
  labels = NULL
) {
  local_call_labels(labels, column_formats, fit)
  check_model_class(fit, "apa_parameters", "aov")
  apa_anova(
    fit,
    starred = starred,
    bolded = bolded,
    column_formats = column_formats,
    ...
  )
}

#' @export
#' @rdname apa_parameters
apa_parameters.aovlist <- apa_parameters.aov

#' @export
#' @rdname apa_parameters
apa_parameters.afex_aov <- apa_parameters.aov

#' @export
#' @rdname apa_parameters
apa_parameters.mixed <- apa_parameters.aov

# Sums of squares and sphericity corrections of afex models ----

#' Type of sums of squares of an afex model
#' @keywords internal
#' @noRd
afex_ss_type <- function(fit) {
  type <- attr(fit, "type")
  if (is.null(type)) {
    return(NA_integer_) # nocov
  }
  anova_ss_type(type)
}

#' Within-subjects factors whose effects get a sphericity correction (those
#' with more than two levels), formatted like the table's effect names
#' @keywords internal
#' @noRd
afex_corrected_factors <- function(fit, formatter) {
  within <- attr(fit, "within")
  if (length(within) == 0) {
    return(character(0))
  }
  factors <- names(within)[lengths(within) > 2]
  if (length(factors) == 0) {
    return(character(0))
  }
  formatter(factors)
}

# F tests of linear mixed models ----

#' Columns of mixed-model ANOVA tables
#' @keywords internal
#' @noRd
mixed_anova_parameters <- c(
  "Parameter",
  "df",
  "df_error",
  "F",
  "p",
  "Effect_Size"
)

#' Denominator df method named in the heading of an lmerTest ANOVA table
#' @keywords internal
#' @noRd
mixed_df_method <- function(tab) {
  heading <- paste(attr(tab, "heading", exact = TRUE), collapse = " ")
  if (grepl("Kenward", heading, fixed = TRUE)) {
    return("kenward")
  }
  if (grepl("Satterthwaite", heading, fixed = TRUE)) {
    return("satterthwaite")
  }
  NA_character_
}

#' ANOVA table of a linear mixed model from an lmerTest ANOVA table (or of
#' another model with F tests on their own denominator degrees of freedom,
#' in the same form)
#' @param mixed whether the note describes the tests of a mixed model
#' @param model_sentences sentences that begin the note, or NULL
#' @keywords internal
#' @noRd
apa_anova_mixed <- function(
  tab,
  anova_parameters,
  effect_size,
  partial,
  generalized,
  ci,
  starred,
  bolded,
  column_formats,
  ss_type = NA,
  df_method = NA,
  mixed = TRUE,
  model_sentences = NULL,
  n = NULL,
  call = rlang::caller_env()
) {
  if (is.null(column_formats)) {
    column_formats <- the$column_formats
  }
  names(anova_parameters) <- NULL

  if (!is.null(effect_size)) {
    effect_size <- match.arg(effect_size, c("eta", "omega", "epsilon"))
    if (isTRUE(generalized)) {
      cli::cli_abort(
        "Generalized effect sizes are not available for mixed models. Use {.code generalized = FALSE}.",
        call = call
      )
    }
    if (!isTRUE(partial)) {
      cli::cli_abort(
        "Only partial effect sizes are available for mixed models. Use {.code partial = TRUE}.",
        call = call
      )
    }
  }
  column_formats <- es_ci_format(column_formats)
  show_ci <- "CI" %in% anova_parameters && !is.null(effect_size)

  d <- tibble::tibble(
    Parameter = rownames(tab),
    Sum_Squares = tab[["Sum Sq"]],
    Mean_Square = tab[["Mean Sq"]],
    df = tab[["NumDF"]],
    df_error = tab[["DenDF"]],
    F = tab[["F value"]],
    p = tab[["Pr(>F)"]]
  )

  # Partial effect sizes from F and its degrees of freedom
  es_col <- NA_character_
  if (!is.null(effect_size)) {
    es_fun <- switch(
      effect_size,
      eta = effectsize::F_to_eta2,
      omega = effectsize::F_to_omega2,
      epsilon = effectsize::F_to_epsilon2
    )
    d_es <- es_fun(
      d$F,
      d$df,
      d$df_error,
      ci = if (show_ci) ci else NULL,
      alternative = "two.sided"
    ) |>
      tibble::as_tibble()
    es_col <- intersect(colnames(d_es), anova_es_columns)[1]
    d[[es_col]] <- d_es[[es_col]]
    if (show_ci) {
      d[c("CI_low", "CI_high")] <- f_es_ci(effect_size, d$F, d$df, d$df_error, ci)
      d$CI <- ci
    }
  }
  if (is.na(es_col)) {
    anova_parameters <- setdiff(anova_parameters, c("Effect_Size", "CI"))
  } else {
    anova_parameters[anova_parameters == "Effect_Size"] <- es_col
    if (!("CI_low" %in% colnames(d))) {
      anova_parameters <- setdiff(anova_parameters, "CI")
    }
  }

  d$Parameter <- gsub(":", " \u00D7 ", d$Parameter, fixed = TRUE)

  # Each effect has its own denominator degrees of freedom
  if (column_formats$Parameter@header == "Variable") {
    column_formats$Parameter@header <- "Effect"
    column_formats$Parameter@latex <- "Effect"
  }
  if (!is.null(column_formats$df)) {
    column_formats$df@header <- "*df*~effect~"
    column_formats$df@latex <- "$df_{\\text{effect}}$"
  }
  if (!is.null(column_formats$df_error)) {
    column_formats$df_error@header <- "*df*~error~"
    column_formats$df_error@latex <- "$df_{\\text{error}}$"
  }

  d_new <- format_apa_parameters(
    d,
    predictor_parameters = anova_parameters,
    starred = starred,
    bolded = bolded,
    column_formats = column_formats,
    t_with_df = FALSE,
    text = list(kind = "anova")
  )

  attr(d_new, "apa_note") <- anova_note_record(
    ss_type = ss_type,
    abbreviations = attr(d_new, "apa_note", exact = TRUE)$abbreviations,
    starred = anova_marked(starred, anova_parameters),
    bolded = anova_marked(bolded, anova_parameters),
    mixed = mixed,
    df_method = df_method,
    effect_size_header = if (is.na(es_col)) NULL else column_formats[[es_col]]@header,
    model_sentences = model_sentences,
    n = n
  )

  as_apa7_tbl(d_new)
}

# Sample sizes of ANOVA notes ----

#' The *N* sentence of a repeated-measures design: "*N* = 16." when each
#' subject has one observation, otherwise "*N* = 48 observations (Id: 16
#' clusters)." as for mixed models (NOTE-6)
#' @keywords internal
#' @noRd
repeated_n_sentence <- function(n_obs, n_ids, id) {
  if (is.null(id) || is.na(n_ids) || n_obs <= n_ids) {
    return(n_sentence(n_obs))
  }
  n_sentence(
    n_obs,
    paste0(
      " observations (",
      cluster_label(id, the$variable_name_formatter),
      ": ",
      format(n_ids, big.mark = ","),
      " clusters)"
    )
  )
}

#' *N* of a repeated-measures `aov` model, from the degrees of freedom of its
#' strata: all of them for the observations, and the subjects' stratum (the
#' first one after the intercept) for the subjects
#' @keywords internal
#' @noRd
aovlist_n_sentence <- function(fit) {
  df <- vapply(
    fit,
    \(s) as.numeric(s$df.residual + sum(!is.na(s$coefficients))),
    numeric(1)
  )
  strata <- setdiff(names(fit), "(Intercept)")
  if (length(strata) == 0 || grepl(":", strata[1], fixed = TRUE) || strata[1] == "Within") {
    return(n_sentence(sum(df[names(df) != "(Intercept)"]) + 1))
  }
  repeated_n_sentence(
    n_obs = sum(df[names(df) != "(Intercept)"]) + 1,
    n_ids = df[[strata[1]]] + 1,
    id = strata[1]
  )
}

#' *N* of an afex ANOVA: subjects, and the cells of the within-subjects
#' design they give
#' @keywords internal
#' @noRd
afex_n_sentence <- function(fit) {
  n_ids <- NROW(fit$data$wide)
  if (n_ids == 0) {
    return(NULL)
  }
  if (length(attr(fit, "within")) == 0) {
    return(n_sentence(n_ids))
  }
  # afex averages each subject's observations in each cell of the
  # within-subjects design (idata has a row per cell)
  repeated_n_sentence(n_ids * NROW(fit$data$idata), n_ids, attr(fit, "id"))
}

#' *N* of an afex mixed model, from its full model
#' @keywords internal
#' @noRd
mixed_n_sentence <- function(fit) {
  full <- fit$full_model
  if (is.list(full) && !inherits(full, "merMod")) {
    full <- full[[length(full)]]
  }
  if (!inherits(full, "merMod")) {
    return(NULL)
  }
  model_n_sentence(full)
}

# Formatting ANOVA tables ----

#' Type of sums of squares as 1, 2, or 3
#' @keywords internal
#' @noRd
anova_ss_type <- function(type, call = rlang::caller_env()) {
  if (is.null(type)) {
    return(1)
  }
  if (is.character(type)) {
    type <- match(toupper(type), c("I", "II", "III", "1", "2", "3"))
    type <- ((type - 1) %% 3) + 1
  }
  if (length(type) != 1 || is.na(type) || !(type %in% 1:3)) {
    cli::cli_abort("{.arg type} must be 1, 2, or 3.", call = call)
  }
  as.integer(type)
}

#' Sentence about contrasts that make Type III tests hard to interpret
#'
#' In a Type III test, an effect that is part of an interaction is tested
#' where the contrasts of the other factors in the interaction are 0. That is
#' the average over their levels only with sum-to-zero contrasts; with R's
#' default, `contr.treatment`, it is their reference level.
#' @param fit fitted model with terms and factors
#' @param type 1, 2, or 3
#' @returns a sentence, or `NULL` when it does not apply
#' @keywords internal
#' @noRd
type3_contrasts_sentence <- function(fit, type) {
  if (type != 3) {
    return(NULL)
  }
  variables <- tryCatch(uncentered_factors(fit), error = function(e) character(0))
  if (length(variables) == 0) {
    return(NULL)
  }
  labels <- purrr::map_chr(variables, variable_name_formatter)
  paste0(
    "The contrasts of ", and_list(labels), " do not sum to zero, so tests of effects that are part of an interaction with ",
    if (length(labels) > 1) "them" else "it",
    " are not averaged over ",
    if (length(labels) > 1) "their" else "its",
    " levels."
  )
}

#' Factors that are part of an interaction and whose contrasts do not sum to
#' zero
#' @keywords internal
#' @noRd
uncentered_factors <- function(fit) {
  terms <- stats::terms(fit)
  in_terms <- attr(terms, "factors")
  interactions <- in_terms[, colSums(in_terms > 0) > 1, drop = FALSE]
  involved <- rownames(interactions)[rowSums(interactions > 0) > 0]
  used <- attr(stats::model.matrix(fit), "contrasts")
  frame <- stats::model.frame(fit)
  purrr::keep(intersect(gsub("`", "", involved, fixed = TRUE), gsub("`", "", names(used), fixed = TRUE)), \(v) {
    contrast <- used[[which(gsub("`", "", names(used), fixed = TRUE) == v)]]
    if (is.character(contrast)) {
      n_levels <- nlevels(as.factor(frame[[v]]))
      contrast <- get(contrast, mode = "function")(n_levels)
    }
    any(abs(colSums(as.matrix(contrast))) > 1e-8)
  })
}

#' Effect size column names from effectsize
#' @keywords internal
#' @noRd
anova_es_columns <- c(
  "Eta2",
  "Eta2_partial",
  "Eta2_generalized",
  "Omega2",
  "Omega2_partial",
  "Epsilon2",
  "Epsilon2_partial"
)

#' Labels for the error strata of repeated-measures models
#'
#' Strata such as "id" and "id:phase" become "Between subjects" and "Within
#' subjects". With more than one within-subjects stratum, the stratum's effect
#' is named (e.g., "Within subjects: Phase").
#' @keywords internal
#' @noRd
anova_stratum_labels <- function(strata, formatter) {
  within <- strata == "Within" | grepl(":", strata, fixed = TRUE)
  labels <- ifelse(within, "Within subjects", "Between subjects")
  within_strata <- unique(strata[within])
  if (length(within_strata) > 1) {
    effect <- sub("^[^:]*:", "", strata[within])
    labels[within] <- paste0(
      "Within subjects: ",
      formatter(gsub(":", " \u00D7 ", effect, fixed = TRUE))
    )
  }
  labels
}

#' Shared by `apa_anova` methods
#' @keywords internal
#' @noRd
apa_anova_table <- function(
  tab,
  anova_parameters,
  effect_size,
  partial,
  generalized,
  ci,
  residual_label,
  starred,
  bolded,
  column_formats,
  note = list(),
  ...,
  call = rlang::caller_env()
) {
  # Prevent warnings
  Parameter <- Group <- NULL
  note <- note_record("model_anova", !!!note)

  if (is.null(column_formats)) {
    column_formats <- the$column_formats
  }
  names(anova_parameters) <- NULL

  # Effect size options
  if (!is.null(effect_size)) {
    effect_size <- match.arg(effect_size, c("eta", "omega", "epsilon"))
  }
  if (isTRUE(generalized) && !identical(effect_size, "eta")) {
    cli::cli_abort("Generalized effect sizes are available only for {.code effect_size = \"eta\"}.", call = call)
  }
  anova_parameters <- drop_generalized_ci(anova_parameters, generalized, call = call)
  column_formats <- es_ci_format(column_formats)
  show_ci <- "CI" %in% anova_parameters && !is.null(effect_size)

  args <- list(tab, ...)
  if (!is.null(effect_size)) {
    args$es_type <- effect_size
    args$partial <- partial
    args$ci <- if (show_ci) ci else NULL
    if (show_ci) {
      args$alternative <- "two.sided"
    }
    if (isTRUE(generalized)) {
      args$generalized <- TRUE
    }
  }

  d <- do.call(parameters::model_parameters, args) |>
    lapply(identity) |>
    tibble::as_tibble() # lapply() drops parameters attributes

  # Only F-test source tables are supported
  if ("RSS" %in% colnames(d)) {
    cli::cli_abort(c(
      "This looks like a model comparison (e.g., {.code anova(m1, m2)}).",
      i = "Use {.fn apa_performance_comparison} for model comparisons."
    ), call = call)
  }
  if (!("F" %in% colnames(d))) {
    cli::cli_abort(
      "{.fn apa_anova} makes tables of {.emph F} tests, but this ANOVA table has none (e.g., a deviance table from a generalized linear model).",
      call = call
    )
  }

  # Error strata of repeated-measures models stay together, error term last
  has_strata <- "Group" %in% colnames(d)
  if (has_strata) {
    d <- d |>
      dplyr::arrange(
        match(Group, unique(Group)),
        Parameter == "Residuals"
      )
  }

  # Effect size and its confidence interval
  if (show_ci && !isTRUE(partial)) {
    anova_parameters <- drop_nonpartial_ci(anova_parameters, d$Parameter, repeated = has_strata, call = call)
  } else if (show_ci && identical(effect_size, "omega")) {
    anova_parameters <- drop_repeated_omega_ci(anova_parameters, has_strata, call = call)
  }
  es_col <- intersect(colnames(d), anova_es_columns)[1]
  if (is.na(es_col)) {
    anova_parameters <- setdiff(anova_parameters, c("Effect_Size", "CI"))
  } else {
    anova_parameters[anova_parameters == "Effect_Size"] <- es_col
    ci_low <- grep("_CI_low$", colnames(d), value = TRUE)
    ci_high <- grep("_CI_high$", colnames(d), value = TRUE)
    if (show_ci && length(ci_low) == 1 && length(ci_high) == 1) {
      d$CI_low <- d[[ci_low]]
      d$CI_high <- d[[ci_high]]
      d$CI <- ci
      if (effect_size != "eta") {
        # The error term of each effect is that of its stratum or outcome
        groups <- do.call(paste, c(list(rep("", nrow(d))), d[intersect(c("Group", "Response"), colnames(d))]))
        errors <- which(d$Parameter == "Residuals")
        n <- stats::ave(ifelse(d$Parameter == "(Intercept)", 0, d$df), groups, FUN = sum) + 1
        d[c("CI_low", "CI_high")] <- f_es_ci(
          effect_size,
          d$F,
          d$df,
          d$df[errors[match(groups, groups[errors])]],
          ci,
          n = n
        )
      }
    } else {
      anova_parameters <- setdiff(anova_parameters, "CI")
    }
  }

  # Source labels
  d$Parameter <- ifelse(
    d$Parameter == "Residuals",
    residual_label,
    gsub(":", " \u00D7 ", d$Parameter, fixed = TRUE)
  )
  if (column_formats$Parameter@header == "Variable") {
    column_formats$Parameter@header <- "Source"
    column_formats$Parameter@latex <- "Source"
  }

  stratum_labels <- if (has_strata) {
    anova_stratum_labels(d$Group, column_formats$Parameter@formatter)
  }

  d_new <- format_apa_parameters(
    d,
    predictor_parameters = anova_parameters,
    starred = starred,
    bolded = bolded,
    column_formats = column_formats,
    t_with_df = FALSE,
    text = list(
      kind = "anova",
      df_error = anova_error_df(d),
      heading = stratum_labels
    )
  )
  # Stratum rows are added with bind_rows(), which drops attributes
  abbreviations <- attr(d_new, "apa_note", exact = TRUE)$abbreviations

  if (has_strata) {
    text <- attr(d_new, "apa7_text", exact = TRUE)
    d_new <- add_stratum_rows(d_new, stratum_labels)
    text$n_rows <- nrow(d_new)
    attr(d_new, "apa7_text") <- text
  }

  attr(d_new, "apa_note") <- anova_note_record(
    ss_type = if (is.null(note$ss_type)) NA else note$ss_type,
    abbreviations = abbreviations,
    starred = anova_marked(starred, anova_parameters),
    bolded = anova_marked(bolded, anova_parameters),
    n = note$n,
    contrasts_sentence = note$contrasts
  )

  as_apa7_tbl(d_new)
}

#' Degrees of freedom of the error term of each row of a source table: the
#' error row of the table, or of the row's stratum
#' @param d source table, with the error rows' `F` missing
#' @keywords internal
#' @noRd
anova_error_df <- function(d) {
  stratum <- if ("Group" %in% colnames(d)) d$Group else rep(1, nrow(d))
  error <- is.na(d$F)
  vapply(
    seq_len(nrow(d)),
    \(i) {
      df <- d$df[error & stratum == stratum[i]]
      # Without a single error row, the test's error term is not known
      if (length(df) == 1) as.numeric(df) else NA_real_
    },
    numeric(1)
  )
}

#' Insert a heading row before each error stratum and indent its rows
#' @keywords internal
#' @noRd
add_stratum_rows <- function(d, labels) {
  source_col <- colnames(d)[1]
  d[[source_col]] <- paste0("\u2003", d[[source_col]])
  pieces <- split(seq_len(nrow(d)), factor(labels, levels = unique(labels)))
  rows <- purrr::imap(pieces, \(i, label) {
    heading <- d[1, ]
    heading[1, ] <- NA
    heading[[source_col]] <- label
    dplyr::bind_rows(heading, d[i, ])
  })
  out <- dplyr::bind_rows(rows)
  out[is.na(out)] <- ""
  out
}

# Effect size intervals ----

#' Format effect size intervals like effect sizes: no leading zero, and
#' decimals kept even when a bound is exactly 0 (e.g., \[.00, .52\])
#' @keywords internal
#' @noRd
es_ci_format <- function(column_formats) {
  if (!is.null(column_formats$CI)) {
    column_formats$CI@formatter <- \(l, u, accuracy = the$accuracy, ...) {
      ci_md(
        align_chr(l, accuracy = accuracy, trim_leading_zeros = TRUE, format_integers = TRUE),
        align_chr(u, accuracy = accuracy, trim_leading_zeros = TRUE, format_integers = TRUE),
        missing = is.na(l) | is.na(u)
      )
    }
  }
  column_formats
}

#' Generalized eta squared intervals from effectsize can exclude the point
#' estimate, so they are not shown
#' @keywords internal
#' @noRd
drop_generalized_ci <- function(anova_parameters, generalized, call = rlang::caller_env()) {
  if (isTRUE(generalized) && "CI" %in% anova_parameters) {
    cli::cli_warn(c(
      "Confidence intervals are not shown for generalized eta squared, because those computed by effectsize can exclude the point estimate.",
      i = "Use {.code generalized = FALSE} for intervals of partial eta squared."
    ), call = call)
    anova_parameters <- setdiff(anova_parameters, "CI")
  }
  anova_parameters
}

#' Interval of omega squared or epsilon squared from that of partial eta
#' squared
#'
#' The limits of the noncentrality parameter come from the observed *F*, and
#' are then converted to the metric of the effect size (Steiger, 2004).
#' effectsize (1.0.3) instead uses the *F*
#' that corresponds to omega or epsilon squared, whose bias correction makes
#' it smaller than the observed *F*. Those intervals are too low (e.g., \[0, 0\]
#' for every *F* below 1), and cover small effects too rarely.
#'
#' Both estimates replace the noncentrality parameter with *df*(*F* - 1), so
#' the interval contains the estimate.
#' @param low,high limits of partial eta squared
#' @param df,df_error degrees of freedom of the effect and its error
#' @param n sample size. By default, that of a design with one effect
#' @returns tibble with `CI_low` and `CI_high`
#' @keywords internal
#' @noRd
unbiased_es_ci <- function(effect_size, low, high, df, df_error, n = NULL) {
  total <- if (effect_size == "omega") n %||% (df + df_error + 1) else df + df_error
  convert <- function(eta) {
    ncp <- df_error * eta / (1 - eta)
    ncp / (ncp + total)
  }
  tibble::tibble(CI_low = convert(low), CI_high = convert(high))
}

#' Interval of a partial effect size from *F* and its degrees of freedom
#' @param effect_size `"eta"`, `"omega"`, or `"epsilon"`
#' @param f *F*, missing for rows without a test
#' @inheritParams unbiased_es_ci
#' @returns tibble with `CI_low` and `CI_high`
#' @keywords internal
#' @noRd
f_es_ci <- function(effect_size, f, df, df_error, ci, n = NULL) {
  tests <- !is.na(f)
  eta <- effectsize::F_to_eta2(
    f[tests],
    df[tests],
    df_error[tests],
    ci = ci,
    alternative = "two.sided"
  )
  limits <- tibble::tibble(CI_low = rep(NA_real_, length(f)), CI_high = NA_real_)
  limits[tests, ] <- if (effect_size == "eta") {
    tibble::tibble(CI_low = eta$CI_low, CI_high = eta$CI_high)
  } else {
    unbiased_es_ci(effect_size, eta$CI_low, eta$CI_high, df[tests], df_error[tests], n[tests])
  }
  limits
}

#' The denominator of omega squared in repeated-measures designs includes the
#' differences between subjects, so *F* does not give its interval
#' @keywords internal
#' @noRd
drop_repeated_omega_ci <- function(anova_parameters, repeated, call = rlang::caller_env()) {
  if (repeated && "CI" %in% anova_parameters) {
    cli::cli_warn(c(
      "Confidence intervals are not shown for omega squared in repeated-measures designs, because those computed by effectsize are inaccurate.",
      i = "Use {.code effect_size = \"eta\"} or {.code effect_size = \"epsilon\"} for effect sizes with intervals."
    ), call = call)
    anova_parameters <- setdiff(anova_parameters, "CI")
  }
  anova_parameters
}

#' effectsize computes the intervals of non-partial effect sizes as if the
#' other effects were error, so they are shown only when there are none
#' (easystats/effectsize#770)
#' @param effects names of the rows of the ANOVA table
#' @param repeated whether there are repeated measures, whose differences
#'   between subjects are also counted as error
#' @keywords internal
#' @noRd
drop_nonpartial_ci <- function(anova_parameters, effects, repeated = FALSE, call = rlang::caller_env()) {
  effects <- setdiff(effects, c("Residuals", "(Intercept)"))
  if (length(effects) > 1 || repeated) {
    cli::cli_warn(c(
      "Confidence intervals are not shown for non-partial effect sizes in this design, because those computed by effectsize are too wide.",
      i = "Use {.code partial = TRUE} for intervals of partial effect sizes."
    ), call = call)
    anova_parameters <- setdiff(anova_parameters, "CI")
  }
  anova_parameters
}
