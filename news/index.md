# Changelog

## apa7 (development version)

### Highlights

This version corrects some results of earlier versions. **If you have
reported tables with any of the following, make them again and
compare:**

- Lists of models that are not nested, or that have different outcomes,
  samples, or cases
- The marginal *R*² of mixed models
- Confidence intervals of *ω*² and *ε*²
- Standard errors clustered with a formula (`vcov = ~cluster`)
- Lists of models given `vcov`
- *p*-values of partial correlations, and of
  [`glm()`](https://rdrr.io/r/stats/glm.html) models with an estimated
  dispersion
- Degrees of freedom of the *F* tests of three or more nested models
- Tests of fixest models clustered with `vcov`

What is new:

- [`apa_text()`](https://wjschne.github.io/apa7/reference/apa_text.md)
  writes a result of a table in a sentence.
- [`choose_options()`](https://wjschne.github.io/apa7/reference/choose_options.md)
  asks about apa7’s settings one at a time, and gives the code that sets
  them.
- [`apa_pairwise()`](https://wjschne.github.io/apa7/reference/apa_pairwise.md)
  makes post hoc tables,
  [`apa_agreement()`](https://wjschne.github.io/apa7/reference/apa_agreement.md)
  tables of agreement between raters, and
  [`apa_balance()`](https://wjschne.github.io/apa7/reference/apa_balance.md)
  tables of covariate balance.
- Models can go side by side, for one outcome or several, and predictors
  can go under headings.
- [`apa_cor()`](https://wjschne.github.io/apa7/reference/apa_cor.md) can
  compare two samples, show correlations within and between groups, or
  relate two sets of variables, and can show reliabilities.
- Equivalence tests in
  [`apa_htest()`](https://wjschne.github.io/apa7/reference/apa_htest.md),
  [`apa_parameters()`](https://wjschne.github.io/apa7/reference/apa_parameters.md),
  and
  [`apa_contrasts()`](https://wjschne.github.io/apa7/reference/apa_means.md),
  and robust tests of trimmed means in
  [`apa_htest()`](https://wjschne.github.io/apa7/reference/apa_htest.md)
- Tables of panel, robust mixed, Firth logistic, conditional logistic,
  mixed-effects Cox, rms, and weighted (WeightIt) models, and of emmeans
  and marginaleffects output

### Changes that can affect existing tables

- Lists of mixed models
  ([`lmer()`](https://rdrr.io/pkg/lme4/man/lmer.html),
  [`glmer()`](https://rdrr.io/pkg/lme4/man/glmer.html), `glmmTMB()`,
  `lme()`), `gls()`, `coxme()`, multivariate
  [`lm()`](https://rdrr.io/r/stats/lm.html), metafor, and pooled
  (`mice`) models have no test of the change in fit for a model that is
  not nested with the one before it (e.g., `y ~ a + b` and then
  `y ~ c`). **Remove any such tests from earlier versions**, which mean
  nothing. The note says why the test is missing. Models are nested if
  the predictors of one can produce those of the other, so a line and a
  curve (`poly(x, 2)`) are compared, now also in lists of
  [`lm()`](https://rdrr.io/r/stats/lm.html),
  [`glm()`](https://rdrr.io/r/stats/glm.html), and similar models.

- The marginal *R*² of mixed models
  ([`lmer()`](https://rdrr.io/pkg/lme4/man/lmer.html),
  [`glmer()`](https://rdrr.io/pkg/lme4/man/glmer.html), `glmmTMB()`,
  `lme()`, and `clmm()`) always takes the random effects into account,
  and the conditional *R*² and ICC are shown when a random-effect
  variance is near 0. **Check the marginal *R*² of mixed models whose
  tables had no conditional *R*².** Before, if one of several variances
  was 0, or a correlation of random effects was 1 or −1, the marginal
  *R*² was computed as if the model had no random effects, so it was too
  large. This also happened to models without such problems when the
  outcome had small units: for a random-slope model of
  [`lme4::sleepstudy`](https://rdrr.io/pkg/lme4/man/sleepstudy.html),
  the marginal *R*² was .28 with reaction times in milliseconds, but .58
  in seconds, because the easystats packages compare the variances with
  a fixed limit. The averages of pooled mixed models (`mice`), which
  were left out in these cases, are now shown. Coefficients and tests
  were not affected.

- Confidence intervals of *ω*² and *ε*² (`effect_size = "omega"` or
  `"epsilon"`) are computed from the observed *F* (Steiger, 2004) in
  [`apa_anova()`](https://wjschne.github.io/apa7/reference/apa_anova.md)
  tables with a `"CI"` column and in one-way tests of
  [`apa_htest()`](https://wjschne.github.io/apa7/reference/apa_htest.md),
  which show them by default. **Replace any such intervals from earlier
  versions.** They came from effectsize, which computes them from a
  smaller *F*, so they were too low: whenever *F* was below 1 they were
  \[.00, .00\], and they could include 0 when *F* was significant. In
  simulated samples of 80 cases, 95% intervals contained a true effect
  of .05 only 83% of the time. In repeated-measures designs, *ω*² no
  longer has an interval, because its denominator includes the
  differences between subjects, which *F* does not reflect. The effect
  sizes themselves, and the intervals of *η*², have not changed.

- `vcov = ~cluster` (e.g., `apa_parameters(fit, vcov = ~school)`) gives
  cluster-robust standard errors for
  [`lm()`](https://rdrr.io/r/stats/lm.html),
  [`glm()`](https://rdrr.io/r/stats/glm.html), `polr()`, `clm()`,
  `ivreg()`, zero-inflated, hurdle, multivariate, and rms models, and
  the note names the clusters. Before, the formula was ignored without a
  warning: the table had the ordinary standard errors, tests, and
  *p*-values, and the note of most models said that the standard errors
  were “from a user-supplied covariance matrix”. **Check tables made
  this way.** Tables made with
  `vcov = "vcovCL", vcov_args = list(cluster = ~school)`, and those of
  fixest models, were right. Models that cannot use a formula give an
  error, and quantile regressions, additive models, and generalized
  estimating equations warn that they ignore `vcov`.

- Lists of models of different outcomes (e.g., the same predictors of
  several outcomes) or of different samples (e.g., a model for men and
  one for women) show each model’s fit without changes in fit or tests,
  and the note says so, in
  [`apa_parameters()`](https://wjschne.github.io/apa7/reference/apa_parameters.md)
  and
  [`apa_performance_comparison()`](https://wjschne.github.io/apa7/reference/apa_performance_comparison.md).
  **Check tables of such lists of mixed, `gls`, `gam`, `rq`, fixest,
  `plm`, `ivreg`, `lm_robust`, survey-weighted, robust mixed, Firth
  logistic, multivariate, and pooled models.** Before, they had tests
  that meant nothing, such as a likelihood ratio test of a model of one
  outcome against a model of another. Lists of
  [`lm()`](https://rdrr.io/r/stats/lm.html),
  [`glm()`](https://rdrr.io/r/stats/glm.html), and most other models
  gave an error.
  [`apa_text()`](https://wjschne.github.io/apa7/reference/apa_text.md)
  reports the fit of each model.

- Lists of models that were fit to different cases, usually because a
  predictor of the larger model has missing values, show each model’s
  fit without changes in fit or tests, with a warning that says how to
  compare them. **Check tables of nested models with different numbers
  of cases.** Before, lists of
  [`lm()`](https://rdrr.io/r/stats/lm.html),
  [`glm()`](https://rdrr.io/r/stats/glm.html), and most other models
  gave an unclear error (“don’t have the same data”), but mixed, `gls`,
  `gam`, `rq`, fixest, and other models were compared without a warning.
  Likelihood ratio tests and changes in *R*² are not valid for such
  models.

- `apa7_defaults(number_formatter = )` and
  `apa7_defaults(trim_leading_zero = )` change the numbers in tables, as
  documented: coefficients, standard errors, test statistics, and fit
  statistics use `number_formatter`, and standardized coefficients,
  correlations, and *R*² use `trim_leading_zero`. Before, the column
  formats kept the default formatters, so these settings changed only a
  few values (e.g., in `lavaan` fit tables and Bayes factor tables).
  **Check tables made after setting either one.**

- Tjur’s *R*² of logistic regressions fit with case weights
  (`glm(weights = )`) counts each case by its weight, so it is the same
  for a row with a weight of 5 as for 5 rows. Before, the weights were
  ignored. The *R*² of weighted Gaussian
  [`glm()`](https://rdrr.io/r/stats/glm.html) models also uses the
  weights, as that of [`lm()`](https://rdrr.io/r/stats/lm.html) does.

- Lists of models without a constant (e.g., `y ~ 0 + x`) say in their
  notes that the first model is tested against a model with no
  predictors. Before, the notes said that it was compared with a model
  with only a constant. Models whose test needs that comparison (e.g.,
  mixed models), but do not contain a constant, have no test of the
  first model.

- Levels of confidence that are not whole percentages are not rounded in
  headers (e.g., “97.5% CI” instead of “98% CI”).

- Lists of [`lm()`](https://rdrr.io/r/stats/lm.html),
  [`glm()`](https://rdrr.io/r/stats/glm.html),
  [`ivreg::ivreg()`](https://zeileis.github.io/ivreg/reference/ivreg.html),
  fixest, ordinal (`polr`, `clm`, `clmm`), `survreg`, Tobit, `gls`,
  zero-inflated, and hurdle models given `vcov` (e.g.,
  `apa_parameters(list(m1, m2), vcov = "HC3")` for
  [`lm()`](https://rdrr.io/r/stats/lm.html) models) test the change in
  fit with the same standard errors as the coefficients. Before, the
  coefficients had robust standard errors, but the tests (and the stars
  of Δ*R*²) were the ordinary ones, and the note did not say so. The
  tests are now Wald tests, as the note says. The tests of multivariate,
  `lmrob`, and mixed models still do not use `vcov`, and their notes say
  that.
  [`apa_performance_comparison()`](https://wjschne.github.io/apa7/reference/apa_performance_comparison.md)
  has new arguments, `vcov` and `vcov_args`, for the same tests.

- Lists of pooled [`lm()`](https://rdrr.io/r/stats/lm.html) and
  [`glm()`](https://rdrr.io/r/stats/glm.html) models after multiple
  imputation (`mice`) test one added coefficient with its own pooled
  degrees of freedom, so that the test of the change agrees with the
  coefficient’s *t* test (*F* = *t*², with the same *p*). Before, the
  degrees of freedom came from a formula of
  [`mice::D1()`](https://amices.org/mice/reference/D1.html) that is not
  valid for few imputations: with mice’s default of 5, the denominator
  *df* was always 4 (and with fewer, the table could show *F*(1, NA)),
  whatever the data (e.g., *F*(1, 4) = 7.46, *p* = .052, for a
  coefficient with *t*(9.43) = 2.73, *p* = .022). With many imputations,
  the *df* change slightly. Tests of several coefficients are those of
  [`mice::D1()`](https://amices.org/mice/reference/D1.html), as before,
  but are left out, with a warning, when there are too few imputations
  for its formula.

- Notes of pooled models made with
  [`mice::as.mira()`](https://amices.org/mice/reference/as.mira.html) no
  longer say that mice imputed the missing values, because another
  package may have done so.

- [`apa_performance()`](https://wjschne.github.io/apa7/reference/apa_performance.md)
  labels the test of the moderators of a meta-regression *F*_(M), with
  both degrees of freedom, when the coefficients have *t* tests (e.g.,
  `metafor::rma(test = "knha")`). Before, the *F* statistic was labeled
  *Q*_(M), which is a chi-squared test. The values are the same.

- `se` reaches every test of lists of
  [`quantreg::rq()`](https://rdrr.io/pkg/quantreg/man/rq.html) and
  [`gee::gee()`](https://rdrr.io/pkg/gee/man/gee.html) models in
  [`apa_parameters()`](https://wjschne.github.io/apa7/reference/apa_parameters.md).
  Before, tests shown in columns (`performance_layout = "columns"`) or
  chosen with `performance_parameters` used the default standard errors.
  [`apa_performance_comparison()`](https://wjschne.github.io/apa7/reference/apa_performance_comparison.md)
  has a new argument, `se`, for the same tests.

- Notes of mixed models (`lmer`, `glmer`, `lme`, `glmmTMB`) and robust
  regressions (`rlm`, `lmrob`, `glmrob`) say when `vcov` changed the
  standard errors. Before, they did not say so, or described the model’s
  own standard errors.

- Notes of Cox, conditional logistic, multinomial, beta, and Tobit
  regressions no longer name robust standard errors that the table does
  not have. These models ignore `vcov = "HC1"` and similar values (with
  a warning), so the standard errors were the ordinary ones, but the
  note said they were robust.

- [`apa_parameters()`](https://wjschne.github.io/apa7/reference/apa_parameters.md)
  tests the coefficients of fixest models with the degrees of freedom
  that go with `vcov`. Before, clustering with `vcov` (e.g.,
  `vcov = ~school`) gave the right standard errors, but the *t* tests
  and confidence intervals used the residual degrees of freedom instead
  of the number of clusters minus 1, so *p* could be much too small.
  Models fit with clustered standard errors were not affected.

- Lists of models of different kinds show each model’s fit without
  changes in fit or tests, and the note says so, in
  [`apa_parameters()`](https://wjschne.github.io/apa7/reference/apa_parameters.md)
  and
  [`apa_performance_comparison()`](https://wjschne.github.io/apa7/reference/apa_performance_comparison.md).
  Before, some had tests that meant nothing, such as a likelihood ratio
  test of a parametric survival model against a Cox model, an ordinary
  *F* test of a robust regression against an `lm` model, or an *F* test
  of a mixed model against an `lm` model. This also applies to `glm`
  models with different links or distributions. Poisson and negative
  binomial models are still tested against each other.

- [`apa_performance_comparison()`](https://wjschne.github.io/apa7/reference/apa_performance_comparison.md)
  compares every model when models of S4 classes (e.g.,
  [`lme4::lmer()`](https://rdrr.io/pkg/lme4/man/lmer.html) fits) are
  given as separate arguments (`apa_performance_comparison(m1, m2)`).
  Before, the table showed only the first model’s fit, without tests; a
  list of models (`apa_performance_comparison(list(m1, m2))`) was not
  affected.

- `apa_anova(partial = FALSE)` leaves out the confidence intervals of
  *η*², *ω*², and *ε*², with a warning, in designs with more than one
  effect or with repeated measures. effectsize computes them as if the
  other effects were error, so they were too wide and could include 0
  when the *F* test was clearly significant (e.g., \[.00, .21\] for an
  effect with *p* \< .001). The effect sizes were correct and have not
  changed. Partial effect sizes (the default) and one-way
  between-subjects designs keep their intervals.

- Lists of Cox models
  ([`survival::coxph()`](https://rdrr.io/pkg/survival/man/coxph.html))
  in
  [`apa_parameters()`](https://wjschne.github.io/apa7/reference/apa_parameters.md)
  define the first model’s test as a test “from a model with no
  predictors”, since Cox models have no constant. Before, the note said
  “from a model with only a constant”.

- *p*-values are rounded correctly. Before,
  [`apa_p()`](https://wjschne.github.io/apa7/reference/apa_p.md), which
  formats the *p*-values of every table, rounded twice, so about 1 in 20
  was off by one in the last digit shown (e.g., *p* = .00253 was shown
  as .002 on Windows, and *p* = .27456 as .28), and some were shown
  differently on Windows than on other platforms. Halves are now rounded
  up everywhere (.0025 is .003). Stars and bold were correct, because
  they use the *p*-values before rounding.

- Likelihood ratio tests of nested mixed models fit by restricted
  maximum likelihood (REML, the default of
  [`lme4::lmer()`](https://rdrr.io/pkg/lme4/man/lmer.html) and
  [`nlme::lme()`](https://rdrr.io/pkg/nlme/man/lme.html)) refit the
  models by maximum likelihood first when their fixed effects differ.
  Before, the *χ*² of
  [`apa_performance_comparison()`](https://wjschne.github.io/apa7/reference/apa_performance_comparison.md)
  and of the test rows of lists of models in
  [`apa_parameters()`](https://wjschne.github.io/apa7/reference/apa_parameters.md)
  came from
  [`performance::test_likelihoodratio()`](https://easystats.github.io/performance/reference/test_performance.html),
  which does not refit them. The difference is small in large samples,
  but with few clusters it can change *p* noticeably (e.g., .04 instead
  of .03), and for `glmmTMB` models with `REML = TRUE` it was larger,
  also in the test of the first model. Models that differ only in their
  random effects are compared as
  [`anova()`](https://rdrr.io/r/stats/anova.html) compares them: by
  maximum likelihood for `lme4` models, and by REML for `lme` and
  `glmmTMB` models. Models fit by maximum likelihood, including
  generalized linear mixed models, are not affected.

- Generalized linear models
  ([`glm()`](https://rdrr.io/r/stats/glm.html)) have the *p*-values,
  tests, and information criteria of
  [`summary()`](https://rdrr.io/r/base/summary.html),
  [`anova()`](https://rdrr.io/r/stats/anova.html), and
  [`AIC()`](https://rdrr.io/r/stats/AIC.html). Models with a fixed
  dispersion (e.g., logistic and Poisson regression) were affected only
  if the outcome was computed in the formula. Before:

  - With an estimated dispersion (Gamma, inverse Gaussian, Gaussian, and
    quasi families),
    [`apa_parameters()`](https://wjschne.github.io/apa7/reference/apa_parameters.md)
    showed *t* with its degrees of freedom but took *p* from the normal
    distribution, so *p* was too small in small samples (e.g., .06
    instead of .08 with *N* = 15).
  - The *F* tests that compare such models (except Gaussian ones) used
    another estimate of the dispersion (e.g., *F* = 3.82 instead of
    3.39), and those of quasi-binomial models were left out.
  - Models whose outcome is computed in the formula (e.g.,
    `status == 2 ~ age`, `factor(status) ~ age`, or `I(k + 1) ~ age`)
    could have an infinite or wrong *AIC* and *BIC*, and a wrong
    likelihood ratio test or none. *AIC* and *BIC* of GAMs
    ([`mgcv::gam()`](https://rdrr.io/pkg/mgcv/man/gam.html)) with such
    outcomes were wrong in the same way, and so was the *R*² of Gaussian
    and inverse Gaussian GLMs.
  - Binomial models of counts with the failures computed from a number,
    such as `cbind(k, 8 - k)`, had an infinite or wrong *AIC* and *BIC*
    and no likelihood ratio test.
  - [`apa_performance_comparison()`](https://wjschne.github.io/apa7/reference/apa_performance_comparison.md)
    stopped with an error for binomial models of counts, which have no
    *R*².

- Partial correlations in `apa_cor(partial = TRUE)` are tested with
  degrees of freedom that count the control variables (*N* - 2 - *k*),
  so a partial Pearson correlation has the *p*-value of the coefficient
  in the corresponding regression. Before, the *p*-values were those of
  [`correlation::correlation()`](https://easystats.github.io/correlation/reference/correlation.html),
  which (through version 0.8.8) uses *N* - 2 whatever the number of
  control variables, so they were too small (e.g., .122 instead of .135
  for `mpg` and `cyl` in `mtcars[1:4]`), most of all with many variables
  and few cases. The correlations have not changed, but some stars may.
  Output of `correlation::correlation(partial = TRUE)` given to
  [`apa_cor()`](https://wjschne.github.io/apa7/reference/apa_cor.md) is
  corrected too. Partial rank correlations (e.g., Spearman) and
  multilevel correlations keep the tests of the correlation package. Too
  few cases to test the partial correlations give an error.

- The *F* tests of three or more nested linear models show the error
  degrees of freedom that the tests use: those of the largest model,
  whose residual mean square is the error term of every test, as in
  [`anova()`](https://rdrr.io/r/stats/anova.html). Before,
  [`apa_performance_comparison()`](https://wjschne.github.io/apa7/reference/apa_performance_comparison.md)
  tables with a `df` column, and the test rows of lists of models in
  [`apa_parameters()`](https://wjschne.github.io/apa7/reference/apa_parameters.md),
  showed each model’s own residual degrees of freedom (e.g., *F*(1, 29)
  instead of *F*(1, 27)). GLMs with an estimated dispersion are also
  affected. *F* and *p* were correct and have not changed, and neither
  have comparisons of two models listed from smaller to larger. Check
  the degrees of freedom of comparisons you have reported.

- [`apa_performance_comparison()`](https://wjschne.github.io/apa7/reference/apa_performance_comparison.md)
  compares meta-analyses (metafor) with likelihood ratio tests, as
  metafor’s [`anova()`](https://rdrr.io/r/stats/anova.html) does. The
  *F* tests it gave before were not valid for these models. Models fit
  by REML are refit by maximum likelihood when their moderators differ.
  The table also has *τ*², the heterogeneity explained by the
  moderators, *AIC*, and *BIC*. Lists of meta-analyses in
  [`apa_parameters()`](https://wjschne.github.io/apa7/reference/apa_parameters.md)
  have the same tests, and can include a model without moderators.

- When mixed models and `gls` models fit by REML are refit by maximum
  likelihood for likelihood ratio tests, *AIC* and *BIC* are now from
  the refit models too, as in
  [`anova()`](https://rdrr.io/r/stats/anova.html), and the note says so.
  Before, they were from the likelihood at the REML estimates, which
  differs slightly. Notes of lists of models in
  [`apa_parameters()`](https://wjschne.github.io/apa7/reference/apa_parameters.md)
  say so, too.

- *AIC* and *BIC* of a single `gls` model fit by REML are from its
  restricted likelihood, as in
  [`AIC()`](https://rdrr.io/r/stats/AIC.html) and as for mixed models.

- *BIC* and *AICc* of Cox models use the number of events as the sample
  size, not the number of cases, as
  [`BIC()`](https://rdrr.io/r/stats/AIC.html) does and as apa7 does for
  mixed-effects Cox models.

- [`str_wrap_equal()`](https://wjschne.github.io/apa7/reference/str_wrap_equal.md)
  (and
  [`hanging_indent()`](https://wjschne.github.io/apa7/reference/hanging_indent.md)
  with `wrap_equal_width = TRUE`) finds the line breaks that make the
  lines most equal in width, in as few lines as possible, so some lines
  break in different places. Short last lines were common before. It
  also no longer stops with an error for empty text, inserts “NA” in
  long texts, or breaks web addresses at slashes, and it replaces every
  line break in the text rather than the first only.

- [`str_wrap_equal()`](https://wjschne.github.io/apa7/reference/str_wrap_equal.md)
  and
  [`hanging_indent()`](https://wjschne.github.io/apa7/reference/hanging_indent.md)
  have a `break_after` argument with the characters that lines can break
  after, besides spaces (e.g., `break_after = "_"` for names of
  variables). By default, lines now also break after dashes between
  words (e.g., “American–White”), as they do after slashes.
  `hanging_indent(whitespace_only = TRUE)` now breaks lines only at
  spaces when `wrap_equal_width = TRUE`, too.

- [`apa_htest()`](https://wjschne.github.io/apa7/reference/apa_htest.md)
  tables of one-sample and paired Bayes factor *t* tests
  ([`BayesFactor::ttestBF()`](https://rdrr.io/pkg/BayesFactor/man/ttestBF.html))
  measure *δ* from the mean under the null hypothesis (`mu`). Before,
  *δ* and its credible interval were measured from 0 whatever mean was
  tested, so they were wrong unless `mu` was 0. The Bayes factors were
  correct.

- [`apa_htest()`](https://wjschne.github.io/apa7/reference/apa_htest.md)
  labels inverted Bayes factors (e.g., `1 / ttestBF(x, y)`) BF₀₁, and
  shows the effect’s posterior. Before, they were labeled BF₁₀, with an
  effect of 0. A Bayes factor that compares two alternative hypotheses
  gives an error.

- Tables of Bayesian models have only coefficients and thresholds.
  Before,
  [`apa_parameters()`](https://wjschne.github.io/apa7/reference/apa_parameters.md)
  repeated the thresholds of `brms` ordinal models, had extra rows for
  [`rstanarm::stan_polr()`](https://mc-stan.org/rstanarm/reference/stan_polr.html)
  and for `rstanarm` models with a prior on *R*², and stopped with an
  error for
  [`rstanarm::stan_glm.nb()`](https://mc-stan.org/rstanarm/reference/stan_glm.html).
  Thresholds are named by the levels they separate, follow the
  predictors, and have no *pd* or odds ratio, as in other ordinal
  tables.

- Covariances of random effects in Bayesian models
  (`random_scale = "variance"`) are the medians of their posterior
  draws, with credible intervals. Before, they were computed from the
  medians of the correlation and *SD*s, without intervals.

- Notes of Bayesian tables name probit, ordinal, and beta regressions
  correctly, say which model has which priors in lists of models, and
  say when a `brms` model has predictors (e.g., of the residual *SD*)
  that are not shown.
  [`apa_performance()`](https://wjschne.github.io/apa7/reference/apa_performance.md)
  supports `brms` models with several outcomes, with an *R*² for each.

- Notes of mediation tables give the values of the covariates when
  effects are for given values (the `covariates` argument of
  [`mediation::mediate()`](https://rdrr.io/pkg/mediation/man/mediate.html)).

- [`p2stars()`](https://wjschne.github.io/apa7/reference/p2stars.md) and
  [`add_star_column()`](https://wjschne.github.io/apa7/reference/add_star_column.md)
  give the right stars for *p*-values that are text (e.g., formatted by
  [`apa_p()`](https://wjschne.github.io/apa7/reference/apa_p.md)). They
  gave most of them three stars before.

- [`add_star_column()`](https://wjschne.github.io/apa7/reference/add_star_column.md)
  puts each star column next to its own column when the columns are
  selected in a different order from the data. With `merge = TRUE`,
  empty cells stay empty instead of showing “NA”, and stars that are not
  superscripts are balanced at full size. Its `star` argument now has an
  effect.

- [`apa_p()`](https://wjschne.github.io/apa7/reference/apa_p.md) keeps
  the bound of text such as `"<.05"`, which it changed to \<.001, and
  returns `NA` for a missing value with `inline = TRUE`.
  [`apa_p_star_note()`](https://wjschne.github.io/apa7/reference/apa_p_star_note.md)
  shows thresholds below .001, which it showed as 0.

- [`align_chr()`](https://wjschne.github.io/apa7/reference/align_chr.md)
  leaves room for the missing decimal point of values such as “10” in a
  column with “11.5”, so that they line up. Its `center` can be any
  text, including `"("` and `"+"`.

- [`sci_md()`](https://wjschne.github.io/apa7/reference/sci_md.md)
  writes negative numbers by the same rules as positive ones, with a
  minus sign, and writes 0 and infinite values without a power of 10.

- [`add_break_columns()`](https://wjschne.github.io/apa7/reference/add_break_columns.md)
  can be used more than once on a table,
  [`separate_star_column()`](https://wjschne.github.io/apa7/reference/separate_star_column.md)
  accepts several columns, and
  [`matrix_display()`](https://wjschne.github.io/apa7/reference/matrix_display.md)
  makes valid LaTeX with `include_names = FALSE` and accepts
  `bracket = ""`.

- Notes of
  [`apa_contrasts()`](https://wjschne.github.io/apa7/reference/apa_means.md)
  tables with adjusted *p*-values say whether the confidence intervals
  are adjusted, and how. They are not with the default backend of
  modelbased, and are with its emmeans backend.

- Notes of
  [`apa_anova()`](https://wjschne.github.io/apa7/reference/apa_anova.md)
  tables with `type = 3` say when factors have contrasts that do not sum
  to zero (e.g., R’s default contrasts), because effects that are part
  of an interaction with them are then not tested as averages over their
  levels.

- The first model of a list of
  [`lme4::glmer()`](https://rdrr.io/pkg/lme4/man/glmer.html) or
  [`lme4::lmer()`](https://rdrr.io/pkg/lme4/man/lmer.html) models in
  [`apa_parameters()`](https://wjschne.github.io/apa7/reference/apa_parameters.md)
  is tested when the outcome is computed in the formula (e.g.,
  `status == 2`). Before, it had no test.

### New table functions

- [`apa_agreement()`](https://wjschne.github.io/apa7/reference/apa_agreement.md)
  makes tables of agreement between raters: Cohen’s kappa (with weights
  for ordered categories), Fleiss’ kappa for three or more raters, and
  intraclass correlations, with confidence intervals. The note says
  which kind was used, and
  [`apa_text()`](https://wjschne.github.io/apa7/reference/apa_text.md)
  writes a result in a sentence. See the new article, *Agreement Between
  Raters*.

- [`apa_balance()`](https://wjschne.github.io/apa7/reference/apa_balance.md)
  shows how similar groups are on their covariates before and after
  weighting
  ([`WeightIt::weightit()`](https://ngreifer.github.io/WeightIt/reference/weightit.html))
  or matching
  ([`MatchIt::matchit()`](https://kosukeimai.github.io/MatchIt/reference/matchit.html)):
  the mean of each group and standardized mean differences, from
  [`cobalt::bal.tab()`](https://ngreifer.github.io/cobalt/reference/bal.tab.html).
  Variance ratios and Kolmogorov–Smirnov statistics can be added
  (`statistics`), and the balance before weighting or matching can be
  left out (`unadjusted = FALSE`). Several groups have the largest
  difference between any two, and continuous treatments have
  correlations. Binary covariates have standardized differences like the
  others, unless `binary = "raw"`.
  [`apa_note()`](https://wjschne.github.io/apa7/reference/apa_note.md)
  names the method and the estimand and gives effective sample sizes. A
  new article, “Propensity Scores”, goes from the balance table to the
  treatment effect.

- [`apa_pairwise()`](https://wjschne.github.io/apa7/reference/apa_pairwise.md)
  makes post hoc tables: it compares every pair of groups, with one row
  per pair, of independent groups (`y ~ group`) or of conditions
  measured in the same blocks (`y ~ condition | id`). Several outcomes
  (`y1 + y2 ~ group`) each get a heading row with their pairs below.
  *p*-values are adjusted for multiple comparisons within each outcome
  (`p_adjust`, Hochberg’s method by default, as in WRS2), and each pair
  has an effect size with its confidence interval. The kinds of
  comparisons follow the omnibus tests of
  [`apa_htest()`](https://wjschne.github.io/apa7/reference/apa_htest.md):

  - `test = "t"` (default): Welch’s or Student’s *t* tests, or paired
    *t* tests, with the difference, its standard error and confidence
    interval, and Cohen’s *d* (or *d*_(av) and the other paired *d*s of
    [`apa_htest()`](https://wjschne.github.io/apa7/reference/apa_htest.md)).
  - `test = "wilcoxon"`: Wilcoxon rank-sum or signed-rank tests with
    rank-biserial correlations.
  - `test = "dunn"`: Dunn’s (1964) tests of the mean ranks of
    independent groups after a Kruskal–Wallis test, ranking all the
    groups together, with *z*, its *p*-value, and rank-biserial
    correlations. apa7 computes them itself, so they need no other
    package.
  - `test = "yuen"`: robust tests of trimmed means after
    `apa_htest(test = "t1way")` or `"rmanova"`, Yuen’s *t* tests with
    the simultaneous intervals of
    [`WRS2::lincon()`](https://rdrr.io/pkg/WRS2/man/t1way.html) for
    independent groups and trimmed-mean *t* tests of the differences
    with the intervals of
    [`WRS2::rmmcp()`](https://rdrr.io/pkg/WRS2/man/rmanova.html) for
    conditions in the same blocks, with the robust standardized
    difference *d*_(R) of Algina et al. (2005). WRS2 does not return the
    *t* statistics and their *df*, so apa7 computes them with WRS2’s
    formulas.

  A new article, “Post Hoc Comparisons”, follows each omnibus test of
  [`apa_htest()`](https://wjschne.github.io/apa7/reference/apa_htest.md)
  with its
  [`apa_pairwise()`](https://wjschne.github.io/apa7/reference/apa_pairwise.md)
  table and explains the choice of `p_adjust`.

### New options for tables

- `apa_parameters(outcomes = "columns")` shows the regressions of a
  `lavaan` path model with predictors in rows and outcomes in columns,
  and the *R*² of each outcome below. The usual table, with a row for
  each path and the other parameters, is still the default.

- `apa_means(letters = TRUE)` marks which means differ with superscript
  letters: means that do not share a letter differ at *p* ≤ .05. The
  tests are those of
  [`apa_contrasts()`](https://wjschne.github.io/apa7/reference/apa_means.md),
  adjusted for multiple comparisons with `p_adjust` (e.g., `"tukey"`).
  With several variables in `by`, means are compared with the others
  under the same heading.

- Lists of models can go side by side in
  [`apa_parameters()`](https://wjschne.github.io/apa7/reference/apa_parameters.md),
  with `models = "columns"`: each model under a column spanner with its
  name, one row for each parameter, and the fit statistics and tests of
  change in rows below. It suits the same predictors of several outcomes
  and hierarchical regressions alike. To leave room, standardized
  coefficients and *t* or *z* are left out unless `predictor_parameters`
  includes them. Models stay in rows by default.

- [`apa_parameters()`](https://wjschne.github.io/apa7/reference/apa_parameters.md)
  takes a list of lists of models, such as
  `list(Reading = list(r1, r2), Math = list(m1, m2))`, for several
  models of each outcome. The models are side by side under a spanner
  for each outcome (`models = "columns"`) or in rows under a heading for
  each. Each model is compared only with the models of the same outcome.

- `apa_parameters(predictor_headings = )` puts predictors under
  headings, e.g.,
  `list(Controls = c("age", "sex"), "Level 2" = "team_size")`. It works
  for single models and for lists of models, in rows or side by side.

- [`apa_parameters()`](https://wjschne.github.io/apa7/reference/apa_parameters.md)
  can put the estimate and its standard error in one cell, e.g., 0.06
  (0.01), with `"Coefficient_SE"` in `predictor_parameters`. With
  `starred = "Coefficient"`, the stars go after the estimate.

- [`apa_performance_comparison()`](https://wjschne.github.io/apa7/reference/apa_performance_comparison.md)
  makes one table of several sequences of models (e.g., tests of
  measurement invariance by school and by sex), each under a heading,
  when it is given a named list of lists of models. `compare_with`
  chooses the model that each is compared with: the previous one
  (default), the first one, or, by name, any earlier one (e.g.,
  `compare_with = c(Strict = "Metric")`).

- [`apa_loadings()`](https://wjschne.github.io/apa7/reference/apa_loadings.md)
  takes multiple-group `lavaan` models (e.g., `group = "school"`), such
  as those of measurement invariance studies. Each group’s standardized
  loadings and their standard errors are under a column spanner, and the
  variables are under a heading for each factor. The note gives the size
  of each group and names the parameters constrained to be equal
  (`group.equal`). Before, these models gave an error.

- `apa_cor(columns = )` makes a table of the correlations between two
  sets of variables, with the variables in `columns` in the columns and
  the others in the rows. Each correlation can have its confidence
  interval beside it (`show_ci = TRUE`). Output of
  `correlation::correlation(x, y)`, which gave an error, makes the same
  table. `ci`, the confidence level, is now an argument of
  [`apa_cor()`](https://wjschne.github.io/apa7/reference/apa_cor.md).

- [`apa_cor()`](https://wjschne.github.io/apa7/reference/apa_cor.md)
  makes one table of two samples when it is given a named list of two
  data frames (e.g., `apa_cor(list(Men = d_men, Women = d_women))`): the
  correlations of the first are below the diagonal, and those of the
  second above it, with the means and standard deviations of each. The
  two can also be two kinds of correlations of the same variables, such
  as ordinary and partial correlations.

- `apa_cor(by = )` makes one table of the correlations within groups
  (below the diagonal) and between groups (above it) for clustered data,
  such as pupils in schools or daily reports of people. The summary
  columns have the *SD* within groups, the *SD* of the group means, and
  the intraclass correlation.

- [`apa_cor()`](https://wjschne.github.io/apa7/reference/apa_cor.md) can
  show reliabilities in parentheses on the diagonal, with `reliability`:
  a vector named by the variables (e.g., `c(Anxiety = .87)`) or a table
  made by
  [`apa_reliability()`](https://wjschne.github.io/apa7/reference/apa_reliability.md).
  The note says what they are (`reliability_coefficient`, e.g.,
  `"alpha"` or `"omega"`), and variables without one keep the dash.

- [`apa_descriptives()`](https://wjschne.github.io/apa7/reference/apa_descriptives.md)
  can show each statistic in its own column, with `summary_functions`
  (e.g., `c("n", "M", "SD", "Range", "Skewness")`, as in
  [`apa_cor()`](https://wjschne.github.io/apa7/reference/apa_cor.md)).
  With `by`, each group’s columns are under a heading. `reliability`
  adds a column of reliabilities.

- [`apa_htest()`](https://wjschne.github.io/apa7/reference/apa_htest.md)
  runs robust tests of trimmed means from the WRS2 package (Mair &
  Wilcox, 2020): `test = "yuen"` for Yuen’s *t* test of two groups
  (`y ~ group`) or of two paired variables (`Pair(y1, y2) ~ 1`),
  `test = "t1way"` for a robust one-way analysis of variance, and
  `test = "rmanova"` for a robust repeated-measures analysis of variance
  (`y ~ condition | id`, as for Friedman tests). The new `trim` argument
  (default .2) sets the trimming of the tests and of the trimmed means
  the table shows (*M*_(t)). The effect size is the explanatory measure
  *ξ* (Wilcox & Tian, 2011), with a bootstrap confidence interval except
  for paired variables, or, for two groups, `effect_size = "akp"`: the
  robust standardized difference *d*_(R) of Algina et al. (2005). Yuen’s
  *t* has the sign of the difference in trimmed means, which WRS2 does
  not print. These tests stack with the other kinds (e.g.,
  `list(t1way = y ~ group, oneway = y ~ group)`). WRS2 joins Suggests.

- [`apa_htest()`](https://wjschne.github.io/apa7/reference/apa_htest.md)
  has a new argument, `equivalence`, which tests whether a difference or
  correlation is too small to matter, with two one-sided tests (Lakens,
  2017; Schuirmann, 1987):
  `apa_htest(d, anxiety ~ group, equivalence = 2)`. The usual test stays
  in the table, the mean difference and its 90% confidence interval take
  the place of Cohen’s *d*, and *p*_(equiv) is the *p*-value of the
  equivalence test. Bounds can be asymmetric (`c(-1, 3)`), differ by
  outcome (a named list), or be in standard deviations
  (`equivalence_units = "sd"`). It works with two-group, paired, and
  one-sample *t* tests, Pearson correlations, and the output of
  [`t.test()`](https://rdrr.io/r/stats/t.test.html) and
  [`cor.test()`](https://rdrr.io/r/stats/cor.test.html).
  [`apa_note()`](https://wjschne.github.io/apa7/reference/apa_note.md)
  gives the bounds, and
  [`apa_text()`](https://wjschne.github.io/apa7/reference/apa_text.md)
  reports the test.

- [`apa_parameters()`](https://wjschne.github.io/apa7/reference/apa_parameters.md)
  has the same argument for [`lm()`](https://rdrr.io/r/stats/lm.html),
  [`glm()`](https://rdrr.io/r/stats/glm.html),
  [`MASS::glm.nb()`](https://rdrr.io/pkg/MASS/man/glm.nb.html),
  [`lme4::lmer()`](https://rdrr.io/pkg/lme4/man/lmer.html), and
  [`lme4::glmer()`](https://rdrr.io/pkg/lme4/man/glmer.html) models,
  with bounds named by the predictors
  (`equivalence = list(age = .5, group = 2)`). When the table shows odds
  ratios or other ratios, the bounds are ratios (`list(age = 1.25)` for
  0.80 to 1.25). Other models and lists of models give an error.

- [`apa_contrasts()`](https://wjschne.github.io/apa7/reference/apa_means.md)
  has the same argument for contrasts of models and for the output of
  modelbased, emmeans, and marginaleffects, with one set of bounds for
  all contrasts, in the units of the differences, as ratios, or in
  standard deviations (`equivalence_units = "sd"`). The equivalence
  tests are not adjusted for multiple comparisons, and the note says so.

### Statistics in running text

- The new function
  [`apa_text()`](https://wjschne.github.io/apa7/reference/apa_text.md)
  writes one result of a table as APA-style text for a sentence (e.g.,
  `apa_text(tbl, "wt")` gives “*t*(26) = −4.15, *p* \< .001” with the
  coefficient and its interval), with the numbers and rounding of the
  table. It reads tables of linear, generalized linear, mixed (`lme4`,
  `glmmTMB`, and
  [`nlme::lme()`](https://rdrr.io/pkg/nlme/man/lme.html)), ordinal
  (`polr`, `clm`), multinomial (`multinom`), survival (`coxph`,
  `clogit`, `survreg`), robust (`rlm`, `lmrob`, `glmrob`, `lm_robust`),
  survey-weighted (`svyglm`, `svyolr`, `svycoxph`), panel and
  fixed-effects (`plm`, `fixest`), instrumental-variable (`ivreg`,
  `fixest`), zero-inflated, hurdle (`zeroinfl`, `hurdle`), pooled
  (`mice`), additive (`gam`, `bam`), quantile (`rq`), beta (`betareg`),
  generalized least squares (`gls`), Tobit (`tobit`, `censReg`, `vglm`),
  multivariate (`mlm`), mixed ordinal and Cox (`clmm`, `coxme`), rms,
  Firth (`logistf`), robust mixed (`rlmer`), and weighted (WeightIt)
  regression models, generalized estimating equations (`geeglm`, `gee`),
  and meta-analyses (`rma`, `rma.mv`), alone or in lists, from
  [`apa_parameters()`](https://wjschne.github.io/apa7/reference/apa_parameters.md)
  and
  [`apa_performance()`](https://wjschne.github.io/apa7/reference/apa_performance.md)
  (*R*² with the test of the whole model), comparisons of such models
  from
  [`apa_performance_comparison()`](https://wjschne.github.io/apa7/reference/apa_performance_comparison.md)
  (Δ*R*² with its test), correlations of two variables from
  [`apa_cor()`](https://wjschne.github.io/apa7/reference/apa_cor.md),
  and the tables of
  [`apa_anova()`](https://wjschne.github.io/apa7/reference/apa_anova.md),
  [`apa_htest()`](https://wjschne.github.io/apa7/reference/apa_htest.md),
  [`apa_means()`](https://wjschne.github.io/apa7/reference/apa_means.md),
  [`apa_contrasts()`](https://wjschne.github.io/apa7/reference/apa_means.md),
  [`apa_slopes()`](https://wjschne.github.io/apa7/reference/apa_means.md),
  [`apa_pairwise()`](https://wjschne.github.io/apa7/reference/apa_pairwise.md),
  and
  [`apa_agreement()`](https://wjschne.github.io/apa7/reference/apa_agreement.md).
  Results are found by variable name or by label, after the name of the
  model or test when a table has several (e.g.,
  `apa_text(tbl, c("Model 2", "wt"))`), or after the outcome category in
  multinomial models (e.g., `c("fulltime", "income")`) or the part of
  zero-inflated and hurdle models (e.g., `c("zero", "income")`), and
  `statistics` chooses what to report. Random effects of mixed models
  are named by their cluster and term (e.g., `c("Subject", "Days")`),
  and their text is a standard deviation or a correlation. Other tables
  give an error. The new article “Statistics in Running Text” shows it
  with each kind of table.

- [`apa_text()`](https://wjschne.github.io/apa7/reference/apa_text.md)
  supports Bayesian models (`rstanarm` and `brms`): the posterior
  median, credible interval, and probability of direction of a
  coefficient (e.g., “*Mdn* = −3.22, 95% CrI \[−4.96, −1.57\], *pd* =
  1.000”), the credible intervals of random effects, the Bayesian *R*²
  of a model, and the difference in ELPD between models with its
  standard error.

### New models

- Robust linear mixed models
  ([`robustlmm::rlmer()`](https://rdrr.io/pkg/robustlmm/man/rlmer.html)),
  which give unusual observations and clusters less weight:
  [`apa_parameters()`](https://wjschne.github.io/apa7/reference/apa_parameters.md),
  alone and in lists,
  [`apa_performance()`](https://wjschne.github.io/apa7/reference/apa_performance.md),
  [`apa_performance_comparison()`](https://wjschne.github.io/apa7/reference/apa_performance_comparison.md),
  and
  [`apa_text()`](https://wjschne.github.io/apa7/reference/apa_text.md).
  Coefficients have *t* tests with robustlmm’s robust Satterthwaite
  degrees of freedom, whatever the size of the data set
  (`ci_method = "wald"` gives *z* tests, which avoid a wait of many
  minutes for models with correlated random slopes or thousands of
  cases). Lists have robust Wald *F* tests of the added fixed effects.
  Notes give the number of observations and clusters whose robustness
  weights are below .10.

- Firth logistic regressions
  ([`logistf::logistf()`](https://rdrr.io/pkg/logistf/man/logistf.html)),
  for rare outcomes and predictors that separate the outcomes perfectly:
  [`apa_parameters()`](https://wjschne.github.io/apa7/reference/apa_parameters.md),
  alone and in lists,
  [`apa_performance()`](https://wjschne.github.io/apa7/reference/apa_performance.md)
  (Tjur’s *R*²),
  [`apa_performance_comparison()`](https://wjschne.github.io/apa7/reference/apa_performance_comparison.md),
  and
  [`apa_text()`](https://wjschne.github.io/apa7/reference/apa_text.md).
  Tables show the model’s own tests and confidence intervals (by
  default, penalized likelihood ratio tests and profile likelihood
  intervals), with the interval of the odds ratio, and notes say that
  they are not based on the standard errors. Lists have penalized
  likelihood ratio tests of the added terms, computed by apa7 because
  [`anova()`](https://rdrr.io/r/stats/anova.html) in logistf 1.26.1 is
  wrong for factor outcomes and added interactions.

- Models weighted for covariate balance (e.g., with propensity scores)
  by WeightIt:
  [`WeightIt::lm_weightit()`](https://ngreifer.github.io/WeightIt/reference/glm_weightit.html),
  [`glm_weightit()`](https://ngreifer.github.io/WeightIt/reference/glm_weightit.html),
  [`ordinal_weightit()`](https://ngreifer.github.io/WeightIt/reference/ordinal_weightit.html),
  [`multinom_weightit()`](https://ngreifer.github.io/WeightIt/reference/multinom_weightit.html),
  and
  [`coxph_weightit()`](https://ngreifer.github.io/WeightIt/reference/coxph_weightit.html),
  in
  [`apa_parameters()`](https://wjschne.github.io/apa7/reference/apa_parameters.md),
  alone and in lists, in
  [`apa_performance_comparison()`](https://wjschne.github.io/apa7/reference/apa_performance_comparison.md),
  and in
  [`apa_text()`](https://wjschne.github.io/apa7/reference/apa_text.md).
  Standard errors are those of the model, which by default account for
  the estimation of the weights, and the tests are the *z* tests of its
  [`summary()`](https://rdrr.io/r/base/summary.html). Notes name the
  weighting method, the estimand, and the kind of standard errors.
  `covariates = FALSE` shows only the constant and the terms with the
  treatment. Lists have the Wald tests of WeightIt’s
  [`anova()`](https://rdrr.io/r/stats/anova.html), except between models
  with different weights.
  [`apa_balance()`](https://wjschne.github.io/apa7/reference/apa_balance.md)
  shows the balance of the weights. Before,
  [`lm_weightit()`](https://ngreifer.github.io/WeightIt/reference/glm_weightit.html)
  and
  [`glm_weightit()`](https://ngreifer.github.io/WeightIt/reference/glm_weightit.html)
  models got the table of [`glm()`](https://rdrr.io/r/stats/glm.html)
  models, with a warning.

- Mixed models pooled after multiple imputation:
  [`apa_parameters()`](https://wjschne.github.io/apa7/reference/apa_parameters.md),
  [`apa_performance()`](https://wjschne.github.io/apa7/reference/apa_performance.md),
  [`apa_performance_comparison()`](https://wjschne.github.io/apa7/reference/apa_performance_comparison.md),
  and
  [`apa_text()`](https://wjschne.github.io/apa7/reference/apa_text.md)
  support `mira` objects of
  [`lme4::lmer()`](https://rdrr.io/pkg/lme4/man/lmer.html) and
  [`lme4::glmer()`](https://rdrr.io/pkg/lme4/man/glmer.html) models
  (e.g., `with(imp, lme4::lmer(...))`, or
  [`mice::as.mira()`](https://amices.org/mice/reference/as.mira.html)
  for data imputed by other packages). Fixed effects are pooled with
  Rubin’s rules from the Kenward–Roger standard errors and degrees of
  freedom of each data set (`ci_method` also takes `"satterthwaite"` and
  `"mice"`), random effects from their average variances and
  covariances, and *R*² and ICC are averages. Lists of models have
  pooled Wald tests of the added fixed effects.

- [`apa_slopes()`](https://wjschne.github.io/apa7/reference/apa_means.md),
  [`apa_contrasts()`](https://wjschne.github.io/apa7/reference/apa_means.md),
  and
  [`apa_means()`](https://wjschne.github.io/apa7/reference/apa_means.md)
  take the output of the marginaleffects package:
  [`slopes()`](https://rdrr.io/pkg/marginaleffects/man/slopes.html) and
  [`avg_slopes()`](https://rdrr.io/pkg/marginaleffects/man/slopes.html)
  in
  [`apa_slopes()`](https://wjschne.github.io/apa7/reference/apa_means.md),
  [`comparisons()`](https://rdrr.io/pkg/marginaleffects/man/comparisons.html)
  and
  [`avg_comparisons()`](https://rdrr.io/pkg/marginaleffects/man/comparisons.html)
  in
  [`apa_contrasts()`](https://wjschne.github.io/apa7/reference/apa_means.md),
  and
  [`predictions()`](https://rdrr.io/pkg/marginaleffects/man/predictions.html)
  and
  [`avg_predictions()`](https://rdrr.io/pkg/marginaleffects/man/predictions.html)
  in
  [`apa_means()`](https://wjschne.github.io/apa7/reference/apa_means.md).
  Tests of hypotheses, computed with a `hypothesis` or
  [`hypotheses()`](https://rdrr.io/pkg/marginaleffects/man/hypotheses.html),
  go in
  [`apa_contrasts()`](https://wjschne.github.io/apa7/reference/apa_means.md),
  with the adjustment for multiple comparisons in the note. The
  estimates and tests are those of marginaleffects, which uses *z* tests
  even for [`lm()`](https://rdrr.io/r/stats/lm.html) models unless `df`
  is set.
  [`apa_note()`](https://wjschne.github.io/apa7/reference/apa_note.md)
  says what was averaged and over which cases, the values at which other
  predictors were held, and whether standard errors are robust. Risk
  ratios (*RR*), odds ratios (*OR*), and other ratios are shown with
  tests of whether they differ from 1; tests of whether a ratio is 0,
  the default of `comparison = "ratio"`, are left out with a warning.
  Ordinal and multinomial models have estimates for each category of the
  outcome. Models with variable names that are not syntactic (e.g.,
  `` `Partner Status` ``) give an error, because marginaleffects
  computes wrong standard errors for them.

- [`apa_means()`](https://wjschne.github.io/apa7/reference/apa_means.md)
  and
  [`apa_contrasts()`](https://wjschne.github.io/apa7/reference/apa_means.md)
  take the output of the emmeans package:
  [`emmeans::emmeans()`](https://rvlenth.github.io/emmeans/reference/emmeans.html)
  for means, [`pairs()`](https://rdrr.io/r/graphics/pairs.html) and
  [`emmeans::contrast()`](https://rvlenth.github.io/emmeans/reference/contrast.html)
  for contrasts, and `emmeans::emmeans(fit, pairwise ~ group)` for both.
  They gave a misleading error before. The tables look like those made
  from a model, and keep the scale, confidence level, and adjustment
  chosen in emmeans. Contrasts of models with a log or logit link and
  `type = "response"` are ratios or odds ratios (*OR*).
  [`apa_note()`](https://wjschne.github.io/apa7/reference/apa_note.md)
  names the adjustments that emmeans used for the *p*-values and for the
  confidence intervals, which can differ (e.g., Holm’s method and the
  Bonferroni correction). Cohen’s *d* is added when `sd` is given.

- [`apa_parameters()`](https://wjschne.github.io/apa7/reference/apa_parameters.md)
  and
  [`apa_performance()`](https://wjschne.github.io/apa7/reference/apa_performance.md)
  support panel regressions fit with
  [`plm::plm()`](https://rdrr.io/pkg/plm/man/plm.html): fixed-effects
  (within, with individual, time, or two-way effects), random-effects,
  pooled, first-difference, and between models. They gave an error
  before. Coefficients are tested with plm’s *t* tests (*z* tests for
  random-effects models), and intervals are at the level of `ci`. The
  new `vcov` and `vcov_args` arguments give robust standard errors from
  plm’s covariance functions (e.g., `vcov = "HC1"` for standard errors
  clustered by unit, or `vcov = "vcovSCC"` for Driscoll–Kraay
  estimates).
  [`apa_note()`](https://wjschne.github.io/apa7/reference/apa_note.md)
  names the estimator, its effects (with θ for random-effects models),
  the kind of standard errors, and the numbers of units and periods, and
  cites plm (Croissant & Millo, 2008).
  [`apa_performance()`](https://wjschne.github.io/apa7/reference/apa_performance.md)
  gives *R*² and the residual *SD*, plus the within *R*² for within
  models, as for `fixest` models. Lists of models are compared with Wald
  *F* tests of the added coefficients, from the covariance matrix that
  `vcov` gives (with the number of clusters minus 1 as the denominator
  *df* when standard errors are clustered). Models with instruments give
  an error.

- [`apa_parameters()`](https://wjschne.github.io/apa7/reference/apa_parameters.md)
  and
  [`apa_performance()`](https://wjschne.github.io/apa7/reference/apa_performance.md)
  support generalized estimating equations fit with
  [`gee::gee()`](https://rdrr.io/pkg/gee/man/gee.html), which got the
  table of `glm` models before (with a warning, the model-based standard
  errors, and a GLM note). The table is that of
  [`geepack::geeglm()`](https://rdrr.io/pkg/geepack/man/geeglm.html)
  models: robust (sandwich) standard errors by default, or gee’s
  model-based ones with `se = "naive"`, Wald *z* tests, exponentiated
  coefficients for logit and log links, and the parameters of the
  working correlation (without standard errors, which gee does not
  estimate).
  [`apa_note()`](https://wjschne.github.io/apa7/reference/apa_note.md)
  names the link, the working correlation, the kind of standard errors,
  and the numbers of observations and clusters, and cites gee (Carey,
  2026).
  [`apa_performance()`](https://wjschne.github.io/apa7/reference/apa_performance.md)
  gives QIC, QICu, and CIC, computed as
  [`geepack::QIC()`](https://rdrr.io/pkg/geepack/man/QIC.html) computes
  them. Lists of models are compared by QIC and Wald *χ*² tests of the
  added coefficients, instead of the likelihood ratio tests they got as
  `glm` models.

- [`apa_parameters()`](https://wjschne.github.io/apa7/reference/apa_parameters.md)
  and
  [`apa_performance()`](https://wjschne.github.io/apa7/reference/apa_performance.md)
  support conditional logistic regressions
  ([`survival::clogit()`](https://rdrr.io/pkg/survival/man/clogit.html)),
  which gave an error before. Exponentiated coefficients are odds
  ratios, labeled *OR*, and
  [`apa_note()`](https://wjschne.github.io/apa7/reference/apa_note.md)
  names the variable that defines the matched sets, with the numbers of
  matched sets, observations, and cases. Fit statistics and comparisons
  are those of Cox models.

- Penalized Cox models (`coxph.penal`, from
  [`survival::coxph()`](https://rdrr.io/pkg/survival/man/coxph.html)
  with [`frailty()`](https://rdrr.io/pkg/survival/man/frailty.html) or
  [`ridge()`](https://rdrr.io/pkg/survival/man/ridge.html) terms) get
  their own table. They got the table of Cox models before, with a
  warning and an empty row for the frailty. The frailty has no row;
  [`apa_note()`](https://wjschne.github.io/apa7/reference/apa_note.md)
  gives its distribution, its variance, and its Wald test. Predictors in
  [`ridge()`](https://rdrr.io/pkg/survival/man/ridge.html) terms are
  named by their variables, and the note gives the penalty. Models with
  [`pspline()`](https://rdrr.io/pkg/survival/man/pspline.html) terms
  give an error.

- [`apa_parameters()`](https://wjschne.github.io/apa7/reference/apa_parameters.md)
  and
  [`apa_performance()`](https://wjschne.github.io/apa7/reference/apa_performance.md)
  support linear, logistic, and ordinal regressions fit with the rms
  package ([`rms::ols()`](https://rdrr.io/pkg/rms/man/ols.html),
  [`rms::lrm()`](https://rdrr.io/pkg/rms/man/lrm.html), and
  [`rms::orm()`](https://rdrr.io/pkg/rms/man/orm.html)). Each model is
  refit with the function whose table apa7 makes, which gives the same
  estimates: [`lm()`](https://rdrr.io/r/stats/lm.html) for `ols()`, a
  binomial [`glm()`](https://rdrr.io/r/stats/glm.html) for `lrm()` with
  two outcome levels, and
  [`ordinal::clm()`](https://rdrr.io/pkg/ordinal/man/clm.html) for
  ordinal outcomes, with the link that matches the `orm()` family.
  [`apa_note()`](https://wjschne.github.io/apa7/reference/apa_note.md)
  says that the model was fit with rms (Harrell, 2026), and, for ordinal
  models, that the thresholds are the negatives of the intercepts rms
  reports. Lists of these models are compared like the models they are
  refit as. Penalized models and terms that rms builds itself (e.g.,
  `rcs()` and `pol()`) give an error. Before, `ols()` models got the
  `lm` table with a warning and rms’s term names, and `lrm()` models
  gave an internal error.

- [`apa_parameters()`](https://wjschne.github.io/apa7/reference/apa_parameters.md)
  supports robust generalized linear models fit with
  [`robustbase::glmrob()`](https://rdrr.io/pkg/robustbase/man/glmrob.html)
  (by its default method, Mallows quasi-likelihood estimation). They got
  the `glm` table before, with a warning and no note. The table is the
  same, with robust standard errors and exponentiated coefficients for
  logit and log links, and
  [`apa_note()`](https://wjschne.github.io/apa7/reference/apa_note.md)
  names the estimator (Cantoni & Ronchetti, 2001), its Huber weights and
  tuning constant, the weights for the predictors, and the number of
  cases whose weights are below .10. The models have no likelihood, so
  [`apa_performance()`](https://wjschne.github.io/apa7/reference/apa_performance.md)
  gives an error instead of the *AIC* and pseudo-*R*² that performance
  computes as if they were ordinary GLMs, and lists of them are compared
  with robust Wald tests
  ([`robustbase::anova.glmrob()`](https://rdrr.io/pkg/robustbase/man/anova.glmrob.html)).
  Models fit with the other methods (`"BY"`, `"WBY"`, `"MT"`) give an
  error.

- [`apa_parameters()`](https://wjschne.github.io/apa7/reference/apa_parameters.md)
  and
  [`apa_performance()`](https://wjschne.github.io/apa7/reference/apa_performance.md)
  support mixed-effects Cox models fit with
  [`coxme::coxme()`](https://rdrr.io/pkg/coxme/man/coxme.html), which
  gave an error before. Fixed effects are shown as for Cox models
  (hazard ratios, *HR*, by default), and random effects as for `lme4`
  models (standard deviations and correlations of the log hazard, by
  cluster, or with `random_scale = "variance"`, variances and
  covariances).
  [`apa_note()`](https://wjschne.github.io/apa7/reference/apa_note.md)
  gives the numbers of cases, events, and clusters. *AIC* and *BIC* come
  from the integrated partial likelihood, and nested models are compared
  with likelihood ratio tests of it, in lists the first model against a
  model with only the random effects. coxme joins Suggests.

- Parametric survival models fit with
  [`rms::psm()`](https://rdrr.io/pkg/rms/man/psm.html) get the table of
  [`survival::survreg()`](https://rdrr.io/pkg/survival/man/survreg.html)
  models, without the warning they got before, and with the Log(scale)
  row they lacked.

### Table notes and citations

- [`apa_note()`](https://wjschne.github.io/apa7/reference/apa_note.md)
  has a new argument, `exclude`, which leaves parts out of a note: the
  sample size (`"n"`), definitions of `"abbreviations"`, the meaning of
  stars and bold (`"probability"`), descriptions of the `"methods"`, and
  `"citations"`. `apa7_defaults(note_exclude = )` leaves them out of
  every note. Notes are complete by default, as before.

- `citations = "none"`, in
  [`apa_note()`](https://wjschne.github.io/apa7/reference/apa_note.md)
  and
  [`apa7_defaults()`](https://wjschne.github.io/apa7/reference/apa7_defaults.md),
  leaves citations out of notes.

- Notes of lists that mix a robust regression with an
  [`lm()`](https://rdrr.io/r/stats/lm.html) or
  [`glm()`](https://rdrr.io/r/stats/glm.html) model give the sample size
  once. Before, they gave it twice.

- Notes of
  [`apa_means()`](https://wjschne.github.io/apa7/reference/apa_means.md),
  [`apa_contrasts()`](https://wjschne.github.io/apa7/reference/apa_means.md),
  and
  [`apa_slopes()`](https://wjschne.github.io/apa7/reference/apa_means.md)
  give the sample size (e.g., “*N* = 45.”), with the number of clusters
  for mixed models. emmeans output does not include the model, so its
  notes give no *N*.

- [`apa_note()`](https://wjschne.github.io/apa7/reference/apa_note.md)
  works with
  [`apa_performance_comparison()`](https://wjschne.github.io/apa7/reference/apa_performance_comparison.md)
  tables of every kind of model, not only `lavaan` models. The note
  gives the sample size (one sentence that names each model’s *N* when
  they differ, with the events of survival models), defines the
  abbreviated headers and the test of the change in fit (e.g., “*F* =
  Wald test of the change in fit from the previous model”), and explains
  the stars when `starred` is used. Before, it gave an error.

- [`apa_performance_comparison()`](https://wjschne.github.io/apa7/reference/apa_performance_comparison.md)
  has a new argument, `labels`, for the variables that its note names,
  such as the clusters of mixed models. The note also uses the
  variables’ own `"label"` attributes.

### Settings

- [`column_format()`](https://wjschne.github.io/apa7/reference/column_format.md)
  has an `accuracy` property, for a column with its own number of
  decimals (e.g., `my_formats$SE@accuracy <- .0001`). The column keeps
  it when the `accuracy` of the other columns changes. Before, an
  accuracy written into a custom formatter (e.g.,
  `\(x, accuracy = .0001) ...`) was replaced by the general setting
  without a message, and it still is.

- [`column_format()`](https://wjschne.github.io/apa7/reference/column_format.md)
  works without a `header` or a `formatter`. The header is the name,
  numbers are formatted as other numbers in tables are, and text is left
  as it is. Before, a table with such a column gave an error.

- The new function
  [`choose_options()`](https://wjschne.github.io/apa7/reference/choose_options.md)
  asks about the main settings of
  [`apa7_defaults()`](https://wjschne.github.io/apa7/reference/apa7_defaults.md)
  in the console: the font, font size, line spacing, decimals, name of
  the intercept, page and table widths, citations, and what notes leave
  out. A sample table shows the effect of each change. At the end, it
  gives the code that sets what you chose. It changes no files, and
  changes the session only if you say so.

- The new function
  [`apa7_settings()`](https://wjschne.github.io/apa7/reference/apa7_settings.md)
  lists every setting, its value, its default, and whether it is
  changed.

### Other improvements and bug fixes

- Tables of [`nlme::gls()`](https://rdrr.io/pkg/nlme/man/gls.html)
  models that were fit in a function work, with their tests. Before,
  they gave an error, or left out a test with a message such as “cannot
  coerce class ‘“function”’ to a data.frame”, because `gls()` keeps only
  the name of its data. If the data no longer exist, the table of a
  model is made without them, and a message says that the tests need
  them.

- New function
  [`check_apaquarto()`](https://wjschne.github.io/apa7/reference/check_apaquarto.md)
  says whether a project has the latest version of the apaquarto
  extension. Each project keeps the version it was made with until you
  update it with
  [`install_apaquarto()`](https://wjschne.github.io/apa7/reference/install_apaquarto.md).

- Arguments that do not exist give a warning, with a suggestion:
  `apa_parameters(fit, stars = TRUE)` says that there is no argument
  `stars` and asks if you meant `starred`. So do unknown names in
  `predictor_parameters`, `anova_parameters`, `performance_parameters`,
  `metrics`, `starred`, and `bolded`. Before, most table functions
  ignored them without a word. **Check tables of
  [`apa_contrasts()`](https://wjschne.github.io/apa7/reference/apa_means.md)
  made with `adjust` (e.g., `adjust = "tukey"`)**: it was ignored, so
  the *p*-values were not adjusted. The argument is `p_adjust`.

- [`apa_performance_comparison()`](https://wjschne.github.io/apa7/reference/apa_performance_comparison.md)
  names an argument that it does not have (e.g., `metric`). Before, it
  took the argument for a model, and the error did not make sense.

- A new article, “A Guide for AI Assistants”, can be given to an AI
  assistant that writes apa7 code. It says which function makes which
  table and what each shows by default, lists mistakes that give no
  error, has complete examples, and says what authors should check and
  which data to keep private.

- [`apa_flextable()`](https://wjschne.github.io/apa7/reference/apa_flextable.md)
  and
  [`apa_style()`](https://wjschne.github.io/apa7/reference/apa_style.md)
  are faster. They start pandoc, which converts the markdown in tables,
  twice for a new table instead of eight times, and not at all for a
  table (or text) that was already converted in the session. (Tables
  with links, code, citations, or footnotes gain less.) The difference
  is large on computers where programs are slow to start (e.g., because
  antivirus software checks them). The tables are the same.

- [`apa_flextable()`](https://wjschne.github.io/apa7/reference/apa_flextable.md)
  puts an outer column spanner over all of its inner spanners in tables
  with three rows of headers. Before, the narrow columns between the
  inner spanners split it, so it was repeated above each.

- Tables with several columns of confidence intervals, such as
  `apa_parameters(models = "columns")` with `"CI"` in
  `predictor_parameters`, can be displayed. They gave the error “no such
  index at level 1”.

- `apa_performance_comparison(starred = "p")` shows the significant
  *p*-values with their stars, instead of leaving them blank.

- The note of `apa_cor(bold_significant = TRUE)` no longer says that
  significant correlations are bolded when none of them are.

- [`apa_parameters()`](https://wjschne.github.io/apa7/reference/apa_parameters.md)
  works with
  [`ivreg::ivreg()`](https://zeileis.github.io/ivreg/reference/ivreg.html)
  and WeightIt models with only a constant, and with Cox models
  ([`survival::coxph()`](https://rdrr.io/pkg/survival/man/coxph.html))
  without predictors, so lists of models can start with one. Before, it
  gave an error. A Cox model has no constant, so the table has a row
  that says “No predictors”.

- [`apa_parameters()`](https://wjschne.github.io/apa7/reference/apa_parameters.md)
  lists and
  [`apa_performance_comparison()`](https://wjschne.github.io/apa7/reference/apa_performance_comparison.md)
  warn when a test of the change in fit is left out because it gave an
  error, and show the error. Before, the test was missing without a
  word.

- Lists of [`lm()`](https://rdrr.io/r/stats/lm.html),
  [`glm()`](https://rdrr.io/r/stats/glm.html), `polr()`, `clm()`,
  `clmm()`, [`coxph()`](https://rdrr.io/pkg/survival/man/coxph.html),
  [`survreg()`](https://rdrr.io/pkg/survival/man/survreg.html),
  `multinom()`, `tobit()`, `betareg()`, `glmmTMB()`, `glm.nb()`,
  zero-inflated, `lmrob()`, and `glmrob()` models that are not nested
  are shown without that test, and the note says why, in
  [`apa_parameters()`](https://wjschne.github.io/apa7/reference/apa_parameters.md)
  and
  [`apa_performance_comparison()`](https://wjschne.github.io/apa7/reference/apa_performance_comparison.md).
  Before, they gave an error. The other models of the list keep their
  tests.

- [`apa_parameters()`](https://wjschne.github.io/apa7/reference/apa_parameters.md)
  works for [`lm()`](https://rdrr.io/r/stats/lm.html),
  [`glm()`](https://rdrr.io/r/stats/glm.html), `glm.nb()`, `ivreg()`,
  `clm()`, and `tobit()` models with a redundant predictor (e.g., the
  same variable in two units), which is left out of the table. Before,
  it gave an error.

- [`apa_performance()`](https://wjschne.github.io/apa7/reference/apa_performance.md)
  and lists of models work for `betareg()` models with only a constant.

- Notes of
  [`apa_parameters()`](https://wjschne.github.io/apa7/reference/apa_parameters.md)
  lists say when a model has no test of the change in fit because it
  does not simply add predictors to the model before it (e.g., mixed
  models that are not nested). A model that is not nested in a list of
  [`geeglm()`](https://rdrr.io/pkg/geepack/man/geeglm.html) models no
  longer removes the tests of the others.

- Notes of lists of mixed and `gls()` models whose first model has only
  a constant no longer describe a test of the first model, which the
  table does not have.

- Lists in which two models have the same name (e.g.,
  `list(A = m1, A = m2)`) give an error that asks for different names.
  Before, the table put both models under one heading, without their
  *R*².

- [`apa_parameters()`](https://wjschne.github.io/apa7/reference/apa_parameters.md)
  of additive models (`gam`, `bam`) can show confidence intervals of the
  parametric terms (`"CI"` in `predictor_parameters`).

- Factor levels that contain a colon (e.g., “No: other”) are shown as
  levels. Before,
  [`apa_parameters()`](https://wjschne.github.io/apa7/reference/apa_parameters.md)
  labeled them as interactions and did not use the variable’s label, and
  tables of [`lm()`](https://rdrr.io/r/stats/lm.html) models gave an
  error.

- Lists of
  [`ivreg::ivreg()`](https://zeileis.github.io/ivreg/reference/ivreg.html)
  and pooled models test the added terms when the models name an
  interaction in a different order (e.g., `x:z` and `z:x`). Before, the
  test was missing.

- Notes of lists of models define only the fit statistics that the table
  shows, not others in `performance_parameters` that the models do not
  have.

- Notes of
  [`apa_performance_comparison()`](https://wjschne.github.io/apa7/reference/apa_performance_comparison.md)
  tables of pooled models (`mice`) give *N*.

- Lists of pooled [`glm()`](https://rdrr.io/r/stats/glm.html) models in
  columns (`performance_layout = "columns"`) no longer have empty *R*²
  and Δ*R*² columns, because mice pools no fit statistics for them.

- Tables of hurdle models
  ([`pscl::hurdle()`](https://rdrr.io/pkg/pscl/man/hurdle.html)) no
  longer give the warning “NaNs produced”.

- Lists of Bayesian models that show the difference in ELPD from the
  best model (`"ELPD_diff"` in `performance_parameters`) show it for the
  first model too. Before, only its standard error was shown.

- Notes of lists of meta-analyses (`metafor`) give the number of studies
  of each model and name the models that were fit in different ways.
  **Check notes of lists of meta-analyses with different studies.**
  Before, the note described only the first model, called models without
  moderators meta-regressions, and defined a test and stars that the
  table did not have.

- [`apa_performance()`](https://wjschne.github.io/apa7/reference/apa_performance.md)
  of a list of meta-analyses with different numbers of studies or
  moderators has one column for each test and a column for its degrees
  of freedom. Before, each number of degrees of freedom had its own
  column (e.g., *Q*(12) and *Q*(8)). The note also describes all of the
  models, not only the first.

- [`apa_performance_comparison()`](https://wjschne.github.io/apa7/reference/apa_performance_comparison.md)
  of one model, and
  [`apa_parameters()`](https://wjschne.github.io/apa7/reference/apa_parameters.md)
  of a list of one model, show the marginal *R*² of mixed models and the
  pseudo-*R*² of other models (e.g., logistic regressions), which were
  missing. For multinomial and beta regressions, it was labeled only
  *R*².

- `apa_cor(keep_empty_star_columns = FALSE)` works when two or more
  columns have no significant correlations. Before, it gave an error.

- `apa_cor(summary_functions = "Range")` shows the minimum and maximum
  (e.g., “10.40–33.90”). Before, it gave an error. Any function that
  returns two numbers can be used, and names that are not available give
  a clear error. `"Quantile"`, which never worked, is no longer listed.

- Notes of lists of models without any test (e.g., one model with only a
  constant) no longer define the test or explain stars.

- [`apa_parameters()`](https://wjschne.github.io/apa7/reference/apa_parameters.md)
  makes tables of ordinal models without predictors (e.g.,
  `ordinal::clm(y ~ 1)`), alone or as the first model in a list. Before,
  they gave an error.

- [`apa_means()`](https://wjschne.github.io/apa7/reference/apa_means.md)
  and
  [`apa_slopes()`](https://wjschne.github.io/apa7/reference/apa_means.md)
  show each level of a numeric variable that the model’s formula makes a
  factor (e.g., `by = "cyl"` for `lm(mpg ~ factor(cyl) + wt)`). Before,
  they gave an error, because they set the variable to its mean and 1
  *SD* above and below it.

- `apa_cor(include_factors = TRUE)` names the indicators of factors by
  their variables. Before, it showed names that apa7 uses internally
  (e.g., “Apa7var4 6”).

- Tables with confidence intervals render in PDF documents made with
  xelatex or lualatex (e.g., Quarto’s `pdf` format). LaTeX read the
  opening bracket of an interval as options of the font command that
  flextable writes before it, so the document stopped with the error
  `Argument of \fontspec has an extra }` or the interval could
  disappear. This applies to every flextable styled by
  [`apa_flextable()`](https://wjschne.github.io/apa7/reference/apa_flextable.md)
  or
  [`apa_style()`](https://wjschne.github.io/apa7/reference/apa_style.md),
  including text in brackets that you add yourself.

- [`apa_performance_comparison()`](https://wjschne.github.io/apa7/reference/apa_performance_comparison.md)
  no longer warns “NaNs produced” for Cox models when the survey package
  is loaded. It now asks performance only for the metrics Cox
  comparisons show (*AIC*, *AICc*, *BIC*, and *R*²), as
  [`apa_performance()`](https://wjschne.github.io/apa7/reference/apa_performance.md)
  does, so the residual *SD* that survey’s
  [`deviance()`](https://rdrr.io/r/stats/deviance.html) method for
  `coxph` made NaN is no longer computed.

- [`apa_performance()`](https://wjschne.github.io/apa7/reference/apa_performance.md)
  and lists of models support
  [`survival::survreg()`](https://rdrr.io/pkg/survival/man/survreg.html)
  models of left- or interval-censored outcomes, alone or in a list with
  other survival models (e.g., a Tobit model). Before, they gave the
  error “left or interval censored data is not supported”, because the
  survival package has no concordance index for these outcomes. The
  index is left out for them.

- Notes of lists of models in columns (`performance_layout = "columns"`)
  explain stars only if the table has them. Before, the notes of
  `glmrob`, `coxme`,
  [`metafor::rma.mv()`](https://wviechtb.github.io/metafor/reference/rma.mv.html),
  WeightIt, and pooled [`glm()`](https://rdrr.io/r/stats/glm.html)
  models explained stars that were not there.

- Lists of one Cox or conditional logistic regression model no longer
  warn that weighted residuals cannot be calculated, and lists of
  [`fixest::fepois()`](https://lrberge.github.io/fixest/reference/feglm.html)
  and other fixest models without a residual *SD* no longer warn about
  an unknown column `Sigma`. The tables have not changed.

## apa7 0.4.0 *2026-12-21*

CRAN release: 2026-12-21

### Changes that can affect existing tables

- [`apa_anova()`](https://wjschne.github.io/apa7/reference/apa_anova.md)
  notes give the sample size, after the sentences about the method: “*N*
  = 32.” for linear models and
  [`aov()`](https://rdrr.io/r/stats/aov.html) fits, and the observations
  and subjects or clusters for repeated-measures and mixed models (e.g.,
  “*N* = 48 observations (Id: 16 clusters).” for an afex ANOVA, which
  counts each subject’s mean in each cell, or “*N* = 180 observations
  (Subject: 18 clusters).” for
  [`lme4::lmer()`](https://rdrr.io/pkg/lme4/man/lmer.html) and
  [`afex::mixed()`](https://rdrr.io/pkg/afex/man/mixed.html) models).
  ANOVA tables passed directly (from
  [`anova()`](https://rdrr.io/r/stats/anova.html) or
  [`car::Anova()`](https://rdrr.io/pkg/car/man/Anova.html)) have no
  data, so their notes still give no *N*.

- Likelihood ratio tests that compare parametric survival models
  ([`survival::survreg()`](https://rdrr.io/pkg/survival/man/survreg.html))
  with a normal or log-normal distribution, in lists of models and in
  [`apa_performance_comparison()`](https://wjschne.github.io/apa7/reference/apa_performance_comparison.md),
  come from the models’ log-likelihoods. Before, performance compared
  them as if they were linear models, by their residuals, which gave the
  wrong *χ*² (Weibull and other models were not affected).

- Transformed predictors ([`log()`](https://rdrr.io/r/base/Log.html),
  [`log1p()`](https://rdrr.io/r/base/Log.html),
  [`log2()`](https://rdrr.io/r/base/Log.html),
  [`log10()`](https://rdrr.io/r/base/Log.html),
  [`sqrt()`](https://rdrr.io/r/base/MathFun.html), and
  [`exp()`](https://rdrr.io/r/base/Log.html)) are labeled as the
  variable with its transform in parentheses, e.g., “Horsepower (log)”
  for `log(hp)` with `labels = c(hp = "Horsepower")`, in coefficient and
  ANOVA tables. Before, they were formatted like factor levels
  (“Hp–Log”) in coefficient tables and as “Log (hp)” in ANOVA tables. A
  label named for the whole term (e.g.,
  `labels = c("log(hp)" = "Log horsepower")`) now replaces it.

- Lists of quantile regressions
  ([`quantreg::rq`](https://rdrr.io/pkg/quantreg/man/rq.html)) are
  compared with Wald *F* tests of the added coefficients
  ([`quantreg::anova.rq()`](https://rdrr.io/pkg/quantreg/man/anova.rq.html),
  with the table’s kind of standard errors): a starred *F* row for each
  model in
  [`apa_parameters()`](https://wjschne.github.io/apa7/reference/apa_parameters.md)
  (the first model tested against a model with only a constant), and
  *F*, *df*, and *p* columns in
  [`apa_performance_comparison()`](https://wjschne.github.io/apa7/reference/apa_performance_comparison.md).
  Before, they were compared by *R*¹ and *AIC* only; to show only these,
  use `performance_parameters = c("R1", "AIC")` in
  [`apa_parameters()`](https://wjschne.github.io/apa7/reference/apa_parameters.md)
  or `metrics = c("R1", "AIC")` in
  [`apa_performance_comparison()`](https://wjschne.github.io/apa7/reference/apa_performance_comparison.md).
  Lists of models with several quantiles (`rqs`) give a clear error
  instead of an internal one.

- [`apa_anova()`](https://wjschne.github.io/apa7/reference/apa_anova.md)
  of survey-weighted GLMs and ordinal regressions
  ([`survey::svyglm()`](https://rdrr.io/pkg/survey/man/svyglm.html),
  [`survey::svyolr()`](https://rdrr.io/pkg/survey/man/svyolr.html))
  tests each term with a design-based Wald *F* test, and
  [`apa_parameters()`](https://wjschne.github.io/apa7/reference/apa_parameters.md)
  of survey-weighted Cox models
  ([`survey::svycoxph()`](https://rdrr.io/pkg/survey/man/svycoxph.html))
  gives design-based standard errors and a note that describes the
  design (see “New models”). Before, these models got the tables of `lm`
  and `coxph` models, with a warning, whose tests ignored the design.

- Variable names are formatted in sentence case, and names that are
  already written for display keep their case. Code-like names
  (snake_case, dot.case, camelCase, and PascalCase) are split into words
  with only the first capitalized: `reading_comp` and `ReadingComp`
  become “Reading comp” (before, “Reading Comp”), and `Sepal.Width`
  becomes “Sepal width”. Words in capitals are kept (`SAT_V` gives “SAT
  V”), and letters and digits stay together (`x1` gives “X1”, not “X
  1”). Names with spaces keep their case apart from a capital first
  letter: “Reading comprehension” and “Weight (1000 lbs)” are no longer
  changed to “Reading Comprehension” and “Weight (1000 Lbs)”. This
  applies to every table that formats variable names (e.g.,
  [`apa_parameters()`](https://wjschne.github.io/apa7/reference/apa_parameters.md),
  [`apa_descriptives()`](https://wjschne.github.io/apa7/reference/apa_descriptives.md),
  [`apa_chisq()`](https://wjschne.github.io/apa7/reference/apa_chisq.md),
  [`apa_htest()`](https://wjschne.github.io/apa7/reference/apa_htest.md),
  [`apa_loadings()`](https://wjschne.github.io/apa7/reference/apa_loadings.md),
  [`apa_means()`](https://wjschne.github.io/apa7/reference/apa_means.md),
  and their notes). Use `format_variable_names = FALSE` or rename the
  variables to choose other labels.

- [`apa_cor()`](https://wjschne.github.io/apa7/reference/apa_cor.md)
  gains `format_variable_names = TRUE`, as in the other table functions,
  so code-like column names are formatted (e.g., `reading_comp` becomes
  “Reading comp”). Column names that are already written for display are
  shown as before. Use `format_variable_names = FALSE` to show every
  name as it is.

- [`apa_reliability()`](https://wjschne.github.io/apa7/reference/apa_reliability.md)
  (item and scale names),
  [`apa_loadings()`](https://wjschne.github.io/apa7/reference/apa_loadings.md)
  and
  [`apa_factor_cor()`](https://wjschne.github.io/apa7/reference/apa_factor_cor.md)
  for `lavaan` models, and the parameter tables and notes of `lavaan`
  models format variable names like the other tables (sentence case for
  code-like names). Before, they only replaced underscores with spaces
  and capitalized the first letter, so `selfEsteem` stayed “SelfEsteem”
  (now “Self esteem”) and `self.esteem` stayed “Self.esteem”. Item codes
  such as A1 and names written for display are unchanged. Use
  `format_variable_names = FALSE` or `labels` to choose the names.

- The constant’s standardized coefficient (*β*) is left blank in
  [`apa_parameters()`](https://wjschne.github.io/apa7/reference/apa_parameters.md)
  tables of linear, generalized linear, and multivariate models, and in
  lists of them. It is 0 by construction (its column of the model matrix
  has an *SD* of 0), and the “.00” shown before read as an estimate.

- [`apa_htest()`](https://wjschne.github.io/apa7/reference/apa_htest.md)
  gains `format_variable_names = TRUE`, as in the other table functions.
  Use `format_variable_names = FALSE` to show variable names without
  labels exactly as they are. Before, names were always formatted.

- `apa_collinearity(flag = )` judges terms with more than 1 *df* (e.g.,
  factors with three or more levels) by *GVIF*^(1/*df*), which is on the
  scale of the *VIF* of a 1-*df* term, as
  [`performance::check_collinearity()`](https://easystats.github.io/performance/reference/check_collinearity.html)
  does since performance 0.20.0. Before, it compared their raw
  generalized *VIF*s with the cutoff, so a factor could be bolded only
  because it has several coefficients (e.g., in
  `lm(mpg ~ factor(cyl) + disp + hp + wt, mtcars)`, Cyl’s generalized
  *VIF* of 8.99 was bolded with `flag = 5`, though 8.99^(1/2) = 3.00).
  The note says so when the table has such terms. The values shown do
  not change. The interaction sentence of the note uses the same scale.
  To bold by the raw values, bold the cells yourself (e.g., with
  [`flextable::bold()`](https://davidgohel.github.io/flextable/reference/bold.html)).

### New table functions

- [`apa_htest()`](https://wjschne.github.io/apa7/reference/apa_htest.md)
  runs Fisher’s exact tests (`test = "fisher"`, with `y ~ group` as for
  chi-square tests) and McNemar’s tests of paired categorical variables
  (`test = "mcnemar"`, with `Pair(before, after) ~ 1`). Fisher’s exact
  tests show *N*, *p*, and Cramér’s *V* (or `"phi"`, or `"oddsratio"`
  for 2 × 2 tables, from
  [`effectsize::oddsratio()`](https://easystats.github.io/effectsize/reference/oddsratio.html));
  McNemar’s tests show the number of pairs, *χ*², *df*, *p*, and Cohen’s
  *g*
  ([`effectsize::cohens_g()`](https://easystats.github.io/effectsize/reference/cohens_g.html)).
  Results of
  [`stats::fisher.test()`](https://rdrr.io/r/stats/fisher.test.html) and
  [`mcnemar.test()`](https://rdrr.io/r/stats/mcnemar.test.html) can be
  given too (without an effect size), and both kinds stack with other
  tests in one table. Whole odds ratios keep their decimals (2.00).

- [`apa_htest()`](https://wjschne.github.io/apa7/reference/apa_htest.md)
  compares two or more groups with one-way analyses of variance
  (`test = "oneway"`, Welch’s *F* test unless `var_equal = TRUE`) and
  Kruskal–Wallis tests (`test = "kruskal"`), and two or more repeated
  conditions with Friedman tests (`test = "friedman"`, with the formula
  `y ~ condition | id`, as in
  [`stats::friedman.test()`](https://rdrr.io/r/stats/friedman.test.html)).
  Each group or condition gets its descriptive statistics (*M* and *SD*,
  or *Mdn*), and the effect sizes come from effectsize: *η*² (or
  `"omega_squared"` or `"epsilon_squared"`;
  [`apa_anova()`](https://wjschne.github.io/apa7/reference/apa_anova.md)’s
  `"eta"`, `"omega"`, and `"epsilon"` work too) from *F* and its degrees
  of freedom, rank *ε*² (or `"rank_eta_squared"`), and Kendall’s *W*.
  Results of
  [`stats::oneway.test()`](https://rdrr.io/r/stats/oneway.test.html),
  [`kruskal.test()`](https://rdrr.io/r/stats/kruskal.test.html), and
  [`friedman.test()`](https://rdrr.io/r/stats/friedman.test.html) can be
  given too (with an effect size for
  [`oneway.test()`](https://rdrr.io/r/stats/oneway.test.html) only), and
  all three kinds stack with other tests in one table.
  [`apa_note()`](https://wjschne.github.io/apa7/reference/apa_note.md)
  names the tests and says when *η*² is approximated from Welch’s *F*.
  Before, a grouping variable with more than two groups gave an error.

- New
  [`apa_clusters()`](https://wjschne.github.io/apa7/reference/apa_clusters.md)
  makes cluster profile tables from
  [`parameters::cluster_analysis()`](https://easystats.github.io/parameters/reference/cluster_analysis.html)
  (or
  [`parameters::model_parameters()`](https://easystats.github.io/parameters/reference/model_parameters.html)
  of a [`kmeans()`](https://rdrr.io/r/stats/kmeans.html) model): each
  variable’s mean in each cluster, with the cluster’s size in its header
  and optional `cluster_names`.
  [`apa_note()`](https://wjschne.github.io/apa7/reference/apa_note.md)
  says whether the means are *z* scores, names the method (*k*-means,
  hierarchical clustering with its linkage, or partitioning around
  medoids), and gives the variance the clusters account for (*R*²) and
  *N*. The factor analysis article has an example.

- [`apa_htest()`](https://wjschne.github.io/apa7/reference/apa_htest.md)
  puts different kinds of tests in one table. Give it a list of formulas
  named by test (e.g.,
  `apa_htest(d, list(t = mpg + wt ~ am, chisq = vs ~ am, cor = mpg ~ hp))`),
  or a list of `htest` objects of different kinds (e.g., from
  [`t.test()`](https://rdrr.io/r/stats/t.test.html) and
  [`chisq.test()`](https://rdrr.io/r/stats/chisq.test.html)), which
  before gave an error. Each test gets a row, in the order given, with
  the same columns for every test: the variable, the test (which names
  its statistic), the statistic, its *df*, *p*, the effect size (named
  in each row), its value, and its confidence interval. The numbers are
  those of the tables of one kind of test, `effect_size` applies to the
  tests it concerns, and
  [`apa_note()`](https://wjschne.github.io/apa7/reference/apa_note.md)
  combines the sentences of each kind. Descriptive statistics are left
  out, since they differ by kind.

### New models

- [`apa_parameters()`](https://wjschne.github.io/apa7/reference/apa_parameters.md)
  and
  [`apa_performance()`](https://wjschne.github.io/apa7/reference/apa_performance.md)
  support linear models with robust standard errors fit with
  [`estimatr::lm_robust()`](https://declaredesign.org/r/estimatr/reference/lm_robust.html),
  which gave an error before. The table shows estimatr’s standard
  errors, degrees of freedom, and *p*-values: with clustered CR2
  standard errors (estimatr’s default for clustered data), each
  coefficient’s Bell–McCaffrey *df* is shown in a *df* column, and the
  note cites Pustejovsky and Tipton (2018). The note names the type of
  standard errors, the clustering variable and its number of clusters,
  absorbed fixed effects, and weights. Lists of models and
  [`apa_performance_comparison()`](https://wjschne.github.io/apa7/reference/apa_performance_comparison.md)
  show *R*² and its change, tested with robust Wald *F* tests of the
  added coefficients.

- [`apa_parameters()`](https://wjschne.github.io/apa7/reference/apa_parameters.md)
  and
  [`apa_performance()`](https://wjschne.github.io/apa7/reference/apa_performance.md)
  support Tobit models fit with
  [`AER::tobit()`](https://rdrr.io/pkg/AER/man/tobit.html) (which gave
  an error before),
  [`censReg::censReg()`](https://rdrr.io/pkg/censReg/man/censReg.html),
  and [`VGAM::vglm()`](https://rdrr.io/pkg/VGAM/man/vglm.html) with the
  [`VGAM::tobit()`](https://rdrr.io/pkg/VGAM/man/tobit.html) family.
  Coefficients are effects on the latent, uncensored outcome, tested
  with Wald *z* tests, and the note cites Tobin (1958) and gives the
  number of observations censored at each limit (e.g., “*N* = 601, of
  which 451 were left-censored at 0”).
  [`apa_performance()`](https://wjschne.github.io/apa7/reference/apa_performance.md)
  shows Nagelkerke’s *R*², the residual *SD* of the latent outcome, and
  *AIC*, and lists of
  [`AER::tobit()`](https://rdrr.io/pkg/AER/man/tobit.html) models are
  compared with likelihood ratio tests. Panel `censReg` models, `vglm`
  models of the standard deviation, and lists of `censReg` or `vglm`
  models give an error.

- [`apa_anova()`](https://wjschne.github.io/apa7/reference/apa_anova.md)
  and
  [`apa_parameters()`](https://wjschne.github.io/apa7/reference/apa_parameters.md)
  make ANOVA tables of mixed models fit with
  [`afex::mixed()`](https://rdrr.io/pkg/afex/man/mixed.html), which gave
  an error before. With *F* tests (`method = "S"` or `"KR"`), the table
  and note are the same as for lmerTest models; with likelihood ratio
  tests (`method = "LRT"`, including generalized linear mixed models),
  the table shows *χ*², *df*, and *p*; and with parametric bootstrap
  tests (`method = "PB"`), *p* comes from the bootstrap and the note
  gives the number of samples and cites Halekoh and Højsgaard (2014).
  The type of tests is read from the model.

- [`apa_parameters()`](https://wjschne.github.io/apa7/reference/apa_parameters.md)
  supports causal mediation analyses fit with
  [`mediation::mediate()`](https://rdrr.io/pkg/mediation/man/mediate.html):
  the indirect effect (ACME), the direct effect (ADE), the total effect,
  and the proportion mediated, each with its confidence interval and
  *p*-value. Effects that differ between the treatment and control
  conditions (e.g., with a logistic outcome model or a
  treatment-by-mediator interaction) are averaged over them, or shown
  for each with `conditions = "separate"`.
  [`apa_note()`](https://wjschne.github.io/apa7/reference/apa_note.md)
  names the treatment, mediator, and outcome, the values compared, how
  the intervals were computed (quasi-Bayesian or bootstrap), and *N*,
  and cites Imai et al. (2010) and Tingley et al. (2014). A new article,
  “Mediation”, shows this approach and mediation as defined parameters
  of a lavaan model, with the same data.

- [`apa_parameters()`](https://wjschne.github.io/apa7/reference/apa_parameters.md)
  makes tables of sensitivity analyses of causal mediation from
  [`mediation::medsens()`](https://rdrr.io/pkg/mediation/man/medsens.html):
  for the indirect effect, the direct effect, or both, the values at
  which the effect would be 0 if an unmeasured variable confounded the
  mediator and the outcome (the correlation between the residuals of the
  mediator and outcome models, *ρ*, and the products of residual and of
  total *R*²). The note defines them and cites Imai et al. (2010). New
  column formats: `rho_sensitivity`, `R2_residual_product`, and
  `R2_total_product`. The Mediation article has an example.

- [`apa_parameters()`](https://wjschne.github.io/apa7/reference/apa_parameters.md)
  and
  [`apa_performance()`](https://wjschne.github.io/apa7/reference/apa_performance.md)
  support generalized least squares models fit with
  [`nlme::gls()`](https://rdrr.io/pkg/nlme/man/gls.html) (e.g., repeated
  measures with correlated or unequal residual variances, without random
  effects). Coefficients are tested with *t* tests using nlme’s degrees
  of freedom. As in tables of
  [`nlme::lme()`](https://rdrr.io/pkg/nlme/man/lme.html) models, the
  residual *SD* and the parameters of the residual structure (e.g., the
  residual correlation and the *SD* ratios of groups) are shown under a
  “Residual structure” heading below the fixed effects.
  [`apa_note()`](https://wjschne.github.io/apa7/reference/apa_note.md)
  names the estimation method, describes the correlation structure and
  the variance function, and gives *N* and the number of clusters.
  [`apa_performance()`](https://wjschne.github.io/apa7/reference/apa_performance.md)
  shows *AIC*, *BIC*, and the residual *SD*. Lists of models and
  [`apa_performance_comparison()`](https://wjschne.github.io/apa7/reference/apa_performance_comparison.md)
  use likelihood ratio tests, refitting models fit by REML by maximum
  likelihood.

- [`apa_parameters()`](https://wjschne.github.io/apa7/reference/apa_parameters.md)
  and
  [`apa_performance()`](https://wjschne.github.io/apa7/reference/apa_performance.md)
  support Bayesian regression models fit with rstanarm (`stanreg`) and
  brms (`brmsfit`). Coefficients are shown as posterior medians (*Mdn*)
  with 95% equal-tailed credible intervals (CrI) and the probability of
  direction (*pd*); the percentage in the region of practical
  equivalence, *R̂*, and effective sample sizes can be added.
  [`apa_note()`](https://wjschne.github.io/apa7/reference/apa_note.md)
  names the model and package, the chains, iterations, and warmup, and
  each coefficient’s prior (for brms, from
  [`bayestestR::describe_prior()`](https://easystats.github.io/bayestestR/reference/describe_prior.html),
  with flat priors named as such), says whether the chains converged
  (with a warning when they did not), and cites Goodrich et al. (2025)
  or Bürkner (2017) and Makowski et al. (2019). With a logit or log
  link, the exponentiated medians are shown too (e.g., *OR* or *IRR*,
  with `"Exp_CI"` for their credible intervals). Mixed models (e.g.,
  [`rstanarm::stan_lmer()`](https://mc-stan.org/rstanarm/reference/stan_glmer.html),
  or brms models with group-level terms) show the random effects below
  the fixed effects as for lme4 models, with the posterior median and
  credible interval of each standard deviation and correlation, and *N*
  gives the number of clusters.
  [`apa_performance()`](https://wjschne.github.io/apa7/reference/apa_performance.md)
  gives the Bayesian *R*², ELPD, and LOOIC, and
  [`apa_performance_comparison()`](https://wjschne.github.io/apa7/reference/apa_performance_comparison.md)
  compares models without tests, by the Bayesian *R*², ELPD, and each
  model’s difference in ELPD from the best model with its standard error
  (from
  [`loo::loo_compare()`](https://mc-stan.org/loo/reference/loo_compare.html)).
  Lists of models show the Bayesian *R*², ELPD, and LOOIC of each model,
  without tests. Stars and bold (`starred`, `bolded`) give an error,
  because these tables have no *p*-values. New column formats: `Median`,
  `pd`, `Rhat`, `ESS`, `ESS_tail`, `ESS_bulk`, `ROPE_Percentage`, `BF`,
  `ELPD`, `ELPD_diff`, `ELPD_diff_SE`, `LOOIC`, and `WAIC`.

- [`apa_htest()`](https://wjschne.github.io/apa7/reference/apa_htest.md)
  makes tables of Bayes factor tests from the BayesFactor package:
  [`BayesFactor::ttestBF()`](https://rdrr.io/pkg/BayesFactor/man/ttestBF.html),
  `correlationBF()`, `proportionBF()`, and `contingencyTableBF()`
  results, or a list of results of one kind. Each row shows the
  posterior median of the effect (*δ*, *ρ*, or the proportion), its
  equal-tailed credible interval, and BF₁₀.
  [`apa_note()`](https://wjschne.github.io/apa7/reference/apa_note.md)
  names the prior and its scale and cites Rouder et al. (2009) for *t*
  tests, Ly et al. (2016) for correlations, and Morey and Rouder (2026).

- [`apa_parameters()`](https://wjschne.github.io/apa7/reference/apa_parameters.md),
  [`apa_performance()`](https://wjschne.github.io/apa7/reference/apa_performance.md),
  and
  [`apa_performance_comparison()`](https://wjschne.github.io/apa7/reference/apa_performance_comparison.md)
  support survey-weighted generalized linear models
  ([`survey::svyglm()`](https://rdrr.io/pkg/survey/man/svyglm.html)),
  which gave an error before. Coefficients have design-based standard
  errors (Taylor series linearization or replicate weights) and *t*
  tests on the design’s degrees of freedom, with exponentiated
  coefficients for logit and log links.
  [`apa_note()`](https://wjschne.github.io/apa7/reference/apa_note.md)
  names the model and the survey package (Lumley, 2004), describes the
  design (strata, primary sampling units and stages, weights, and finite
  population correction) or its replicate weights, and gives *N* and the
  sum of the weights.
  [`apa_performance()`](https://wjschne.github.io/apa7/reference/apa_performance.md)
  gives the weighted *R*² (Nagelkerke’s pseudo-*R*² for binomial and
  Poisson models) and the design-based *AIC* (Lumley & Scott, 2015).
  Lists of models are compared with design-based Wald *F* tests of the
  added terms
  ([`survey::regTermTest()`](https://rdrr.io/pkg/survey/man/regTermTest.html)),
  because the models have no likelihood, and by *R*² and its change
  (Nagelkerke’s pseudo-*R*² alone for binomial and Poisson models).
  [`apa_anova()`](https://wjschne.github.io/apa7/reference/apa_anova.md)
  tests each term with a design-based Wald *F* test (Type II by default,
  or Type III), on the design’s degrees of freedom, from
  [`car::Anova()`](https://rdrr.io/pkg/car/man/Anova.html); factors with
  several levels get one test. Before,
  [`apa_anova()`](https://wjschne.github.io/apa7/reference/apa_anova.md)
  gave these models the table of `lm` models (with a warning), whose
  tests ignored the design. Survey-weighted Cox models
  ([`survey::svycoxph()`](https://rdrr.io/pkg/survey/man/svycoxph.html),
  which got the `coxph` table with a warning) have hazard ratios with
  design-based standard errors and *z* tests, a note that describes the
  design and gives *N*, the sum of the weights, and the number of
  events, the weighted concordance in
  [`apa_performance()`](https://wjschne.github.io/apa7/reference/apa_performance.md),
  and design-based Wald *F* tests in lists. Survey-weighted ordinal
  regressions
  ([`survey::svyolr()`](https://rdrr.io/pkg/survey/man/svyolr.html)) are
  supported too: coefficients with cumulative odds ratios and thresholds
  as for `polr` models, *t* tests on the design’s degrees of freedom
  (from [`summary()`](https://rdrr.io/r/base/summary.html), because
  `parameters` computes them incorrectly for these models), McFadden’s
  pseudo-*R*² from the weighted deviances, tests of each term in
  [`apa_anova()`](https://wjschne.github.io/apa7/reference/apa_anova.md),
  and Wald *F* comparisons.

- [`apa_parameters()`](https://wjschne.github.io/apa7/reference/apa_parameters.md),
  [`apa_performance()`](https://wjschne.github.io/apa7/reference/apa_performance.md),
  and
  [`apa_performance_comparison()`](https://wjschne.github.io/apa7/reference/apa_performance_comparison.md)
  support instrumental-variable regressions fit with
  [`ivreg::ivreg()`](https://zeileis.github.io/ivreg/reference/ivreg.html)
  (and the older
  [`AER::ivreg()`](https://rdrr.io/pkg/AER/man/ivreg.html)), and
  fixed-effects models fit with fixest (`feols()`, `feglm()`, and
  `fepois()`, with or without instruments). Tables have the layout of
  `lm` tables (or of `glm` tables, with *OR* or *IRR*, for fixest GLMs),
  without standardized coefficients. The note names the instrumented
  predictors and their instruments, the absorbed fixed effects with
  their numbers of levels, how the standard errors were computed (e.g.,
  “clustered by school (79 clusters)”, from the model or from `vcov`),
  and the fixed-effect groups that fixest dropped.
  [`apa_performance()`](https://wjschne.github.io/apa7/reference/apa_performance.md)
  of IV models gives the tests of the instruments, one row per test: the
  first-stage (weak instruments) *F* for each instrumented predictor,
  the Wu–Hausman test, and Sargan’s test for overidentified models.
  Linear fixed-effects models get *R*² and the within *R*². Lists of
  models are compared with Wald *F* tests of the coefficients each model
  adds, from each model’s covariance matrix
  ([`fixest::wald()`](https://lrberge.github.io/fixest/reference/wald.html)
  for fixest models), not with changes in *R*². Several estimations from
  one fixest call (`fixest_multi` objects, e.g., `feols(c(y1, y2) ~ x)`,
  `split = ~group`, or `csw()`) are shown as a list of models named for
  the outcome, sample, or right-hand side that differs; only models that
  differ in their right-hand sides are compared with Wald tests.
  `apa_parameters(fit, stage = "first")` shows the first-stage
  regressions of IV models: the regression of each instrumented
  predictor on the instruments and the other predictors, under a heading
  row for each (for fixest models, with the model’s fixed effects and
  standard errors).

- [`apa_parameters()`](https://wjschne.github.io/apa7/reference/apa_parameters.md),
  [`apa_performance()`](https://wjschne.github.io/apa7/reference/apa_performance.md),
  and
  [`apa_performance_comparison()`](https://wjschne.github.io/apa7/reference/apa_performance_comparison.md)
  support regressions pooled after multiple imputation with mice: `mira`
  objects (from `with(imp, lm(...))` or `with(imp, glm(...))`) and
  `mipo` objects (from
  [`mice::pool()`](https://amices.org/mice/reference/pool.html)), which
  gave an error before. Coefficients are pooled with Rubin’s rules, and
  each is tested with a *t* test on its own small-sample degrees of
  freedom (Barnard & Rubin, 1999), shown in a *df* column. Logistic and
  log-link models show exponentiated coefficients (e.g., *OR*), and
  `"FMI"` (a new column format) adds each coefficient’s fraction of
  missing information.
  [`apa_note()`](https://wjschne.github.io/apa7/reference/apa_note.md)
  gives the number of imputed data sets, the pooling rules, the link of
  `glm` analyses, and *N*, and cites Rubin (1987) and van Buuren and
  Groothuis-Oudshoorn (2011).
  [`apa_performance()`](https://wjschne.github.io/apa7/reference/apa_performance.md)
  gives *R*² and adjusted *R*² pooled with
  [`mice::pool.r.squared()`](https://amices.org/mice/reference/pool.r.squared.html)
  (Harel, 2009) for `lm` analyses; mice pools no fit statistics for
  `glm` analyses, so they give an error that points to comparisons.
  Lists of models and
  [`apa_performance_comparison()`](https://wjschne.github.io/apa7/reference/apa_performance_comparison.md)
  use pooled Wald *F* tests of the added terms
  ([`mice::D1()`](https://amices.org/mice/reference/D1.html), mice’s
  default; Li et al., 1991). Only `lm` and `glm` analyses are supported.

### Table notes and citations

- The notes of lists of models whose *N* differs give one sentence with
  each model’s *N* (e.g., “*N* = 2,963 (Gender: Male) and 2,803 (Gender:
  Female).” or “*N* = 32 (Models 1 and 2) and 27 (Model 3).”). Before,
  most such notes gave no *N*, and some gave one sentence per model.
- The notes of
  [`apa_slopes()`](https://wjschne.github.io/apa7/reference/apa_means.md)
  give Johnson–Neyman intervals for models with a link function, such as
  logistic and Poisson regression
  ([`glm()`](https://rdrr.io/r/stats/glm.html),
  [`lme4::glmer()`](https://rdrr.io/pkg/lme4/man/glmer.html), and
  [`glmmTMB::glmmTMB()`](https://rdrr.io/pkg/glmmTMB/man/glmmTMB.html)).
  The intervals are computed on the link scale (e.g., log odds), where
  the slope changes linearly with the moderator, and the note says so
  (e.g., “the slope of Extraversion (on the logit scale) is
  significant”). Before, they were given only for models with an
  identity link. Generalized linear models whose dispersion is estimated
  (e.g., Gaussian or Gamma) use *t* with the residual degrees of
  freedom, as their coefficient tests do; before, Gaussian
  [`glm()`](https://rdrr.io/r/stats/glm.html) models used the normal
  distribution.
- The scale sentence of
  [`apa_means()`](https://wjschne.github.io/apa7/reference/apa_means.md),
  [`apa_contrasts()`](https://wjschne.github.io/apa7/reference/apa_means.md),
  and
  [`apa_slopes()`](https://wjschne.github.io/apa7/reference/apa_means.md)
  notes for models with a link function (e.g., logistic regression) says
  whether predictions were back-transformed before or after averaging.
  Since modelbased 0.19.0, `estimate = "average"` and `"population"`
  default to `predict = "response"` for `glm` models, which
  back-transforms each prediction and then averages them; the note now
  says “each prediction was back-transformed from the logit scale before
  averaging”. With `predict = "inverse_link"`, it says “predictions were
  averaged on the logit scale and then back-transformed”. Before, both
  said “back-transformed from the logit scale”, which described only the
  default `estimate = "typical"` (unchanged).

### Settings

- Variable labels can be set once for every table.
  `apa7_defaults(labels = c(ses = "Socioeconomic status", read_comp = "Reading comprehension"))`
  names these variables by their labels, as written, in every table and
  note: the rows of
  [`apa_descriptives()`](https://wjschne.github.io/apa7/reference/apa_descriptives.md),
  [`apa_cor()`](https://wjschne.github.io/apa7/reference/apa_cor.md),
  [`apa_htest()`](https://wjschne.github.io/apa7/reference/apa_htest.md),
  [`apa_reliability()`](https://wjschne.github.io/apa7/reference/apa_reliability.md),
  [`apa_loadings()`](https://wjschne.github.io/apa7/reference/apa_loadings.md),
  and
  [`apa_collinearity()`](https://wjschne.github.io/apa7/reference/apa_collinearity.md);
  the terms, headings, and notes of
  [`apa_parameters()`](https://wjschne.github.io/apa7/reference/apa_parameters.md),
  [`apa_anova()`](https://wjschne.github.io/apa7/reference/apa_anova.md),
  [`apa_means()`](https://wjschne.github.io/apa7/reference/apa_means.md),
  [`apa_contrasts()`](https://wjschne.github.io/apa7/reference/apa_means.md),
  [`apa_slopes()`](https://wjschne.github.io/apa7/reference/apa_means.md),
  and
  [`apa_subgroups()`](https://wjschne.github.io/apa7/reference/apa_subgroups.md);
  and the variables of `lavaan` and meta-analysis tables. In model
  terms, each variable is replaced by its label and factor levels are
  not (e.g., `ses [High]` becomes “Socioeconomic status–High”, and an
  interaction with `grade` becomes “Socioeconomic status × Grade”).
  `apa7_defaults(labels = character(0))` removes them, and like the
  other settings,
  [`apa7_defaults()`](https://wjschne.github.io/apa7/reference/apa7_defaults.md)
  returns the previous labels so that they can be restored. The labels
  are stored in the `labels` property of
  [`column_formats()`](https://wjschne.github.io/apa7/reference/column_formats.md),
  which was reserved in apa7 0.3.0, so labels set there are now used,
  too.
- Variables with a `"label"` attribute, as in data imported from SPSS,
  Stata, or SAS with haven, or labeled with the labelled package, are
  named by it in every table and note, unless the default labels or the
  `labels` argument name them. Model tables read the attributes from the
  model’s data. Before, the attributes were ignored; use
  `apa7_defaults(label_attributes = FALSE)` (or
  `options(apa7.label_attributes = FALSE)`) to ignore them again.
- Every table function that shows variable names takes `labels`
  ([`apa_descriptives()`](https://wjschne.github.io/apa7/reference/apa_descriptives.md)
  and
  [`apa_chisq()`](https://wjschne.github.io/apa7/reference/apa_chisq.md)
  already did). Its labels are added to the default labels and replace
  them for the variables they name. Variables without a label are
  formatted as before (or shown as they are with
  `format_variable_names = FALSE`).
  [`apa_performance()`](https://wjschne.github.io/apa7/reference/apa_performance.md)
  takes `labels` too, for the outcomes of multivariate linear models and
  the instrumented predictors in the tests of instrumental-variable
  models.

### Other improvements and bug fixes

- Lists of
  [`estimatr::lm_robust()`](https://declaredesign.org/r/estimatr/reference/lm_robust.html)
  models with the same absorbed fixed effects now say in the note that
  the first model is tested against a model with only the fixed effects.
  Before, the note said “a model with only a constant”, though the test
  was right.

- [`apa_parameters()`](https://wjschne.github.io/apa7/reference/apa_parameters.md)
  of
  [`estimatr::lm_robust()`](https://declaredesign.org/r/estimatr/reference/lm_robust.html)
  models takes `ci` as a documented argument. It worked before, through
  `...`.

- Errors from
  [`apa_htest()`](https://wjschne.github.io/apa7/reference/apa_htest.md)
  (e.g., a grouping variable with one group, or an odds ratio of a
  larger table) and from the effect sizes of mixed models in
  [`apa_anova()`](https://wjschne.github.io/apa7/reference/apa_anova.md)
  name the function you called. Before, they named an internal function,
  and
  [`apa_htest()`](https://wjschne.github.io/apa7/reference/apa_htest.md)
  errors came wrapped in a purrr message.

- Errors and warnings raised inside apa7’s internal functions name the
  function you called in every table function (e.g.,
  [`apa_reliability()`](https://wjschne.github.io/apa7/reference/apa_reliability.md),
  [`apa_loadings()`](https://wjschne.github.io/apa7/reference/apa_loadings.md),
  [`apa_cor()`](https://wjschne.github.io/apa7/reference/apa_cor.md),
  [`apa_means()`](https://wjschne.github.io/apa7/reference/apa_means.md),
  [`apa_htest()`](https://wjschne.github.io/apa7/reference/apa_htest.md)
  with test objects or Bayes factors, the convergence warnings of
  Bayesian models, and the warning about models that inherit an
  unchecked method). Before, many named an internal function (e.g.,
  [`vapply()`](https://rdrr.io/r/base/lapply.html) or `null_loglik()`),
  and some came wrapped in a purrr message.

- [`apa_supported_models()`](https://wjschne.github.io/apa7/reference/apa_supported_models.md)
  says that `censReg` panel models and lists of Tobit models are not
  supported.

- `apa_htest(effect_size = "cohens_w")` asks effectsize for the
  unadjusted Cohen’s *w*, as it does for Cramér’s *V* and *φ*. The next
  version of effectsize corrects *w* for small-sample bias by default,
  which would have changed the values and broken the column. The values
  shown do not change.

- New
  [`apa_supported_models()`](https://wjschne.github.io/apa7/reference/apa_supported_models.md)
  lists the classes of models and other objects that apa7’s table
  functions take, like
  [`insight::supported_models()`](https://easystats.github.io/insight/reference/is_model_supported.html):
  a tibble with each class, the function that takes it, the class of the
  method that makes the table, whether it is supported, and a note on
  limits (e.g., `glm` models in
  [`apa_anova()`](https://wjschne.github.io/apa7/reference/apa_anova.md),
  which have no *F* tests, and `vglm` models, which must have the
  [`VGAM::tobit()`](https://rdrr.io/pkg/VGAM/man/tobit.html) family). It
  is built from the classes each method was tested with, so it changes
  with the code. The error for a model without a table points to it.

- Lists of multivariate regressions (`lm(cbind(y1, y2) ~ x)`, class
  `mlm`) work in
  [`apa_parameters()`](https://wjschne.github.io/apa7/reference/apa_parameters.md)
  and
  [`apa_performance_comparison()`](https://wjschne.github.io/apa7/reference/apa_performance_comparison.md),
  which gave an error before. Each model is tested against the one
  before it (the first against a model with only a constant) with the
  approximate *F* of Pillai’s trace for the added terms, from
  `anova.mlm()`: a starred *F* row in the rows layout, and *V*, *F*,
  *df*, and *p* columns in comparisons. Lists that mix multivariate and
  other models give a clear error.

- [`apa_anova()`](https://wjschne.github.io/apa7/reference/apa_anova.md)
  gives sequential (Type I) multivariate tests of
  `lm(cbind(y1, y2) ~ x)` fits, as for
  [`manova()`](https://rdrr.io/r/stats/manova.html) fits. Before, it
  gave an error unless `type = 2` or `3` was given.

- [`apa_parameters()`](https://wjschne.github.io/apa7/reference/apa_parameters.md),
  [`apa_performance()`](https://wjschne.github.io/apa7/reference/apa_performance.md),
  and
  [`apa_anova()`](https://wjschne.github.io/apa7/reference/apa_anova.md)
  warn, once per session, when a model inherits a method that apa7 has
  not checked for its class (e.g., a model that is also a `glm` or a
  `gam`), because the table’s labels, tests, or note may not fit it.
  Before, such models got the other model’s table without a warning.
  Objects that no method handles give a clear error instead of R’s “no
  applicable method”; when the easystats packages support the model, the
  error suggests a basic table,
  `parameters::model_parameters(fit) |> apa_format_columns() |> apa_flextable()`.

- [`matrix_display()`](https://wjschne.github.io/apa7/reference/matrix_display.md)
  returns an object of class `apa7_latex` rather than `latex`, a class
  that other packages use too. When `Hmisc` was loaded (e.g., by the
  `mediation` package), printing the result gave the error “\$ operator
  is invalid for atomic vectors”, and apa7’s `knit_print()` method would
  have displayed `Hmisc`’s own `latex` objects. The result is displayed
  the same way in documents, and is printed as LaTeX in the console.

- `matrix_display(include_names = FALSE)` works. Before, it always gave
  an error.

- A label that contains its variable’s name as a word (e.g.,
  `labels = c(hp = "Gross hp")`) is no longer applied twice. Before,
  lists of models and
  [`apa_flextable()`](https://wjschne.github.io/apa7/reference/apa_flextable.md)
  with labels set by `apa7_defaults(labels = )` showed “Gross Gross hp”,
  because the second pass labeled the “hp” in the label.

- Labels apply to variables whose names have periods or underscores
  (e.g.,
  `labels = c(avg.ed = "Parents' education", read_comp = "Reading")`) in
  the terms of model tables. Before, these variables kept their
  formatted names (“Avg ed”, “Read comp”), because parameters writes
  such names with spaces in model terms.

- [`apa_performance_comparison()`](https://wjschne.github.io/apa7/reference/apa_performance_comparison.md)
  gives an error for models that
  [`apa_performance()`](https://wjschne.github.io/apa7/reference/apa_performance.md)
  has no table for (e.g., `nls` models). Before, it compared them as if
  they were linear models: for instrumental-variable models, which are
  now supported, it gave *F* tests from changes in *R*², which are not
  valid for them.

- The documentation of
  [`apa_collinearity()`](https://wjschne.github.io/apa7/reference/apa_collinearity.md)’s
  `"SE_factor"` column says that it is *GVIF*^(1/(2*df*)) for terms with
  more than 1 *df*, not √*VIF* (as the column’s header already did).

## apa7 0.3.0 *2026-12-01*

CRAN release: 2026-12-01

### Changes that can affect existing tables

These change the output of code that worked with apa7 0.2.0.

- `table_width` works the same way in every function that takes it
  ([`apa_flextable()`](https://wjschne.github.io/apa7/reference/apa_flextable.md),
  [`apa_style()`](https://wjschne.github.io/apa7/reference/apa_style.md),
  [`apa_cor()`](https://wjschne.github.io/apa7/reference/apa_cor.md),
  [`apa_chisq()`](https://wjschne.github.io/apa7/reference/apa_chisq.md),
  and
  [`pretty_widths()`](https://wjschne.github.io/apa7/reference/pretty_widths.md)):
  a proportion of the page width from 0 to 1, the name of a width
  (`"page"`, `"landscape"`, or `"column"`), or a named number (e.g.,
  `c(landscape = .8)` or `c(cm = 10)`). Its default, `NULL`, is the new
  `table_width` setting of
  [`apa7_defaults()`](https://wjschne.github.io/apa7/reference/apa7_defaults.md)
  (1, the full width of the page, unless changed). This changes three
  functions:
  - [`apa_cor()`](https://wjschne.github.io/apa7/reference/apa_cor.md):
    `table_width` was a width in inches.
  - [`pretty_widths()`](https://wjschne.github.io/apa7/reference/pretty_widths.md):
    `table_width` was a width in `unit`, with `NULL` for the page width.
  - [`apa_style()`](https://wjschne.github.io/apa7/reference/apa_style.md):
    `table_width` defaulted to 0 (only as wide as the contents); use
    `table_width = 0` for that.

  A number greater than 1 is still read as inches (or in `unit` in
  [`pretty_widths()`](https://wjschne.github.io/apa7/reference/pretty_widths.md)),
  with a warning to write it with its unit (e.g., `c(inches = 5)`), and
  a table wider than its page fills the page. In
  [`apa_cor()`](https://wjschne.github.io/apa7/reference/apa_cor.md),
  the table’s width now matches `table_width`: before, the number
  column’s adjustment made the table wider than requested (e.g., 6.71
  rather than 6.5 inches), and very narrow tables could get a Variable
  column of negative width.
- The `accuracy` setting now changes the number of decimals in tables.
  Before, the default column formats kept the accuracy they had when
  apa7 was loaded, so `apa7_defaults(accuracy = .001)` did not change
  the decimals of most tables. Setting `column_formats` without
  `accuracy` in
  [`apa7_defaults()`](https://wjschne.github.io/apa7/reference/apa7_defaults.md)
  makes the formats’ own accuracy the `accuracy` setting.
- [`apa_parameters()`](https://wjschne.github.io/apa7/reference/apa_parameters.md)
  introduces the fixed and random effects of mixed models (`lme4`,
  `glmmTMB`, and `nlme`) with “Fixed effects” and “Random effects”
  heading rows, as
  [`parameters::model_parameters()`](https://easystats.github.io/parameters/reference/model_parameters.html)
  does. Use `effect_headings = FALSE` to leave them out. The
  random-effects heading names the statistic of the *SD* rows (e.g.,
  “Random effects (*SD*)”), and each cluster (grouping factor) gets a
  subheading with its terms indented below it, so cluster names are not
  repeated on every row. Correlations name their own statistic (e.g.,
  “*r* (Constant, Days)”), and nested clusters are spelled out (e.g.,
  “Classroom in School”).
- [`apa_cor()`](https://wjschne.github.io/apa7/reference/apa_cor.md)
  passes its other arguments to
  [`correlation::correlation()`](https://easystats.github.io/correlation/reference/correlation.html)
  rather than
  [`psych::corTest()`](https://rdrr.io/pkg/psych/man/corr.test.html).
  `adjust` is still accepted as `p_adjust`, and `use = "complete"`
  removes incomplete rows, each with a warning.
- [`apa_chisq()`](https://wjschne.github.io/apa7/reference/apa_chisq.md)
  has been rewritten to work like the other table functions. It returns
  a tibble (an `apa7_tbl`) that is displayed as an APA-style table in
  documents, and
  [`apa_note()`](https://wjschne.github.io/apa7/reference/apa_note.md)
  writes its note instead of the footer it added itself.
  - The variables are chosen with `variable` (the rows) and `by` (the
    columns), unquoted or quoted. A data frame with exactly two columns
    still works without them: the first column gives the columns of the
    table, and the second gives its rows, as before.
  - `percent` shows percentages of each column (`"column"`, the default,
    as before), of each row (`"row"`), or of the whole sample
    (`"total"`), or counts only (`"none"`), with `percent_digits`
    decimals. `total = TRUE` (default) adds a “Total” row and column.
  - `test` chooses the chi-square test of independence (`"chisq"`,
    default), Fisher’s exact test (`"fisher"`), or no test (`"none"`). 2
    × 2 tables use Yates’s continuity correction unless
    `correct = FALSE`, and the note says so. When an expected count is
    below 5, the note says that the chi-square approximation may be
    inaccurate.
  - The effect size is *φ* for 2 × 2 tables and Cramér’s *V* otherwise
    (`effect_size`). Before, it was the adjusted Cramér’s *V* (labeled
    “Adj. Cramer’s *V*”) for every table.
  - The note gives the number of cases left out because of missing
    values, and `labels` names the variables.
  - The arguments that styled the flextable (e.g., `note`, `font_size`,
    and `table_width`) and `suppress_warnings` are deprecated. If any is
    given, a flextable is returned as before, with a warning. Pass the
    table to
    [`apa_flextable()`](https://wjschne.github.io/apa7/reference/apa_flextable.md)
    instead, with `note = TRUE` for the note.
- [`column_formats()`](https://wjschne.github.io/apa7/reference/column_formats.md)
  takes variable labels as `labels`, named by the variables (e.g.,
  `c(parental_income = "Parental Income")`), as
  [`apa_descriptives()`](https://wjschne.github.io/apa7/reference/apa_descriptives.md)
  and
  [`apa_chisq()`](https://wjschne.github.io/apa7/reference/apa_chisq.md)
  do. `variable_labels`, which was named by the labels, still works,
  with a warning. Both are reserved for a future version, in which they
  will be the default labels of every table function; no table function
  uses them yet. Its `intercept_text` and `starred_columns` arguments,
  which no function ever used, are deprecated: set the intercept label
  with `apa7_defaults(intercept_text = )` and stars with each table
  function’s `starred`.
- [`apa_cor()`](https://wjschne.github.io/apa7/reference/apa_cor.md)
  returns a tibble (an `apa7_tbl`) that is displayed as an APA-style
  table in documents, like the other table functions, and
  [`apa_note()`](https://wjschne.github.io/apa7/reference/apa_note.md)
  writes its note. Before, it returned a flextable with the note below
  it.
  - With apaquarto, use `#| apa-note: !expr apa7::apa_note(tbl)`.
    Otherwise, use `apa_flextable(tbl, note = TRUE)`, which lays out the
    table as before: numbered variables under a “Variable” header,
    correlation columns of equal width, and centered summary columns.
  - The probability note is now part of the note’s paragraph, ending
    with a period, rather than a paragraph of its own.
  - The arguments that styled the flextable (`note`, `font_family`,
    `font_size`, `text_color`, `border_color`, `border_width`,
    `line_spacing`, and `table_width`) and `output` are deprecated. If
    any is given, a flextable is returned as before (or the table, for
    `output = "tibble"`), with a warning. Pass the table to
    [`apa_flextable()`](https://wjschne.github.io/apa7/reference/apa_flextable.md),
    which takes the same arguments, instead.
  - `column_formats` now formats the summary columns. Before, it was
    ignored.
- Tables of lists of models from
  [`apa_parameters()`](https://wjschne.github.io/apa7/reference/apa_parameters.md)
  put the model comparison statistics (e.g., *R*² and Δ*R*²) in rows
  below each model’s parameters (and random effects), as in many
  hierarchical regression tables, rather than in columns. This makes
  room for more statistics without widening the table. Use
  `performance_layout = "columns"` for the earlier layout. In both
  layouts, the first model has no change statistics (before, lists of
  GAMs showed its *R*² as its change). In rows, each kind of model has
  its own default statistics: its fit (e.g., *R*² and Δ*R*² for linear
  models, a pseudo-*R*² for GLMs, and the marginal and conditional *R*²
  for mixed models), the test of the change with its degrees of freedom
  in the label (e.g., *F*(1, 29) or *χ*²(2)), and *AIC* where it helps.
  The stars are on the test, which tests the first model against a model
  with only a constant (and the random effects of mixed models), as in
  hierarchical regression tables. The columns layout keeps its defaults.
- Three arguments were renamed so that the same idea has the same name
  everywhere. The old names still work, with a warning:
  - `apa_cor(p_value = )` is now `alpha`, as in
    [`p2stars()`](https://wjschne.github.io/apa7/reference/p2stars.md)
    and
    [`add_star_column()`](https://wjschne.github.io/apa7/reference/add_star_column.md).
  - `apa_p_star_note(x = )` is now `alpha`.
  - `add_break_columns(d = )` is now `data`, as in the other functions.
- Some models that inherit from a supported class get their own tables
  instead of the parent’s, which did not fit them:
  [`MASS::rlm`](https://rdrr.io/pkg/MASS/man/rlm.html) models got an
  `lm` table (with an ordinary-least-squares *β* and nothing saying the
  fit was robust),
  [`geepack::geeglm`](https://rdrr.io/pkg/geepack/man/geeglm.html)
  models got a GLM table (without a test statistic, and with likelihood
  ratio tests and *AIC* in lists), and
  [`manova()`](https://rdrr.io/r/stats/manova.html) models got an `aov`
  table. Conditional logistic
  ([`survival::clogit`](https://rdrr.io/pkg/survival/man/clogit.html)),
  tobit ([`AER::tobit`](https://rdrr.io/pkg/AER/man/tobit.html)), and
  survey-weighted
  ([`survey::svyglm`](https://rdrr.io/pkg/survey/man/svyglm.html))
  models, which would get Cox, parametric survival, or GLM tables with
  the wrong labels and notes, now give an error. See “New models” below.
- Notes say *p* ≤ .05 (and ≤ .01 and ≤ .001) where they explain stars or
  bold, matching the values that are marked: a *p*-value equal to a
  threshold has always been starred or bolded, but star notes (from
  [`apa_p_star_note()`](https://wjschne.github.io/apa7/reference/apa_p_star_note.md)
  and
  [`apa_cor()`](https://wjschne.github.io/apa7/reference/apa_cor.md)),
  [`apa_cor()`](https://wjschne.github.io/apa7/reference/apa_cor.md)’s
  bold note, and Johnson–Neyman sentences said *p* \< .05.
- [`apa_note()`](https://wjschne.github.io/apa7/reference/apa_note.md)
  gives the sample size of every model table (e.g., “*N* = 32.”),
  including `lm`, `glm`, ordinal, and multinomial models, so notes that
  were empty now have a sentence, and `apa_flextable(note = TRUE)`
  always adds a note to these tables. Mixed models give the number of
  clusters of each grouping factor (e.g., “*N* = 180 observations
  (Subject: 18 clusters).”). Lists of models give *N* once when the
  models share it.
- [`apa_note()`](https://wjschne.github.io/apa7/reference/apa_note.md)
  puts non-breaking spaces (U+00A0) around comparison signs (=, \<, \>,
  ≤, ≥, ≠, ≈), so that “*N* = 32” or “*p* ≤ .05” never breaks across
  lines. Code that searches note text for `" = "` should search for
  `"\u00A0=\u00A0"` instead.
- Table notes are now single-spaced, even when the table is
  double-spaced. This applies to `apa_flextable(note = TRUE)`,
  [`apa_cor()`](https://wjschne.github.io/apa7/reference/apa_cor.md),
  [`apa_chisq()`](https://wjschne.github.io/apa7/reference/apa_chisq.md),
  and footers styled by
  [`apa_style()`](https://wjschne.github.io/apa7/reference/apa_style.md).
  `line_spacing` now sets only the spacing of the header and body.

### New table functions

- New
  [`apa_descriptives()`](https://wjschne.github.io/apa7/reference/apa_descriptives.md)
  makes descriptive statistics tables (“Table 1”): *M* (*SD*) or *Mdn*
  (*IQR*) for continuous variables and *n* (%) for categorical
  variables, with a column for each group of `by` and for the whole
  sample, and optional tests of group differences (`test = "auto"`,
  `"chisq"`, or `"fisher"`).
  [`apa_note()`](https://wjschne.github.io/apa7/reference/apa_note.md)
  says which statistics are shown and lists missing values.
- [`apa_descriptives()`](https://wjschne.github.io/apa7/reference/apa_descriptives.md)
  uses Fisher’s exact test instead of the chi-square test for a
  categorical variable whose table has an expected count below 5, and
  the note names those variables (`test = "chisq"` or `"fisher"` chooses
  one test for all). New `missing = "row"` shows the missing values of
  each variable in a “Missing” row instead of the note, and
  `range = TRUE` adds a “Range” row (minimum and maximum) below each
  continuous variable.
- New
  [`apa_reliability()`](https://wjschne.github.io/apa7/reference/apa_reliability.md)
  makes reliability and item analysis tables: for each item, *M*, *SD*,
  the corrected item–total correlation, and Cronbach’s α if deleted,
  followed for each scale by the scale mean and *SD*, α with a
  confidence interval, McDonald’s *ω*_(total), and the mean inter-item
  correlation. It handles several scales, reverse-keyed items, and items
  scored 0 or 1 (difficulty and KR-20), and `level = "scales"` gives one
  row per scale. `flag = .30` bolds item–total correlations below .30
  and values of α if deleted above the scale’s α, as `flag` bolds large
  *VIF*s in
  [`apa_collinearity()`](https://wjschne.github.io/apa7/reference/apa_collinearity.md).
- [`apa_descriptives()`](https://wjschne.github.io/apa7/reference/apa_descriptives.md)
  selects `variables`, `by`, and `categorical`, and
  [`apa_reliability()`](https://wjschne.github.io/apa7/reference/apa_reliability.md)
  selects the items in `scales` and `reverse`, with unquoted or quoted
  names or tidyselect helpers (e.g.,
  `variables = c(age, starts_with("item")), by = group` or
  `scales = list(Anxiety = anx1:anx5), reverse = c(anx2, anx4)`).
- New
  [`apa_means()`](https://wjschne.github.io/apa7/reference/apa_means.md),
  [`apa_contrasts()`](https://wjschne.github.io/apa7/reference/apa_means.md),
  and
  [`apa_slopes()`](https://wjschne.github.io/apa7/reference/apa_means.md)
  make tables of estimated marginal means, contrasts (e.g., pairwise
  comparisons after an ANOVA), and simple slopes (e.g., to probe a
  moderation effect) from
  [`modelbased::estimate_means()`](https://easystats.github.io/modelbased/reference/estimate_means.html),
  [`estimate_contrasts()`](https://easystats.github.io/modelbased/reference/estimate_contrasts.html),
  and
  [`estimate_slopes()`](https://easystats.github.io/modelbased/reference/estimate_slopes.html).
  They take a model (with the modelbased arguments, such as `by`,
  `contrast`, `trend`, and `p_adjust`) or the modelbased output. Other
  variables in `by` get heading rows, probabilities from logistic models
  have no leading zero, and
  [`apa_note()`](https://wjschne.github.io/apa7/reference/apa_note.md)
  says what the values are, how the other predictors were held constant,
  on which scale the estimates are, which level was subtracted from
  which, and how *p*-values were adjusted for multiple comparisons.
  Moderator values set with a modelbased shortcut are named (e.g.,
  `by = "x=[sd]"` gives “−1*SD* (12.23)”, “*M* (14.23)”, and “+1*SD*
  (16.23)”, and `"x=[fivenum]"` gives the minimum, quartiles, median,
  and maximum), contrasts between such values (`contrast = "x=[sd]"`)
  are labeled by name (e.g., “+1*SD* − *M*”), and a numeric variable
  named in `by` without values (`by = "x"`) is set to its mean and 1
  *SD* above and below it rather than to the 10 values that modelbased
  uses by default. `by`, `contrast` (in
  [`apa_contrasts()`](https://wjschne.github.io/apa7/reference/apa_means.md)),
  and `trend` (in
  [`apa_slopes()`](https://wjschne.github.io/apa7/reference/apa_means.md))
  are named arguments, and their variable names can be quoted or
  unquoted (e.g., `apa_contrasts(fit, contrast = cyl, by = am)`). Models
  with variable names that are not syntactic (e.g.,
  `` `Partner Status` ``), for which marginaleffects gives standard
  errors of 0 or `NA`, are refit with syntactic names, and the tables
  keep the original names.
- [`apa_contrasts()`](https://wjschne.github.io/apa7/reference/apa_means.md)
  adds Cohen’s *d* with its confidence interval for models of continuous
  outcomes with an identity link (e.g.,
  [`lm()`](https://rdrr.io/r/stats/lm.html) and
  [`aov()`](https://rdrr.io/r/stats/aov.html)): each difference divided
  by the model’s residual standard deviation, with an interval that
  accounts for the uncertainty in that standard deviation (as in
  [`emmeans::eff_size()`](https://rvlenth.github.io/emmeans/reference/eff_size.html)).
  For mixed models, give the standard deviation with `sd`.
  `effect_size = FALSE` leaves *d* out, and
  [`apa_note()`](https://wjschne.github.io/apa7/reference/apa_note.md)
  says how it was computed.
- The note of
  [`apa_slopes()`](https://wjschne.github.io/apa7/reference/apa_means.md)
  gives the Johnson–Neyman intervals (Johnson & Neyman, 1936) when the
  slope depends on a single continuous moderator through a two-way
  interaction: the values of the moderator, within its observed range,
  at which the slope is significant. The boundaries are computed exactly
  from the coefficients and their covariance matrix, rather than from a
  grid of moderator values. `johnson_neyman = FALSE` leaves them out.
- New
  [`apa_n_factors()`](https://wjschne.github.io/apa7/reference/apa_n_factors.md)
  makes a factor retention table from
  [`parameters::n_factors()`](https://easystats.github.io/parameters/reference/n_factors.html):
  each method (e.g., parallel analysis, Velicer’s minimum average
  partial test, and the Kaiser criterion) with the number of factors it
  suggests, the numbers supported by the most methods bolded, and method
  names spelled out. With `table = "agreement"`, each suggested number
  of factors gets a row with the number of methods that suggest it and
  the cumulative variance explained. It can run
  [`parameters::n_factors()`](https://easystats.github.io/parameters/reference/n_factors.html)
  on a data frame or format its output, and
  [`apa_note()`](https://wjschne.github.io/apa7/reference/apa_note.md)
  names the number of factors supported by the most methods.
- New
  [`apa_collinearity()`](https://wjschne.github.io/apa7/reference/apa_collinearity.md)
  makes tables of collinearity diagnostics from
  [`performance::check_collinearity()`](https://easystats.github.io/performance/reference/check_collinearity.html):
  the variance inflation factor (*VIF*) of each predictor with its
  confidence interval, and tolerance (or the standard-error inflation
  factor and the tolerance interval). Terms with more than 1 *df* get
  generalized *VIF*s, models with several parts (e.g., zero-inflated
  models) get a heading for each part, and `flag = 10` (or 5) bolds
  large *VIF*s.
  [`apa_note()`](https://wjschne.github.io/apa7/reference/apa_note.md)
  names the terms with generalized *VIF*s, explains the *VIF*s of
  interaction terms, and defines tolerance.
- New
  [`apa_htest()`](https://wjschne.github.io/apa7/reference/apa_htest.md)
  runs *t* tests (Welch’s or Student’s, two-group or one-sample),
  Wilcoxon rank-sum and signed-rank tests, correlation tests (Pearson,
  Spearman, or Kendall), and chi-square tests of independence on the
  variables in a data frame, and makes a table with one row per outcome
  (e.g., `apa_htest(d, mpg + hp ~ am)`). It shows group means and
  standard deviations (or medians) under group spanners, the test
  statistic, *df*, *p*, and an effect size with a two-sided confidence
  interval: Cohen’s *d* or Hedges’ *g*, the rank-biserial correlation,
  or Cramér’s *V*, *φ*, or Cohen’s *w*. Effect sizes are computed from
  the data, so they do not depend on where the function is called, and
  Cohen’s *d* for Welch’s test is exact rather than approximated from
  *t*.
  [`apa_note()`](https://wjschne.github.io/apa7/reference/apa_note.md)
  says which tests were done, how *d* was standardized, and what the
  abbreviations stand for.
- [`apa_htest()`](https://wjschne.github.io/apa7/reference/apa_htest.md)
  runs paired *t* tests and Wilcoxon signed-rank tests of paired
  variables with [`Pair()`](https://rdrr.io/r/stats/Pair.html) in the
  formula (e.g., `apa_htest(d, Pair(pre, post) ~ 1)`, or several pairs
  joined with `+`). Paired *t* tests show *d*_(av) by default, which is
  comparable to *d* for independent groups; *d*_(z), *d*_(rm), and
  Hedges’ *g* versions come from
  [`effectsize::repeated_measures_d()`](https://easystats.github.io/effectsize/reference/repeated_measures_d.html).
  New `pair_labels` argument sets the headings above each pair’s
  descriptive statistics.
- [`apa_htest()`](https://wjschne.github.io/apa7/reference/apa_htest.md)
  accepts test results already computed: an `htest` object from
  [`t.test()`](https://rdrr.io/r/stats/t.test.html),
  [`wilcox.test()`](https://rdrr.io/r/stats/wilcox.test.html),
  [`cor.test()`](https://rdrr.io/r/stats/cor.test.html), or
  [`chisq.test()`](https://rdrr.io/r/stats/chisq.test.html), or a list
  of them. Effect sizes are computed from what the objects keep (exactly
  for one-sample and paired *t* tests and for chi-square tests of
  independence, and approximately for two-sample *t* tests), and
  [`apa_note()`](https://wjschne.github.io/apa7/reference/apa_note.md)
  says how.
- New
  [`apa_subgroups()`](https://wjschne.github.io/apa7/reference/apa_subgroups.md)
  makes a table of a subgroup analysis of a meta-analysis fit with
  [`metafor::rma()`](https://wviechtb.github.io/metafor/reference/rma.uni.html):
  each subgroup’s *k*, pooled estimate, confidence interval, *p*, and
  *I*², followed by the overall estimate. By default, each subgroup has
  its own *τ*² and the subgroups are compared with *Q*_(between); with
  `tau2 = "common"`, the estimates and the test (*Q*_(M), or *F* with
  the Knapp–Hartung adjustment) come from a meta-regression with the
  subgroup as a moderator.
  [`apa_note()`](https://wjschne.github.io/apa7/reference/apa_note.md)
  describes the model and gives the test of subgroup differences.
- New
  [`apa_publication_bias()`](https://wjschne.github.io/apa7/reference/apa_publication_bias.md)
  makes a table of tests and corrections for publication bias in
  meta-analyses fit with
  [`metafor::rma()`](https://wviechtb.github.io/metafor/reference/rma.uni.html):
  Egger’s regression test with its limit estimate, Begg and Mazumdar’s
  rank correlation test, trim and fill with the number of imputed
  studies and the adjusted estimate, and (optionally) the fail-safe *N*.
  Adjusted estimates are on the same scale as in
  [`apa_parameters()`](https://wjschne.github.io/apa7/reference/apa_parameters.md),
  and
  [`apa_note()`](https://wjschne.github.io/apa7/reference/apa_note.md)
  gives the unadjusted pooled estimate and describes each method.

### New models

- [`apa_anova()`](https://wjschne.github.io/apa7/reference/apa_anova.md)
  makes *F* tables of the fixed effects of linear mixed models from
  [`lme4::lmer()`](https://rdrr.io/pkg/lme4/man/lmer.html) or
  [`lmerTest::lmer()`](https://rdrr.io/pkg/lmerTest/man/lmer.html), and
  formats ANOVA tables from lmerTest’s
  [`anova()`](https://rdrr.io/r/stats/anova.html). Tests come from
  lmerTest, with Kenward-Roger (default, as in
  [`apa_parameters()`](https://wjschne.github.io/apa7/reference/apa_parameters.md))
  or Satterthwaite (`ddf = "Satterthwaite"`) denominator degrees of
  freedom, and are Type III by default. The table shows *df*_(effect),
  *df*_(error), *F*, and *p*. Partial effect sizes, computed from *F*
  and its degrees of freedom, are shown only when requested (e.g.,
  `effect_size = "eta"`).
  [`apa_note()`](https://wjschne.github.io/apa7/reference/apa_note.md)
  gives the type of tests, the degrees-of-freedom method, and how the
  effect size was computed.
- [`apa_anova()`](https://wjschne.github.io/apa7/reference/apa_anova.md)
  makes tables of multivariate analyses of variance from
  [`manova()`](https://rdrr.io/r/stats/manova.html), from
  [`lm()`](https://rdrr.io/r/stats/lm.html) with several outcomes
  (`lm(cbind(y1, y2) ~ x)`), and from
  [`car::Anova()`](https://rdrr.io/pkg/car/man/Anova.html) tables of
  such models. Each effect has its multivariate statistic (Pillai’s
  trace by default; `test = "Wilks"`, `"Hotelling-Lawley"`, or `"Roy"`),
  its approximate *F* test with *df*₁ and *df*₂, and partial *η*²
  computed from the approximate *F*. Sums of squares are sequential by
  default, and `type = 2` or `3` gives
  [`car::Anova()`](https://rdrr.io/pkg/car/man/Anova.html) tests.
  `univariate = TRUE` shows the ANOVA of each outcome under its own
  heading instead.
  [`apa_note()`](https://wjschne.github.io/apa7/reference/apa_note.md)
  names the statistic, the outcomes, *N* (when the model, rather than a
  [`car::Anova()`](https://rdrr.io/pkg/car/man/Anova.html) table, is
  given), and the type of sums of squares. Before,
  [`manova()`](https://rdrr.io/r/stats/manova.html) models were treated
  as `aov` models, and multivariate
  [`lm()`](https://rdrr.io/r/stats/lm.html) models gave an error.
- [`apa_parameters()`](https://wjschne.github.io/apa7/reference/apa_parameters.md)
  and
  [`apa_performance()`](https://wjschne.github.io/apa7/reference/apa_performance.md)
  support multinomial logistic regression models fit with
  [`nnet::multinom()`](https://rdrr.io/pkg/nnet/man/multinom.html). Each
  outcome category gets a heading row naming its comparison with the
  reference category (e.g., “Part time vs. Not working”), with its
  coefficients indented below it (or `category_headings = FALSE` for
  labels such as “Part time: Constant”). Exponentiated coefficients are
  odds ratios relative to the reference category, labeled *OR*, and
  [`apa_note()`](https://wjschne.github.io/apa7/reference/apa_note.md)
  names the reference category.
  [`apa_performance()`](https://wjschne.github.io/apa7/reference/apa_performance.md)
  reports McFadden’s pseudo-*R*², and lists of multinomial models are
  compared with likelihood ratio tests.
- [`apa_parameters()`](https://wjschne.github.io/apa7/reference/apa_parameters.md)
  and
  [`apa_performance()`](https://wjschne.github.io/apa7/reference/apa_performance.md)
  support zero-inflated and hurdle count models fit with
  [`pscl::zeroinfl()`](https://rdrr.io/pkg/pscl/man/zeroinfl.html) and
  [`pscl::hurdle()`](https://rdrr.io/pkg/pscl/man/hurdle.html). The
  count model and the zero model appear under their own headings (“Count
  model”, and “Zero-inflation model” or “Zero hurdle model”; or labels
  such as “Zero-inflation: Ment” with `component_headings = FALSE`), and
  only the count model’s coefficients are exponentiated (*IRR*).
  [`apa_note()`](https://wjschne.github.io/apa7/reference/apa_note.md)
  names the count distribution, gives the negative binomial dispersion
  parameter, and says what the zero model’s coefficients mean. Lists of
  these models are compared with likelihood ratio tests.
- [`apa_parameters()`](https://wjschne.github.io/apa7/reference/apa_parameters.md)
  and
  [`apa_performance()`](https://wjschne.github.io/apa7/reference/apa_performance.md)
  support beta regression models fit with
  [`betareg::betareg()`](https://rdrr.io/pkg/betareg/man/betareg.html),
  for outcomes between 0 and 1 such as proportions. The mean model and
  the precision model (*φ*) are under their own headings (or labeled
  with `component_headings = FALSE`), and with a logit link, the mean
  model’s exponentiated coefficients are odds ratios (*OR*). A constant
  precision is shown as one *φ* row without a test.
  [`apa_note()`](https://wjschne.github.io/apa7/reference/apa_note.md)
  names the links and gives *N*.
  [`apa_performance()`](https://wjschne.github.io/apa7/reference/apa_performance.md)
  shows betareg’s pseudo-*R*² and *AIC*, and
  [`apa_performance_comparison()`](https://wjschne.github.io/apa7/reference/apa_performance_comparison.md)
  compares nested models with likelihood ratio tests.
- [`apa_parameters()`](https://wjschne.github.io/apa7/reference/apa_parameters.md)
  and
  [`apa_performance()`](https://wjschne.github.io/apa7/reference/apa_performance.md)
  support quantile regression models fit with
  [`quantreg::rq()`](https://rdrr.io/pkg/quantreg/man/rq.html).
  Coefficients are tested with *t* tests, with standard errors chosen
  with the new `se` argument (Hendricks–Koenker sandwich estimates by
  default), and
  [`apa_note()`](https://wjschne.github.io/apa7/reference/apa_note.md)
  names the quantile and the standard errors. Models with several
  quantiles (e.g., `tau = c(.25, .5, .75)`) show each quantile’s
  estimates side by side under column spanners, or stacked under heading
  rows with `quantiles = "rows"`.
  [`apa_performance()`](https://wjschne.github.io/apa7/reference/apa_performance.md)
  shows the Koenker–Machado *R*¹ and *AIC* of each quantile, and lists
  of models are compared by *R*¹ and *AIC*, without tests.
- [`apa_parameters()`](https://wjschne.github.io/apa7/reference/apa_parameters.md)
  and
  [`apa_performance()`](https://wjschne.github.io/apa7/reference/apa_performance.md)
  support robust regression models fit with
  [`MASS::rlm()`](https://rdrr.io/pkg/MASS/man/rlm.html) and
  [`robustbase::lmrob()`](https://rdrr.io/pkg/robustbase/man/lmrob.html).
  The table has the layout of a linear regression without standardized
  coefficients, and
  [`apa_note()`](https://wjschne.github.io/apa7/reference/apa_note.md)
  names the estimator and its weights (e.g., MM-estimation with bisquare
  weights), says how the standard errors were computed, and gives *N*
  and the number of cases with weights below .10.
  [`apa_performance()`](https://wjschne.github.io/apa7/reference/apa_performance.md)
  shows the robust *R*² and residual scale of `lmrob` models and the
  robust scale of `rlm` models.
  [`apa_performance_comparison()`](https://wjschne.github.io/apa7/reference/apa_performance_comparison.md)
  compares nested `lmrob` models with robust Wald tests and `rlm` models
  without tests. Before, `rlm` models got an ordinary linear regression
  table, and `lmrob` models gave an error.
- [`apa_parameters()`](https://wjschne.github.io/apa7/reference/apa_parameters.md)
  and
  [`apa_performance()`](https://wjschne.github.io/apa7/reference/apa_performance.md)
  support Cox proportional hazards models fit with
  [`survival::coxph()`](https://rdrr.io/pkg/survival/man/coxph.html).
  Coefficients are tested with *z* tests, and their exponentiated values
  are hazard ratios (*HR*).
  [`apa_note()`](https://wjschne.github.io/apa7/reference/apa_note.md)
  names the model and gives the number of cases and of events.
  [`apa_performance()`](https://wjschne.github.io/apa7/reference/apa_performance.md)
  shows Nagelkerke’s pseudo-*R*², the concordance index (*C*), and
  *AIC*, and
  [`apa_performance_comparison()`](https://wjschne.github.io/apa7/reference/apa_performance_comparison.md)
  compares nested models with likelihood ratio tests.
- [`apa_parameters()`](https://wjschne.github.io/apa7/reference/apa_parameters.md)
  and
  [`apa_performance()`](https://wjschne.github.io/apa7/reference/apa_performance.md)
  support parametric survival models fit with
  [`survival::survreg()`](https://rdrr.io/pkg/survival/man/survreg.html)
  (accelerated failure time models). Coefficients are changes in log
  survival time, tested with *z* tests, and their exponentiated values
  are time ratios (*TR*). The log of the scale parameter has its own
  row, tested only for Weibull models (where it tests the exponential
  model).
  [`apa_note()`](https://wjschne.github.io/apa7/reference/apa_note.md)
  names the distribution and gives the number of cases and of events.
  [`apa_performance()`](https://wjschne.github.io/apa7/reference/apa_performance.md)
  shows Nagelkerke’s pseudo-*R*², the concordance index (*C*), and
  *AIC*, and
  [`apa_performance_comparison()`](https://wjschne.github.io/apa7/reference/apa_performance_comparison.md)
  compares nested models with likelihood ratio tests.
- [`apa_parameters()`](https://wjschne.github.io/apa7/reference/apa_parameters.md)
  and
  [`apa_performance()`](https://wjschne.github.io/apa7/reference/apa_performance.md)
  support generalized additive models fit with
  [`mgcv::gam()`](https://rdrr.io/pkg/mgcv/man/gam.html) and
  [`mgcv::bam()`](https://rdrr.io/pkg/mgcv/man/bam.html). The table has
  the parametric terms (coefficients, standard errors, and *t* or *z*
  tests) and the smooth terms (effective degrees of freedom and
  approximate *F* or *χ*² tests) under their own headings
  (`terms = "parametric"` or `"smooth"` shows one kind). Smooth terms
  are labeled by type and variables (e.g., “s(Age)”, “te(Longitude,
  Latitude)”), with a row for each level of a factor-`by` variable, and
  [`apa_note()`](https://wjschne.github.io/apa7/reference/apa_note.md)
  names the method that estimated the smoothing parameters.
  [`apa_performance()`](https://wjschne.github.io/apa7/reference/apa_performance.md)
  gives the adjusted *R*² and the deviance explained. Lists of GAMs are
  compared by *R*² and *AIC*, without nested tests, which are not well
  defined for penalized smooths.
- [`apa_parameters()`](https://wjschne.github.io/apa7/reference/apa_parameters.md)
  and
  [`apa_performance()`](https://wjschne.github.io/apa7/reference/apa_performance.md)
  support generalized estimating equations fit with
  [`geepack::geeglm()`](https://rdrr.io/pkg/geepack/man/geeglm.html).
  Coefficients have geepack’s robust (sandwich) standard errors,
  exponentiated coefficients by link (e.g., *OR*), and Wald *z* tests,
  and the estimated working correlation (*α*) is shown below them
  (`correlation_rows`).
  [`apa_note()`](https://wjschne.github.io/apa7/reference/apa_note.md)
  names the link, the working correlation, the kind of standard errors,
  and the numbers of observations and clusters.
  [`apa_performance()`](https://wjschne.github.io/apa7/reference/apa_performance.md)
  gives QIC and QIC_(u) rather than *AIC* or *R*², and lists of models
  are compared by QIC with Wald tests of the added terms. Before,
  `geeglm` models were treated as GLMs: the table had no test statistic,
  and lists got likelihood ratio tests and *AIC*, which GEE models do
  not have.
- [`apa_parameters()`](https://wjschne.github.io/apa7/reference/apa_parameters.md)
  and
  [`apa_performance()`](https://wjschne.github.io/apa7/reference/apa_performance.md)
  support mixed models fit with
  [`glmmTMB::glmmTMB()`](https://rdrr.io/pkg/glmmTMB/man/glmmTMB.html).
  Fixed effects are tested with *z* tests, coefficients of log and logit
  links are exponentiated by default (e.g., *IRR* for negative binomial
  models), and random effects are shown as for `lme4` models.
  Zero-inflation and dispersion parts appear under their own headings
  (“Zero-inflation model”, “Dispersion model”), and
  [`apa_note()`](https://wjschne.github.io/apa7/reference/apa_note.md)
  gives their scale. glmmTMB models also work in lists of models and in
  [`apa_performance_comparison()`](https://wjschne.github.io/apa7/reference/apa_performance_comparison.md).
- [`apa_parameters()`](https://wjschne.github.io/apa7/reference/apa_parameters.md)
  and
  [`apa_performance()`](https://wjschne.github.io/apa7/reference/apa_performance.md)
  support linear mixed models fit with
  [`nlme::lme()`](https://rdrr.io/pkg/nlme/man/lme.html). Fixed effects
  are tested with *t* tests using nlme’s degrees of freedom, random
  effects are shown as for `lme4` models, and parameters of residual
  correlation structures (e.g., `corAR1()`) and variance functions
  (e.g., `varIdent()`) are shown below the residual *SD*.
  [`apa_note()`](https://wjschne.github.io/apa7/reference/apa_note.md)
  names the structures and says how the degrees of freedom were
  computed. `lme` models also work in lists of models and in
  [`apa_performance_comparison()`](https://wjschne.github.io/apa7/reference/apa_performance_comparison.md).
- [`apa_parameters()`](https://wjschne.github.io/apa7/reference/apa_parameters.md)
  and
  [`apa_performance()`](https://wjschne.github.io/apa7/reference/apa_performance.md)
  support ordinal mixed models (cumulative link mixed models fit with
  [`ordinal::clmm()`](https://rdrr.io/pkg/ordinal/man/clmm.html)). The
  predictors and thresholds are displayed as for
  [`ordinal::clm()`](https://rdrr.io/pkg/ordinal/man/clm.html) models
  (Wald *z* tests, cumulative odds ratios for logit links, and untested
  thresholds), and the random effects as for `lme4` models.
  [`apa_performance()`](https://wjschne.github.io/apa7/reference/apa_performance.md)
  shows the marginal and conditional *R*² and *AIC*, and
  [`apa_performance_comparison()`](https://wjschne.github.io/apa7/reference/apa_performance_comparison.md)
  compares nested models with likelihood ratio tests.
- [`apa_performance()`](https://wjschne.github.io/apa7/reference/apa_performance.md)
  makes fit-index tables for `lavaan` models (e.g., from
  [`lavaan::cfa()`](https://rdrr.io/pkg/lavaan/man/cfa.html) and
  [`lavaan::sem()`](https://rdrr.io/pkg/lavaan/man/sem.html)): the model
  *χ*² test, CFI, TLI, RMSEA with its 90% confidence interval, and SRMR
  (or any of these plus AIC and BIC). Models fit with robust estimators
  (e.g., MLR or WLSMV) show the scaled *χ*² test and robust (or scaled)
  indices.
  [`apa_note()`](https://wjschne.github.io/apa7/reference/apa_note.md)
  gives the sample size, the estimator, and how missing data were
  handled, and defines the abbreviations. Lists of lavaan models give
  one row per model.
- [`apa_parameters()`](https://wjschne.github.io/apa7/reference/apa_parameters.md)
  makes parameter tables for `lavaan` models. Fully standardized
  estimates (*β*) with their standard errors and *p*-values are shown by
  default (`standardize = FALSE` for unstandardized estimates), under
  headings for factor loadings (e.g., Visual → x1), regressions (e.g.,
  Speed ← Visual), correlations (e.g., Visual ↔︎ Textual), and defined
  parameters such as indirect effects. Variances, intercepts, and
  thresholds can be added. Parameters fixed to set the scale are not
  tested, and
  [`apa_note()`](https://wjschne.github.io/apa7/reference/apa_note.md)
  names them, along with the estimator, the standardization, and robust
  or bootstrap standard errors.
- [`apa_parameters()`](https://wjschne.github.io/apa7/reference/apa_parameters.md)
  supports multiple-group `lavaan` models. The groups are shown side by
  side under column spanners (or stacked under group headings with
  `groups = "rows"`), and
  [`apa_note()`](https://wjschne.github.io/apa7/reference/apa_note.md)
  gives each group’s size and names the parameters constrained to be
  equal across groups.
- [`apa_loadings()`](https://wjschne.github.io/apa7/reference/apa_loadings.md)
  and
  [`apa_factor_cor()`](https://wjschne.github.io/apa7/reference/apa_factor_cor.md)
  accept `lavaan` models. The loading matrix shows the fully
  standardized loadings, sorted as for exploratory analyses, with
  loadings fixed at 0 left blank (cross-loadings are shown), and the
  factor correlation table shows the standardized latent correlations.
  [`apa_note()`](https://wjschne.github.io/apa7/reference/apa_note.md)
  gives the sample size and the estimator.
- [`apa_performance_comparison()`](https://wjschne.github.io/apa7/reference/apa_performance_comparison.md)
  compares nested `lavaan` models (e.g., the configural, metric, and
  scalar models of a measurement invariance analysis), each with the one
  before it. Each row shows the model’s fit and, under a “Change from
  previous model” spanner, the *χ*² difference test from
  [`lavaan::lavTestLRT()`](https://rdrr.io/pkg/lavaan/man/lavTestLRT.html)
  (scaled for robust estimators) and the changes in CFI and RMSEA (or
  TLI and SRMR).
  [`apa_note()`](https://wjschne.github.io/apa7/reference/apa_note.md)
  names the difference test.
- [`apa_cor()`](https://wjschne.github.io/apa7/reference/apa_cor.md)
  computes its correlations with
  [`correlation::correlation()`](https://easystats.github.io/correlation/reference/correlation.html)
  (now imported) rather than
  [`psych::corTest()`](https://rdrr.io/pkg/psych/man/corr.test.html), so
  the table can show Spearman, Kendall, robust, partial, or multilevel
  correlations with the new `method`, `p_adjust`, and `partial`
  arguments, and other arguments are passed to
  [`correlation::correlation()`](https://easystats.github.io/correlation/reference/correlation.html).
  The defaults (Pearson correlations, pairwise deletion, and unadjusted
  *p*-values) give the same tables as before. Variable names with spaces
  work for every kind of correlation, because
  [`apa_cor()`](https://wjschne.github.io/apa7/reference/apa_cor.md)
  uses internal names while computing them.
  [`apa_cor()`](https://wjschne.github.io/apa7/reference/apa_cor.md)
  also accepts the output of
  [`correlation::correlation()`](https://easystats.github.io/correlation/reference/correlation.html).
  The note says what kind of correlations are shown and how the
  *p*-values were adjusted for multiple comparisons.
- [`apa_parameters()`](https://wjschne.github.io/apa7/reference/apa_parameters.md)
  and
  [`apa_performance()`](https://wjschne.github.io/apa7/reference/apa_performance.md)
  support meta-analyses fit with
  [`metafor::rma()`](https://wviechtb.github.io/metafor/reference/rma.uni.html).
  For models without moderators,
  [`apa_parameters()`](https://wjschne.github.io/apa7/reference/apa_parameters.md)
  shows each study’s effect size, confidence interval, and percentage of
  the total weight, followed by the pooled estimate under a rule. The
  effect-size column is named by the measure (e.g., *g*, *r*, or *RR*);
  ratios are exponentiated, and Fisher’s *z* values are converted back
  to correlations (`transform = FALSE` keeps the analysis scale).
  Meta-regressions get a coefficient table, with exponentiated
  coefficients for ratio measures.
  [`apa_performance()`](https://wjschne.github.io/apa7/reference/apa_performance.md)
  gives *k*, *Q*, *τ*², *I*² (and *τ*, *H*², and confidence intervals),
  and, for meta-regressions, the test of the moderators and *R*².
  [`apa_note()`](https://wjschne.github.io/apa7/reference/apa_note.md)
  names the measure and the model (including the estimator of *τ*² and
  the Knapp–Hartung adjustment) and gives the test of the pooled
  estimate, its prediction interval, and the test of heterogeneity.
  Multilevel meta-analyses fit with
  [`metafor::rma.mv()`](https://wviechtb.github.io/metafor/reference/rma.mv.html)
  (random intercepts at one or more nested levels, e.g., effect sizes in
  studies) get the same tables, with each level’s variance component
  (*σ*²) and the multilevel *I*² (Cheung, 2014). A new article describes
  the tables.

### Table notes and citations

- Articles cited in table notes (e.g., for trim and fill or the
  multilevel *I*²) can be resolved by citeproc and added to the
  reference list. apa7 comes with a BibTeX file of these references, and
  [`apa7_write_bib()`](https://wjschne.github.io/apa7/reference/apa7_write_bib.md)
  copies it to a document’s folder. With the new `citations` argument of
  [`apa_note()`](https://wjschne.github.io/apa7/reference/apa_note.md)
  (or `options(apa7.citations = )`), citations are written as Pandoc
  citation keys (`"keys"`, e.g., `[@duvalTrimFillSimple2000]`) or as
  text (`"text"`, e.g., “(Duval & Tweedie, 2000)”). The default,
  `"auto"`, writes a key when a Quarto or R Markdown document is being
  rendered and its bibliography has that entry, and text otherwise, so
  listing the file in the document’s `bibliography` is enough. A
  bibliography set for a whole Quarto project or folder (in
  `_quarto.yml` or `_metadata.yml`) is found, too. References cited in
  notes inside flextables (from `apa_flextable(note = TRUE)`,
  [`apa_cor()`](https://wjschne.github.io/apa7/reference/apa_cor.md),
  and
  [`apa_chisq()`](https://wjschne.github.io/apa7/reference/apa_chisq.md))
  are added to the document’s reference list: ftExtra formats such a
  note on its own, so apa7 adds the keys to the document’s `nocite`
  field when the table is printed. The keys are those of Zotero’s Better
  BibTeX extension. Notes cite the methods they name: Kenward–Roger and
  Satterthwaite degrees of freedom, Greenhouse–Geisser and Huynh–Feldt
  corrections, generalized *η*², Feldt’s confidence interval for α and
  McDonald’s *ω*_(total), the generalized *VIF*, paired-samples *d*,
  Holm and Benjamini–Hochberg adjustments, the DerSimonian–Laird
  estimator and Knapp–Hartung adjustment, the multilevel *I*²,
  publication-bias methods, the MLM and MLR estimators and scaled *χ*²
  difference tests of `lavaan`, and pseudo-*R*² (Tjur, Nagelkerke,
  McFadden, and the marginal *R*² of mixed models), which notes of lists
  of models now define.

### Settings

- [`apa7_defaults()`](https://wjschne.github.io/apa7/reference/apa7_defaults.md)
  sets all of apa7’s settings in one place: new `print` and `citations`
  arguments set the `apa7.print` and `apa7.citations` options. Its other
  simple settings (`accuracy`, `font_family`, `intercept_text`,
  `width_aware_padding`, and `page_width`) are now R options, too
  (`apa7.accuracy`, `apa7.font_family`, `apa7.intercept_text`,
  `apa7.width_aware_padding`, and `apa7.page_width`), so they can be set
  with [`options()`](https://rdrr.io/r/base/options.html), including in
  an `.Rprofile` file, before apa7 is loaded.
  [`apa7_defaults()`](https://wjschne.github.io/apa7/reference/apa7_defaults.md)
  checks its values before changing anything, and it returns the
  previous values of the settings it changed, which
  `do.call(apa7_defaults, old)` restores (before, it returned the
  settings’ environment itself, which changed along with the settings).
  `apa7_defaults(reset = TRUE)` now restores the same *p*-value
  formatter that is used when apa7 is loaded.
- New `page_width` setting in
  [`apa7_defaults()`](https://wjschne.github.io/apa7/reference/apa7_defaults.md)
  sets the width of the text area that tables fill: a number in inches,
  or the name of a paper size, whose width less APA’s 1-inch margins is
  used (e.g., `apa7_defaults(page_width = "a4")` for 6.27 inches). The
  paper sizes are those of Typst’s `page` function (e.g., `"a4"`,
  `"a5"`, `"us-letter"`, `"us-legal"`).
  [`apa_flextable()`](https://wjschne.github.io/apa7/reference/apa_flextable.md),
  [`apa_cor()`](https://wjschne.github.io/apa7/reference/apa_cor.md),
  and
  [`pretty_widths()`](https://wjschne.github.io/apa7/reference/pretty_widths.md)
  use it in place of the fixed 6.5 inches (the width of letter-size
  paper with 1-inch margins, which is still the default).
- Tables can be made for landscape pages and for two-column documents
  without changing the page width. `table_width = "landscape"` fills the
  text area of a landscape page, `table_width = "column"` fills one
  column of a two-column page, and `table_width = "page"` (or
  `"portrait"`) fills a portrait page, in every table function. A named
  number gives a proportion of one of these widths (e.g.,
  `c(landscape = .8)`) or a width in `inches`, `cm`, or `mm` (e.g.,
  `c(cm = 10)`).
  - New `landscape_width` and `column_width` settings in
    [`apa7_defaults()`](https://wjschne.github.io/apa7/reference/apa7_defaults.md)
    give these widths in inches. By default, they follow `page_width`:
    the paper’s height less 1-inch margins (9 inches for letter-size
    paper), and the width of a column in apaquarto’s two-column journal
    mode (`documentmode: jou`), which has 0.75-inch margins and a gutter
    of 4% of the text width (3.36 inches for letter-size paper).
  - New `table_width` setting in
    [`apa7_defaults()`](https://wjschne.github.io/apa7/reference/apa7_defaults.md)
    sets the default width of tables (e.g.,
    `apa7_defaults(table_width = "column")` in a two-column document).
    Proportions given to a table function are then proportions of that
    width.
  - New `apa7-width` chunk option (`apa7.width` in R Markdown) sets the
    width of the tables made in one code chunk, including tables printed
    automatically, without changing any other table (e.g.,
    `#| apa7-width: landscape`, or `#| apa7-width: {landscape: .8}`). A
    `table_width` given to a function overrides it. A chunk with
    apaquarto’s `apa-twocolumn: true`, which spans a table across both
    columns of a two-column page, makes the table as wide as the page.
  - When `page_width` and `table_width` are not set with
    [`apa7_defaults()`](https://wjschne.github.io/apa7/reference/apa7_defaults.md),
    the document being rendered supplies them: its `papersize` (e.g.,
    `papersize: a4`) sets the paper, and apaquarto’s `documentmode` sets
    the margins (0.75 inches on each side in journal mode and 1.5 inches
    on the left in thesis mode). In journal mode (`documentmode: jou`),
    which sets the text in two columns, tables are as wide as a column
    unless a chunk or function asks for another width, and a table with
    `apa-twocolumn: true` spans both columns.
  - The Getting Started article has a new section on table widths.
- New `font_size` setting in
  [`apa7_defaults()`](https://wjschne.github.io/apa7/reference/apa7_defaults.md)
  (the `apa7.font_size` option) sets the font size of all tables and
  their notes (12 points by default).
  [`apa_flextable()`](https://wjschne.github.io/apa7/reference/apa_flextable.md),
  [`apa_style()`](https://wjschne.github.io/apa7/reference/apa_style.md),
  [`apa_cor()`](https://wjschne.github.io/apa7/reference/apa_cor.md),
  and
  [`apa_chisq()`](https://wjschne.github.io/apa7/reference/apa_chisq.md)
  use it unless `font_size` is given.
- New `line_spacing` setting in
  [`apa7_defaults()`](https://wjschne.github.io/apa7/reference/apa7_defaults.md)
  (the `apa7.line_spacing` option) sets the spacing of the headers and
  bodies of all tables (2, double spacing, by default; APA style also
  allows 1.5 or single spacing in tables).
  [`apa_flextable()`](https://wjschne.github.io/apa7/reference/apa_flextable.md),
  [`apa_style()`](https://wjschne.github.io/apa7/reference/apa_style.md),
  [`apa_cor()`](https://wjschne.github.io/apa7/reference/apa_cor.md),
  and
  [`apa_chisq()`](https://wjschne.github.io/apa7/reference/apa_chisq.md)
  use it unless `line_spacing` is given. Notes stay single-spaced.

### Other improvements and bug fixes

- [`apa_parameters()`](https://wjschne.github.io/apa7/reference/apa_parameters.md)
  and
  [`apa_performance()`](https://wjschne.github.io/apa7/reference/apa_performance.md)
  of multivariate linear models (`lm(cbind(y1, y2) ~ x)`) gave an
  internal error and a single residual *SD* for all outcomes. Now
  [`apa_parameters()`](https://wjschne.github.io/apa7/reference/apa_parameters.md)
  shows each outcome’s coefficients (*B*, *SE*, β, *t*, *p*) under a
  heading for each outcome, or side by side with `outcomes = "columns"`,
  and the note says that they come from separate regressions.
  [`apa_performance()`](https://wjschne.github.io/apa7/reference/apa_performance.md)
  gives a row for each outcome with its *R*², adjusted *R*², and
  residual *SD* (and its overall *F* test with `metrics = "all"`). Lists
  of multivariate models give an error saying that they are not
  supported yet.
- New `performance_layout` argument for lists of models in
  [`apa_parameters()`](https://wjschne.github.io/apa7/reference/apa_parameters.md):
  `"rows"` puts the model comparison metrics (e.g., *R*² and Δ*R*²) in
  rows below each model’s parameters (and random effects), with their
  values in the first value column, as in many hierarchical regression
  tables. The default, `"columns"`, keeps them in columns as before.
- New `random_scale` argument for mixed models in
  [`apa_parameters()`](https://wjschne.github.io/apa7/reference/apa_parameters.md):
  `"sd"` (default) for standard deviations and correlations, or
  `"variance"` for variances and covariances.
  [`apa_note()`](https://wjschne.github.io/apa7/reference/apa_note.md)
  defines the symbols.
- [`apa_flextable()`](https://wjschne.github.io/apa7/reference/apa_flextable.md)
  keeps the table width set by `table_width` when
  `pretty_widths = TRUE`. Before,
  [`pretty_widths()`](https://wjschne.github.io/apa7/reference/pretty_widths.md)
  reset it to the full width, so in HTML a table could be stretched
  wider than its columns.
- Decimal-aligned columns in
  [`apa_flextable()`](https://wjschne.github.io/apa7/reference/apa_flextable.md)
  tables are centered in HTML as well as in Word.
- Named character vectors can select columns in every argument that
  takes tidyselect selections (e.g., the items in `scales` and `reverse`
  of
  [`apa_reliability()`](https://wjschne.github.io/apa7/reference/apa_reliability.md),
  or `variables` of
  [`apa_descriptives()`](https://wjschne.github.io/apa7/reference/apa_descriptives.md)):
  the names are ignored. Before, tidyselect read them as new names and
  gave the error “Can’t rename variables in this context”, so a lookup
  vector such as `c(A1 = "Am indifferent to the feelings of others")`
  could not be used.
- [`apa_performance()`](https://wjschne.github.io/apa7/reference/apa_performance.md),
  [`apa_performance_comparison()`](https://wjschne.github.io/apa7/reference/apa_performance_comparison.md),
  and
  [`apa_parameters()`](https://wjschne.github.io/apa7/reference/apa_parameters.md)
  with a list of models no longer pass on insight’s warning about
  variable names quoted in backticks (e.g., `` `SAT-V` ``), which read
  well in tables and give the same results as other names. Other
  warnings are passed on as before.
- [`apa_cor()`](https://wjschne.github.io/apa7/reference/apa_cor.md)
  centers every summary column (e.g., *SD*, which was off-center when
  its values had different numbers of digits).
- [`apa_cor()`](https://wjschne.github.io/apa7/reference/apa_cor.md)
  lines up correlations on the decimal point when there are no star
  columns (`star_significant = FALSE` or `bold_significant = TRUE`), and
  lines up the summary columns (e.g., *M*, Skewness, and Kurtosis) on
  the decimal point.
- [`apa_flextable()`](https://wjschne.github.io/apa7/reference/apa_flextable.md)
  no longer re-formats row labels that
  [`apa_parameters()`](https://wjschne.github.io/apa7/reference/apa_parameters.md)
  (for `lme4` and `glmmTMB` models) and
  [`apa_htest()`](https://wjschne.github.io/apa7/reference/apa_htest.md)
  have already formatted. Before, random-effect labels such as “Subject:
  *r* (Constant, Days)” lost their spacing and commas in flextables.
- [`apa_performance_comparison()`](https://wjschne.github.io/apa7/reference/apa_performance_comparison.md)
  can star more than one column (e.g., `starred = c("deltaR2", "F")`).
  Before, it gave an error.
- [`apa_flextable()`](https://wjschne.github.io/apa7/reference/apa_flextable.md)
  no longer gives the error “Tibble columns must have compatible sizes”
  when formatting combines or drops columns: confidence-interval bounds
  (`CI`, `CI_low`, and `CI_high`, as in the output of
  [`parameters::parameters()`](https://easystats.github.io/parameters/reference/model_parameters.html))
  or `df_error` beside `t`.
- [`apa_format_columns()`](https://wjschne.github.io/apa7/reference/apa_format_columns.md)
  combines the confidence-interval columns of each column spanner (e.g.,
  `Model 1_CI`, `Model 1_CI_low`, and `Model 1_CI_high`) into one
  interval column with its own level (e.g., “Model 1_95% CI”). Before,
  it gave an error. A `CI` column without its bounds is left as it is.
- [`apa_format_columns()`](https://wjschne.github.io/apa7/reference/apa_format_columns.md)
  puts the degrees of freedom in the *t* header (e.g., *t*(28)) when it
  drops the `df_error` column. Before, the header was *t*, and the
  degrees of freedom were lost.
- `apa_flextable(note = TRUE)` adds the note of tables of several models
  from
  [`apa_parameters()`](https://wjschne.github.io/apa7/reference/apa_parameters.md).
  Before, it gave an error, because the note’s information was lost
  along the way.
- [`apa_parameters()`](https://wjschne.github.io/apa7/reference/apa_parameters.md),
  [`apa_performance()`](https://wjschne.github.io/apa7/reference/apa_performance.md),
  and
  [`apa_performance_comparison()`](https://wjschne.github.io/apa7/reference/apa_performance_comparison.md)
  give an error for conditional logistic regression models
  ([`survival::clogit()`](https://rdrr.io/pkg/survival/man/clogit.html)),
  tobit models
  ([`AER::tobit()`](https://rdrr.io/pkg/AER/man/tobit.html)), and
  survey-weighted GLMs
  ([`survey::svyglm()`](https://rdrr.io/pkg/survey/man/svyglm.html)),
  which are not supported yet. Before, they got the table of the class
  they inherit from (Cox models, parametric survival models, and GLMs),
  with labels or notes that do not fit them (e.g., hazard ratios for
  what are odds ratios).
- [`apa_parameters()`](https://wjschne.github.io/apa7/reference/apa_parameters.md)
  works for glmmTMB models without random effects (e.g., a beta
  regression with a dispersion formula). Before, it gave an error.
- [`pivot_wider_name_first()`](https://wjschne.github.io/apa7/reference/pivot_wider_name_first.md)
  uses its `names_prefix`, `names_sep`, and `names_vary` arguments,
  which it accepted but ignored. For example, `names_prefix = "Model "`
  turns `names_from` values 1 and 2 into the spanners “Model 1” and
  “Model 2”. The defaults give the same names as before.
- `header_align_vertical` in
  [`apa_flextable()`](https://wjschne.github.io/apa7/reference/apa_flextable.md)
  and
  [`apa_style()`](https://wjschne.github.io/apa7/reference/apa_style.md)
  aligns the header cells of every table. Before, it applied only when
  the first column was named `Variable` or `Predictor`, and other
  headers were always top-aligned.
- Every error, warning, and message uses cli formatting and names the
  function you called (e.g.,
  [`apa_anova()`](https://wjschne.github.io/apa7/reference/apa_anova.md)),
  with hints in separate lines. When a model needs a package that is not
  installed (e.g., car for Type 2 and 3 sums of squares, or lavaan),
  [`rlang::check_installed()`](https://rlang.r-lib.org/reference/is_installed.html)
  offers to install it in interactive sessions.
- The documentation of every argument was reviewed. Descriptions that
  contradicted the defaults were corrected (e.g., `trim_leading_zeros`
  and `add_plusses` in
  [`align_chr()`](https://wjschne.github.io/apa7/reference/align_chr.md),
  `inline` in
  [`apa_p()`](https://wjschne.github.io/apa7/reference/apa_p.md),
  `bracket` in
  [`matrix_display()`](https://wjschne.github.io/apa7/reference/matrix_display.md),
  `type` in
  [`add_list_column()`](https://wjschne.github.io/apa7/reference/add_list_column.md),
  and `right_tag` in
  [`tagger()`](https://wjschne.github.io/apa7/reference/tagger.md)), and
  units, accepted values, and defaults were added (e.g.,
  [`apa_flextable()`](https://wjschne.github.io/apa7/reference/apa_flextable.md)
  and
  [`apa_style()`](https://wjschne.github.io/apa7/reference/apa_style.md)
  sizes are in points).
  [`apa_note()`](https://wjschne.github.io/apa7/reference/apa_note.md)
  lists every table function whose notes it writes, and
  [`apa_performance()`](https://wjschne.github.io/apa7/reference/apa_performance.md)
  lists its default metrics for each kind of model.
- The documentation of `table_width` in
  [`apa_flextable()`](https://wjschne.github.io/apa7/reference/apa_flextable.md),
  [`apa_style()`](https://wjschne.github.io/apa7/reference/apa_style.md),
  and
  [`apa_chisq()`](https://wjschne.github.io/apa7/reference/apa_chisq.md)
  now says that it is a proportion of the container’s width (from 0 to
  1), not a width in pixels. A `table_width` that is not a valid width
  now gives a clear error instead of flextable’s “width is \> 1”.

## apa7 0.2.0 *2026-11-21*

CRAN release: 2026-11-21

- New
  [`apa_anova()`](https://wjschne.github.io/apa7/reference/apa_anova.md)
  makes APA-style ANOVA source tables for `aov` and `lm` models (Type 1
  sums of squares, or Types 2 and 3 via
  [`car::Anova()`](https://rdrr.io/pkg/car/man/Anova.html)),
  repeated-measures `aov` models with `Error()` strata, `afex` models,
  and tables from [`stats::anova()`](https://rdrr.io/r/stats/anova.html)
  and [`car::Anova()`](https://rdrr.io/pkg/car/man/Anova.html). Effect
  sizes (partial, non-partial, or generalized *η*², *ω*², or *ε*²) and
  their two-sided confidence intervals come from `effectsize`.

- New
  [`apa_note()`](https://wjschne.github.io/apa7/reference/apa_note.md)
  writes the text of a table note. For
  [`apa_parameters()`](https://wjschne.github.io/apa7/reference/apa_parameters.md)
  tables of regression models (including lists of models and `lme4`
  models), it says which robust standard errors were used, how
  mixed-model degrees of freedom were approximated, and that ordinal
  thresholds are not tested, and it defines the standardized
  coefficient, exponentiated coefficient (e.g., *OR*), confidence
  interval, and *R*² change columns. For
  [`apa_loadings()`](https://wjschne.github.io/apa7/reference/apa_loadings.md)
  and
  [`apa_factor_cor()`](https://wjschne.github.io/apa7/reference/apa_factor_cor.md)
  tables, it gives the extraction method and rotation, says that oblique
  loadings are pattern coefficients, and explains omitted and bolded
  loadings and the *h*², *u*², and Complexity columns. For
  [`apa_anova()`](https://wjschne.github.io/apa7/reference/apa_anova.md)
  tables, it gives the type of sums of squares, which effects have
  sphericity-corrected degrees of freedom (`afex` models), what the
  effect size and *MSE* stand for, and what stars or bold values mean.
  With apaquarto, use it as `#| apa-note: !expr apa7::apa_note(tbl)`.
  Without apaquarto, `apa_flextable(note = TRUE)` places the note below
  the table.

- [`apa_parameters()`](https://wjschne.github.io/apa7/reference/apa_parameters.md)
  now returns the ANOVA table for `aov`, repeated-measures `aov`, and
  `afex` models. Before, `aov` models were treated as `lm` models and
  gave a coefficients table.

- [`apa_loadings()`](https://wjschne.github.io/apa7/reference/apa_loadings.md)
  has been reworked:

  - It now returns an `apa7_tbl`, so it renders as a flextable in Quarto
    and R Markdown. It supports
    [`psych::principal()`](https://rdrr.io/pkg/psych/man/principal.html)
    as well as [`psych::fa()`](https://rdrr.io/pkg/psych/man/fa.html),
    and output from
    [`parameters::factor_analysis()`](https://easystats.github.io/parameters/reference/principal_components.html)
    and
    [`parameters::principal_components()`](https://easystats.github.io/parameters/reference/principal_components.html)
    (including unrotated components from
    [`stats::prcomp()`](https://rdrr.io/r/stats/prcomp.html)).
  - New `bold_max` argument bolds the largest loading in each row.
  - New `factor_names` argument relabels the factors.
  - New `variance` argument adds rows for the sum of squared loadings
    and the proportion and cumulative proportion of variance explained,
    with a rule above them.
  - New `communality`, `digits`, and `format_variable_names` arguments.
    [`apa_flextable()`](https://wjschne.github.io/apa7/reference/apa_flextable.md)
    no longer reformats item text in the `Variable` column.
  - Small loadings are now blank strings rather than `NA`.
  - The unused `column_formats` argument has been removed.

- New
  [`apa_factor_cor()`](https://wjschne.github.io/apa7/reference/apa_factor_cor.md)
  makes a table of factor correlations from obliquely rotated
  [`psych::fa()`](https://rdrr.io/pkg/psych/man/fa.html),
  [`psych::principal()`](https://rdrr.io/pkg/psych/man/principal.html),
  and
  [`parameters::factor_analysis()`](https://easystats.github.io/parameters/reference/principal_components.html)
  solutions.

- [`column_format()`](https://wjschne.github.io/apa7/reference/column_format.md)
  gains an `abbreviation` slot that says what a header stands for (e.g.,
  `"standardized coefficient"` for β).
  [`apa_note()`](https://wjschne.github.io/apa7/reference/apa_note.md)
  defines every abbreviated header in a table from these slots, for any
  table type, so setting the slot in `column_formats` adds or changes a
  definition. The default column formats define common abbreviations
  (e.g., CI, *AIC*, *BIC*, RMSEA, effect sizes, and *R*² variants), and
  [`column_formats()`](https://wjschne.github.io/apa7/reference/column_formats.md)
  gains a `get_abbreviations` getter. New column formats `h2`, `u2`, and
  `Complexity` set the headers of those
  [`apa_loadings()`](https://wjschne.github.io/apa7/reference/apa_loadings.md)
  columns.

- [`apa_flextable()`](https://wjschne.github.io/apa7/reference/apa_flextable.md)
  gains a `note` argument: `TRUE` adds the note from
  [`apa_note()`](https://wjschne.github.io/apa7/reference/apa_note.md)
  below the table, and a character string adds a custom note. The note
  does not affect column widths.

- [`apa_flextable()`](https://wjschne.github.io/apa7/reference/apa_flextable.md)
  leaves alone any columns named in a `"no_format_columns"` attribute of
  the data, and draws a rule above the row named in a `"rule_above"`
  attribute.

- Partial *η*² columns (`Eta2_partial`) are now headed *η*²_(p). New
  column formats: `Sum_Squares`, `Mean_Square`, `Eta2_generalized`,
  `Omega2`, `Omega2_partial`, `Epsilon2`, and `Epsilon2_partial`.

- [`make_apaquarto()`](https://wjschne.github.io/apa7/reference/make_apaquarto.md)
  and
  [`install_apaquarto()`](https://wjschne.github.io/apa7/reference/install_apaquarto.md)
  now list missing packages separately and ask a short “Install them
  now?” question, so the prompt is readable in the console (e.g., R on
  macOS). New `ask` argument installs missing packages without asking
  when `FALSE`. If installation is declined, the function stops and
  prints the
  [`install.packages()`](https://rdrr.io/r/utils/install.packages.html)
  command to run.

## apa7 0.1.3 *2026-05-26*

CRAN release: 2026-05-26

- Used AI (Claude) and old-fashioned effort to generate a more complete
  set of unit tests, fix minor bugs, and make documentation more
  consistent.
- User prompted to install any missing packages when running the
  `make_apaquarto` shiny app locally.

## apa7 0.1.1 *2025-09-07*

- Not released to CRAN; these changes reached CRAN in 0.1.3.
- Fix `align_chr` so that setting `format_numeric_character = FALSE`
  works.
- `list_column` gains a `unite` parameter that joins list and text
  columns.
- `add_star_column` no longer add stars if the column value is missing.

## apa7 0.1.0 *2025-09-10*

CRAN release: 2025-09-10

- Initial Cran Release

## apa7 0.0.0.9002

- removed apaquarto installation functions

## apa7 0.0.0.9001

- Added S7 objects for automatic column formats

## apa7 0.0.0.9000

- Initial development version
