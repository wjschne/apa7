# format model performance metrics in APA style

format model performance metrics in APA style

Fit indices of lavaan models

## Usage

``` r
apa_performance(
  fit,
  metrics = c("R2", "Sigma"),
  column_formats = NULL,
  labels = NULL
)

# S3 method for class 'stanreg'
apa_performance(
  fit,
  metrics = c("R2", "ELPD", "LOOIC"),
  column_formats = NULL,
  labels = NULL
)

# S3 method for class 'brmsfit'
apa_performance(
  fit,
  metrics = c("R2", "ELPD", "LOOIC"),
  column_formats = NULL,
  labels = NULL
)

# S3 method for class 'betareg'
apa_performance(
  fit,
  metrics = c("R2", "AIC"),
  column_formats = NULL,
  labels = NULL
)

# S3 method for class 'clmm'
apa_performance(
  fit,
  metrics = c("R2_marginal", "R2_conditional", "AIC"),
  column_formats = NULL,
  labels = NULL
)

# S3 method for class 'coxme'
apa_performance(
  fit,
  metrics = c("AIC", "BIC"),
  column_formats = NULL,
  labels = NULL
)

# S3 method for class 'lm_robust'
apa_performance(
  fit,
  metrics = c("R2", "Sigma"),
  column_formats = NULL,
  labels = NULL
)

# S3 method for class 'fixest_multi'
apa_performance(fit, metrics = NULL, column_formats = NULL, labels = NULL)

# S3 method for class 'fixest'
apa_performance(fit, metrics = NULL, column_formats = NULL, labels = NULL)

# S3 method for class 'gam'
apa_performance(
  fit,
  metrics = c("R2_adjusted", "Deviance_explained", "AIC"),
  column_formats = NULL,
  labels = NULL
)

# S3 method for class 'bam'
apa_performance(
  fit,
  metrics = c("R2_adjusted", "Deviance_explained", "AIC"),
  column_formats = NULL,
  labels = NULL
)

# S3 method for class 'geeglm'
apa_performance(
  fit,
  metrics = c("QIC", "QICu"),
  column_formats = NULL,
  labels = NULL
)

# S3 method for class 'gee'
apa_performance(
  fit,
  metrics = c("QIC", "QICu"),
  column_formats = NULL,
  labels = NULL
)

# S3 method for class 'gls'
apa_performance(
  fit,
  metrics = c("AIC", "BIC", "Sigma"),
  column_formats = NULL,
  labels = NULL
)

# S3 method for class 'ivreg'
apa_performance(
  fit,
  metrics = c("Weak_instruments", "Wu_Hausman", "Sargan"),
  column_formats = NULL,
  labels = NULL
)

# S3 method for class 'lavaan'
apa_performance(
  fit,
  metrics = c("Chi2", "Chi2_df", "p_Chi2", "CFI", "TLI", "RMSEA", "RMSEA_CI", "SRMR"),
  column_formats = NULL,
  labels = NULL
)

# S3 method for class 'logistf'
apa_performance(fit, metrics = "R2", column_formats = NULL, labels = NULL)

# S3 method for class 'rma'
apa_performance(fit, metrics = NULL, column_formats = NULL, labels = NULL)

# S3 method for class 'mira'
apa_performance(fit, metrics = NULL, column_formats = NULL, labels = NULL)

# S3 method for class 'mlm'
apa_performance(
  fit,
  metrics = c("R2", "R2_adjusted", "Sigma"),
  column_formats = NULL,
  labels = NULL
)

# S3 method for class 'multinom'
apa_performance(
  fit,
  metrics = c("R2", "AIC"),
  column_formats = NULL,
  labels = NULL
)

# S3 method for class 'lm'
apa_performance(
  fit,
  metrics = c("R2", "Sigma"),
  column_formats = NULL,
  labels = NULL
)

# S3 method for class 'glm'
apa_performance(
  fit,
  metrics = c("R2", "AIC"),
  column_formats = NULL,
  labels = NULL
)

# S3 method for class 'polr'
apa_performance(
  fit,
  metrics = c("R2", "AIC"),
  column_formats = NULL,
  labels = NULL
)

# S3 method for class 'clm'
apa_performance(
  fit,
  metrics = c("R2", "AIC"),
  column_formats = NULL,
  labels = NULL
)

# S3 method for class 'merMod'
apa_performance(
  fit,
  metrics = c("R2_marginal", "R2_conditional", "ICC"),
  column_formats = NULL,
  labels = NULL
)

# S3 method for class 'glmmTMB'
apa_performance(
  fit,
  metrics = c("R2_marginal", "R2_conditional", "ICC"),
  column_formats = NULL,
  labels = NULL
)

# S3 method for class 'lme'
apa_performance(
  fit,
  metrics = c("R2_marginal", "R2_conditional", "ICC"),
  column_formats = NULL,
  labels = NULL
)

# S3 method for class 'list'
apa_performance(fit, metrics = NULL, column_formats = NULL, labels = NULL)

# S3 method for class 'plm'
apa_performance(fit, metrics = NULL, column_formats = NULL, labels = NULL)

# S3 method for class 'zeroinfl'
apa_performance(
  fit,
  metrics = c("R2", "AIC"),
  column_formats = NULL,
  labels = NULL
)

# S3 method for class 'hurdle'
apa_performance(
  fit,
  metrics = c("R2", "AIC"),
  column_formats = NULL,
  labels = NULL
)

# S3 method for class 'rq'
apa_performance(
  fit,
  metrics = c("R1", "AIC"),
  column_formats = NULL,
  labels = NULL
)

# S3 method for class 'rqs'
apa_performance(
  fit,
  metrics = c("R1", "AIC"),
  column_formats = NULL,
  labels = NULL
)

# S3 method for class 'rlmerMod'
apa_performance(
  fit,
  metrics = c("R2_marginal", "R2_conditional", "ICC"),
  column_formats = NULL,
  labels = NULL
)

# S3 method for class 'ols'
apa_performance(fit, ...)

# S3 method for class 'lrm'
apa_performance(fit, ...)

# S3 method for class 'orm'
apa_performance(fit, ...)

# S3 method for class 'glmrob'
apa_performance(fit, ...)

# S3 method for class 'lmrob'
apa_performance(
  fit,
  metrics = c("R2", "Sigma_robust"),
  column_formats = NULL,
  labels = NULL
)

# S3 method for class 'rlm'
apa_performance(
  fit,
  metrics = "Sigma_robust",
  column_formats = NULL,
  labels = NULL
)

# S3 method for class 'svyolr'
apa_performance(fit, metrics = "R2", column_formats = NULL, labels = NULL)

# S3 method for class 'svyglm'
apa_performance(
  fit,
  metrics = c("R2", "AIC"),
  column_formats = NULL,
  labels = NULL
)

# S3 method for class 'svycoxph'
apa_performance(
  fit,
  metrics = "Concordance",
  column_formats = NULL,
  labels = NULL
)

# S3 method for class 'coxph'
apa_performance(
  fit,
  metrics = c("R2", "Concordance", "AIC"),
  column_formats = NULL,
  labels = NULL
)

# S3 method for class 'survreg'
apa_performance(
  fit,
  metrics = c("R2", "Concordance", "AIC"),
  column_formats = NULL,
  labels = NULL
)

# S3 method for class 'tobit'
apa_performance(
  fit,
  metrics = c("R2", "Sigma", "AIC"),
  column_formats = NULL,
  labels = NULL
)

# S3 method for class 'censReg'
apa_performance(
  fit,
  metrics = c("R2", "Sigma", "AIC"),
  column_formats = NULL,
  labels = NULL
)

# S3 method for class 'vglm'
apa_performance(
  fit,
  metrics = c("R2", "Sigma", "AIC"),
  column_formats = NULL,
  labels = NULL
)

# S3 method for class 'glm_weightit'
apa_performance(fit, ...)

# S3 method for class 'ordinal_weightit'
apa_performance(fit, ...)

# S3 method for class 'multinom_weightit'
apa_performance(fit, ...)

# S3 method for class 'coxph_weightit'
apa_performance(fit, ...)
```

## Arguments

- fit:

  a fitted model of any class that
  [`apa_parameters()`](https://wjschne.github.io/apa7/reference/apa_parameters.md)
  accepts (except `aov`, `aovlist`, `afex_aov`, and `mixed`), or a named
  list of models

- metrics:

  fit statistics to display, named as in
  [`performance::model_performance()`](https://easystats.github.io/performance/reference/model_performance.html)
  (e.g., `"R2"`, `"R2_adjusted"`, `"AIC"`, `"BIC"`, `"RMSE"`,
  `"Sigma"`). The defaults depend on the model: `R2` and `Sigma` for
  `lm`; `R2` (a pseudo-*R*^2^) and `AIC` for `glm`, ordinal,
  multinomial, zero-inflated, and hurdle models; `R2_marginal`,
  `R2_conditional`, and `ICC` for mixed models; `R2_adjusted`,
  `Deviance_explained`, and `AIC` for generalized additive models; and
  the fit indices listed under `apa_performance.lavaan()` for `lavaan`
  models. For meta-analyses and lists, `NULL` (default) chooses them.

- column_formats:

  column_formats object to format columns. If NULL, the default
  column_formats is used.

- labels:

  named character vector of variable labels, named by the variables
  (e.g., `c(education = "Years of education")`), for the tables that
  name variables: the outcomes of multivariate linear models and the
  instrumented predictors in the tests of instrumental-variable models.
  They are added to the default labels set with
  [`apa7_defaults()`](https://wjschne.github.io/apa7/reference/apa7_defaults.md)
  (and the `labels` of `column_formats`), and replace them for the
  variables they name. For lists of models, they apply to every model.

- ...:

  for models of the rms package, arguments passed to the method of the
  model they are refit as (e.g., `metrics`)

## Value

`apa7_tbl` (tibble)

## Details

For Bayesian regression models (`rstanarm` and `brms`), the default
metrics are the Bayesian *R*^2^, the expected log pointwise predictive
density (`ELPD`), and the leave-one-out information criterion (`LOOIC`),
from
[`performance::model_performance()`](https://easystats.github.io/performance/reference/model_performance.html).
[`apa_performance_comparison()`](https://wjschne.github.io/apa7/reference/apa_performance_comparison.md)
compares these models without tests, by the Bayesian *R*^2^, ELPD, and
each model's difference in ELPD from the best model (`ELPD_diff`, 0 for
the best model) with its standard error (`ELPD_diff_SE`), from
[`loo::loo_compare()`](https://mc-stan.org/loo/reference/loo_compare.html).
A warning is given when some observations have Pareto *k* \> 0.7, which
makes the leave-one-out estimates unreliable.

For beta regression models
([`betareg::betareg`](https://rdrr.io/pkg/betareg/man/betareg.html)),
`R2` is the pseudo-*R*^2^ of Ferrari and Cribari-Neto (2004): the
squared correlation of the linear predictor and the link-transformed
outcome. The default metrics are `R2` and `AIC`. Nested models are
compared with likelihood ratio tests in
[`apa_performance_comparison()`](https://wjschne.github.io/apa7/reference/apa_performance_comparison.md).

For ordinal mixed models
([`ordinal::clmm`](https://rdrr.io/pkg/ordinal/man/clmm.html)), the
default metrics are the marginal and conditional *R*^2^ (`R2_marginal`
and `R2_conditional`) and `AIC`. Nested models are compared with
likelihood ratio tests in
[`apa_performance_comparison()`](https://wjschne.github.io/apa7/reference/apa_performance_comparison.md).

For mixed-effects Cox models
([`coxme::coxme`](https://rdrr.io/pkg/coxme/man/coxme.html)), *AIC* and
*BIC* are from the integrated partial likelihood, with the fixed effects
and the variance parameters counted as parameters, and *BIC* uses the
number of events as the sample size, as coxme does. The default metrics
are `AIC` and `BIC`. Nested models are compared with likelihood ratio
tests of the integrated partial likelihoods in
[`apa_performance_comparison()`](https://wjschne.github.io/apa7/reference/apa_performance_comparison.md),
the first model against a model with only the random effects.

For
[`estimatr::lm_robust()`](https://declaredesign.org/r/estimatr/reference/lm_robust.html)
models, the default metrics are `R2` and `Sigma`, as for `lm` models,
and `"all"` adds the adjusted *R*^2^ and the information criteria (from
the least-squares likelihood).

For `fixest_multi` objects, each model's fit statistics, in a row named
for the outcome, sample, or right-hand side that differs.

For fixed-effects models fit with the fixest package, the default
metrics (`metrics = NULL`) are *R*^2^, the within *R*^2^ (`R2_within`,
the variance within the fixed-effect groups explained by the
predictors), and the residual *SD* for linear models, and McFadden's
pseudo-*R*^2^ and *AIC* for generalized linear models, from
[`fixest::fitstat()`](https://lrberge.github.io/fixest/reference/fitstat.html).
`"all"` adds the adjusted values, *RMSE*, *AIC*, and *BIC*. Models with
an instrument part get the tests of the instruments, as `ivreg` models
do.

For generalized additive models
([`mgcv::gam`](https://rdrr.io/pkg/mgcv/man/gam.html) and
[`mgcv::bam`](https://rdrr.io/pkg/mgcv/man/bam.html)), the metrics are
the adjusted *R*^2^ (`"R2_adjusted"`), the percentage of the deviance
explained (`"Deviance_explained"`), the number of observations (`"n"`),
`"AIC"`, and `"BIC"`, as reported by
[`summary()`](https://rdrr.io/r/base/summary.html). The defaults are
`"R2_adjusted"`, `"Deviance_explained"`, and `"AIC"`.

For generalized estimating equations
([`geepack::geeglm`](https://rdrr.io/pkg/geepack/man/geeglm.html)), the
default metrics are `QIC` and `QICu` (Pan, 2001), from
[`geepack::QIC()`](https://rdrr.io/pkg/geepack/man/QIC.html); `"all"`
adds `CIC`. GEE models have no likelihood, so there is no *AIC* or
likelihood-based *R*^2^.

For generalized estimating equations fit with
[`gee::gee()`](https://rdrr.io/pkg/gee/man/gee.html), the metrics are
the same, computed as
[`geepack::QIC()`](https://rdrr.io/pkg/geepack/man/QIC.html) computes
them: the model is refit with an independence working correlation, whose
model-based covariance matrix enters the penalty of QIC.

For generalized least squares models fit with
[`nlme::gls()`](https://rdrr.io/pkg/nlme/man/gls.html), the default
metrics are *AIC*, *BIC*, and the residual standard deviation (`Sigma`).
Nested models are compared with likelihood ratio tests, after models fit
by REML are refit by maximum likelihood, since REML likelihoods cannot
compare models with different fixed effects.

For instrumental-variable models
([`ivreg::ivreg()`](https://zeileis.github.io/ivreg/reference/ivreg.html),
[`AER::ivreg()`](https://rdrr.io/pkg/AER/man/ivreg.html), and
[`fixest::feols()`](https://lrberge.github.io/fixest/reference/feols.html)
with an instrument part), the table has a row for each test of the
instruments, with its statistic, *df*, and *p*: the first-stage *F* test
of the excluded instruments for each instrumented predictor
(`"Weak_instruments"`; small values mean weak instruments, Stock & Yogo,
2005), the Wu–Hausman test of whether the instrumented predictors are
endogenous (`"Wu_Hausman"`), and, when there are more instruments than
instrumented predictors, Sargan's test of the overidentifying
restrictions (`"Sargan"`). *R*^2^ is not reported, because it does not
measure the fit of an instrumental-variable model (it can even be
negative).

For structural equation models and confirmatory factor analyses fit with
`lavaan` (e.g.,
[`lavaan::cfa()`](https://rdrr.io/pkg/lavaan/man/cfa.html) or
[`lavaan::sem()`](https://rdrr.io/pkg/lavaan/man/sem.html)), the default
metrics are the model \\\chi^2\\ test (`"Chi2"`, `"Chi2_df"`,
`"p_Chi2"`), the comparative fit index (`"CFI"`), the Tucker-Lewis index
(`"TLI"`), the root mean square error of approximation with its
confidence interval (`"RMSEA"`, `"RMSEA_CI"`), and the standardized root
mean square residual (`"SRMR"`). `"AIC"` and `"BIC"` are also available,
and `"all"` selects every metric. Values come from
[`lavaan::fitMeasures()`](https://rdrr.io/pkg/lavaan/man/fitMeasures.html).
When the model was fit with a robust estimator (e.g.,
`estimator = "MLR"` or `"WLSMV"`), the scaled \\\chi^2\\ test and the
robust (or, if unavailable, scaled) CFI, TLI, and RMSEA are displayed.
[`apa_note()`](https://wjschne.github.io/apa7/reference/apa_note.md)
gives the sample size, the estimator, and how missing data were handled,
and defines the abbreviations.

For Firth logistic regressions
([`logistf::logistf`](https://rdrr.io/pkg/logistf/man/logistf.html)),
`R2` is Tjur's *R*^2^, as for logistic regressions fit with
[`glm()`](https://rdrr.io/r/stats/glm.html). They have no *AIC*, because
their likelihood is penalized.

For meta-analyses
([`metafor::rma()`](https://wviechtb.github.io/metafor/reference/rma.uni.html)),
the metrics are the number of studies (`"k"`), the test of residual
heterogeneity (`"QE"` and `"p_QE"`, with its *df* in the header),
\\\tau^2\\ (`"tau2"`) and \\\tau\\ (`"tau"`), \\I^2\\ (`"I2"`), \\H^2\\
(`"H2"`), confidence intervals of \\\tau^2\\ and \\I^2\\ (`"tau2_CI"`
and `"I2_CI"`, from
[`stats::confint()`](https://rdrr.io/r/stats/confint.html)), and, for
meta-regressions, the omnibus test of the moderators (`"QM"` and
`"p_QM"`, an *F* test when the coefficients have *t* tests, as with
`test = "knha"`) and the proportion of heterogeneity they explain
(`"R2"`). The defaults are `"k"`, `"QE"`, `"p_QE"`, `"tau2"`, and
`"I2"`, plus `"QM"`, `"p_QM"`, and `"R2"` for meta-regressions.
Equal-effects models have no \\\tau^2\\.

For multilevel meta-analyses
([`metafor::rma.mv()`](https://wviechtb.github.io/metafor/reference/rma.mv.html)),
`"k"` is the number of effect sizes, and the variance components are
reported for each level: \\\sigma^2\\ (`"sigma2"`), \\\sigma\\
(`"sigma"`), and their confidence intervals (`"sigma2_CI"`), with the
level as a subscript. `"I2"` is the multilevel \\I^2\\ for all levels
together, and `"I2_levels"` gives it for each level (Cheung, 2014). The
defaults are `"k"`, `"QE"`, `"p_QE"`, `"sigma2"`, and `"I2"`, plus
`"QM"` and `"p_QM"` for meta-regressions.

For regressions fit to data sets imputed with mice (`mira`), `R2` and
`R2_adjusted` are pooled across the imputed data sets with
[`mice::pool.r.squared()`](https://amices.org/mice/reference/pool.r.squared.html)
(Harel, 2009), which pools only `lm` analyses. mice pools no fit
statistics for `glm` analyses, so they give an error; compare nested
models with
[`apa_performance_comparison()`](https://wjschne.github.io/apa7/reference/apa_performance_comparison.md)
instead, which tests them with pooled Wald tests
([`mice::D1()`](https://amices.org/mice/reference/D1.html), or, for one
added coefficient, the square of its pooled *t* test). For mixed models
([`lme4::lmer()`](https://rdrr.io/pkg/lme4/man/lmer.html) and
[`lme4::glmer()`](https://rdrr.io/pkg/lme4/man/glmer.html) analyses),
the marginal *R*^2^, conditional *R*^2^, and ICC are averaged across the
data sets. One that cannot be computed in every data set is left out,
with a warning.

For multivariate linear models (class `mlm`), each outcome gets a row
(labeled in an Outcome column) with its *R*^2^, adjusted *R*^2^, and
residual *SD* (`Sigma`), computed from
[`stats::summary.lm()`](https://rdrr.io/r/stats/summary.lm.html) for
each outcome. `"all"` adds the overall *F* test of each outcome's
regression.

For multinomial logistic regression models
([`nnet::multinom`](https://rdrr.io/pkg/nnet/man/multinom.html)), `R2`
is McFadden's pseudo-*R*^2^, and the default metrics are `R2` and `AIC`.

For `glm` objects, `R2` is the pseudo-*R*^2^ that
[`performance::r2()`](https://easystats.github.io/performance/reference/r2.html)
selects for the model family (e.g., Tjur's *R*^2^ for logistic
regression and Nagelkerke's *R*^2^ for count models). The header names
the pseudo-*R*^2^ that was used. Because the residual standard deviation
is not meaningful for most GLMs, the default metrics are `R2` and `AIC`.

For mixed models
([`lme4::lmer`](https://rdrr.io/pkg/lme4/man/lmer.html),
[`lme4::glmer`](https://rdrr.io/pkg/lme4/man/glmer.html),
[`glmmTMB::glmmTMB`](https://rdrr.io/pkg/glmmTMB/man/glmmTMB.html), and
[`nlme::lme`](https://rdrr.io/pkg/nlme/man/lme.html)), the default
metrics are the marginal *R*^2^ (variance explained by the fixed
effects), the conditional *R*^2^ (fixed and random effects), and the
intraclass correlation (ICC), as computed by
[`performance::model_performance()`](https://easystats.github.io/performance/reference/model_performance.html).

For a list of models, each model's metrics are displayed in a row,
labeled in a `Model` column by the list's names (or "Model 1", "Model
2", ... for unnamed elements). If `metrics` is `NULL` (default), each
model's default metrics are used.

For panel regressions
([`plm::plm`](https://rdrr.io/pkg/plm/man/plm.html)), the default
metrics (`metrics = NULL`) are *R*^2^ and the residual *SD*, and, for
fixed-effects (within) models, the within *R*^2^ (`R2_within`, the
variance within units or periods explained by the predictors, which is
the *R*^2^ that plm reports). The *R*^2^ of within models is that of the
model with the fixed effects, as for `fixest` models; for the other
models, it is the *R*^2^ that plm reports, of the transformed data that
each estimator fits (e.g., the first differences of first-difference
models). `"all"` adds the adjusted values. There is no *AIC*, because
plm models have no likelihood.

For zero-inflated and hurdle models
([`pscl::zeroinfl`](https://rdrr.io/pkg/pscl/man/zeroinfl.html) and
[`pscl::hurdle`](https://rdrr.io/pkg/pscl/man/hurdle.html)), `R2` is
computed by
[`performance::r2_zeroinflated()`](https://easystats.github.io/performance/reference/r2_zeroinflated.html),
and the default metrics are `R2` and `AIC`.

For quantile regression models
([`quantreg::rq`](https://rdrr.io/pkg/quantreg/man/rq.html)), `R1` is
the Koenker-Machado goodness of fit, *R*^1^: the proportional reduction
in the sum of weighted absolute residuals from the model with only an
intercept at the same quantile. It is the quantile regression
counterpart of *R*^2^, and it is usually smaller. The default metrics
are `R1` and `AIC`. Models with several quantiles get a row for each
quantile. Lists of nested models with the same quantile are compared in
[`apa_performance_comparison()`](https://wjschne.github.io/apa7/reference/apa_performance_comparison.md)
by *R*^1^, *AIC*, and Wald *F* tests of the added coefficients
([`quantreg::anova.rq()`](https://rdrr.io/pkg/quantreg/man/anova.rq.html),
with Hendricks-Koenker sandwich standard errors). Lists of models with
several quantiles give an error: fit each quantile separately.

Robust linear mixed models
([`robustlmm::rlmer`](https://rdrr.io/pkg/robustlmm/man/rlmer.html))
have the metrics of mixed models, computed from the robust estimates of
the variances. They have no likelihood, so they have no *AIC*. In
[`apa_performance_comparison()`](https://wjschne.github.io/apa7/reference/apa_performance_comparison.md),
nested models are compared with robust Wald *F* tests of the added fixed
effects, with Satterthwaite degrees of freedom (or \\\chi^2\\ tests,
where these are not available).

Regression models fit with the rms package
([`rms::ols()`](https://rdrr.io/pkg/rms/man/ols.html),
[`rms::lrm()`](https://rdrr.io/pkg/rms/man/lrm.html), and
[`rms::orm()`](https://rdrr.io/pkg/rms/man/orm.html)) get the fit
statistics of the models they are refit as (see
[`apa_parameters()`](https://wjschne.github.io/apa7/reference/apa_parameters.md)):
those of `lm` models for `ols()`, of binomial `glm` models for `lrm()`
with two outcome levels, and of
[`ordinal::clm()`](https://rdrr.io/pkg/ordinal/man/clm.html) models for
ordinal outcomes.

Robust generalized linear models fit with
[`robustbase::glmrob()`](https://rdrr.io/pkg/robustbase/man/glmrob.html)
have no likelihood, so `apa_performance()` gives an error; nested models
are compared with robust Wald tests in
[`apa_performance_comparison()`](https://wjschne.github.io/apa7/reference/apa_performance_comparison.md).

For robust regression models fit with
[`robustbase::lmrob`](https://rdrr.io/pkg/robustbase/man/lmrob.html),
`R2` is the robust *R*^2^ of Renaud and Victoria-Feser (2010), and
`Sigma_robust` is the robust residual scale. For models fit with
[`MASS::rlm`](https://rdrr.io/pkg/MASS/man/rlm.html), which have no
*R*^2^, the default metric is the robust residual scale. Nested `lmrob`
models are compared with robust Wald tests in
[`apa_performance_comparison()`](https://wjschne.github.io/apa7/reference/apa_performance_comparison.md),
and `rlm` models without tests.

For survey-weighted ordinal regression models
([`survey::svyolr`](https://rdrr.io/pkg/survey/man/svyolr.html)), `R2`
is McFadden's pseudo-*R*^2^, computed from the weighted deviances of the
model and of a model with only the thresholds, refit to the same design.
These models have no likelihood, so there is no *AIC* or *BIC*.

For survey-weighted generalized linear models
([`survey::svyglm`](https://rdrr.io/pkg/survey/man/svyglm.html)), `R2`
is the weighted *R*^2^ (1 minus the ratio of the residual to the null
deviance) for linear models and Nagelkerke's pseudo-*R*^2^ from
[`survey::psrsq()`](https://rdrr.io/pkg/survey/man/psrsq.html) for
binomial and Poisson models. `AIC` is the design-based *AIC* of Lumley
and Scott (2015), from
[`survey::AIC.svyglm()`](https://rdrr.io/pkg/survey/man/anova.svyglm.html).
Survey-weighted models have no likelihood, so there is no *BIC* or
likelihood-based *AICc*.

For survey-weighted Cox models
([`survey::svycoxph`](https://rdrr.io/pkg/survey/man/svycoxph.html)),
`Concordance` is the weighted concordance index (Harrell's *C*). These
models have no likelihood, so there is no *AIC*, *BIC*, or
likelihood-based *R*^2^.

For Cox proportional hazards models
([`survival::coxph`](https://rdrr.io/pkg/survival/man/coxph.html)), `R2`
is Nagelkerke's pseudo-*R*^2^ and `Concordance` is the concordance index
(Harrell's *C*): the proportion of pairs of cases in which the case with
the higher predicted risk had the event sooner. The default metrics are
`R2`, `Concordance`, and `AIC`. `BIC` and `AICc` use the number of
events as the sample size, as
[`stats::BIC()`](https://rdrr.io/r/stats/AIC.html) does. Nested models
are compared with likelihood ratio tests in
[`apa_performance_comparison()`](https://wjschne.github.io/apa7/reference/apa_performance_comparison.md).

For parametric survival models
([`survival::survreg`](https://rdrr.io/pkg/survival/man/survreg.html)),
`R2` is Nagelkerke's pseudo-*R*^2^ and `Concordance` is the concordance
index (Harrell's *C*), as for Cox models, which is left out for left- or
interval-censored outcomes. The default metrics are `R2`, `Concordance`,
and `AIC`, and nested models are compared with likelihood ratio tests in
[`apa_performance_comparison()`](https://wjschne.github.io/apa7/reference/apa_performance_comparison.md).

For Tobit models
([`AER::tobit()`](https://rdrr.io/pkg/AER/man/tobit.html),
[`censReg::censReg()`](https://rdrr.io/pkg/censReg/man/censReg.html),
and [`VGAM::vglm()`](https://rdrr.io/pkg/VGAM/man/vglm.html) with the
[`VGAM::tobit()`](https://rdrr.io/pkg/VGAM/man/tobit.html) family), `R2`
is Nagelkerke's pseudo-*R*^2^ and `Sigma` is the residual standard
deviation of the latent outcome (the model's scale). The default metrics
are `R2`, `Sigma`, and `AIC`. For `censReg` and `vglm` models, the
*R*^2^ compares the model with a refit that has only a constant, so the
data must still exist where the model was fit (otherwise the *R*^2^ is
left out, with a warning). Lists of
[`AER::tobit()`](https://rdrr.io/pkg/AER/man/tobit.html) models are
compared with likelihood ratio tests in
[`apa_performance_comparison()`](https://wjschne.github.io/apa7/reference/apa_performance_comparison.md).

Models weighted for covariate balance with WeightIt have no ordinary
likelihood, so `apa_performance()` gives an error; nested models with
the same weights are compared with Wald tests in
[`apa_performance_comparison()`](https://wjschne.github.io/apa7/reference/apa_performance_comparison.md).

## Other models

Each method was built and tested for particular kinds of models. A model
of another class that inherits a method (e.g., a model that is also a
`glm`) gets that method's table with a warning, once per session,
because its labels, tests, or note may not fit the model; check the
table before reporting it. Objects that no method handles give an error.
When the easystats packages support the model, the error suggests a
basic table without an apa7 note
(`performance::model_performance(fit) |> apa_format_columns() |> apa_flextable()`).
To ask for support of a model, open an issue at
<https://github.com/wjschne/apa7/issues>.

## References

McFadden, D. (1974). Conditional logit analysis of qualitative choice
behavior. In P. Zarembka (Ed.), *Frontiers in econometrics* (pp.
105–142). Academic Press.

Nagelkerke, N. J. D. (1991). A note on a general definition of the
coefficient of determination. *Biometrika, 78*(3), 691–692.
[doi:10.1093/biomet/78.3.691](https://doi.org/10.1093/biomet/78.3.691)

Nakagawa, S., & Schielzeth, H. (2013). A general and simple method for
obtaining \\R^2\\ from generalized linear mixed-effects models. *Methods
in Ecology and Evolution, 4*(2), 133–142.
[doi:10.1111/j.2041-210x.2012.00261.x](https://doi.org/10.1111/j.2041-210x.2012.00261.x)

Satorra, A., & Bentler, P. M. (1994). Corrections to test statistics and
standard errors in covariance structure analysis. In A. von Eye & C. C.
Clogg (Eds.), *Latent variables analysis: Applications for developmental
research* (pp. 399–419). Sage.

Tjur, T. (2009). Coefficients of determination in logistic regression
models—A new proposal: The coefficient of discrimination. *The American
Statistician, 63*(4), 366–372.
[doi:10.1198/tast.2009.08210](https://doi.org/10.1198/tast.2009.08210)

Yuan, K.-H., & Bentler, P. M. (2000). Three likelihood-based methods for
mean and covariance structure analysis with nonnormal missing data.
*Sociological Methodology, 30*(1), 165–200.
[doi:10.1111/0081-1750.00078](https://doi.org/10.1111/0081-1750.00078)

Stock, J. H., & Yogo, M. (2005). Testing for weak instruments in linear
IV regression. In D. W. K. Andrews & J. H. Stock (Eds.), *Identification
and inference for econometric models* (pp. 80–108). Cambridge University
Press.
[doi:10.1017/CBO9780511614491.006](https://doi.org/10.1017/CBO9780511614491.006)

Harel, O. (2009). The estimation of *R*^2^ and adjusted *R*^2^ in
incomplete data sets using multiple imputation. *Journal of Applied
Statistics, 36*(10), 1109–1118.
[doi:10.1080/02664760802553000](https://doi.org/10.1080/02664760802553000)

Lumley, T., & Scott, A. (2015). AIC and BIC for modeling with complex
survey data. *Journal of Survey Statistics and Methodology, 3*(1), 1–18.
[doi:10.1093/jssam/smu021](https://doi.org/10.1093/jssam/smu021)

## Examples

``` r
lm(mpg ~ cyl + wt, data = mtcars) |>
   apa_performance() |>
   apa_flextable()


.cl-d8bad469{}.cl-f148d26d{font-family:'Times New Roman';font-size:12pt;font-weight:normal;font-style:italic;text-decoration:none;color:rgba(0, 0, 0, 1.00);background-color:transparent;}.cl-733a321e{font-family:'Times New Roman';font-size:7.8pt;font-weight:normal;font-style:normal;text-decoration:none;color:rgba(0, 0, 0, 1.00);background-color:transparent;vertical-align:4.08pt;}.cl-fd7caf76{font-family:'Times New Roman';font-size:12pt;font-weight:normal;font-style:normal;text-decoration:none;color:rgba(0, 0, 0, 1.00);background-color:transparent;}.cl-8812a095{font-family:'Times New Roman';font-size:7.8pt;font-weight:normal;font-style:italic;text-decoration:none;color:rgba(0, 0, 0, 1.00);background-color:transparent;vertical-align:-0.84pt;}.cl-0c8a4094{margin:0;text-align:center;border-bottom: 0 solid rgba(0, 0, 0, 1.00);border-top: 0 solid rgba(0, 0, 0, 1.00);border-left: 0 solid rgba(0, 0, 0, 1.00);border-right: 0 solid rgba(0, 0, 0, 1.00);padding-bottom:8pt;padding-top:8pt;padding-left:3pt;padding-right:3pt;line-height: 1.15;background-color:transparent;}.cl-8dbfbcff{margin:0;text-align:left;border-bottom: 0 solid rgba(0, 0, 0, 1.00);border-top: 0 solid rgba(0, 0, 0, 1.00);border-left: 0 solid rgba(0, 0, 0, 1.00);border-right: 0 solid rgba(0, 0, 0, 1.00);padding-bottom:8pt;padding-top:8pt;padding-left:3pt;padding-right:3pt;line-height: 1.15;background-color:transparent;}.cl-7a9068f9{margin:0;text-align:center;border-bottom: 0 solid rgba(0, 0, 0, 1.00);border-top: 0 solid rgba(0, 0, 0, 1.00);border-left: 0 solid rgba(0, 0, 0, 1.00);border-right: 0 solid rgba(0, 0, 0, 1.00);padding-bottom:8pt;padding-top:8pt;padding-left:3pt;padding-right:3pt;line-height: 1.15;background-color:transparent;}.cl-cfb6e4f4{width:2.875in;background-color:transparent;vertical-align: top;border-bottom: 0.5pt solid rgba(0, 0, 0, 1.00);border-top: 0.5pt solid rgba(0, 0, 0, 1.00);border-left: 0 solid rgba(0, 0, 0, 1.00);border-right: 0 solid rgba(0, 0, 0, 1.00);margin-bottom:0;margin-top:0;margin-left:0;margin-right:0;}.cl-58ccb284{width:3.625in;background-color:transparent;vertical-align: top;border-bottom: 0.5pt solid rgba(0, 0, 0, 1.00);border-top: 0.5pt solid rgba(0, 0, 0, 1.00);border-left: 0 solid rgba(0, 0, 0, 1.00);border-right: 0 solid rgba(0, 0, 0, 1.00);margin-bottom:0;margin-top:0;margin-left:0;margin-right:0;}.cl-0f968896{width:2.875in;background-color:transparent;vertical-align: top;border-bottom: 0.5pt solid rgba(0, 0, 0, 1.00);border-top: 0 solid rgba(0, 0, 0, 1.00);border-left: 0 solid rgba(0, 0, 0, 1.00);border-right: 0 solid rgba(0, 0, 0, 1.00);margin-bottom:0;margin-top:0;margin-left:0;margin-right:0;}.cl-73ed64fd{width:3.625in;background-color:transparent;vertical-align: top;border-bottom: 0.5pt solid rgba(0, 0, 0, 1.00);border-top: 0 solid rgba(0, 0, 0, 1.00);border-left: 0 solid rgba(0, 0, 0, 1.00);border-right: 0 solid rgba(0, 0, 0, 1.00);margin-bottom:0;margin-top:0;margin-left:0;margin-right:0;}.apa7-nowrap-1-2 tbody td:nth-last-child(1):not([colspan]),.apa7-nowrap-1-2 tbody td:nth-last-child(2):not([colspan]){white-space:nowrap;}


R2
```
