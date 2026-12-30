# format model comparison metrics in APA style

format model comparison metrics in APA style

## Usage

``` r
apa_performance_comparison(
  ...,
  metrics = NULL,
  starred = NA,
  column_formats = NULL,
  vcov = NULL,
  vcov_args = NULL,
  se = NULL,
  compare_with = "previous",
  labels = NULL
)
```

## Arguments

- ...:

  model fit objects, or a list of them. Models are labeled by the list's
  names (or the argument names), and "Model 1", "Model 2", ... for
  unnamed models. For several sequences of models, a named list of lists
  (e.g., `list(Men = list(m1, m2), Women = list(w1, w2))`): each
  sequence has a heading row, and its models are compared only with each
  other.

- metrics:

  performance metrics. If `NULL` (default), R2, deltaR2, F, and p for
  models with an estimated dispersion parameter (e.g., `lm`, Gaussian or
  quasi-family `glm`), and R2, deltaR2, Chi2, df, and p for GLMs with a
  fixed dispersion parameter (binomial, Poisson, negative binomial); the
  defaults of other kinds of models are given in Details. Use "all" for
  all available metrics.

- starred:

  columns to which significance stars are added (e.g., `"Coefficient"`
  or `"p"`). `NULL` or `NA` for none.

- column_formats:

  column_formats object to format columns. If NULL, the default
  column_formats is used.

- vcov, vcov_args:

  the standard errors of the tests, as in
  [`apa_parameters()`](https://wjschne.github.io/apa7/reference/apa_parameters.md)
  (e.g., `vcov = "HC3"`), whose Details list the models that can use
  them. The tests are then Wald tests. If `NULL` (default), the tests
  are those described in Details.

- se:

  for lists of quantile regressions
  ([`quantreg::rq()`](https://rdrr.io/pkg/quantreg/man/rq.html)) or
  [`gee::gee()`](https://rdrr.io/pkg/gee/man/gee.html) models, the kind
  of standard errors of the tests, as in
  [`apa_parameters()`](https://wjschne.github.io/apa7/reference/apa_parameters.md):
  `"nid"` (default), `"iid"`, `"ker"`, or `"boot"` for `rq`, and
  `"robust"` (default) or `"naive"` for `gee`.

- compare_with:

  the model that each model is compared with: `"previous"` (default),
  `"first"`, or a character vector of model names, named by the models
  to compare with them (e.g., `c(Strict = "Metric")`). Models that are
  not named are compared with the previous one. A model can only be
  compared with one that is listed before it.

- labels:

  named character vector of variable labels, named by the variables, for
  the variables that the note names, such as the clusters of mixed
  models (e.g., `c(school_id = "School")`). They are added to the
  default labels set with
  [`apa7_defaults()`](https://wjschne.github.io/apa7/reference/apa7_defaults.md),
  and replace them for the variables they name.

## Value

`apa7_tbl` (tibble)

## Details

Nested models are compared with *F* tests unless every model is a GLM
with a fixed dispersion parameter, in which case likelihood ratio tests
are used. The *F* tests are those of `anova(test = "F")`, with the
residual variance (or the dispersion of GLMs such as Gamma and quasi
families) of the largest model. For GLMs, `R2` is the pseudo-*R*^2^ that
[`performance::r2()`](https://easystats.github.io/performance/reference/r2.html)
selects for the model family, and the header names it (e.g.,
*R*^2^~Tjur~).

Models of different kinds (e.g., `lm` and `lmrob` models, or `glm`
models with different links) are shown without changes in fit or tests,
because they are not nested or have likelihoods that cannot be compared.
The note says so. So are models of different outcomes, or of different
samples (e.g., a model for men and one for women), and models that were
fit to different cases, usually because a predictor has missing values
(with a warning). A model that is not nested with the one before it (the
predictors of neither can produce those of the other; those of
`poly(x, 2)` can produce `x`) has no test of the change in fit, and the
note says so; the other models keep their tests.

Robust regression models fit with
[`robustbase::lmrob`](https://rdrr.io/pkg/robustbase/man/lmrob.html) are
compared with robust Wald tests
([`robustbase::anova.lmrob()`](https://rdrr.io/pkg/robustbase/man/anova.lmrob.html)),
and `R2` is the robust *R*^2^; robust GLMs
([`robustbase::glmrob`](https://rdrr.io/pkg/robustbase/man/glmrob.html))
are compared with robust Wald tests only
([`robustbase::anova.glmrob()`](https://rdrr.io/pkg/robustbase/man/anova.glmrob.html)),
because they have no likelihood, and so are models weighted for
covariate balance with WeightIt (e.g.,
[`WeightIt::lm_weightit()`](https://ngreifer.github.io/WeightIt/reference/glm_weightit.html)),
when they have the same weights, with Wald tests of the added terms;
models fit with [`MASS::rlm`](https://rdrr.io/pkg/MASS/man/rlm.html) are
compared by the robust residual scale, without tests.

Cox proportional hazards models
([`survival::coxph`](https://rdrr.io/pkg/survival/man/coxph.html)) are
compared with likelihood ratio tests, and `R2` is Nagelkerke's
pseudo-*R*^2^. So are beta regression models
([`betareg::betareg`](https://rdrr.io/pkg/betareg/man/betareg.html)),
with Ferrari and Cribari-Neto's pseudo-*R*^2^. Multivariate regressions
(`lm(cbind(y1, y2) ~ x)`, class `mlm`) with the same outcomes are
compared by Pillai's trace (*V*) of the added terms and its approximate
*F* test
([`stats::anova.mlm()`](https://rdrr.io/r/stats/anova.mlm.html)).
Quantile regression models
([`quantreg::rq`](https://rdrr.io/pkg/quantreg/man/rq.html)) are
compared by the Koenker-Machado *R*^1^, *AIC*, and Wald *F* tests of the
added coefficients
([`quantreg::anova.rq()`](https://rdrr.io/pkg/quantreg/man/anova.rq.html));
lists of models with several quantiles give an error.

Bayesian regression models (`rstanarm` and `brms`) are compared without
tests, by the Bayesian *R*^2^, the expected log pointwise predictive
density (ELPD), and each model's difference in ELPD from the best model
(`ELPD_diff`, which is 0 for the best model) with its standard error
(`ELPD_diff_SE`), from
[`loo::loo_compare()`](https://mc-stan.org/loo/reference/loo_compare.html).

Conditional logistic regressions
([`survival::clogit`](https://rdrr.io/pkg/survival/man/clogit.html)) and
penalized Cox models (`coxph.penal`) are compared like Cox models, from
their conditional or penalized partial likelihoods. Mixed-effects Cox
models ([`coxme::coxme`](https://rdrr.io/pkg/coxme/man/coxme.html)) are
compared by *AIC*, *BIC*, and likelihood ratio tests of their integrated
partial likelihoods. Parametric survival models
([`survival::survreg`](https://rdrr.io/pkg/survival/man/survreg.html)
and [`rms::psm`](https://rdrr.io/pkg/rms/man/psm.html)) are compared
like Cox models, and Tobit models
([`AER::tobit`](https://rdrr.io/pkg/AER/man/tobit.html)) by Nagelkerke's
*R*^2^ and likelihood ratio tests. Generalized estimating equations
([`geepack::geeglm`](https://rdrr.io/pkg/geepack/man/geeglm.html) and
[`gee::gee`](https://rdrr.io/pkg/gee/man/gee.html)) have no likelihood,
so they are compared by QIC and Wald tests of the added terms (from
geepack's [`anova()`](https://rdrr.io/r/stats/anova.html), or, for `gee`
models, from the robust covariance matrix of the larger model).
Survey-weighted GLMs
([`survey::svyglm`](https://rdrr.io/pkg/survey/man/svyglm.html)) have no
likelihood either, so they are compared by *R*^2^ and its change
(Nagelkerke's pseudo-*R*^2^ alone for binomial and Poisson models) and
design-based Wald *F* tests of the added terms (from
[`survey::regTermTest()`](https://rdrr.io/pkg/survey/man/regTermTest.html));
with `"all"`, the design-based *AIC* (Lumley & Scott, 2015) is added;
survey-weighted Cox models
([`survey::svycoxph`](https://rdrr.io/pkg/survey/man/svycoxph.html)) are
compared by the concordance and the same tests. Pooled models after
multiple imputation (`mice` `mira` objects) are compared by pooled Wald
*F* tests of the added terms
([`mice::D1()`](https://amices.org/mice/reference/D1.html), mice's
default, or, for one coefficient, the square of its pooled *t* test)
and, for `lm` analyses, by *R*^2^ pooled with
[`mice::pool.r.squared()`](https://amices.org/mice/reference/pool.r.squared.html)
(Harel, 2009), or, for
[`lme4::lmer`](https://rdrr.io/pkg/lme4/man/lmer.html) and
[`lme4::glmer`](https://rdrr.io/pkg/lme4/man/glmer.html) analyses, by
the averages of the marginal and conditional *R*^2^. Pooled mixed models
whose random effects differ are not tested. Linear models with robust
standard errors
([`estimatr::lm_robust()`](https://declaredesign.org/r/estimatr/reference/lm_robust.html))
are compared by *R*^2^ and its change and robust Wald *F* tests of the
added coefficients, from each model's covariance matrix (with the number
of clusters minus 1 as the denominator degrees of freedom when standard
errors are clustered). Instrumental-variable models
([`ivreg::ivreg()`](https://zeileis.github.io/ivreg/reference/ivreg.html),
and `fixest` models with instruments) are compared by their residual
*SD* and Wald *F* tests of the coefficients each model adds, from its
covariance matrix (changes in *R*^2^ are not valid for them), and
fixed-effects models (`fixest`) by *R*^2^ and the within *R*^2^
(McFadden's pseudo-*R*^2^ and *AIC* for GLMs) and Wald *F* tests from
[`fixest::wald()`](https://lrberge.github.io/fixest/reference/wald.html),
when they have the same fixed effects. Panel regressions
([`plm::plm()`](https://rdrr.io/pkg/plm/man/plm.html)) are compared by
*R*^2^ (and the within *R*^2^ for fixed-effects models) and Wald *F*
tests of the coefficients each model adds, from the covariance matrix
that `vcov` gives (plm's ordinary one by default), when they have the
same estimator and effects. Firth logistic regressions
([`logistf::logistf()`](https://rdrr.io/pkg/logistf/man/logistf.html))
are compared by Tjur's *R*^2^ and penalized likelihood ratio tests of
the added terms. Robust mixed models
([`robustlmm::rlmer()`](https://rdrr.io/pkg/robustlmm/man/rlmer.html))
are compared by the marginal and conditional *R*^2^ and robust Wald *F*
tests of the added fixed effects
([`robustlmm::contrast_test()`](https://rdrr.io/pkg/robustlmm/man/contrast_test.html)),
when they have the same cases, random effects, and robustness settings.
Models of a class that
[`apa_performance()`](https://wjschne.github.io/apa7/reference/apa_performance.md)
has no table for give an error.

Mixed models ([`lme4::lmer`](https://rdrr.io/pkg/lme4/man/lmer.html),
[`lme4::glmer`](https://rdrr.io/pkg/lme4/man/glmer.html),
[`glmmTMB::glmmTMB`](https://rdrr.io/pkg/glmmTMB/man/glmmTMB.html),
[`nlme::lme`](https://rdrr.io/pkg/nlme/man/lme.html), and
[`ordinal::clmm`](https://rdrr.io/pkg/ordinal/man/clmm.html)) are
compared with likelihood ratio tests. Models fit by restricted maximum
likelihood (REML, the default of `lmer` and `lme`) are refit by maximum
likelihood for these tests when their fixed effects differ, because REML
likelihoods cannot compare such models. When only the random effects or
the residual structure differ, `lme4` models are also refit, and the
REML likelihoods of `lme` and `glmmTMB` models are compared, as
[`anova()`](https://rdrr.io/r/stats/anova.html) does for each. The
information criteria (e.g., `AIC`) are those of the models that the
tests compare. `R2` is the marginal *R*^2^ (variance explained by the
fixed effects), and by default the conditional *R*^2^ (fixed and random
effects) and its change (`R2_conditional`, `deltaR2_conditional`) are
shown too, because adding random effects changes the conditional but not
the marginal *R*^2^.

Meta-analyses
([`metafor::rma`](https://wviechtb.github.io/metafor/reference/rma.uni.html)
and
[`metafor::rma.mv`](https://wviechtb.github.io/metafor/reference/rma.mv.html))
are compared with likelihood ratio tests, as in metafor's
[`anova()`](https://rdrr.io/r/stats/anova.html). When their moderators
differ, models fit by REML (metafor's default) or with an estimator that
has no likelihood are refit by maximum likelihood for the tests and the
information criteria. The default metrics are \\\tau^2\\ (`"tau2"`) and
the proportion of heterogeneity explained by the moderators (`"R2"`),
both from the models as they were fit (not for `rma.mv` models),
`"AIC"`, `"BIC"`, and the test (`"Chi2"`, `"df"`, and `"p"`). `"k"`,
`"I2"`, and `"AICc"` are also available. Models fit to different effect
sizes are shown without tests, with a warning.

Nested `lavaan` models (e.g., the configural, metric, and scalar models
of a measurement invariance analysis) are compared each with the one
before it, so they should be listed from the least to the most
constrained. Each row shows the fit of the model (any of the metrics of
[`apa_performance.lavaan()`](https://wjschne.github.io/apa7/reference/apa_performance.md)),
followed, under a "Change from previous model" spanner, by the
chi-square difference test from
[`lavaan::lavTestLRT()`](https://rdrr.io/pkg/lavaan/man/lavTestLRT.html)
(`"deltaChi2"`, `"deltaChi2_df"`, `"p_deltaChi2"`) and the changes in
fit indices (`"deltaCFI"`, `"deltaTLI"`, `"deltaRMSEA"`, `"deltaSRMR"`),
shown with three decimals. The default metrics are `"Chi2"`,
`"Chi2_df"`, `"CFI"`, `"RMSEA"`, `"RMSEA_CI"`, `"SRMR"`, `"deltaChi2"`,
`"deltaChi2_df"`, `"p_deltaChi2"`, `"deltaCFI"`, and `"deltaRMSEA"`.
With a robust estimator (e.g., MLR or WLSMV), the difference test is
scaled (e.g., the Satorra-Bentler scaled difference test), and the
changes in fit indices are computed from their robust versions.
[`apa_note()`](https://wjschne.github.io/apa7/reference/apa_note.md)
names the difference test. Models with the same degrees of freedom, and
models that are not nested according to lavaan, have no test, and the
note says why. `starred` is ignored for `lavaan` models.

With `compare_with = "first"`, or with the names of models, each such
comparison is made as if the two models were the only ones in the list,
so an *F* test has the residual variance of the larger of the two. With
names, a "Compared with" column names the model that each one is
compared with. Bayesian models are always compared with the best one.

Sequences of models (a list of lists) must be of the same kind of model,
so that the columns mean the same thing. In `compare_with`, names apply
to every sequence that has a model of that name.

[`apa_note()`](https://wjschne.github.io/apa7/reference/apa_note.md)
gives the sample size (one sentence that names each model's when they
differ), defines the abbreviated headers and the test of the change in
fit, which compares each model with the one before it (the first model
is not tested), and explains the stars when `starred` is used.

## References

Harel, O. (2009). The estimation of *R*^2^ and adjusted *R*^2^ in
incomplete data sets using multiple imputation. *Journal of Applied
Statistics, 36*(10), 1109–1118.
[doi:10.1080/02664760802553000](https://doi.org/10.1080/02664760802553000)

Lumley, T., & Scott, A. (2015). AIC and BIC for modeling with complex
survey data. *Journal of Survey Statistics and Methodology, 3*(1), 1–18.
[doi:10.1093/jssam/smu021](https://doi.org/10.1093/jssam/smu021)

Nagelkerke, N. J. D. (1991). A note on a general definition of the
coefficient of determination. *Biometrika, 78*(3), 691–692.
[doi:10.1093/biomet/78.3.691](https://doi.org/10.1093/biomet/78.3.691)

Tjur, T. (2009). Coefficients of determination in logistic regression
models—A new proposal: The coefficient of discrimination. *The American
Statistician, 63*(4), 366–372.
[doi:10.1198/tast.2009.08210](https://doi.org/10.1198/tast.2009.08210)

Satorra, A. (2000). Scaled and adjusted restricted tests in multi-sample
analysis of moment structures. In R. D. H. Heijmans, D. S. G. Pollock, &
A. Satorra (Eds.), *Innovations in multivariate statistical analysis*
(pp. 233–247). Kluwer Academic Publishers.
[doi:10.1007/978-1-4615-4603-0_17](https://doi.org/10.1007/978-1-4615-4603-0_17)

Satorra, A., & Bentler, P. M. (2001). A scaled difference chi-square
test statistic for moment structure analysis. *Psychometrika, 66*(4),
507–514. [doi:10.1007/BF02296192](https://doi.org/10.1007/BF02296192)

Satorra, A., & Bentler, P. M. (2010). Ensuring positiveness of the
scaled difference chi-square test statistic. *Psychometrika, 75*(2),
243–248.
[doi:10.1007/s11336-009-9135-y](https://doi.org/10.1007/s11336-009-9135-y)

## Examples

``` r
m1 <- lm(mpg ~ cyl, data = mtcars)
m2 <- lm(mpg ~ cyl + wt, data = mtcars)
apa_performance_comparison(list(Cylinders = m1, `Cylinders and weight` = m2)) |>
   apa_flextable()


.cl-d8bad469{}.cl-fd7caf76{font-family:'Times New Roman';font-size:12pt;font-weight:normal;font-style:normal;text-decoration:none;color:rgba(0, 0, 0, 1.00);background-color:transparent;}.cl-f148d26d{font-family:'Times New Roman';font-size:12pt;font-weight:normal;font-style:italic;text-decoration:none;color:rgba(0, 0, 0, 1.00);background-color:transparent;}.cl-733a321e{font-family:'Times New Roman';font-size:7.8pt;font-weight:normal;font-style:normal;text-decoration:none;color:rgba(0, 0, 0, 1.00);background-color:transparent;vertical-align:4.08pt;}.cl-0c8a4094{margin:0;text-align:center;border-bottom: 0 solid rgba(0, 0, 0, 1.00);border-top: 0 solid rgba(0, 0, 0, 1.00);border-left: 0 solid rgba(0, 0, 0, 1.00);border-right: 0 solid rgba(0, 0, 0, 1.00);padding-bottom:8pt;padding-top:8pt;padding-left:3pt;padding-right:3pt;line-height: 1.15;background-color:transparent;}.cl-ad1774ca{margin:0;text-align:left;border-bottom: 0 solid rgba(0, 0, 0, 1.00);border-top: 0 solid rgba(0, 0, 0, 1.00);border-left: 0 solid rgba(0, 0, 0, 1.00);border-right: 0 solid rgba(0, 0, 0, 1.00);padding-bottom:8pt;padding-top:8pt;padding-left:3pt;padding-right:3pt;line-height: 1.15;background-color:transparent;}.cl-8dbfbcff{margin:0;text-align:left;border-bottom: 0 solid rgba(0, 0, 0, 1.00);border-top: 0 solid rgba(0, 0, 0, 1.00);border-left: 0 solid rgba(0, 0, 0, 1.00);border-right: 0 solid rgba(0, 0, 0, 1.00);padding-bottom:8pt;padding-top:8pt;padding-left:3pt;padding-right:3pt;line-height: 1.15;background-color:transparent;}.cl-7a9068f9{margin:0;text-align:center;border-bottom: 0 solid rgba(0, 0, 0, 1.00);border-top: 0 solid rgba(0, 0, 0, 1.00);border-left: 0 solid rgba(0, 0, 0, 1.00);border-right: 0 solid rgba(0, 0, 0, 1.00);padding-bottom:8pt;padding-top:8pt;padding-left:3pt;padding-right:3pt;line-height: 1.15;background-color:transparent;}.cl-043b684e{width:3.121in;background-color:transparent;vertical-align: top;border-bottom: 0.5pt solid rgba(0, 0, 0, 1.00);border-top: 0.5pt solid rgba(0, 0, 0, 1.00);border-left: 0 solid rgba(0, 0, 0, 1.00);border-right: 0 solid rgba(0, 0, 0, 1.00);margin-bottom:0;margin-top:0;margin-left:0;margin-right:0;}.cl-0aaba733{width:0.649in;background-color:transparent;vertical-align: top;border-bottom: 0.5pt solid rgba(0, 0, 0, 1.00);border-top: 0.5pt solid rgba(0, 0, 0, 1.00);border-left: 0 solid rgba(0, 0, 0, 1.00);border-right: 0 solid rgba(0, 0, 0, 1.00);margin-bottom:0;margin-top:0;margin-left:0;margin-right:0;}.cl-6813ddab{width:0.735in;background-color:transparent;vertical-align: top;border-bottom: 0.5pt solid rgba(0, 0, 0, 1.00);border-top: 0.5pt solid rgba(0, 0, 0, 1.00);border-left: 0 solid rgba(0, 0, 0, 1.00);border-right: 0 solid rgba(0, 0, 0, 1.00);margin-bottom:0;margin-top:0;margin-left:0;margin-right:0;}.cl-8f6619bd{width:0.987in;background-color:transparent;vertical-align: top;border-bottom: 0.5pt solid rgba(0, 0, 0, 1.00);border-top: 0.5pt solid rgba(0, 0, 0, 1.00);border-left: 0 solid rgba(0, 0, 0, 1.00);border-right: 0 solid rgba(0, 0, 0, 1.00);margin-bottom:0;margin-top:0;margin-left:0;margin-right:0;}.cl-7916f84e{width:1.009in;background-color:transparent;vertical-align: top;border-bottom: 0.5pt solid rgba(0, 0, 0, 1.00);border-top: 0.5pt solid rgba(0, 0, 0, 1.00);border-left: 0 solid rgba(0, 0, 0, 1.00);border-right: 0 solid rgba(0, 0, 0, 1.00);margin-bottom:0;margin-top:0;margin-left:0;margin-right:0;}.cl-4ea99107{width:3.121in;background-color:transparent;vertical-align: top;border-bottom: 0 solid rgba(0, 0, 0, 1.00);border-top: 0 solid rgba(0, 0, 0, 1.00);border-left: 0 solid rgba(0, 0, 0, 1.00);border-right: 0 solid rgba(0, 0, 0, 1.00);margin-bottom:0;margin-top:0;margin-left:0;margin-right:0;}.cl-7739a124{width:0.649in;background-color:transparent;vertical-align: top;border-bottom: 0 solid rgba(0, 0, 0, 1.00);border-top: 0 solid rgba(0, 0, 0, 1.00);border-left: 0 solid rgba(0, 0, 0, 1.00);border-right: 0 solid rgba(0, 0, 0, 1.00);margin-bottom:0;margin-top:0;margin-left:0;margin-right:0;}.cl-f90b206e{width:0.735in;background-color:transparent;vertical-align: top;border-bottom: 0 solid rgba(0, 0, 0, 1.00);border-top: 0 solid rgba(0, 0, 0, 1.00);border-left: 0 solid rgba(0, 0, 0, 1.00);border-right: 0 solid rgba(0, 0, 0, 1.00);margin-bottom:0;margin-top:0;margin-left:0;margin-right:0;}.cl-024c7c8c{width:0.987in;background-color:transparent;vertical-align: top;border-bottom: 0 solid rgba(0, 0, 0, 1.00);border-top: 0 solid rgba(0, 0, 0, 1.00);border-left: 0 solid rgba(0, 0, 0, 1.00);border-right: 0 solid rgba(0, 0, 0, 1.00);margin-bottom:0;margin-top:0;margin-left:0;margin-right:0;}.cl-75c59bdb{width:1.009in;background-color:transparent;vertical-align: top;border-bottom: 0 solid rgba(0, 0, 0, 1.00);border-top: 0 solid rgba(0, 0, 0, 1.00);border-left: 0 solid rgba(0, 0, 0, 1.00);border-right: 0 solid rgba(0, 0, 0, 1.00);margin-bottom:0;margin-top:0;margin-left:0;margin-right:0;}.cl-8f5b1ad9{width:3.121in;background-color:transparent;vertical-align: top;border-bottom: 0.5pt solid rgba(0, 0, 0, 1.00);border-top: 0 solid rgba(0, 0, 0, 1.00);border-left: 0 solid rgba(0, 0, 0, 1.00);border-right: 0 solid rgba(0, 0, 0, 1.00);margin-bottom:0;margin-top:0;margin-left:0;margin-right:0;}.cl-7acfb8c9{width:0.649in;background-color:transparent;vertical-align: top;border-bottom: 0.5pt solid rgba(0, 0, 0, 1.00);border-top: 0 solid rgba(0, 0, 0, 1.00);border-left: 0 solid rgba(0, 0, 0, 1.00);border-right: 0 solid rgba(0, 0, 0, 1.00);margin-bottom:0;margin-top:0;margin-left:0;margin-right:0;}.cl-7159c046{width:0.735in;background-color:transparent;vertical-align: top;border-bottom: 0.5pt solid rgba(0, 0, 0, 1.00);border-top: 0 solid rgba(0, 0, 0, 1.00);border-left: 0 solid rgba(0, 0, 0, 1.00);border-right: 0 solid rgba(0, 0, 0, 1.00);margin-bottom:0;margin-top:0;margin-left:0;margin-right:0;}.cl-12a5638e{width:0.987in;background-color:transparent;vertical-align: top;border-bottom: 0.5pt solid rgba(0, 0, 0, 1.00);border-top: 0 solid rgba(0, 0, 0, 1.00);border-left: 0 solid rgba(0, 0, 0, 1.00);border-right: 0 solid rgba(0, 0, 0, 1.00);margin-bottom:0;margin-top:0;margin-left:0;margin-right:0;}.cl-1d5da1ea{width:1.009in;background-color:transparent;vertical-align: top;border-bottom: 0.5pt solid rgba(0, 0, 0, 1.00);border-top: 0 solid rgba(0, 0, 0, 1.00);border-left: 0 solid rgba(0, 0, 0, 1.00);border-right: 0 solid rgba(0, 0, 0, 1.00);margin-bottom:0;margin-top:0;margin-left:0;margin-right:0;}.apa7-nowrap-1-2-3-4 tbody td:nth-last-child(1):not([colspan]),.apa7-nowrap-1-2-3-4 tbody td:nth-last-child(2):not([colspan]),.apa7-nowrap-1-2-3-4 tbody td:nth-last-child(3):not([colspan]),.apa7-nowrap-1-2-3-4 tbody td:nth-last-child(4):not([colspan]){white-space:nowrap;}


Model
```
