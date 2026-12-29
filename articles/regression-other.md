# Robust, Bayesian, and Other Regression Tables

``` r

library(dplyr)
library(parameters)
library(performance)
library(apa7)
library(psych)
apa7_defaults(font_family = "Open Sans", line_spacing = 1.5)
```

This article has examples of tables for regression models that relax the
assumptions of ordinary regression, or that suit data from surveys, data
with missing values, and studies of causal effects. [Linear Regression
Tables](https://wjschne.github.io/apa7/articles/regression.md) explains
how `apa_parameters` works, how to compare models and label variables,
and how [table
notes](https://wjschne.github.io/apa7/articles/regression.html#table-notes)
are made. For logistic, multinomial, count, beta, survival, and tobit
models, see [Logistic, Count, and Survival Regression
Tables](https://wjschne.github.io/apa7/articles/regression-outcomes.md).

## Generalized Additive Models

Generalized additive models (GAMs), fit with
[`mgcv::gam`](https://rdrr.io/pkg/mgcv/man/gam.html), let a predictor’s
effect be a smooth curve instead of a straight line. The `Wong` data set
in the carData package ([Wong et al.,
2001](#ref-wongMathematicalModelsCognitive2001)) has the performance IQ
of 200 patients tested after they woke from a coma caused by a traumatic
brain injury, with the number of days in the coma and the number of days
between waking and testing. Some patients were tested more than once, so
only each patient’s first test is kept. Here, performance IQ depends on
smooth functions of the length of the coma and the time since waking:

``` r

d_coma <- carData::Wong |>
  arrange(id, days) |>
  distinct(id, .keep_all = TRUE) |>
  transmute(
    IQ = piq,
    Coma = duration,
    Recovery = days
  )

fit_gam <- mgcv::gam(
  IQ ~ s(Coma) + s(Recovery),
  data = d_coma,
  method = "REML"
)

apa_parameters(fit_gam) |>
  apa_flextable(note = TRUE)
```

| Variable | B | SE | t(195.33) | edf | F | p |
|----|----|----|----|----|----|----|
| Parametric terms |  |  |  |  |  |  |
|  Constant | 83.34 | 0.95 | 88.09 |  |  | \<.001 |
| Smooth terms |  |  |  |  |  |  |
|  s(Coma) |  |  |  | 2.67 | 5.88 | \<.001 |
|  s(Recovery) |  |  |  | 1.00 | 1.27 |  .26  |
| Note. Smoothing parameters were estimated by restricted maximum likelihood (REML). Smooth terms are tested with approximate F tests. N = 200. edf = effective degrees of freedom. |  |  |  |  |  |  |

Table 1

Generalized Additive Model of Performance IQ After a Coma

The parametric terms (here, only the constant) have coefficients and *t*
tests, as in other regression models. Each smooth term has its effective
degrees of freedom (*edf*: 1 for a straight line, more for a curvier
shape) and an approximate *F* test of whether the smooth differs from
zero. Here, the smooth of the time since waking is nearly a straight
line (*edf* close to 1), and the smooth of the coma’s length is curved:
patients in longer comas had lower IQs, but the decline levels off after
about two or three months of coma. For non-Gaussian families (e.g.,
`family = binomial`), the parametric terms are tested with *z*, the
smooth terms with *χ*², and exponentiated coefficients (e.g., *OR*) are
added. Use `terms = "parametric"` or `terms = "smooth"` to show only one
kind of term. Smooths of a factor-`by` variable (e.g.,
`s(Coma, by = Sex)`) get a row for each level.

`apa_performance` gives the adjusted *R*² and the percentage of the
deviance explained:

``` r

apa_performance(fit_gam)
```

| R2adj | Deviance explained (%) | AIC      |
|-------|------------------------|----------|
| .08   | 9.8                    | 1,612.78 |

Table 2

Fit of the Generalized Additive Model

The smooth terms are shrunk toward simpler shapes, so nested GAMs cannot
be compared with the usual *F* or likelihood ratio tests. Lists of GAMs
are compared by *R*² and *AIC* instead.

## Robust Regression

A few unusual cases can pull an ordinary regression line toward them.
Robust regression gives each case a weight from 0 to 1 that shrinks as
its residual grows, so that cases far from the rest have little
influence. The `Davis` data set in the carData package, from a study of
body image ([Davis, 1990](#ref-davisBodyImageWeight1990)), has the
measured and self-reported weights (in kilograms) of 183 men and women
who exercise regularly. One woman’s measured weight is a data entry
error: her weight and height were swapped, so her measured weight is 166
kg, though she reported 56 kg. Here, reported weight depends on measured
weight and sex, fit by ordinary least squares (OLS) and by MM-estimation
with
[`robustbase::lmrob`](https://rdrr.io/pkg/robustbase/man/lmrob.html):

``` r

d_weight <- carData::Davis |>
  transmute(
    `Reported Weight` = repwt,
    `Measured Weight` = weight,
    Sex = factor(sex, levels = c("F", "M"), labels = c("Female", "Male"))
  ) |>
  tidyr::drop_na()

fit_ols <- lm(`Reported Weight` ~ `Measured Weight` * Sex, data = d_weight)
fit_robust <- robustbase::lmrob(`Reported Weight` ~ `Measured Weight` * Sex, data = d_weight)

# The R2 of OLS and robust fits are different statistics, so they are left out
apa_parameters(list(OLS = fit_ols, Robust = fit_robust), performance_parameters = NA) |>
  apa_flextable(row_title_column = Model, note = TRUE)
```

| Variable | B | SE | β | t | df | p |
|----|----|----|----|----|----|----|
| OLS |  |  |  |  |  |  |
| Constant |  41.32 | 2.17 |  |  19.06 | 179 | \<.001 |
| Measured Weight |   0.26 | 0.04 |   .29 |   7.28 | 179 | \<.001 |
| Sex–Male | −39.96 | 3.93 | −1.45 | −10.17 | 179 | \<.001 |
| Measured Weight × Sex–Male |   0.73 | 0.06 |  2.04 |  12.96 | 179 | \<.001 |
| Robust |  |  |  |  |  |  |
| Constant |   2.39 | 1.50 |  |   1.59 | 179 |  .11  |
| Measured Weight |   0.95 | 0.03 |  |  35.66 | 179 | \<.001 |
| Sex–Male |   3.03 | 2.13 |  |   1.43 | 179 |  .16  |
| Measured Weight × Sex–Male |  −0.02 | 0.03 |  |  −0.59 | 179 |  .56  |
| Note. Estimates are from a robust regression using MM-estimation with bisquare weights ([Yohai,](#ref-yohaiHighBreakdownpointHigh1987)[ ](#ref-yohaiHighBreakdownpointHigh1987)[1987](#ref-yohaiHighBreakdownpointHigh1987)). Standard errors are robust estimates. N = 183. Cases with weights below .10 (n = 5) had almost no influence on the estimates. β = standardized coefficient. |  |  |  |  |  |  |

Table 3

Ordinary and Robust Regressions of Reported Weight on Measured Weight
and Sex

The one error ruins the OLS fit: women’s reported weights seem to rise
by only 0.26 kg per kilogram of measured weight, and men’s seem to rise
much faster, a large and significant interaction. The robust fit gives
the case almost no weight and shows what the rest of the data say:
reported weight rose by about 0.95 kg per kilogram for both sexes, with
no interaction. The note names the estimator and says how many cases had
almost no influence. Standardized coefficients are not shown for robust
fits, because standardizing with the ordinary standard deviations does
not match them.

[`MASS::rlm`](https://rdrr.io/pkg/MASS/man/rlm.html) fits robust
regressions as well, by M-estimation with Huber weights by default (or
`method = "MM"`). `apa_performance` gives the robust *R*² and residual
scale of `lmrob` models (and the robust scale of `rlm` models), and
nested `lmrob` models are compared with robust Wald tests. Robust
regression does not fix the data: here, the better course is to correct
the error, which gives nearly the same estimates as the robust fit.
Robust regression protects against errors and unusual cases that cannot
be found or fixed.

## Quantile Regression

Ordinary regression models the mean of the outcome. Quantile regression
([`quantreg::rq`](https://rdrr.io/pkg/quantreg/man/rq.html)) models a
quantile instead, such as the median, which is less affected by
outliers, or the lower and upper quartiles, which show whether
predictors matter more for low or high scorers. Here, self-reported ACT
scores in the `sat.act` data set ([Revelle,
2026](#ref-revellePsychProceduresPsychological2026)) depend on education
(from 0, less than 12 years, to 5, a graduate degree) and gender, at the
25th, 50th, and 75th percentiles (`tau = c(.25, .5, .75)`):

``` r

d_act <- sat.act |>
  transmute(
    ACT,
    Education = education,
    Gender = factor(gender, levels = 1:2, labels = c("Male", "Female"))
  )

fit_quantiles <- quantreg::rq(
  ACT ~ Education + Gender,
  tau = c(.25, .5, .75),
  data = d_act
) |>
  # ACT scores are whole numbers, so quantreg warns that the solution "may
  # be nonunique": other coefficients can fit equally well
  suppressWarnings()

apa_parameters(fit_quantiles) |>
  apa_flextable(note = TRUE)
```

| Variable | τ = .25 |  |  |  |  | τ = .50 |  |  |  |  | τ = .75 |  |  |  |
|----|----|----|----|----|----|----|----|----|----|----|----|----|----|----|
|  | B | SE | t(697) | p |  | B | SE | t(697) | p |  | B | SE | t(697) | p |
| Constant | 23.67 | 0.91 | 26.12 | \<.001 |  | 28.00 | 0.70 | 40.02 | \<.001 |  | 33.00 | 0.64 | 51.93 | \<.001 |
| Education |  0.67 | 0.24 |  2.83 |  .005 |  |  0.60 | 0.18 |  3.29 |  .001 |  |  0.00 | 0.14 |  0.00 | \>.99  |
| Gender–Female | −0.67 | 0.69 | −0.97 |  .33  |  | −1.40 | 0.54 | −2.57 |  .01  |  | −1.00 | 0.30 | −3.35 | \<.001 |
| Note. Estimates are from quantile regressions ([Koenker](#ref-koenkerRegressionQuantiles1978)[ ](#ref-koenkerRegressionQuantiles1978)[&](#ref-koenkerRegressionQuantiles1978)[ ](#ref-koenkerRegressionQuantiles1978)[Bassett,](#ref-koenkerRegressionQuantiles1978)[ ](#ref-koenkerRegressionQuantiles1978)[1978](#ref-koenkerRegressionQuantiles1978)) of ACT at τ = .25, .50, and .75. Standard errors are Hendricks–Koenker sandwich estimates ([Hendricks](#ref-hendricksHierarchicalSplineModels1992)[ ](#ref-hendricksHierarchicalSplineModels1992)[&](#ref-hendricksHierarchicalSplineModels1992)[ ](#ref-hendricksHierarchicalSplineModels1992)[Koenker,](#ref-hendricksHierarchicalSplineModels1992)[ ](#ref-hendricksHierarchicalSplineModels1992)[1992](#ref-hendricksHierarchicalSplineModels1992)). N = 700. |  |  |  |  |  |  |  |  |  |  |  |  |  |  |

Table 4

Quantile Regressions of ACT Scores on Education and Gender

Each quantile’s estimates are under their own column spanner. A
coefficient is the change in that quantile of ACT per unit of the
predictor: education was related to the lower quartile and the median of
ACT, but not to the upper quartile, and women’s scores were lower than
men’s at the median and the upper quartile (and, not significantly, at
the lower quartile). With `quantiles = "rows"`, the quantiles are
stacked under heading rows instead. A model with a single quantile
(e.g., `tau = .5`) has a single set of columns.

Standard errors are Hendricks–Koenker sandwich estimates (`se = "nid"`),
which allow the variability of the errors to differ across cases. Use
`se = "iid"` for estimates that assume the same variability for every
case, `se = "ker"` for Powell kernel estimates, or `se = "boot"` for
bootstrap estimates. The note names the kind of standard errors.

`apa_performance` gives the Koenker–Machado *R*¹ of each quantile, the
quantile regression counterpart of *R*² (usually smaller), and *AIC*:

``` r

apa_performance(fit_quantiles)
```

| Quantile | R1  | AIC      |
|----------|-----|----------|
| .25      | .02 | 4,422.18 |
| .50      | .02 | 4,253.28 |
| .75      | .00 | 4,204.82 |

Table 5

Fit of the Quantile Regressions of ACT Scores

Lists of models of the same quantile are compared by *R*¹, *AIC*, and
Wald *F* tests of the added coefficients (from
[`quantreg::anova.rq()`](https://rdrr.io/pkg/quantreg/man/anova.rq.html),
with the same kind of standard errors as the table). The first model is
tested against a model with only a constant:

``` r

list(
  `Model 1` = quantreg::rq(ACT ~ Education, tau = .5, data = d_act),
  `Model 2` = quantreg::rq(ACT ~ Education + Gender, tau = .5, data = d_act)
) |>
  suppressWarnings() |>
  apa_parameters() |> 
  apa_flextable(note = TRUE)
```

| Model | Variable | B | SE | t | df | p |
|----|----|----|----|----|----|----|
| Model 1 |  |  |  |  |  |  |
|  | Constant |    27.50   | 0.63 | 43.57 | 698 | \<.001 |
|  | Education |     0.50   | 0.18 |  2.75 | 698 |  .006 |
|  | R1 |      .01   |  |  |  |  |
|  | F(1, 698) |     7.56\*\* |  |  |  |  |
|  | AIC | 4,263.01   |  |  |  |  |
| Model 2 |  |  |  |  |  |  |
|  | Constant |    28.00   | 0.70 | 40.02 | 697 | \<.001 |
|  | Education |     0.60   | 0.18 |  3.29 | 697 |  .001 |
|  | Gender–Female |    −1.40   | 0.54 | −2.57 | 697 |  .01  |
|  | R1 |      .02   |  |  |  |  |
|  | F(1, 697) |     6.62\*    |  |  |  |  |
|  | AIC | 4,253.28   |  |  |  |  |
| Note. Estimates are from a quantile regression ([Koenker](#ref-koenkerRegressionQuantiles1978)[ ](#ref-koenkerRegressionQuantiles1978)[&](#ref-koenkerRegressionQuantiles1978)[ ](#ref-koenkerRegressionQuantiles1978)[Bassett,](#ref-koenkerRegressionQuantiles1978)[ ](#ref-koenkerRegressionQuantiles1978)[1978](#ref-koenkerRegressionQuantiles1978)) of the median of ACT (τ = .50). Standard errors are Hendricks–Koenker sandwich estimates ([Hendricks](#ref-hendricksHierarchicalSplineModels1992)[ ](#ref-hendricksHierarchicalSplineModels1992)[&](#ref-hendricksHierarchicalSplineModels1992)[ ](#ref-hendricksHierarchicalSplineModels1992)[Koenker,](#ref-hendricksHierarchicalSplineModels1992)[ ](#ref-hendricksHierarchicalSplineModels1992)[1992](#ref-hendricksHierarchicalSplineModels1992)). N = 700. R1 = Koenker–Machado goodness of fit ([Koenker](#ref-koenkerGoodnessFitRelated1999)[ ](#ref-koenkerGoodnessFitRelated1999)[&](#ref-koenkerGoodnessFitRelated1999)[ ](#ref-koenkerGoodnessFitRelated1999)[Machado,](#ref-koenkerGoodnessFitRelated1999)[ ](#ref-koenkerGoodnessFitRelated1999)[1999](#ref-koenkerGoodnessFitRelated1999)); AIC = Akaike information criterion; F = Wald test of the change in fit from the previous model (for the first model, from a model with only a constant). \* p ≤ .05. \*\* p ≤ .01. \*\*\* p ≤ .001. |  |  |  |  |  |  |

Table 6

Median Regressions of ACT Scores

Lists of models with several quantiles give an error: fit each quantile
separately and compare the models of each quantile.

## Bayesian Regression

`apa_parameters` makes tables of Bayesian regression models fit with
rstanarm or brms. Each coefficient’s posterior median is shown with its
95% equal-tailed credible interval (CrI) and its probability of
direction (*pd*), the proportion of the posterior that has the sign of
the median:

``` r

d_sat <- tidyr::drop_na(sat.act)
fit_bayes <- rstanarm::stan_glm(
  ACT ~ age + SATV + SATQ,
  data = d_sat,
  chains = 2,
  iter = 2000,
  refresh = 0,
  seed = 1
)
apa_parameters(fit_bayes) |>
  apa_flextable(note = TRUE)
```

| Variable | Mdn | 95% CrI | pd |
|----|----|----|----|
| Constant | 8.54 | \[6.73, 10.46\] | 1.000 |
| Age | 0.07 | \[0.04,  0.10\] | 1.000 |
| SATV | 0.01 | \[0.01,  0.02\] | 1.000 |
| SATQ | 0.02 | \[0.01,  0.02\] | 1.000 |
| Note. Estimates are posterior medians from a Bayesian linear regression fit with rstanarm ([Goodrich](#ref-goodrichRstanarmBayesianApplied2025)[ ](#ref-goodrichRstanarmBayesianApplied2025)[et](#ref-goodrichRstanarmBayesianApplied2025)[ ](#ref-goodrichRstanarmBayesianApplied2025)[al.,](#ref-goodrichRstanarmBayesianApplied2025)[ ](#ref-goodrichRstanarmBayesianApplied2025)[2025](#ref-goodrichRstanarmBayesianApplied2025)), with 2 chains of 2,000 iterations (1,000 of them warmup). Priors: Constant ~ Normal(28.55, 12.08); Age ~ Normal(0.00, 1.27); SATV ~ Normal(0.00, 0.11); SATQ ~ Normal(0.00, 0.10). The prior of Constant is for centered predictors. Credible intervals are equal-tailed, and pd is the probability that the coefficient has the sign of its median ([Makowski](#ref-makowskiIndicesEffectExistence2019)[ ](#ref-makowskiIndicesEffectExistence2019)[et](#ref-makowskiIndicesEffectExistence2019)[ ](#ref-makowskiIndicesEffectExistence2019)[al.,](#ref-makowskiIndicesEffectExistence2019)[ ](#ref-makowskiIndicesEffectExistence2019)[2019](#ref-makowskiIndicesEffectExistence2019)). All R̂ ≤ 1.01 and all tail effective sample sizes ≥ 400. N = 687. Mdn = posterior median; CrI = credible interval; pd = probability of direction. |  |  |  |

Table 7

Bayesian Regression of ACT Scores

The note names the model and the sampling, gives each coefficient’s
prior (for brms models too, where coefficients have flat priors by
default), and says whether the chains converged (all *R̂* ≤ 1.01 and tail
effective sample sizes ≥ 400); if they did not, `apa_parameters` warns.
Add `"ROPE_Percentage"`, `"Rhat"`, or `"ESS_tail"` to
`predictor_parameters` to show them. `apa_performance` gives the
Bayesian *R*², the expected log pointwise predictive density (ELPD), and
the leave-one-out information criterion (LOOIC). With a logit or log
link (e.g., Bayesian logistic regression), the exponentiated medians are
shown too (e.g., *OR*).

For Bayesian mixed models, the random effects are shown below the fixed
effects as for lme4 models, each standard deviation and correlation with
its posterior median and credible interval:

``` r

fit_bayes_slopes <- rstanarm::stan_glmer(
  Reaction ~ Days + (Days | Subject),
  data = lme4::sleepstudy,
  chains = 2,
  iter = 2000,
  refresh = 0,
  seed = 1
)
apa_parameters(fit_bayes_slopes) |>
  apa_flextable(note = TRUE)
```

| Variable | Mdn | 95% CrI | pd |
|----|----|----|----|
| Fixed effects |  |  |  |
|  Constant | 251.26 | \[237.92, 264.94\] | 1.000 |
|  Days |  10.51 | \[  6.66,  14.09\] | 1.000 |
| Random effects (SD) |  |  |  |
|  Subject |  |  |  |
|   Constant |  23.39 | \[ 12.75,  37.84\] |  |
|   Days |   6.68 | \[  4.36,  10.57\] |  |
|   r (Constant, Days) |    .12 | \[−.43, .70\] |  |
|  Residual |  25.77 | \[ 23.08,  29.24\] |  |
| Note. Estimates are posterior medians from a Bayesian linear regression fit with rstanarm ([Goodrich](#ref-goodrichRstanarmBayesianApplied2025)[ ](#ref-goodrichRstanarmBayesianApplied2025)[et](#ref-goodrichRstanarmBayesianApplied2025)[ ](#ref-goodrichRstanarmBayesianApplied2025)[al.,](#ref-goodrichRstanarmBayesianApplied2025)[ ](#ref-goodrichRstanarmBayesianApplied2025)[2025](#ref-goodrichRstanarmBayesianApplied2025)), with 2 chains of 2,000 iterations (1,000 of them warmup). Priors: Constant ~ Normal(298.51, 140.82); Days ~ Normal(0.00, 48.89). The prior of Constant is for centered predictors. Credible intervals are equal-tailed, and pd is the probability that the coefficient has the sign of its median ([Makowski](#ref-makowskiIndicesEffectExistence2019)[ ](#ref-makowskiIndicesEffectExistence2019)[et](#ref-makowskiIndicesEffectExistence2019)[ ](#ref-makowskiIndicesEffectExistence2019)[al.,](#ref-makowskiIndicesEffectExistence2019)[ ](#ref-makowskiIndicesEffectExistence2019)[2019](#ref-makowskiIndicesEffectExistence2019)). All R̂ ≤ 1.01 and all tail effective sample sizes ≥ 400. N = 180 observations (Subject: 18 clusters). Mdn = posterior median; CrI = credible interval; pd = probability of direction; SD = standard deviation; r = correlation. |  |  |  |

Table 8

Bayesian Mixed Model of Reaction Times Over Days of Sleep Deprivation

`apa_performance_comparison` compares Bayesian models without tests.
Each model’s difference in ELPD from the best model (ΔELPD, 0 for the
best model) is shown with its standard error, from
[`loo::loo_compare`](https://mc-stan.org/loo/reference/loo_compare.html).
A difference several times its standard error favors the best model:

``` r

fit_bayes_intercepts <- rstanarm::stan_glmer(
  Reaction ~ Days + (1 | Subject),
  data = lme4::sleepstudy,
  chains = 2,
  iter = 2000,
  refresh = 0,
  seed = 1
)
apa_performance_comparison(
  list(
    `Random intercepts` = fit_bayes_intercepts,
    `Random intercepts and slopes` = fit_bayes_slopes
  )
) |>
  apa_flextable()
```

| Model                        | R2  | ELPD    | ΔELPD  | SEΔELPD |
|------------------------------|-----|---------|--------|---------|
| Random intercepts            | .70 | −884.75 | −24.58 | 11.62   |
| Random intercepts and slopes | .79 | −860.17 |   0.00 |         |

Table 9

Comparison of Bayesian Mixed Models of Reaction Times

## Survey-Weighted Regression

Data from complex surveys (e.g., national studies of students and
schools such as ECLS, NAEP, and HSLS) come with strata, clusters, and
sampling weights. Ordinary regression ignores the design and usually
understates the standard errors. The survey package fits survey-weighted
models ([`survey::svyglm`](https://rdrr.io/pkg/survey/man/svyglm.html))
whose standard errors come from the design ([Lumley,
2004](#ref-lumleyAnalysisComplexSurvey2004)). The `apistrat` data in the
survey package are a stratified sample of 200 California schools,
sampled separately from elementary, middle, and high schools. Does a
school’s Academic Performance Index (API) depend on the percentages of
English language learners and of students eligible for subsidized meals?

``` r

data(api, package = "survey")
design_schools <- survey::svydesign(
  id = ~1,
  strata = ~stype,
  weights = ~pw,
  fpc = ~fpc,
  data = apistrat
)
fit_survey <- survey::svyglm(api00 ~ ell + meals, design = design_schools)
apa_parameters(
  fit_survey,
  labels = c(ell = "English learners (%)", meals = "Free or reduced-price meals (%)")
) |>
  apa_flextable(note = TRUE)
```

| Variable | B | SE | t(195) | p |
|----|----|----|----|----|
| Constant | 823.86 | 8.76 |  94.05 | \<.001 |
| English learners (%) |  −0.51 | 0.39 |  −1.30 |  .19  |
| Free or reduced-price meals (%) |  −3.11 | 0.28 | −11.28 | \<.001 |
| Note. Estimates are from a survey-weighted linear regression, fit with the survey package ([Lumley,](#ref-lumleyAnalysisComplexSurvey2004)[ ](#ref-lumleyAnalysisComplexSurvey2004)[2004](#ref-lumleyAnalysisComplexSurvey2004)). The survey design had 3 strata, independently sampled units, sampling weights, and a finite population correction. Standard errors are design-based (Taylor series linearization) estimates, and t tests use the design’s degrees of freedom. N = 200 (sum of weights = 6,194). |  |  |  |  |

Table 10

Survey-Weighted Regression of School Academic Performance

The *t* tests use the design’s degrees of freedom. The note describes
the design (strata, primary sampling units, weights, and the finite
population correction) and gives the sum of the weights, which here
estimates the number of schools in the population. For designs with
replicate weights
([`survey::svrepdesign`](https://rdrr.io/pkg/survey/man/svrepdesign.html)),
the note names the kind and number of replicates. With a logit or log
link (e.g., `family = quasibinomial()`), the exponentiated coefficients
are shown too.

Survey-weighted models have no likelihood, so `apa_performance` gives
the weighted *R*² (Nagelkerke’s pseudo-*R*² for binomial and Poisson
models) and the design-based *AIC*, and lists of models are compared
with design-based Wald *F* tests of the terms each model adds:

``` r

fit_survey_ell <- survey::svyglm(api00 ~ ell, design = design_schools)
apa_parameters(
  list(`Model 1` = fit_survey_ell, `Model 2` = fit_survey),
  labels = c(ell = "English learners (%)", meals = "Free or reduced-price meals (%)")
) |>
  apa_flextable(note = TRUE)
```

| Model | Variable | B | SE | t | df | p |
|----|----|----|----|----|----|----|
| Model 1 |  |  |  |  |  |  |
|  | Constant | 747.54     | 9.94 |  75.18 | 196 | \<.001 |
|  | English learners (%) |  −3.73     | 0.32 | −11.73 | 196 | \<.001 |
|  | R2 |    .41     |  |  |  |  |
|  | F(1, 196) | 137.51\*\*\* |  |  |  |  |
| Model 2 |  |  |  |  |  |  |
|  | Constant | 823.86     | 8.76 |  94.05 | 195 | \<.001 |
|  | English learners (%) |  −0.51     | 0.39 |  −1.30 | 195 |  .19  |
|  | Free or reduced-price meals (%) |  −3.11     | 0.28 | −11.28 | 195 | \<.001 |
|  | R2 |    .66     |  |  |  |  |
|  | ΔR2 |    .25     |  |  |  |  |
|  | F(1, 195) | 127.24\*\*\* |  |  |  |  |
| Note. Estimates are from a survey-weighted linear regression, fit with the survey package ([Lumley,](#ref-lumleyAnalysisComplexSurvey2004)[ ](#ref-lumleyAnalysisComplexSurvey2004)[2004](#ref-lumleyAnalysisComplexSurvey2004)). The survey design had 3 strata, independently sampled units, sampling weights, and a finite population correction. Standard errors are design-based (Taylor series linearization) estimates, and t tests use the design’s degrees of freedom. N = 200 (sum of weights = 6,194). ΔR2 = change in R2; F = design-based Wald test of the change in fit from the previous model (for the first model, from a model with only a constant). \* p ≤ .05. \*\* p ≤ .01. \*\*\* p ≤ .001. |  |  |  |  |  |  |

Table 11

Hierarchical Survey-Weighted Regression of School Academic Performance

A coefficient table shows a separate row for each level of a factor. To
test whether a factor matters as a whole (e.g., school type, with
elementary, middle, and high schools), `apa_anova` gives a design-based
Wald *F* test of each term, on the design’s degrees of freedom:

``` r

fit_survey_type <- survey::svyglm(api00 ~ ell + meals + stype, design = design_schools)
apa_anova(
  fit_survey_type,
  labels = c(
    ell = "English learners (%)",
    meals = "Free or reduced-price meals (%)",
    stype = "School type"
  )
) |>
  apa_flextable(note = TRUE)
```

    Registered S3 method overwritten by 'car':
      method           from
      na.action.merMod lme4

| Effect | dfeffect | dferror | F | p |
|----|----|----|----|----|
| English learners (%) | 1 | 193 |   2.66 |  .10  |
| Free or reduced-price meals (%) | 1 | 193 | 207.51 | \<.001 |
| School type | 2 | 193 |  79.99 | \<.001 |
| Note. F tests are design-based Wald tests of each term (Type II) of a survey-weighted linear regression, fit with the survey package ([Lumley,](#ref-lumleyAnalysisComplexSurvey2004)[ ](#ref-lumleyAnalysisComplexSurvey2004)[2004](#ref-lumleyAnalysisComplexSurvey2004)). The survey design had 3 strata, independently sampled units, sampling weights, and a finite population correction. The tests use the design-based (Taylor series linearization) covariances of the coefficients and the design’s degrees of freedom. N = 200 (sum of weights = 6,194). |  |  |  |  |

Table 12

Design-Based Tests of the Predictors of School Academic Performance

Ordinal outcomes, such as rating-scale items or categories of a
percentage, are fit with
[`survey::svyolr`](https://rdrr.io/pkg/survey/man/svyolr.html). The
coefficients are shown with cumulative odds ratios and the thresholds,
as for ordinal models without weights. Here, schools are grouped by the
percentage of students eligible for subsidized meals:

``` r

design_schools <- update(
  design_schools,
  meals_group = cut(meals, c(0, 25, 50, 75, 100), include.lowest = TRUE)
)
fit_survey_ordinal <- survey::svyolr(meals_group ~ avg.ed + ell, design = design_schools)
apa_parameters(
  fit_survey_ordinal,
  labels = c(avg.ed = "Parents' average education", ell = "English learners (%)")
) |>
  apa_flextable(note = TRUE)
```

| Variable | B | SE | OR | t(195) | p |
|----|----|----|----|----|----|
| Parents’ average education |  −3.27 | 0.51 | 0.04 | −6.46 | \<.001 |
| English learners (%) |   0.04 | 0.01 | 1.04 |  3.33 |  .001 |
| \[0,25\] \| (25,50\] | −10.26 | 1.71 |  |  |  |
| (25,50\] \| (50,75\] |  −7.73 | 1.57 |  |  |  |
| (50,75\] \| (75,100\] |  −5.32 | 1.45 |  |  |  |
| Note. Estimates are from a survey-weighted ordinal (proportional odds) logistic regression, fit with the survey package ([Lumley,](#ref-lumleyAnalysisComplexSurvey2004)[ ](#ref-lumleyAnalysisComplexSurvey2004)[2004](#ref-lumleyAnalysisComplexSurvey2004)). Thresholds (cutpoints) are on the logit scale and are not tested. The survey design had 3 strata, independently sampled units, sampling weights, and a finite population correction. Standard errors are design-based (Taylor series linearization) estimates, and t tests use the design’s degrees of freedom. N = 200 (sum of weights = 6,194). OR = cumulative odds ratio. |  |  |  |  |  |

Table 13

Survey-Weighted Ordinal Regression of the Percentage of Students
Eligible for Subsidized Meals

Survey-weighted Cox models
([`survey::svycoxph`](https://rdrr.io/pkg/survey/man/svycoxph.html)) of
the time to an event are shown as Cox models are, with hazard ratios,
design-based standard errors, and a note that describes the design and
gives the number of events. Lists of them are compared by the
concordance (*C*) and design-based Wald *F* tests of the added terms.

## Missing Data and Multiple Imputation

When data are missing, deleting incomplete cases wastes information and
can bias the estimates. Multiple imputation fills in each missing value
several times, analyzes each completed data set, and pools the results
with Rubin’s rules ([Rubin,
1987](#ref-rubinMultipleImputationNonresponse1987)). The `nhanes2` data
in the mice package ([van Buuren & Groothuis-Oudshoorn,
2011](#ref-vanbuurenMiceMultivariateImputation2011)) have 25 adults’ age
group, body mass index, hypertension, and cholesterol, with 27 values
missing. Here, each missing value is imputed 20 times, cholesterol is
regressed on age group and body mass index in each completed data set
(`with(imp, lm(...))`), and `apa_parameters` pools the coefficients:

``` r

imp_nhanes <- mice::mice(mice::nhanes2, m = 20, seed = 1, printFlag = FALSE)
labels_nhanes <- c(age = "Age", bmi = "Body mass index", chl = "Cholesterol")
fit_mice <- with(imp_nhanes, lm(chl ~ age + bmi))
apa_parameters(fit_mice, labels = labels_nhanes) |>
  apa_flextable(note = TRUE)
```

| Variable | B | SE | t | df | p |
|----|----|----|----|----|----|
| Constant |  4.18 | 68.53 | 0.06 |  9.61 | .95 |
| Age–40-59 | 41.43 | 20.46 | 2.02 | 11.08 | .07 |
| Age–60-99 | 65.63 | 22.92 | 2.86 |  9.97 | .02 |
| Body mass index |  6.10 |  2.31 | 2.64 | 10.12 | .02 |
| Note. Missing values were imputed with mice ([van](#ref-vanbuurenMiceMultivariateImputation2011)[ ](#ref-vanbuurenMiceMultivariateImputation2011)[Buuren](#ref-vanbuurenMiceMultivariateImputation2011)[ ](#ref-vanbuurenMiceMultivariateImputation2011)[&](#ref-vanbuurenMiceMultivariateImputation2011)[ ](#ref-vanbuurenMiceMultivariateImputation2011)[Groothuis-Oudshoorn,](#ref-vanbuurenMiceMultivariateImputation2011)[ ](#ref-vanbuurenMiceMultivariateImputation2011)[2011](#ref-vanbuurenMiceMultivariateImputation2011)), and estimates were pooled across 20 imputed data sets with Rubin’s rules ([Rubin,](#ref-rubinMultipleImputationNonresponse1987)[ ](#ref-rubinMultipleImputationNonresponse1987)[1987](#ref-rubinMultipleImputationNonresponse1987)), with degrees of freedom adjusted for small samples ([Barnard](#ref-barnardSmallsampleDegreesFreedom1999)[ ](#ref-barnardSmallsampleDegreesFreedom1999)[&](#ref-barnardSmallsampleDegreesFreedom1999)[ ](#ref-barnardSmallsampleDegreesFreedom1999)[Rubin,](#ref-barnardSmallsampleDegreesFreedom1999)[ ](#ref-barnardSmallsampleDegreesFreedom1999)[1999](#ref-barnardSmallsampleDegreesFreedom1999)). N = 25. |  |  |  |  |  |

Table 14

Regression of Cholesterol on Age and Body Mass Index, Pooled Across 20
Imputed Data Sets

Each coefficient has its own degrees of freedom, which depend on how
much the imputed data sets disagree about it and are adjusted for small
samples ([Barnard & Rubin,
1999](#ref-barnardSmallsampleDegreesFreedom1999)), so they have their
own column. To show how much of each coefficient’s uncertainty is due to
the missing data, add `"FMI"` (the fraction of missing information) to
`predictor_parameters`. Logistic regressions
(`with(imp, glm(..., family = binomial))`) show odds ratios, as without
imputation. A pooled object from
[`mice::pool()`](https://amices.org/mice/reference/pool.html) gives the
same table, except that it does not store the link function, so odds
ratios are shown only with `exponentiate = TRUE`.

`apa_performance` gives *R*² and adjusted *R*² pooled across the imputed
data sets ([Harel, 2009](#ref-harelEstimationR2Adjusted2009)). Lists of
models are compared with pooled Wald *F* tests of the terms each model
adds ([Li et al., 1991](#ref-liLargesampleSignificanceLevels1991)). The
test of one coefficient is the square of its *t* test, with the same
degrees of freedom, and tests of several are those of
[`mice::D1()`](https://amices.org/mice/reference/D1.html):

``` r

fit_mice_age <- with(imp_nhanes, lm(chl ~ age))
apa_parameters(
  list(`Model 1` = fit_mice_age, `Model 2` = fit_mice),
  labels = labels_nhanes
) |>
  apa_flextable(note = TRUE)
```

| Model | Variable | B | SE | t | df | p |
|----|----|----|----|----|----|----|
| Model 1 |  |  |  |  |  |  |
|  | Constant | 179.34    | 13.78 | 13.01 | 12.44 | \<.001 |
|  | Age–40-59 |  20.64    | 21.65 |  0.95 | 13.99 |  .36  |
|  | Age–60-99 |  40.21    | 23.10 |  1.74 | 13.49 |  .10  |
|  | R2 |    .17    |  |  |  |  |
|  | F(2, 17.78) |   1.67    |  |  |  |  |
| Model 2 |  |  |  |  |  |  |
|  | Constant |   4.18    | 68.53 |  0.06 |  9.61 |  .95  |
|  | Age–40-59 |  41.43    | 20.46 |  2.02 | 11.08 |  .07  |
|  | Age–60-99 |  65.63    | 22.92 |  2.86 |  9.97 |  .02  |
|  | Body mass index |   6.10    |  2.31 |  2.64 | 10.12 |  .02  |
|  | R2 |    .49    |  |  |  |  |
|  | ΔR2 |    .32    |  |  |  |  |
|  | F(1, 10.12) |   6.98\* |  |  |  |  |
| Note. Missing values were imputed with mice ([van](#ref-vanbuurenMiceMultivariateImputation2011)[ ](#ref-vanbuurenMiceMultivariateImputation2011)[Buuren](#ref-vanbuurenMiceMultivariateImputation2011)[ ](#ref-vanbuurenMiceMultivariateImputation2011)[&](#ref-vanbuurenMiceMultivariateImputation2011)[ ](#ref-vanbuurenMiceMultivariateImputation2011)[Groothuis-Oudshoorn,](#ref-vanbuurenMiceMultivariateImputation2011)[ ](#ref-vanbuurenMiceMultivariateImputation2011)[2011](#ref-vanbuurenMiceMultivariateImputation2011)), and estimates were pooled across 20 imputed data sets with Rubin’s rules ([Rubin,](#ref-rubinMultipleImputationNonresponse1987)[ ](#ref-rubinMultipleImputationNonresponse1987)[1987](#ref-rubinMultipleImputationNonresponse1987)), with degrees of freedom adjusted for small samples ([Barnard](#ref-barnardSmallsampleDegreesFreedom1999)[ ](#ref-barnardSmallsampleDegreesFreedom1999)[&](#ref-barnardSmallsampleDegreesFreedom1999)[ ](#ref-barnardSmallsampleDegreesFreedom1999)[Rubin,](#ref-barnardSmallsampleDegreesFreedom1999)[ ](#ref-barnardSmallsampleDegreesFreedom1999)[1999](#ref-barnardSmallsampleDegreesFreedom1999)). N = 25. R2 = proportion of variance explained, pooled across imputed data sets ([Harel,](#ref-harelEstimationR2Adjusted2009)[ ](#ref-harelEstimationR2Adjusted2009)[2009](#ref-harelEstimationR2Adjusted2009)); ΔR2 = change in R2; F = pooled Wald test ([Li](#ref-liLargesampleSignificanceLevels1991)[ ](#ref-liLargesampleSignificanceLevels1991)[et](#ref-liLargesampleSignificanceLevels1991)[ ](#ref-liLargesampleSignificanceLevels1991)[al.,](#ref-liLargesampleSignificanceLevels1991)[ ](#ref-liLargesampleSignificanceLevels1991)[1991](#ref-liLargesampleSignificanceLevels1991)) of the change in fit from the previous model (for the first model, from a model with only a constant). \* p ≤ .05. \*\* p ≤ .01. \*\*\* p ≤ .001. |  |  |  |  |  |  |

Table 15

Hierarchical Regression of Cholesterol, Pooled Across 20 Imputed Data
Sets

With so few cases and so many missing values, the pooled tests have few
degrees of freedom. mice pools no fit statistics for logistic
regressions, so lists of them show only the tests.

## Instrumental Variables and Fixed Effects

When a predictor is correlated with unmeasured causes of the outcome,
ordinary regression gives biased estimates of its effect. Two common
remedies in education research are instrumental variables and fixed
effects.

### Instrumental Variables

An instrument changes the predictor but affects the outcome only through
it. Card ([1995](#ref-cardUsingGeographicVariation1995)) used growing up
near a four-year college as an instrument for years of education, to
estimate the return to schooling for young men in the 1976 wave of the
National Longitudinal Survey of Young Men. The `SchoolingReturns` data
in the ivreg package are his data. Two-stage least squares regression
([`ivreg::ivreg`](https://zeileis.github.io/ivreg/reference/ivreg.html))
puts the predictors before the `|` and the instruments after it (the
exogenous predictors are their own instruments):

``` r

data("SchoolingReturns", package = "ivreg")
labels_iv <- c(
  education = "Education (years)",
  experience = "Experience (years)",
  smsa = "Metropolitan area",
  south = "South",
  nearcollege = "College proximity"
)
fit_iv <- ivreg::ivreg(
  log(wage) ~ education + experience + smsa + south |
    nearcollege + experience + smsa + south,
  data = SchoolingReturns
)
apa_parameters(fit_iv, labels = labels_iv) |>
  apa_flextable(note = TRUE)
```

| Variable | B | SE | t(3,005) | p |
|----|----|----|----|----|
| Constant |  3.89 | 0.82 |  4.73 | \<.001 |
| Education (years) |  0.13 | 0.05 |  2.76 |  .006 |
| Experience (years) |  0.06 | 0.02 |  3.11 |  .002 |
| Metropolitan area–Yes |  0.13 | 0.03 |  4.49 | \<.001 |
| South–Yes | −0.14 | 0.03 | −4.19 | \<.001 |
| Note. Estimates are from two-stage least squares regression, fit with the ivreg package ([Fox](#ref-foxIvregInstrumentalvariablesRegression2026)[ ](#ref-foxIvregInstrumentalvariablesRegression2026)[et](#ref-foxIvregInstrumentalvariablesRegression2026)[ ](#ref-foxIvregInstrumentalvariablesRegression2026)[al.,](#ref-foxIvregInstrumentalvariablesRegression2026)[ ](#ref-foxIvregInstrumentalvariablesRegression2026)[2026](#ref-foxIvregInstrumentalvariablesRegression2026)). Education (years) was instrumented by College proximity. N = 3,010. |  |  |  |  |

Table 16

Two-Stage Least Squares Regression of Log Wages on Education

The note names the instrumented predictor and its instrument. Robust
standard errors can be requested with `vcov` (e.g., `vcov = "HC1"`).
*R*² does not measure the fit of an instrumental-variable model, so
`apa_performance` gives the tests of the instruments instead: the
first-stage *F* test of the instrument (a small *F* means a weak
instrument, whose estimates are unreliable), the Wu–Hausman test of
whether education is endogenous (if it is not, ordinary regression would
do), and, when there are more instruments than instrumented predictors,
Sargan’s test of the overidentifying restrictions.

``` r

apa_performance(fit_iv, labels = labels_iv) |>
  apa_flextable(note = TRUE)
```

| Test | Statistic | df | p |
|----|----|----|----|
| Weak instruments: Education (years) (F) | 16.86 | 1, 3,005 | \<.001 |
| Wu–Hausman (F) |  1.30 | 1, 3,004 |  .25  |
| Note. Weak instruments = first-stage F test of the excluded instruments for each instrumented predictor, whose small values mean weak instruments ([Stock](#ref-stockTestingWeakInstruments2005)[ ](#ref-stockTestingWeakInstruments2005)[&](#ref-stockTestingWeakInstruments2005)[ ](#ref-stockTestingWeakInstruments2005)[Yogo,](#ref-stockTestingWeakInstruments2005)[ ](#ref-stockTestingWeakInstruments2005)[2005](#ref-stockTestingWeakInstruments2005)); Wu–Hausman = test of whether the instrumented predictors are endogenous (if they are not, ordinary least squares estimates are consistent and more precise). |  |  |  |

Table 17

Tests of the Instrument

Many papers also show the first stage, the regression of the
instrumented predictor on the instrument and the other predictors, from
which readers can judge the strength of the instrument:

``` r

apa_parameters(fit_iv, stage = "first", labels = labels_iv) |>
  apa_flextable(note = TRUE)
```

| Variable | B | SE | t(3,005) | p |
|----|----|----|----|----|
| Education (years) |  |  |  |  |
|  Constant | 16.60 | 0.12 | 136.29 | \<.001 |
|  College proximity–Yes |  0.35 | 0.08 |   4.11 | \<.001 |
|  Experience (years) | −0.41 | 0.01 | −45.98 | \<.001 |
|  Metropolitan area–Yes |  0.36 | 0.09 |   4.19 | \<.001 |
|  South–Yes | −0.58 | 0.08 |  −7.61 | \<.001 |
| Note. Estimates are from the first stage of a two-stage least squares regression, fit with the ivreg package ([Fox](#ref-foxIvregInstrumentalvariablesRegression2026)[ ](#ref-foxIvregInstrumentalvariablesRegression2026)[et](#ref-foxIvregInstrumentalvariablesRegression2026)[ ](#ref-foxIvregInstrumentalvariablesRegression2026)[al.,](#ref-foxIvregInstrumentalvariablesRegression2026)[ ](#ref-foxIvregInstrumentalvariablesRegression2026)[2026](#ref-foxIvregInstrumentalvariablesRegression2026)): the regression of Education (years) on the excluded instrument (College proximity) and the other predictors. N = 3,010. |  |  |  |  |

Table 18

First-Stage Regression of Education

Lists of instrumental-variable models are compared with Wald *F* tests
of the coefficients each model adds, rather than with changes in *R*².

### Fixed Effects

Fixed effects remove everything that differs between groups (e.g.,
schools) and stays the same within them. In the Tennessee class-size
experiment (Project STAR), students and teachers were randomly assigned
to small classes, regular classes, or regular classes with a teacher’s
aide within each school. The `STAR` data in the AER package have the
kindergarten reading scores. With school fixed effects
([`fixest::feols`](https://lrberge.github.io/fixest/reference/feols.html),
with the fixed effects after the `|`), class types are compared within
schools, as they were assigned. Students in the same school are not
independent, so the standard errors are clustered by school:

``` r

data("STAR", package = "AER")
labels_star <- c(
  stark = "Class type",
  experiencek = "Teacher experience (years)",
  schoolidk = "school"
)
fit_fe <- fixest::feols(
  readk ~ stark + experiencek | schoolidk,
  data = STAR,
  cluster = ~schoolidk
)
apa_parameters(fit_fe, labels = labels_star) |>
  apa_flextable(note = TRUE)
```

| Variable | B | SE | t(78) | p |
|----|----|----|----|----|
| Class type–Small | 6.54 | 1.69 | 3.86 | \<.001 |
| Class type–Regular+aide | 0.79 | 1.42 | 0.56 |  .58  |
| Teacher experience (years) | 0.32 | 0.14 | 2.31 |  .02  |
| Note. Estimates are from a linear regression with fixed effects for school (79 levels), fit with the fixest package ([Bergé](#ref-bergeFixestFastFeaturerich2026)[ ](#ref-bergeFixestFastFeaturerich2026)[et](#ref-bergeFixestFastFeaturerich2026)[ ](#ref-bergeFixestFastFeaturerich2026)[al.,](#ref-bergeFixestFastFeaturerich2026)[ ](#ref-bergeFixestFastFeaturerich2026)[2026](#ref-bergeFixestFastFeaturerich2026)). Standard errors are clustered by school (79 clusters). N = 5,769. |  |  |  |  |

Table 19

Fixed-Effects Regression of Kindergarten Reading Scores on Class Type

The fixed effects have no rows. The note names them with their numbers
of levels and says how the standard errors were computed.
`apa_performance` gives *R*² and the within *R*², the variance within
schools explained by the predictors. Lists of models with the same fixed
effects are compared with Wald *F* tests from
[`fixest::wald()`](https://lrberge.github.io/fixest/reference/wald.html),
and the first model is tested against a model with only the fixed
effects:

``` r

star_complete <- STAR[!is.na(STAR$experiencek), ]
fit_fe_class <- fixest::feols(
  readk ~ stark | schoolidk,
  data = star_complete,
  cluster = ~schoolidk
)
fit_fe_teacher <- fixest::feols(
  readk ~ stark + experiencek | schoolidk,
  data = star_complete,
  cluster = ~schoolidk
)
apa_parameters(
  list(`Model 1` = fit_fe_class, `Model 2` = fit_fe_teacher),
  labels = labels_star
) |>
  apa_flextable(note = TRUE)
```

| Model | Variable | B | SE | t | df | p |
|----|----|----|----|----|----|----|
| Model 1 |  |  |  |  |  |  |
|  | Class type–Small | 6.56     | 1.70 | 3.86 | 78 | \<.001 |
|  | Class type–Regular+aide | 1.10     | 1.45 | 0.76 | 78 |  .45  |
|  | R2 |  .21     |  |  |  |  |
|  | R2within |  .01     |  |  |  |  |
|  | F(2, 78) | 8.30\*\*\* |  |  |  |  |
| Model 2 |  |  |  |  |  |  |
|  | Class type–Small | 6.54     | 1.69 | 3.86 | 78 | \<.001 |
|  | Class type–Regular+aide | 0.79     | 1.42 | 0.56 | 78 |  .58  |
|  | Teacher experience (years) | 0.32     | 0.14 | 2.31 | 78 |  .02  |
|  | R2 |  .21     |  |  |  |  |
|  | R2within |  .01     |  |  |  |  |
|  | F(1, 78) | 5.31\*   |  |  |  |  |
| Note. Estimates are from a linear regression with fixed effects for school (79 levels), fit with the fixest package ([Bergé](#ref-bergeFixestFastFeaturerich2026)[ ](#ref-bergeFixestFastFeaturerich2026)[et](#ref-bergeFixestFastFeaturerich2026)[ ](#ref-bergeFixestFastFeaturerich2026)[al.,](#ref-bergeFixestFastFeaturerich2026)[ ](#ref-bergeFixestFastFeaturerich2026)[2026](#ref-bergeFixestFastFeaturerich2026)). Standard errors are clustered by school (79 clusters). N = 5,769. R2within = variance within the fixed-effect groups explained by the predictors; F = Wald test of the change in fit from the previous model (for the first model, from a model with only the fixed effects). \* p ≤ .05. \*\* p ≤ .01. \*\*\* p ≤ .001. |  |  |  |  |  |  |

Table 20

Hierarchical Fixed-Effects Regression of Kindergarten Reading Scores

Several estimations from one fixest call, such as
`fixest::feols(readk ~ csw(stark, experiencek) | schoolidk, data = STAR)`
for the two models above, or several outcomes
(`c(readk, mathk) ~ stark`) or samples (`split = ~gender`), can be given
to `apa_parameters` directly: they are shown as a list of models named
for what differs, and only models that differ in their predictors are
compared with tests. Generalized linear models with fixed effects
([`fixest::feglm`](https://lrberge.github.io/fixest/reference/feglm.html)
and
[`fixest::fepois`](https://lrberge.github.io/fixest/reference/feglm.html))
get exponentiated coefficients (*OR* or *IRR*), and models with an
instrument part (`y ~ x | fe | endogenous ~ instruments`) are described
and tested like `ivreg` models.

### Robust and clustered standard errors

[`estimatr::lm_robust`](https://declaredesign.org/r/estimatr/reference/lm_robust.html)
fits linear models with robust standard errors:
heteroskedasticity-consistent (HC2) by default, and cluster-robust (CR2)
when `clusters` is given. CR2 standard errors, with Bell–McCaffrey
degrees of freedom for each coefficient, work well even with few
clusters ([Pustejovsky & Tipton,
2018](#ref-pustejovskySmallsampleMethodsClusterrobust2018)), which is
why they are common in analyses of cluster-randomized trials. Here the
Project STAR models are fit without fixed effects, with standard errors
clustered by school:

``` r

fit_robust_class <- estimatr::lm_robust(
  readk ~ stark,
  data = star_complete,
  clusters = schoolidk
)
fit_robust_teacher <- estimatr::lm_robust(
  readk ~ stark + experiencek,
  data = star_complete,
  clusters = schoolidk
)
apa_parameters(
  list(`Model 1` = fit_robust_class, `Model 2` = fit_robust_teacher),
  labels = labels_star
) |>
  apa_flextable(note = TRUE)
```

| Model | Variable | B | SE | β | t | df | p |
|----|----|----|----|----|----|----|----|
| Model 1 |  |  |  |  |  |  |  |
|  | Constant | 434.73     | 2.03 |  | 213.78 | 64.66 | \<.001 |
|  | Class type–Small |   5.82     | 1.85 | .08 |   3.14 | 69.09 |  .003 |
|  | Class type–Regular+aide |   0.75     | 1.55 | .01 |   0.48 | 69.49 |  .63  |
|  | R2 |    .01     |  |  |  |  |  |
|  | F(2, 78) |   5.62\*\*    |  |  |  |  |  |
| Model 2 |  |  |  |  |  |  |  |
|  | Constant | 428.97     | 2.43 |  | 176.34 | 51.72 | \<.001 |
|  | Class type–Small |   5.86     | 1.88 | .08 |   3.13 | 69.05 |  .003 |
|  | Class type–Regular+aide |   0.28     | 1.59 | .00 |   0.18 | 69.52 |  .86  |
|  | Teacher experience (years) |   0.64     | 0.18 | .12 |   3.50 | 47.07 |  .001 |
|  | R2 |    .02     |  |  |  |  |  |
|  | ΔR2 |    .01     |  |  |  |  |  |
|  | F(1, 78) |  12.25\*\*\* |  |  |  |  |  |
| Note. Standard errors are cluster-robust (CR2), clustered by school (79 clusters). t tests have Bell–McCaffrey degrees of freedom ([Pustejovsky](#ref-pustejovskySmallsampleMethodsClusterrobust2018)[ ](#ref-pustejovskySmallsampleMethodsClusterrobust2018)[&](#ref-pustejovskySmallsampleMethodsClusterrobust2018)[ ](#ref-pustejovskySmallsampleMethodsClusterrobust2018)[Tipton,](#ref-pustejovskySmallsampleMethodsClusterrobust2018)[ ](#ref-pustejovskySmallsampleMethodsClusterrobust2018)[2018](#ref-pustejovskySmallsampleMethodsClusterrobust2018)). N = 5,769. β = standardized coefficient; ΔR2 = change in R2; F = Wald test of the change in fit from the previous model (for the first model, from a model with only a constant). \* p ≤ .05. \*\* p ≤ .01. \*\*\* p ≤ .001. |  |  |  |  |  |  |  |

Table 21

Regression of Kindergarten Reading Scores on Class Type With
Cluster-Robust Standard Errors

Each coefficient has its own degrees of freedom, so they are shown in a
*df* column, and the note says how the standard errors were computed and
names the clusters. The change in *R*² is tested with a robust Wald *F*
test of the added coefficients, with the number of clusters minus 1 as
its denominator degrees of freedom. The type of standard errors is set
when fitting the model (e.g., `se_type = "HC3"`, or `se_type = "stata"`
for the CR1 standard errors of Stata), and the note follows it. Absorbed
fixed effects (`fixed_effects = ~schoolidk`) and weights are named in
the note, too.

## References

Barnard, J., & Rubin, D. B. (1999). Small-sample degrees of freedom with
multiple imputation. *Biometrika*, *86*(4), 948–955.
<https://doi.org/10.1093/biomet/86.4.948>

Bergé, L., Butts, K., & McDermott, G. (2026). *fixest: A fast and
feature-rich framework for econometric estimations in R*.
<https://doi.org/10.48550/arXiv.2601.21749>

Card, D. (1995). Using geographic variation in college proximity to
estimate the return to schooling. In L. N. Christofides, E. K. Grant, &
R. Swidinsky (Eds.), *Aspects of labour market behaviour: Essays in
honour of John Vanderkamp* (pp. 201–222). University of Toronto Press.

Davis, C. (1990). Body image and weight preoccupation: A comparison
between exercising and non-exercising women. *Appetite*, *15*(1), 13–21.
<https://doi.org/10.1016/0195-6663(90)90096-Q>

Fox, J., Kleiber, C., & Zeileis, A. (2026). *ivreg:
Instrumental-variables regression by ’2SLS’, ’2SM’, or ’2SMM’, with
diagnostics* (Version 0.6.8) \[Computer software\].
<https://doi.org/10.32614/CRAN.package.ivreg>

Goodrich, B., Gabry, J., Ali, I., & Brilleman, S. (2025). *rstanarm:
Bayesian applied regression modeling via Stan* (Version 2.32.2)
\[Computer software\]. <https://mc-stan.org/rstanarm/>

Harel, O. (2009). The estimation of R² and adjusted R² in incomplete
data sets using multiple imputation. *Journal of Applied Statistics*,
*36*(10), 1109–1118. <https://doi.org/10.1080/02664760802553000>

Hendricks, W., & Koenker, R. (1992). Hierarchical spline models for
conditional quantiles and the demand for electricity. *Journal of the
American Statistical Association*, *87*(417), 58–68.
<https://doi.org/10.1080/01621459.1992.10475175>

Koenker, R., & Bassett, G. (1978). Regression quantiles. *Econometrica*,
*46*(1), 33–50. <https://doi.org/10.2307/1913643>

Koenker, R., & Machado, J. A. F. (1999). Goodness of fit and related
inference processes for quantile regression. *Journal of the American
Statistical Association*, *94*(448), 1296–1310.
<https://doi.org/10.1080/01621459.1999.10473882>

Li, K. H., Raghunathan, T. E., & Rubin, D. B. (1991). Large-sample
significance levels from multiply imputed data using moment-based
statistics and an F reference distribution. *Journal of the American
Statistical Association*, *86*(416), 1065–1073.
<https://doi.org/10.1080/01621459.1991.10475152>

Lumley, T. (2004). Analysis of complex survey samples. *Journal of
Statistical Software*, *9*(8), 1–19.
<https://doi.org/10.18637/jss.v009.i08>

Makowski, D., Ben-Shachar, M. S., Chen, S. H. A., & Lüdecke, D. (2019).
Indices of effect existence and significance in the Bayesian framework.
*Frontiers in Psychology*, *10*, Article 2767.
<https://doi.org/10.3389/fpsyg.2019.02767>

Pustejovsky, J. E., & Tipton, E. (2018). Small-sample methods for
cluster-robust variance estimation and hypothesis testing in fixed
effects models. *Journal of Business & Economic Statistics*, *36*(4),
672–683. <https://doi.org/10.1080/07350015.2016.1247004>

Revelle, W. (2026). *psych: Procedures for psychological, psychometric,
and personality research* (Version 2.6.9) \[Computer software\].
Northwestern University. <https://CRAN.R-project.org/package=psych>

Rubin, D. B. (1987). *Multiple imputation for nonresponse in surveys*.
Wiley. <https://doi.org/10.1002/9780470316696>

Stock, J. H., & Yogo, M. (2005). Testing for weak instruments in linear
IV regression. In D. W. K. Andrews & J. H. Stock (Eds.), *Identification
and inference for econometric models: Essays in honor of Thomas
Rothenberg* (pp. 80–108). Cambridge University Press.
<https://doi.org/10.1017/CBO9780511614491.006>

van Buuren, S., & Groothuis-Oudshoorn, K. (2011). mice: Multivariate
imputation by chained equations in R. *Journal of Statistical Software*,
*45*(3), 1–67. <https://doi.org/10.18637/jss.v045.i03>

Wong, P. P., Monette, G., & Weiner, N. I. (2001). Mathematical models of
cognitive recovery. *Brain Injury*, *15*(6), 519–530.
<https://doi.org/10.1080/02699050116774>

Yohai, V. J. (1987). High breakdown-point and high efficiency robust
estimates for regression. *The Annals of Statistics*, *15*(2), 642–656.
<https://doi.org/10.1214/aos/1176350366>
