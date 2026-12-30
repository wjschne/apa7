# Statistics in Running Text

``` r

library(dplyr)
library(apa7)
library(tidyr)

apa7_defaults(font_family = my_font, line_spacing = 1.5)
```

A results section reports statistics in its tables and in its sentences.
The `apa_text` function writes a result of an apa7 table as APA-style
text, with the numbers and rounding of the table, so the two always
agree, even after the data change.

## Reporting a Result

Make a table, and keep it in a variable:

``` r

fit <- lm(mpg ~ wt + factor(cyl), data = mtcars)
tbl <- apa_parameters(fit, labels = c(wt = "Weight", cyl = "Cylinders"))
```

``` r

tbl
```

| Variable    | B     | SE   | β    | t(28) | p      |
|-------------|-------|------|------|-------|--------|
| Constant    | 33.99 | 1.89 |      | 18.01 | \<.001 |
| Weight      | −3.21 | 0.75 | −.52 | −4.25 | \<.001 |
| Cylinders–6 | −4.26 | 1.39 | −.30 | −3.07 |  .005  |
| Cylinders–8 | −6.07 | 1.65 | −.51 | −3.67 | \<.001 |

Table 1

Predictors of Gas Mileage

Then name the row to report in inline code. This sentence

``` markdown
Heavier cars had lower gas mileage, `r apa_text(tbl, "wt")`.
```

is rendered as

> Heavier cars had lower gas mileage, *B* = −3.21, 95% CI \[−4.75,
> −1.66\], *t*(28) = −4.25, *p* \< .001.

A row can be named as in the model (`"wt"` or `"factor(cyl)6"`) or as in
the table (`"Weight"`). If no row or more than one has the name, an
error lists the names to choose from.

The interval is reported even though this table does not show it. The
values are stored when the table is made, so filtering its rows,
removing columns, or editing its cells does not change the text.

## Choosing Statistics

The `statistics` argument selects what to report, in order, by the names
used in `column_formats`:

``` r

apa_text(tbl, "wt", statistics = c("Std_Coefficient", "p"))
```

    [1] "&beta; = −.52, *p* < .001"

> Weight was the strongest predictor (β = −.52, *p* \< .001).

For logistic regression, the text gives odds ratios and their intervals
when the table shows odds ratios, as it does by default:

``` r

tbl_logistic <- glm(am ~ wt, data = mtcars, family = binomial) |>
  apa_parameters(
    predictor_parameters = c("Parameter", "Exp_Coefficient", "Exp_CI", "z", "p")
  )
```

> Heavier cars were less likely to have manual transmissions,
> *OR* = 0.02, 95% CI \[4.53×10⁻⁴, 0.16\], *z* = −2.80, *p* = .005.

## Model Fit

The text of an `apa_performance` table is *R*² and the test of the whole
model, which the table itself does not show:

``` r

tbl_fit <- apa_performance(fit)
```

> Weight and cylinders explained most of the variance in gas mileage,
> *R*² = .84, *F*(3, 28) = 48.08, *p* \< .001.

For hierarchical regression, `apa_performance_comparison` gives the
change from the previous model and its test. Name the model, unless
there are only two:

``` r

tbl_steps <- apa_performance_comparison(
  list(
    Weight = lm(mpg ~ wt, data = mtcars),
    Cylinders = fit,
    Horsepower = update(fit, . ~ . + hp)
  )
)
```

> Adding cylinders improved the model, Δ*R*² = .08, *F*(2, 27) = 8.00,
> *p* = .002, but adding horsepower did not improve it significantly,
> Δ*R*² = .02, *F*(1, 27) = 3.74, *p* = .06.

With three or more models, every *F* test uses the error term of the
largest model, as in `anova`, so the tests share their error degrees of
freedom.

## Several Models in One Table

An `apa_parameters` table of several models has both the coefficients
and the changes in fit. Give the model first, and then the variable:

``` r

tbl_list <- list(
  lm(mpg ~ wt, data = mtcars),
  lm(mpg ~ wt + hp, data = mtcars)
) |>
  apa_parameters(labels = c(wt = "Weight", hp = "Horsepower"))
```

``` r

tbl_list
```

| Model   | Variable   | B            | SE   | β    | t     | df  | p      |
|---------|------------|--------------|------|------|-------|-----|--------|
| Model 1 |            |              |      |      |       |     |        |
|         | Constant   | 37.29        | 1.88 |      | 19.86 | 30  | \<.001 |
|         | Weight     | −5.34        | 0.56 | −.87 | −9.56 | 30  | \<.001 |
|         | R2         |   .75        |      |      |       |     |        |
|         | F(1, 30)   | 91.38\*\*\*  |      |      |       |     |        |
| Model 2 |            |              |      |      |       |     |        |
|         | Constant   | 37.23        | 1.60 |      | 23.28 | 29  | \<.001 |
|         | Weight     | −3.88        | 0.63 | −.63 | −6.13 | 29  | \<.001 |
|         | Horsepower | −0.03        | 0.01 | −.36 | −3.52 | 29  |  .001  |
|         | R2         |   .83        |      |      |       |     |        |
|         | ΔR2        |   .07        |      |      |       |     |        |
|         | F(1, 29)   | 12.38\*\*    |      |      |       |     |        |

Table 2

Hierarchical Regression Predicting Gas Mileage

The model alone gives its change from the model before it:

| Code | Text |
|:---|:---|
| `apa_text(tbl_list, c("Model 2", "wt"))` | *B* = −3.88, 95% CI \[−5.17, −2.58\], *t*(29) = −6.13, *p* \< .001 |
| `apa_text(tbl_list, "Model 2")` | Δ*R*² = .07, *F*(1, 29) = 12.38, *p* = .001 |
| `apa_text(tbl_list, "Model 1")` | *R*² = .75, *F*(1, 30) = 91.38, *p* \< .001 |

The first model has no model before it, so its text is *R*² and the test
against a model with only a constant.

## Mixed Models

For mixed models (from `lme4`, `glmmTMB`, or `nlme`), `apa_text` reports
the fixed effects, with the degrees of freedom of the table:

``` r

fit_mixed <- lme4::lmer(Reaction ~ Days + (Days | Subject), data = lme4::sleepstudy)
tbl_mixed <- apa_parameters(fit_mixed)
```

> Reaction times slowed with each day of sleep deprivation, *B* = 10.47,
> 95% CI \[7.21, 13.73\], *t*(17) = 6.77, *p* \< .001.

Random effects have no tests, so their text is a standard deviation or a
correlation. They are named by the cluster and the term, because the
term alone is the fixed effect. For a correlation, copy its label from
the table, or join the original names of the terms with `~`:

| Code                                                    | Text         |
|:--------------------------------------------------------|:-------------|
| `apa_text(tbl_mixed, c("Subject", "(Intercept)"))`      | *SD* = 24.74 |
| `apa_text(tbl_mixed, c("Subject", "Days"))`             | *SD* = 5.92  |
| `apa_text(tbl_mixed, c("Subject", "(Intercept)~Days"))` | *r* = .07    |
| `apa_text(tbl_mixed, "Residual")`                       | *SD* = 25.59 |

> The effect of sleep deprivation varied across people, *SD* = 5.92.

The text of `apa_performance` is the marginal *R*² (fixed effects) and
the conditional *R*² (fixed and random effects):

> The model explained most of the variance in reaction times,
> *R*²_(marginal) = .28, *R*²_(conditional) = .80.

## Bayesian Models

Models fit with `rstanarm` or `brms` have no tests or *p*-values. The
text of a coefficient is its posterior median, its credible interval,
and its probability of direction (*pd*):

``` r

fit_bayes_1 <- rstanarm::stan_glm(mpg ~ wt, data = mtcars, refresh = 0, seed = 1)
fit_bayes_2 <- rstanarm::stan_glm(mpg ~ wt + hp, data = mtcars, refresh = 0, seed = 1)
tbl_bayes <- apa_parameters(fit_bayes_2)
```

> Heavier cars had lower mileage, *Mdn* = −3.86, 95% CrI \[−5.18,
> −2.55\], *pd* = 1.000.

The text of `apa_performance` is the Bayesian *R*². The text of
`apa_performance_comparison` is a model’s difference in expected log
pointwise predictive density (ELPD) from the best model, with its
standard error:

> The model without horsepower predicted mileage less well,
> ΔELPD = −4.53, *SE* = 1.98.

## Ordinal, Multinomial, and Survival Models

These models are reported like logistic regression models. For a Cox
model, `"Exp_Coefficient"` is the hazard ratio:

``` r

d_lung <- survival::lung |>
  mutate(sex = factor(sex, labels = c("male", "female")))
tbl_cox <- survival::coxph(survival::Surv(time, status) ~ age + sex, data = d_lung) |>
  apa_parameters(
    predictor_parameters = c("Parameter", "Exp_Coefficient", "Exp_CI", "z", "p")
  )
```

> Women had a lower hazard of death than men of the same age,
> *HR* = 0.60, 95% CI \[0.43, 0.83\], *z* = −3.06, *p* = .002.

In a multinomial model, each variable has a coefficient for each outcome
category, so `row` gives the category and then the variable:

``` r

d_work <- carData::Womenlf |>
  mutate(partic = relevel(partic, ref = "not.work"))
tbl_work <- nnet::multinom(partic ~ hincome + children, data = d_work, trace = FALSE) |>
  apa_parameters(labels = c(hincome = "Husband's income"))
tbl_work
```

| Variable              | B     | SE   | OR   | z     | p      |
|-----------------------|-------|------|------|-------|--------|
| fulltime vs. not.work |       |      |      |       |        |
|  Constant             |  1.98 | 0.48 | 7.26 |  4.10 | \<.001 |
|  Husband’s income     | −0.10 | 0.03 | 0.91 | −3.46 | \<.001 |
|  Children–Present     | −2.56 | 0.36 | 0.08 | −7.06 | \<.001 |
| parttime vs. not.work |       |      |      |       |        |
|  Constant             | −1.43 | 0.59 | 0.24 | −2.42 |  .02   |
|  Husband’s income     |  0.01 | 0.02 | 1.01 |  0.29 |  .77   |
|  Children–Present     |  0.02 | 0.47 | 1.02 |  0.05 |  .96   |

Table 3

Multinomial Regression Predicting Women’s Labor-Force Participation

> Women with higher-income husbands were less likely to work full time
> than not to work, *OR* = 0.91, *z* = −3.46, *p* \< .001, but husband’s
> income was not significantly related to working part time,
> *OR* = 1.01, *z* = 0.29, *p* = .77.

In a table of several models, the model comes first (e.g.,
`c("Model 2", "fulltime", "hincome")`).

The text of `apa_performance` is a pseudo-*R*² and the likelihood ratio
test of the whole model. Robust regressions
([`MASS::rlm`](https://rdrr.io/pkg/MASS/man/rlm.html),
[`robustbase::lmrob`](https://rdrr.io/pkg/robustbase/man/lmrob.html),
and
[`robustbase::glmrob`](https://rdrr.io/pkg/robustbase/man/glmrob.html))
work in the same way, with robust Wald tests where they have them.

## Survey, Panel, and Count Models

Models from the survey, geepack, gee, plm, fixest, ivreg, estimatr, and
pscl packages are reported with the tests of their tables. For example,
survey-weighted models have design-based tests:

``` r

data(api, package = "survey")
design <- survey::svydesign(id = ~dnum, weights = ~pw, data = apiclus1, fpc = ~fpc)
fit_survey <- survey::svyglm(api00 ~ ell + meals, design = design)
tbl_survey <- apa_parameters(fit_survey)
```

> Schools with more students eligible for subsidized meals had lower
> scores, *B* = −3.15, 95% CI \[−3.80, −2.49\], *t*(12) = −10.42,
> *p* \< .001. The model explained most of the variance in scores,
> *R*² = .72, *F*(2, 12) = 86.83, *p* \< .001.

Zero-inflated and hurdle models have two parts, so `row` gives the part
and then the variable:

``` r

data(bioChemists, package = "pscl")
tbl_articles <- pscl::hurdle(art ~ fem + ment, data = bioChemists) |>
  apa_parameters(labels = c(fem = "Gender", ment = "Mentor's articles"))
tbl_articles
```

| Variable           | B     | SE   | IRR  | z     | p      |
|--------------------|-------|------|------|-------|--------|
| Count model        |       |      |      |       |        |
|  Constant          |  0.63 | 0.05 | 1.88 | 12.63 | \<.001 |
|  Gender–Women      | −0.20 | 0.06 | 0.82 | −3.13 |  .002  |
|  Mentor’s articles |  0.02 | 0.00 | 1.02 |  8.12 | \<.001 |
| Zero hurdle model  |       |      |      |       |        |
|  Constant          |  0.35 | 0.13 |      |  2.64 |  .008  |
|  Gender–Women      | −0.19 | 0.15 |      | −1.31 |  .19   |
|  Mentor’s articles |  0.08 | 0.01 |      |  6.42 | \<.001 |

Table 4

Hurdle Model of Articles Published by Doctoral Students

> Students whose mentors published more were more likely to publish at
> all, *B* = 0.08, 95% CI \[0.06, 0.10\], *z* = 6.42, *p* \< .001, and
> those who published had more articles, *IRR* = 1.02, *z* = 8.12,
> *p* \< .001.

For an instrumental-variable model, the text of `apa_performance` is a
test of the instruments:

``` r

tbl_instruments <- ivreg::ivreg(mpg ~ wt | disp, data = mtcars) |>
  apa_performance()
```

    Registered S3 method overwritten by 'car':
      method           from
      na.action.merMod lme4

> Displacement was a strong instrument for weight, *F*(1, 30) = 111.85,
> *p* \< .001.

## Pooled and Additive Models

Regressions of multiply imputed data (from `mice`) are reported from
their pooled estimates, with the pooled degrees of freedom:

``` r

imputed <- mice::mice(mice::nhanes2, m = 20, seed = 1, printFlag = FALSE)
fits_pooled <- list(
  `Body mass` = with(imputed, lm(chl ~ bmi)),
  `Age` = with(imputed, lm(chl ~ bmi + age))
)
tbl_pooled <- apa_parameters(fits_pooled)
```

> Cholesterol was higher in people with a higher body mass index,
> *B* = 6.10, 95% CI \[0.96, 11.23\], *t*(10.12) = 2.64, *p* = .02.
> Adding age improved the model, Δ*R*² = .40, *F*(2, 14.89) = 4.88,
> *p* = .02.

The smooth terms of additive models (from `mgcv`) have effective degrees
of freedom and a test, but no coefficient:

``` r

tbl_smooth <- mgcv::gam(mpg ~ s(wt) + hp, data = mtcars) |>
  apa_parameters()
```

> Gas mileage was related to weight after adjusting for horsepower,
> *edf* = 2.26, *F* = 21.20, *p* \< .001.

## Correlations

For `apa_cor`, `row` names two variables, in either order:

``` r

tbl_cor <- apa_cor(mtcars[, c("mpg", "wt", "hp")])
```

> Gas mileage was negatively correlated with weight, *r*(30) = −.87,
> *p* \< .001, 95% CI \[−.93, −.74\].

## Other Tables

Each kind of table has its own default statistics. A table with one
result does not need a row.

``` r

d <- mutate(mtcars, cyl = factor(cyl))
tbl_anova <- apa_anova(lm(mpg ~ cyl * am, data = d))
tbl_t <- apa_htest(d, mpg ~ am)
tbl_r <- apa_htest(d, mpg ~ wt, test = "cor")
tbl_pairs <- apa_pairwise(d, mpg + wt ~ cyl)
```

| Code | Text |
|:---|:---|
| `apa_text(tbl_anova, "cyl")` | *F*(2, 26) = 44.85, *p* \< .001, *η*²_(p) = .78 |
| `apa_text(tbl_t)` | *t*(18.33) = −3.77, *p* = .001, Cohen’s *d* = −1.41, 95% CI \[−2.26, −0.53\] |
| `apa_text(tbl_r)` | *r*(30) = −.87, *p* \< .001, 95% CI \[−.93, −.74\] |
| `apa_text(tbl_pairs, c("mpg", "4 - 6"))` | difference = 6.92, 95% CI \[3.75, 10.09\], *t*(12.96) = 4.72, *p* \< .001, Cohen’s *d* = 2.07, 95% CI \[0.88, 3.21\] |

In the last table, each outcome has a heading with the same comparisons
below it, so `row` gives the heading and then the comparison.

In an `apa_htest` table that combines different kinds of tests, a
variable with more than one test needs the name of the test first:

``` r

tbl_tests <- apa_htest(d, list(t = mpg ~ am, cor = mpg ~ wt, kruskal = hp ~ cyl))
```

| Code | Text |
|:---|:---|
| `apa_text(tbl_tests, c("t", "mpg"))` | *t*(18.33) = −3.77, *p* = .001, Cohen’s *d* = −1.41, 95% CI \[−2.26, −0.53\] |
| `apa_text(tbl_tests, c("cor", "mpg"))` | *r*(30) = −.87, *p* \< .001, 95% CI \[−.93, −.74\] |
| `apa_text(tbl_tests, "hp")` | *χ*²(2) = 25.22, *p* \< .001, *ε*²_(R) = .81, 95% CI \[.76, .88\] |

`apa_text` also reads the tables of `apa_means`, `apa_contrasts`,
`apa_slopes`, `apa_chisq`, and `apa_agreement`, and of Firth logistic
regressions (logistf), robust mixed models (robustlmm), and models
weighted with WeightIt. Tables of other models (e.g., structural
equation models) are not supported and give an error.
