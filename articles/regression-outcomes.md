# Logistic, Count, and Survival Regression Tables

``` r

library(dplyr)
library(parameters)
library(performance)
library(apa7)
library(survival)
apa7_defaults(font_family = "Open Sans", line_spacing = 1.5)
```

This article has examples of regression tables for outcomes that are
categories, counts, proportions, times to an event, or censored scores.
[Linear Regression
Tables](https://wjschne.github.io/apa7/articles/regression.md) explains
how `apa_parameters` works, how to compare models and label variables,
and how [table
notes](https://wjschne.github.io/apa7/articles/regression.html#table-notes)
are made. For additive, robust, quantile, Bayesian, and survey-weighted
models, multiple imputation, instrumental variables, and fixed effects,
see [Robust, Bayesian, and Other Regression
Tables](https://wjschne.github.io/apa7/articles/regression-other.md).

## Binary Logistic Regression

`apa_parameters` also accepts `glm` objects. The table reports
coefficients on the link scale (*B*), their standard errors, the
exponentiated coefficient, and the test statistic. For logistic
regression, the exponentiated coefficient is the odds ratio (*OR*), and
the test statistic is *z*.

The `Cowles` data set in the carData package ([Cowles & Davis,
1987](#ref-cowlesSubjectMatterPsychology1987)) has the neuroticism and
extraversion scores of 1,421 introductory psychology students and
whether they volunteered to take part in psychological research. Here,
the odds of volunteering depend on extraversion, neuroticism, and sex:

``` r

d_volunteer <- carData::Cowles |>
  transmute(
    Volunteered = factor(volunteer, levels = c("no", "yes"), labels = c("No", "Yes")),
    Extraversion = extraversion,
    Neuroticism = neuroticism,
    Sex = factor(sex, levels = c("female", "male"), labels = c("Female", "Male"))
  )

glm1 <- glm(
  Volunteered ~ Extraversion + Neuroticism + Sex,
  data = d_volunteer,
  family = binomial
)
apa_parameters(glm1)
```

| Variable     | B     | SE   | OR   | z     | p      |
|--------------|-------|------|------|-------|--------|
| Constant     | −1.12 | 0.25 | 0.33 | −4.48 | \<.001 |
| Extraversion |  0.07 | 0.01 | 1.07 |  4.65 | \<.001 |
| Neuroticism  |  0.01 | 0.01 | 1.01 |  0.56 |  .58   |
| Sex–Male     | −0.24 | 0.11 | 0.79 | −2.12 |  .03   |

Table 1

Logistic Regression of Volunteering on Personality and Sex

Exponentiated coefficients are added whenever the link function is logit
or log. They are labeled *OR* for logit links, *IRR* (incidence rate
ratio) for log links in count models, and *RR* (risk ratio) for log
links in binomial models. Set `exponentiate = FALSE` to leave them out,
or `exponentiate = TRUE` to add them for other links such as probit.

``` r

apa_parameters(glm1, exponentiate = FALSE)
```

| Variable     | B     | SE   | z     | p      |
|--------------|-------|------|-------|--------|
| Constant     | −1.12 | 0.25 | −4.48 | \<.001 |
| Extraversion |  0.07 | 0.01 |  4.65 | \<.001 |
| Neuroticism  |  0.01 | 0.01 |  0.56 |  .58   |
| Sex–Male     | −0.24 | 0.11 | −2.12 |  .03   |

Table 2

Logistic Regression Coefficients on the Log-Odds Scale

To choose and order the columns, use `predictor_parameters`. Columns
that the model does not report (for example, *t* for a model tested with
*z*) are dropped silently.

``` r

apa_parameters(
  glm1,
  predictor_parameters = c("Parameter", "Exp_Coefficient", "z", "p")
)
```

| Variable     | OR   | z     | p      |
|--------------|------|-------|--------|
| Constant     | 0.33 | −4.48 | \<.001 |
| Extraversion | 1.07 |  4.65 | \<.001 |
| Neuroticism  | 1.01 |  0.56 |  .58   |
| Sex–Male     | 0.79 | −2.12 |  .03   |

Table 3

Logistic Regression With Selected Columns

As with `lm`, `starred` and `bolded` mark significant coefficients.

``` r

apa_parameters(glm1, starred = "Coefficient", bolded = "p")
```

| Variable     | B           | SE   | OR   | z     | p      |
|--------------|-------------|------|------|-------|--------|
| Constant     | −1.12\*\*\* | 0.25 | 0.33 | −4.48 | \<.001 |
| Extraversion |  0.07\*\*\* | 0.01 | 1.07 |  4.65 | \<.001 |
| Neuroticism  |  0.01       | 0.01 | 1.01 |  0.56 |  .58   |
| Sex–Male     | −0.24\*     | 0.11 | 0.79 | −2.12 |  .03   |

Table 4

Logistic Regression With Significance Stars and Bold *p*-Values

### Comparing logistic regression models

A list of `glm` models is displayed with a pseudo-*R*² (Tjur’s for
logistic regression, as chosen by
[`performance::r2`](https://easystats.github.io/performance/reference/r2.html))
and a likelihood ratio test of the change, because the binomial family
has a fixed dispersion parameter.

``` r

glm0 <- glm(Volunteered ~ Extraversion, data = d_volunteer, family = binomial)
apa_parameters(list(glm0, glm1))
```

| Model   | Variable     | B              | SE   | OR   | z     | p      |
|---------|--------------|----------------|------|------|-------|--------|
| Model 1 |              |                |      |      |       |        |
|         | Constant     |    −1.14       | 0.19 | 0.32 | −6.15 | \<.001 |
|         | Extraversion |     0.07       | 0.01 | 1.07 |  4.64 | \<.001 |
|         | R2Tjur       |      .02       |      |      |       |        |
|         | χ2(1)        |    22.02\*\*\* |      |      |       |        |
|         | AIC          | 1,915.48       |      |      |       |        |
| Model 2 |              |                |      |      |       |        |
|         | Constant     |    −1.12       | 0.25 | 0.33 | −4.48 | \<.001 |
|         | Extraversion |     0.07       | 0.01 | 1.07 |  4.65 | \<.001 |
|         | Neuroticism  |     0.01       | 0.01 | 1.01 |  0.56 |  .58   |
|         | Sex–Male     |    −0.24       | 0.11 | 0.79 | −2.12 |  .03   |
|         | R2Tjur       |      .02       |      |      |       |        |
|         | χ2(2)        |     5.42       |      |      |       |        |
|         | AIC          | 1,914.06       |      |      |       |        |

Table 5

Two Logistic Regression Models of Volunteering

The model comparison can also be displayed separately with
`apa_performance_comparison`.

``` r

apa_performance_comparison(list(glm0, glm1))
```

| Model   | R2Tjur | ΔR2Tjur | χ2   | df  | p   |
|---------|--------|---------|------|-----|-----|
| Model 1 | .02    | .02     |      |     |     |
| Model 2 | .02    | .00     | 5.42 | 2   | .07 |

Table 6

Comparison of Two Logistic Regression Models of Volunteering

### Rare outcomes and separation

When an outcome is rare, or a predictor separates the outcomes
perfectly, `glm` can give huge coefficients with meaningless standard
errors. The `sex2` data set in the logistf package has 239 college
women, 130 of whom had a urinary tract infection. All 7 women who used a
diaphragm had an infection, so the ordinary odds ratio for diaphragm use
is infinite. Firth’s penalized likelihood ([Firth,
1993](#ref-firthBiasReductionMaximum1993); [Heinze & Schemper,
2002](#ref-heinzeSolutionProblemSeparation2002)), in
[`logistf::logistf`](https://rdrr.io/pkg/logistf/man/logistf.html),
gives finite estimates:

``` r

data("sex2", package = "logistf")
uti_labels <- c(age = "Age 24 or older", oc = "Oral contraceptive", dia = "Diaphragm")
firth1 <- logistf::logistf(case ~ age + oc, data = sex2)
firth2 <- logistf::logistf(case ~ age + oc + dia, data = sex2)
apa_parameters(firth2, labels = uti_labels) |>
  apa_flextable(note = TRUE)
```

| Variable | B | SE | OR | 95% CI for OR | χ2 | p |
|----|----|----|----|----|----|----|
| Constant |  0.32 | 0.23 |  1.37 | \[0.88, 2.17      \] | 1.90 | .17  |
| Age 24 or older | −0.93 | 0.37 |  0.40 | \[0.18, 0.81      \] | 6.42 | .01  |
| Oral contraceptive | −0.08 | 0.28 |  0.92 | \[0.53, 1.59      \] | 0.08 | .77  |
| Diaphragm |  2.77 | 1.47 | 16.03 | \[1.84, 2.12×103\] | 7.23 | .007 |
| Note. Estimates are from a logistic regression fit with Firth’s penalized likelihood ([Firth,](#ref-firthBiasReductionMaximum1993)[ ](#ref-firthBiasReductionMaximum1993)[1993](#ref-firthBiasReductionMaximum1993); [Heinze](#ref-heinzeSolutionProblemSeparation2002)[ ](#ref-heinzeSolutionProblemSeparation2002)[&](#ref-heinzeSolutionProblemSeparation2002)[ ](#ref-heinzeSolutionProblemSeparation2002)[Schemper,](#ref-heinzeSolutionProblemSeparation2002)[ ](#ref-heinzeSolutionProblemSeparation2002)[2002](#ref-heinzeSolutionProblemSeparation2002)). Tests of coefficients are penalized likelihood ratio tests with 1 degree of freedom, and confidence intervals are from the profile penalized likelihood; neither is based on the standard errors. N = 239. OR = odds ratio; CI = confidence interval. |  |  |  |  |  |  |

Table 7

Firth Logistic Regression of Urinary Tract Infection on Age and
Contraceptive Use

The confidence interval of the odds ratio is shown by default, because
the odds ratio alone can mislead: here, the interval for diaphragm use
runs from about 2 to over 2,000. The tests are penalized likelihood
ratio tests, so *p* cannot be worked out from *B* and *SE*, as the note
says. A list of models tests the added terms in the same way:

``` r

apa_parameters(list(firth1, firth2), labels = uti_labels) |>
  apa_flextable(note = TRUE)
```

| Model | Variable | B | SE | OR | 95% CI for OR | χ2 | p |
|----|----|----|----|----|----|----|----|
| Model 1 |  |  |  |  |  |  |  |
|  | Constant |  0.39   | 0.23 |  1.47 | \[0.94, 2.32      \] | 2.90 | .09  |
|  | Age 24 or older | −0.83   | 0.36 |  0.44 | \[0.21, 0.88      \] | 5.46 | .02  |
|  | Oral contraceptive | −0.12   | 0.27 |  0.89 | \[0.52, 1.52      \] | 0.19 | .66  |
|  | R2Tjur |   .02   |  |  |  |  |  |
|  | χ2(2) |  5.70   |  |  |  |  |  |
| Model 2 |  |  |  |  |  |  |  |
|  | Constant |  0.32   | 0.23 |  1.37 | \[0.88, 2.17      \] | 1.90 | .17  |
|  | Age 24 or older | −0.93   | 0.37 |  0.40 | \[0.18, 0.81      \] | 6.42 | .01  |
|  | Oral contraceptive | −0.08   | 0.28 |  0.92 | \[0.53, 1.59      \] | 0.08 | .77  |
|  | Diaphragm |  2.77   | 1.47 | 16.03 | \[1.84, 2.12×103\] | 7.23 | .007 |
|  | R2Tjur |   .05   |  |  |  |  |  |
|  | χ2(1) |  7.23\*\* |  |  |  |  |  |
| Note. Estimates are from a logistic regression fit with Firth’s penalized likelihood ([Firth,](#ref-firthBiasReductionMaximum1993)[ ](#ref-firthBiasReductionMaximum1993)[1993](#ref-firthBiasReductionMaximum1993); [Heinze](#ref-heinzeSolutionProblemSeparation2002)[ ](#ref-heinzeSolutionProblemSeparation2002)[&](#ref-heinzeSolutionProblemSeparation2002)[ ](#ref-heinzeSolutionProblemSeparation2002)[Schemper,](#ref-heinzeSolutionProblemSeparation2002)[ ](#ref-heinzeSolutionProblemSeparation2002)[2002](#ref-heinzeSolutionProblemSeparation2002)). Tests of coefficients are penalized likelihood ratio tests with 1 degree of freedom, and confidence intervals are from the profile penalized likelihood; neither is based on the standard errors. N = 239. OR = odds ratio; CI = confidence interval; R2Tjur = Tjur’s coefficient of discrimination ([Tjur,](#ref-tjurCoefficientsDeterminationLogistic2009)[ ](#ref-tjurCoefficientsDeterminationLogistic2009)[2009](#ref-tjurCoefficientsDeterminationLogistic2009)); χ2 = penalized likelihood ratio test of the change in fit from the previous model (for the first model, from a model with only a constant). \* p ≤ .05. \*\* p ≤ .01. \*\*\* p ≤ .001. |  |  |  |  |  |  |  |

Table 8

Two Firth Logistic Regressions of Urinary Tract Infection

## Multinomial Logistic Regression

When the outcome has more than two unordered categories, multinomial
logistic regression
([`nnet::multinom`](https://rdrr.io/pkg/nnet/man/multinom.html))
compares each category with a reference category, which is the first
level of the outcome. The `BEPS` data set in the carData package ([Fox &
Andersen, 2006](#ref-foxEffectDisplaysMultinomial2006)) has the votes of
1,525 people in the British Election Panel Study of 1997–2001
(Conservative, Labour, or Liberal Democrat), their attitudes toward
European integration (from 1 to 11, with higher scores for more
Eurosceptic attitudes), and their knowledge of the parties’ positions on
European integration (from 0 to 3). Here, Conservative is the reference
category:

``` r

d_vote <- carData::BEPS |>
  transmute(
    Vote = vote,
    Euroscepticism = Europe,
    Knowledge = political.knowledge
  )

multinom1 <- nnet::multinom(
  Vote ~ Euroscepticism + Knowledge,
  data = d_vote,
  trace = FALSE
)

apa_parameters(multinom1) |>
  apa_flextable(note = TRUE)
```

| Variable | B | SE | OR | z | p |
|----|----|----|----|----|----|
| Labour vs. Conservative |  |  |  |  |  |
|  Constant |  3.80 | 0.24 | 44.75 |  15.82 | \<.001 |
|  Euroscepticism | −0.35 | 0.02 |  0.71 | −14.84 | \<.001 |
|  Knowledge | −0.53 | 0.07 |  0.59 |  −8.13 | \<.001 |
| Liberal Democrat vs. Conservative |  |  |  |  |  |
|  Constant |  2.24 | 0.26 |  9.39 |   8.49 | \<.001 |
|  Euroscepticism | −0.29 | 0.03 |  0.75 | −11.13 | \<.001 |
|  Knowledge | −0.23 | 0.07 |  0.79 |  −3.12 |  .002 |
| Note. Coefficients compare each category of Vote with the reference category (Conservative). N = 1,525. OR = odds ratio (relative to the reference category). |  |  |  |  |  |

Table 9

Multinomial Logistic Regression of Vote on Euroscepticism and Political
Knowledge

Each comparison gets a heading row with its coefficients indented below
it, and the exponentiated coefficients are odds ratios relative to the
reference category. More Eurosceptic voters had lower odds of voting
Labour or Liberal Democrat rather than Conservative, and so did voters
who knew more about the parties’ positions on Europe. To compare the
categories with another reference, reorder the levels of the outcome
(e.g., with `relevel`) before fitting the model. With
`category_headings = FALSE`, each row is labeled with its category
instead (e.g., “Labour: Constant”).

Lists of multinomial models are compared with McFadden’s pseudo-*R*² and
likelihood ratio tests:

``` r

multinom0 <- nnet::multinom(Vote ~ Euroscepticism, data = d_vote, trace = FALSE)
apa_performance_comparison(list(multinom0, multinom1))
```

| Model   | R2McFadden | ΔR2McFadden | χ2    | df  | p      |
|---------|------------|-------------|-------|-----|--------|
| Model 1 | .08        | .08         |       |     |        |
| Model 2 | .10        | .02         | 75.16 | 2   | \<.001 |

Table 10

Comparison of Multinomial Models of Vote

## Count Regression

For Poisson and negative binomial regression, the exponentiated
coefficients are incidence rate ratios (*IRR*). The `quine` data set in
the MASS package ([Venables & Ripley,
2002](#ref-ripleyModernApplied2002)) has the number of days that 146
children in New South Wales, Australia, were absent from school in a
year. Here, absences depend on the child’s sex and on whether the child
was classified as an average or a slow learner:

``` r

d_absences <- MASS::quine |>
  transmute(
    Absences = Days,
    Sex = factor(Sex, levels = c("F", "M"), labels = c("Female", "Male")),
    Learner = factor(Lrn, levels = c("AL", "SL"), labels = c("Average", "Slow"))
  )

glm_pois <- glm(Absences ~ Sex + Learner, data = d_absences, family = poisson)
apa_parameters(glm_pois)
```

| Variable     | B    | SE   | IRR   | z     | p      |
|--------------|------|------|-------|-------|--------|
| Constant     | 2.66 | 0.04 | 14.33 | 73.75 | \<.001 |
| Sex–Male     | 0.18 | 0.04 |  1.20 |  4.43 | \<.001 |
| Learner–Slow | 0.12 | 0.04 |  1.12 |  2.84 |  .005  |

Table 11

Poisson Regression of School Absences on Sex and Learner Status

Quasi-families and other families with an estimated dispersion parameter
are tested with *t* instead of *z*, and the degrees of freedom are shown
in the column header. Nested models are compared with *F* tests instead
of likelihood ratio tests. The absences vary much more than a Poisson
model expects, so the quasi-Poisson standard errors are about four times
as large, and neither predictor is significant.

``` r

glm_qpois <- glm(Absences ~ Sex + Learner, data = d_absences, family = quasipoisson)
apa_parameters(glm_qpois)
```

| Variable     | B    | SE   | IRR   | t(143) | p      |
|--------------|------|------|-------|--------|--------|
| Constant     | 2.66 | 0.14 | 14.33 | 18.50  | \<.001 |
| Sex–Male     | 0.18 | 0.16 |  1.20 |  1.11  |  .27   |
| Learner–Slow | 0.12 | 0.17 |  1.12 |  0.71  |  .48   |

Table 12

Quasi-Poisson Regression of School Absences on Sex and Learner Status

### Zero-inflated and hurdle models

Counts often have more zeros than a Poisson or negative binomial model
expects. A zero-inflated model
([`pscl::zeroinfl`](https://rdrr.io/pkg/pscl/man/zeroinfl.html)) adds a
logistic model of *excess* zeros, which come from cases that could only
be zero (e.g., people who would not have an affair under any
circumstances). A hurdle model
([`pscl::hurdle`](https://rdrr.io/pkg/pscl/man/hurdle.html)) instead has
a logistic model of whether the count is zero or positive, and a
zero-truncated count model of the positive counts. Either way,
`apa_parameters` puts each part under its own heading. Only the count
model’s coefficients are exponentiated (*IRR*), because the zero model’s
coefficients are log odds. The `Affairs` data set in the AER package,
from a magazine survey analyzed by Fair
([1978](#ref-fairTheoryExtramaritalAffairs1978)), has the number of
extramarital affairs that 601 married people reported having in the past
year. The counts were coded from response categories (0, 1, 2, and 3
times; 7 for 4 to 10 times; and 12 for monthly or more often), and 75%
of them are zeros. Here, the number of affairs depends on how happy
people rated their marriages (from 1, very unhappy, to 5, very happy)
and how religious they were (from 1, anti-religious, to 5, very
religious), and so does the probability of an excess zero:

``` r

data("Affairs", package = "AER")
d_affairs <- Affairs |>
  transmute(
    Affairs = affairs,
    Happiness = rating,
    Religiousness = religiousness
  )

zinb <- pscl::zeroinfl(
  Affairs ~ Happiness + Religiousness | Happiness + Religiousness,
  data = d_affairs,
  dist = "negbin"
)

apa_parameters(zinb) |>
  apa_flextable(note = TRUE)
```

| Variable | B | SE | IRR | z | p |
|----|----|----|----|----|----|
| Count model |  |  |  |  |  |
|  Constant |  2.59 | 0.33 | 13.35 |  7.86 | \<.001 |
|  Happiness | −0.18 | 0.07 |  0.84 | −2.67 |  .007 |
|  Religiousness | −0.13 | 0.07 |  0.87 | −1.88 |  .06  |
| Zero-inflation model |  |  |  |  |  |
|  Constant | −1.78 | 0.48 |  | −3.75 | \<.001 |
|  Happiness |  0.50 | 0.09 |  |  5.36 | \<.001 |
|  Religiousness |  0.25 | 0.09 |  |  2.74 |  .006 |
| Note. The count model is negative binomial with dispersion parameter θ = 1.34, and its coefficients are on the log scale. Zero-inflation coefficients are log odds of an excess zero (a zero not produced by the count model). N = 601. IRR = incidence rate ratio. |  |  |  |  |  |

Table 13

Zero-Inflated Negative Binomial Regression of Extramarital Affairs

People who were happier in their marriages or more religious were more
likely to be among those who would not have an affair at all, and
happier people who did have affairs had fewer of them. The note names
the count distribution, gives the negative binomial dispersion parameter
(*θ*), and explains the zero model. For a hurdle model, the zero model’s
heading is “Zero hurdle model”, and its coefficients are the log odds of
a count greater than zero:

``` r

pscl::hurdle(
  Affairs ~ Happiness + Religiousness | Happiness + Religiousness,
  data = d_affairs,
  dist = "negbin"
) |>
  apa_parameters() |>
  apa_note()
```

    [1] "The count model is zero-truncated negative binomial with dispersion parameter *θ* = 1.35, and its coefficients are on the log scale. Zero hurdle coefficients are log odds of a count greater than zero. *N* = 601. *IRR* = incidence rate ratio."

`apa_performance_comparison` compares nested zero-inflated or hurdle
models with likelihood ratio tests.

For nested counts, or counts with many zeros, negative binomial and
zero-inflated mixed models fit with glmmTMB are described in the
[multilevel
article](https://wjschne.github.io/apa7/articles/multilevel.html#count-outcomes-with-glmmtmb).

## Beta Regression

Proportions and rates, such as the proportion of items answered
correctly, are bounded by 0 and 1, and their variability usually depends
on their mean (scores near a bound vary less). Beta regression
([`betareg::betareg`](https://rdrr.io/pkg/betareg/man/betareg.html))
models such outcomes with two parts: a mean model, with a logit link by
default, and a precision model (*φ*), where higher precision means less
variability around the mean ([Cribari-Neto & Zeileis,
2010](#ref-cribari-netoBetaRegression2010); [Smithson & Verkuilen,
2006](#ref-smithsonBetterLemonSqueezer2006)). The precision can be
constant or have predictors of its own, written after a `|` in the
formula. The `ReadingSkills` data set in the betareg package, analyzed
by Smithson and Verkuilen
([2006](#ref-smithsonBetterLemonSqueezer2006)), has the reading accuracy
of 44 children, 19 of them with dyslexia, and their nonverbal IQ
(standardized, so 0 is the sample mean). Here, the mean accuracy depends
on dyslexia, IQ, and their interaction, and the precision depends on
dyslexia and IQ:

``` r

data("ReadingSkills", package = "betareg")
d_reading <- ReadingSkills |>
  transmute(
    Accuracy = accuracy,
    Dyslexia = factor(dyslexia, levels = c("no", "yes"), labels = c("No", "Yes")),
    IQ = iq
  )

fit_beta <- betareg::betareg(
  Accuracy ~ Dyslexia * IQ | Dyslexia + IQ,
  data = d_reading
)

apa_parameters(fit_beta) |>
  apa_flextable(note = TRUE)
```

| Variable | B | SE | OR | z | p |
|----|----|----|----|----|----|
| Mean model |  |  |  |  |  |
|  Constant |  1.86 | 0.28 | 6.46 |  6.61 | \<.001 |
|  Dyslexia–Yes | −1.48 | 0.29 | 0.23 | −5.20 | \<.001 |
|  IQ |  1.07 | 0.26 | 2.91 |  4.09 | \<.001 |
|  Dyslexia–Yes × IQ | −1.16 | 0.27 | 0.31 | −4.38 | \<.001 |
| Precision model |  |  |  |  |  |
|  Constant |  1.56 | 0.32 |  |  4.88 | \<.001 |
|  Dyslexia–Yes |  3.49 | 0.52 |  |  6.66 | \<.001 |
|  IQ |  1.23 | 0.27 |  |  4.60 | \<.001 |
| Note. Estimates are from a beta regression ([Ferrari](#ref-ferrariBetaRegressionModelling2004)[ ](#ref-ferrariBetaRegressionModelling2004)[&](#ref-ferrariBetaRegressionModelling2004)[ ](#ref-ferrariBetaRegressionModelling2004)[Cribari-Neto,](#ref-ferrariBetaRegressionModelling2004)[ ](#ref-ferrariBetaRegressionModelling2004)[2004](#ref-ferrariBetaRegressionModelling2004); [Smithson](#ref-smithsonBetterLemonSqueezer2006)[ ](#ref-smithsonBetterLemonSqueezer2006)[&](#ref-smithsonBetterLemonSqueezer2006)[ ](#ref-smithsonBetterLemonSqueezer2006)[Verkuilen,](#ref-smithsonBetterLemonSqueezer2006)[ ](#ref-smithsonBetterLemonSqueezer2006)[2006](#ref-smithsonBetterLemonSqueezer2006)) with a logit link for the mean. N = 44. Mean coefficients are log odds of the mean proportion. Higher precision (φ) means less variability around the mean. Precision coefficients are on the log scale. OR = odds ratio of the mean proportion. |  |  |  |  |  |

Table 14

Beta Regression of Reading Accuracy on Dyslexia and IQ

The mean model’s coefficients are log odds of the mean proportion, and
the exponentiated coefficients are odds ratios (*OR*). Children with
dyslexia read less accurately, and IQ was related to accuracy only among
children without dyslexia: the odds ratio of IQ for children with
dyslexia, the product of the odds ratios of IQ and of the interaction,
is about 0.91, so IQ made almost no difference for them. The precision
model’s coefficients are on the log scale. Accuracy varied less among
children with dyslexia and among children with higher IQs. A model
without a precision part (`Accuracy ~ Dyslexia * IQ`) has a constant
precision, shown as a single *φ* row without a test. Beta regressions
fit with glmmTMB (`family = glmmTMB::beta_family()`), including mixed
models, work as well; there, the precision model is called the
dispersion model.

`apa_performance` gives the pseudo-*R*² of Ferrari and Cribari-Neto
([2004](#ref-ferrariBetaRegressionModelling2004)) and *AIC*, and nested
models are compared with likelihood ratio tests. Here, the precision
model improves on a constant precision:

``` r

fit_beta0 <- betareg::betareg(Accuracy ~ Dyslexia * IQ, data = d_reading)
apa_performance_comparison(list(
  `Constant precision` = fit_beta0,
  `Modeled precision` = fit_beta
))
```

| Model              | R2pseudo | ΔR2pseudo | χ2    | df  | p      |
|--------------------|----------|-----------|-------|-----|--------|
| Constant precision | .61      |  .61      |       |     |        |
| Modeled precision  | .58      | −.03      | 29.10 | 2   | \<.001 |

Table 15

Comparison of Beta Regressions of Reading Accuracy With Constant and
Modeled Precision

The pseudo-*R*² describes only the mean model, so it can go down, as it
does here, when the precision model improves the fit.

The outcome must be strictly between 0 and 1. In `ReadingSkills`,
perfect scores were recorded as .99. A common alternative for outcomes
with exact 0s or 1s is the transformation of Smithson and Verkuilen
([2006](#ref-smithsonBetterLemonSqueezer2006)), (*y*(*n* − 1) + .5) /
*n*, where *n* is the sample size.

## Survival Analysis

Survival analysis models how long it takes for an event to happen. Cox
proportional hazards models
([`survival::coxph`](https://rdrr.io/pkg/survival/man/coxph.html))
relate predictors to the hazard of the event: the rate at which it
happens among the cases that have not had it yet. Cases that never have
the event during the study are *censored*: their times count only up to
the end of follow-up. The `Rossi` data set in the carData package
([Rossi et al., 1980](#ref-rossiMoneyWorkCrime1980)) follows 432 men for
a year after their release from Maryland state prisons and records the
week of their first arrest, if any. Half of the men received financial
aid after their release. Here, the time to arrest depends on financial
aid, age at release, and the number of prior convictions:

``` r

d_rearrest <- carData::Rossi |>
  transmute(
    Week = week,
    Arrested = arrest,
    `Financial Aid` = factor(fin, levels = c("no", "yes"), labels = c("No", "Yes")),
    Age = age,
    `Prior Convictions` = prio
  )

fit_cox <- coxph(
  Surv(Week, Arrested) ~ `Financial Aid` + Age + `Prior Convictions`,
  data = d_rearrest
)

apa_parameters(fit_cox) |>
  apa_flextable(note = TRUE)
```

| Variable | B | SE | HR | z | p |
|----|----|----|----|----|----|
| Financial Aid–Yes | −0.35 | 0.19 | 0.71 | −1.82 |  .07  |
| Age | −0.07 | 0.02 | 0.94 | −3.22 |  .001 |
| Prior Convictions |  0.10 | 0.03 | 1.10 |  3.56 | \<.001 |
| Note. Estimates are from a Cox proportional hazards model ([Cox,](#ref-coxRegressionModelsLifetables1972)[ ](#ref-coxRegressionModelsLifetables1972)[1972](#ref-coxRegressionModelsLifetables1972)). N = 432, with 114 events. HR = hazard ratio. |  |  |  |  |  |

Table 16

Cox Regression of Time to Rearrest

The coefficients are log hazard ratios, and the exponentiated
coefficients are hazard ratios (*HR*). A hazard ratio below 1 means that
the event happens more slowly: each year of age multiplied the hazard of
arrest by about 0.94 (6% lower), and each prior conviction multiplied it
by about 1.10 (10% higher). Men who received financial aid had a 29%
lower hazard of arrest, a difference that is not quite significant. The
note gives the number of cases and of events (arrests), which matters
more than the number of cases for the precision of the estimates. Cox
models have no constant.

`apa_performance` gives Nagelkerke’s pseudo-*R*², the concordance index
(*C*, the proportion of pairs of men in which the one with the higher
predicted hazard was arrested sooner), and *AIC*:

``` r

apa_performance(fit_cox)
```

| R2Nagelkerke | C   | AIC      |
|--------------|-----|----------|
| .07          | .63 | 1,327.71 |

Table 17

Fit of the Cox Regression of Time to Rearrest

Nested Cox models are compared with likelihood ratio tests:

``` r

fit_cox0 <- coxph(Surv(Week, Arrested) ~ `Financial Aid`, data = d_rearrest)
apa_performance_comparison(list(fit_cox0, fit_cox))
```

| Model   | R2Nagelkerke | ΔR2Nagelkerke | χ2    | df  | p      |
|---------|--------------|---------------|-------|-----|--------|
| Model 1 | .01          | .01           |       |     |        |
| Model 2 | .07          | .06           | 25.21 | 2   | \<.001 |

Table 18

Comparison of Cox Regressions of Time to Rearrest

### Parametric survival models

Cox models leave the shape of the hazard over time unspecified.
Parametric survival models
([`survival::survreg`](https://rdrr.io/pkg/survival/man/survreg.html))
assume a distribution of survival times instead, such as the Weibull
distribution (the default), the exponential, the log-normal, or the
log-logistic, and model log survival time directly. They are accelerated
failure time models: a predictor stretches or shrinks the time until the
event. Here is the same model of rearrest with a Weibull distribution:

``` r

fit_weibull <- survreg(
  Surv(Week, Arrested) ~ `Financial Aid` + Age + `Prior Convictions`,
  data = d_rearrest
)

apa_parameters(fit_weibull) |>
  apa_flextable(note = TRUE)
```

| Variable | B | SE | TR | z | p |
|----|----|----|----|----|----|
| Constant |  3.77 | 0.36 |  | 10.54 | \<.001 |
| Financial Aid–Yes |  0.25 | 0.14 | 1.28 |  1.82 |  .07  |
| Age |  0.05 | 0.02 | 1.05 |  3.11 |  .002 |
| Prior Convictions | −0.07 | 0.02 | 0.93 | −3.47 | \<.001 |
| Log(scale) | −0.34 | 0.09 |  | −3.77 | \<.001 |
| Note. Estimates are from an accelerated failure time model ([Wei,](#ref-weiAcceleratedFailureTime1992)[ ](#ref-weiAcceleratedFailureTime1992)[1992](#ref-weiAcceleratedFailureTime1992)) with a Weibull distribution. Coefficients are changes in log survival time. The test of Log(scale) is a test of the exponential model (scale = 1). N = 432, with 114 events. TR = time ratio. |  |  |  |  |  |

Table 19

Weibull Accelerated Failure Time Model of Time to Rearrest

The coefficients are changes in log survival time, and the exponentiated
coefficients are time ratios (*TR*). A time ratio above 1 means a longer
time to the event, so the signs are the reverse of those of the Cox
model: each year of age stretched the time to arrest by about 5%, and
each prior conviction shrank it by about 7%. Log(scale) is the log of
the Weibull scale parameter. Its test is a test of the exponential
model, which has a scale of 1 (a constant hazard). `apa_performance` and
`apa_performance_comparison` work as for Cox models.

## Censored Outcomes (Tobit Models)

An outcome is censored when values beyond a limit are recorded as the
limit itself, as when a test is too hard for some students (a floor
effect) or too easy for others (a ceiling effect). Ordinary regression
underestimates effects on such outcomes, because the recorded values
pile up at the limit. Tobit models ([Tobin,
1958](#ref-tobinEstimationRelationshipsLimited1958)), fit with
[`AER::tobit`](https://rdrr.io/pkg/AER/man/tobit.html), treat the
recorded outcome as a censored version of a latent, uncensored outcome
and estimate effects on the latent outcome. The `Affairs` data set in
the AER package ([Fair, 1978](#ref-fairTheoryExtramaritalAffairs1978))
has the number of extramarital affairs in the past year reported by 601
survey respondents, of whom 451 reported none. Here, the number of
affairs, censored below at 0, depends on age, years married,
religiousness, and self-rated happiness of the marriage (from 1, very
unhappy, to 5, very happy):

``` r

data("Affairs", package = "AER")
d_affairs <- Affairs |>
  rename(
    Age = age,
    `Years Married` = yearsmarried,
    Religiousness = religiousness,
    `Marriage Rating` = rating
  )

fit_tobit <- AER::tobit(
  affairs ~ Age + `Years Married` + Religiousness + `Marriage Rating`,
  data = d_affairs
)

apa_parameters(fit_tobit) |>
  apa_flextable(note = TRUE)
```

| Variable | B | SE | z | p |
|----|----|----|----|----|
| Constant |  9.08 | 2.66 |  3.42 | \<.001 |
| Age | −0.16 | 0.08 | −2.06 |  .04  |
| Years Married |  0.54 | 0.13 |  4.02 | \<.001 |
| Religiousness | −1.72 | 0.40 | −4.26 | \<.001 |
| Marriage Rating | −2.27 | 0.41 | −5.56 | \<.001 |
| Note. Estimates are from a Tobit model ([Tobin,](#ref-tobinEstimationRelationshipsLimited1958)[ ](#ref-tobinEstimationRelationshipsLimited1958)[1958](#ref-tobinEstimationRelationshipsLimited1958)). Coefficients are effects on the latent, uncensored outcome. N = 601, of which 451 were left-censored at 0. |  |  |  |  |

Table 20

Tobit Model of the Number of Extramarital Affairs

The coefficients are effects on the latent outcome, not on the recorded
number of affairs, and the note gives the number of censored
observations. Set `left` and `right` in
[`AER::tobit`](https://rdrr.io/pkg/AER/man/tobit.html) for other limits
(e.g., `right = 40` for a 40-item test), and the note counts the
observations censored at each. `apa_performance` shows Nagelkerke’s
*R*², the residual *SD* of the latent outcome (*σ*_(*e*)), and *AIC*,
and lists of Tobit models are compared with likelihood ratio tests.
Tobit models fit with
[`censReg::censReg`](https://rdrr.io/pkg/censReg/man/censReg.html) or
with [`VGAM::vglm`](https://rdrr.io/pkg/VGAM/man/vglm.html) and the
[`VGAM::tobit`](https://rdrr.io/pkg/VGAM/man/tobit.html) family get the
same tables, but compare models fit with
[`AER::tobit`](https://rdrr.io/pkg/AER/man/tobit.html):

``` r

apa_performance(fit_tobit) |>
  apa_flextable()
```

| R2Nagelkerke | σe   | AIC      |
|--------------|------|----------|
| .13          | 8.27 | 1,424.81 |

Table 21

Fit of the Tobit Model of Extramarital Affairs

## References

Cowles, M., & Davis, C. (1987). The subject matter of psychology:
Volunteers. *British Journal of Social Psychology*, *26*(2), 97–102.
<https://doi.org/10.1111/j.2044-8309.1987.tb00769.x>

Cox, D. R. (1972). Regression models and life-tables. *Journal of the
Royal Statistical Society: Series B (Methodological)*, *34*(2), 187–202.
<https://doi.org/10.1111/j.2517-6161.1972.tb00899.x>

Cribari-Neto, F., & Zeileis, A. (2010). Beta regression in R. *Journal
of Statistical Software*, *34*(2), 1–24.
<https://doi.org/10.18637/jss.v034.i02>

Fair, R. C. (1978). A theory of extramarital affairs. *Journal of
Political Economy*, *86*(1), 45–61. <https://doi.org/10.1086/260646>

Ferrari, S. L. P., & Cribari-Neto, F. (2004). Beta regression for
modelling rates and proportions. *Journal of Applied Statistics*,
*31*(7), 799–815. <https://doi.org/10.1080/0266476042000214501>

Firth, D. (1993). Bias reduction of maximum likelihood estimates.
*Biometrika*, *80*(1), 27–38. <https://doi.org/10.1093/biomet/80.1.27>

Fox, J., & Andersen, R. (2006). Effect displays for multinomial and
proportional-odds logit models. *Sociological Methodology*, *36*(1),
225–255. <https://doi.org/10.1111/j.1467-9531.2006.00180.x>

Heinze, G., & Schemper, M. (2002). A solution to the problem of
separation in logistic regression. *Statistics in Medicine*, *21*(16),
2409–2419. <https://doi.org/10.1002/sim.1047>

Rossi, P. H., Berk, R. A., & Lenihan, K. J. (1980). *Money, work, and
crime: Experimental evidence*. Academic Press.
<https://doi.org/10.1016/C2013-0-11412-2>

Smithson, M., & Verkuilen, J. (2006). A better lemon squeezer?
Maximum-likelihood regression with beta-distributed dependent variables.
*Psychological Methods*, *11*(1), 54–71.
<https://doi.org/10.1037/1082-989X.11.1.54>

Tjur, T. (2009). Coefficients of determination in logistic regression
models—A new proposal: The coefficient of discrimination. *The American
Statistician*, *63*(4), 366–372.
<https://doi.org/10.1198/tast.2009.08210>

Tobin, J. (1958). Estimation of relationships for limited dependent
variables. *Econometrica*, *26*(1), 24–36.
<https://doi.org/10.2307/1907382>

Venables, W. N., & Ripley, B. D. (2002). *Modern applied statistics with
S* (4th ed.). Springer. <https://www.stats.ox.ac.uk/pub/MASS4/>

Wei, L. J. (1992). The accelerated failure time model: A useful
alternative to the Cox regression model in survival analysis.
*Statistics in Medicine*, *11*(14–15), 1871–1879.
<https://doi.org/10.1002/sim.4780111409>
