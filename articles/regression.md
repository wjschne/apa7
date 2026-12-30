# Linear Regression Tables

``` r

library(dplyr)
library(parameters)
library(performance)
library(apa7)
library(psych)
apa7_defaults(font_family = "Open Sans", line_spacing = 1.5)
```

The apa7 package is closely aligned with the
[easystats](https://easystats.github.io/easystats/) suite of packages
for reporting statistical analyses. In most cases, it relies on
easystats functions to do most of the hard work and then converts the
output to APA style tables. For example, the easystats package
parameters has a function `model_parameters` that takes regression fit
objects and displays regression coefficient tables into a `tibble` that
is displayed as a markdown table. The `apa_parameters` function converts
the output of `model_parameters` into a `tibble` that is ready for
`apa_flextable` to display as an APA-style table. The workflow has three
steps:

1.  Make a regression model fit object with `lm`, `glm`, or a similar
    function.
2.  `apa_parameters` converts the fit object into a tibble using
    easystats functions.
3.  `apa_flextable` converts the tibble into an APA-style table.

Because step 2 returns a tibble, you can post-process it with dplyr
before step 3. In Quarto and R Markdown documents, however, the output
of `apa_parameters` is displayed as an APA-style table automatically, so
step 3 is only needed when you want to customize the table or save it.

## Other Kinds of Regression

This article is about linear regression and about what all regression
tables have in common, such as their notes. Two other articles have
examples of other models:

- [Logistic, Count, and Survival Regression
  Tables](https://wjschne.github.io/apa7/articles/regression-outcomes.md):
  binary and multinomial logistic, count, zero-inflated, beta, survival,
  and tobit models
- [Robust, Bayesian, and Other Regression
  Tables](https://wjschne.github.io/apa7/articles/regression-other.md):
  generalized additive, robust, quantile, Bayesian, and survey-weighted
  models, multiple imputation, instrumental variables, and fixed effects

For models with random effects, including ordinal ones, see [Multilevel
Model Tables](https://wjschne.github.io/apa7/articles/multilevel.md).

## Linear Regression

``` r

d <- sat.act |>
  mutate(
    gender = factor(
      gender,
      levels = 1:2,
      labels = c("Male", "Female")
    ),
    education = factor(
      education,
      levels = 0:5,
      labels =     c("None", "High School", "Some College", "Bachelor", "Master", "Doctorate")
    )
  ) |>
  tidyr::drop_na()

lm1 <- lm(ACT ~ age + gender, d)
lm2 <- update(lm1, . ~ . + education)
lm3 <- update(lm2, . ~ . + SATV + SATQ)
```

In the console, `apa_parameters` prints as an ordinary tibble, so you
can inspect it. Here `as_tibble` is used to show that tibble in this
document.

``` r

apa_parameters(lm1) |>
  tibble::as_tibble()
```

    # A tibble: 3 × 6
      Variable      `*B*` `*SE*` `&beta;` `*t*(684)` `*p*`
      <chr>         <chr> <chr>  <chr>    <chr>      <chr>
    1 Constant      27.35 0.59   ""       46.55      <.001
    2 Age            0.06 0.02   " .11"    2.93       .003
    3 Gender–Female −0.40 0.38   "−.04"   −1.03       .30 

Table 1

Regression of ACT Scores on Age and Gender as a Tibble

In a rendered document, the output of `apa_parameters` is displayed as a
table without further processing.

``` r

apa_parameters(lm1)
```

| Variable      | B     | SE   | β    | t(684) | p      |
|---------------|-------|------|------|--------|--------|
| Constant      | 27.35 | 0.59 |      | 46.55  | \<.001 |
| Age           |  0.06 | 0.02 |  .11 |  2.93  |  .003  |
| Gender–Female | −0.40 | 0.38 | −.04 | −1.03  |  .30   |

Table 2

Regression of ACT Scores on Age and Gender

The output is still a tibble, so ordinary dplyr verbs work. Pass the
result to `apa_flextable` to customize the table. For example, to drop
the intercept:

``` r

apa_parameters(lm1) |>
  filter(Variable != "Constant") 
```

| Variable      | B     | SE   | β    | t(684) | p     |
|---------------|-------|------|------|--------|-------|
| Age           |  0.06 | 0.02 |  .11 |  2.93  |  .003 |
| Gender–Female | −0.40 | 0.38 | −.04 | −1.03  |  .30  |

Table 3

Regression of ACT Scores on Age and Gender Without the Constant

To compare nested models, pass a list. As in many hierarchical
regression tables, *R*², its change, and the *F* test of the change go
in rows below each model’s coefficients. The first model is tested
against a model with only a constant, so its *F* is the overall test of
the model, and the stars are on the *F* tests:

``` r

apa_parameters(list(lm1, lm2, lm3))
```

| Model   | Variable               | B             | SE   | β    | t     | df  | p      |
|---------|------------------------|---------------|------|------|-------|-----|--------|
| Model 1 |                        |               |      |      |       |     |        |
|         | Constant               |  27.35        | 0.59 |      | 46.55 | 684 | \<.001 |
|         | Age                    |   0.06        | 0.02 |  .11 |  2.93 | 684 |  .003  |
|         | Gender–Female          |  −0.40        | 0.38 | −.04 | −1.03 | 684 |  .30   |
|         | R2                     |    .01        |      |      |       |     |        |
|         | F(2, 684)              |   4.90\*\*    |      |      |       |     |        |
| Model 2 |                        |               |      |      |       |     |        |
|         | Constant               |  27.54        | 0.80 |      | 34.47 | 679 | \<.001 |
|         | Age                    |   0.02        | 0.03 |  .03 |  0.60 | 679 |  .55   |
|         | Gender–Female          |  −0.57        | 0.38 | −.06 | −1.49 | 679 |  .14   |
|         | Education–High School  |  −0.24        | 0.97 | −.01 | −0.25 | 679 |  .81   |
|         | Education–Some College |  −0.78        | 1.00 | −.04 | −0.78 | 679 |  .44   |
|         | Education–Bachelor     |   0.86        | 0.71 |  .09 |  1.20 | 679 |  .23   |
|         | Education–Master       |   1.57        | 0.83 |  .13 |  1.89 | 679 |  .06   |
|         | Education–Doctorate    |   1.99        | 0.89 |  .17 |  2.25 | 679 |  .02   |
|         | R2                     |    .04        |      |      |       |     |        |
|         | ΔR2                    |    .02        |      |      |       |     |        |
|         | F(5, 677)              |   4.95\*\*\*  |      |      |       |     |        |
| Model 3 |                        |               |      |      |       |     |        |
|         | Constant               |   8.15        | 1.09 |      |  7.46 | 677 | \<.001 |
|         | Age                    |   0.05        | 0.02 |  .11 |  2.77 | 677 |  .006  |
|         | Gender–Female          |   0.23        | 0.30 |  .02 |  0.75 | 677 |  .45   |
|         | Education–High School  |   0.08        | 0.75 |  .00 |  0.10 | 677 |  .92   |
|         | Education–Some College |   0.14        | 0.77 |  .01 |  0.18 | 677 |  .86   |
|         | Education–Bachelor     |   0.86        | 0.55 |  .09 |  1.57 | 677 |  .12   |
|         | Education–Master       |   1.12        | 0.64 |  .09 |  1.75 | 677 |  .08   |
|         | Education–Doctorate    |   1.05        | 0.69 |  .09 |  1.52 | 677 |  .13   |
|         | SATV                   |   0.01        | 0.00 |  .31 |  8.01 | 677 | \<.001 |
|         | SATQ                   |   0.02        | 0.00 |  .39 | 10.12 | 677 | \<.001 |
|         | R2                     |    .43        |      |      |       |     |        |
|         | ΔR2                    |    .39        |      |      |       |     |        |
|         | F(2, 677)              | 231.40\*\*\*  |      |      |       |     |        |

Table 4

Hierarchical Regression of ACT Scores

With `performance_layout = "columns"`, the model fit statistics go in
columns instead, with their values on each model’s heading row:

``` r

apa_parameters(list(lm1, lm2, lm3), performance_layout = "columns")
```

| Model   | Variable               | B     | SE   | β    | t     | df  | p      | R2  | ΔR2       |
|---------|------------------------|-------|------|------|-------|-----|--------|-----|-----------|
| Model 1 |                        |       |      |      |       |     |        | .01 |           |
|         | Constant               | 27.35 | 0.59 |      | 46.55 | 684 | \<.001 |     |           |
|         | Age                    |  0.06 | 0.02 |  .11 |  2.93 | 684 |  .003  |     |           |
|         | Gender–Female          | −0.40 | 0.38 | −.04 | −1.03 | 684 |  .30   |     |           |
| Model 2 |                        |       |      |      |       |     |        | .04 | .02\*\*\* |
|         | Constant               | 27.54 | 0.80 |      | 34.47 | 679 | \<.001 |     |           |
|         | Age                    |  0.02 | 0.03 |  .03 |  0.60 | 679 |  .55   |     |           |
|         | Gender–Female          | −0.57 | 0.38 | −.06 | −1.49 | 679 |  .14   |     |           |
|         | Education–High School  | −0.24 | 0.97 | −.01 | −0.25 | 679 |  .81   |     |           |
|         | Education–Some College | −0.78 | 1.00 | −.04 | −0.78 | 679 |  .44   |     |           |
|         | Education–Bachelor     |  0.86 | 0.71 |  .09 |  1.20 | 679 |  .23   |     |           |
|         | Education–Master       |  1.57 | 0.83 |  .13 |  1.89 | 679 |  .06   |     |           |
|         | Education–Doctorate    |  1.99 | 0.89 |  .17 |  2.25 | 679 |  .02   |     |           |
| Model 3 |                        |       |      |      |       |     |        | .43 | .39\*\*\* |
|         | Constant               |  8.15 | 1.09 |      |  7.46 | 677 | \<.001 |     |           |
|         | Age                    |  0.05 | 0.02 |  .11 |  2.77 | 677 |  .006  |     |           |
|         | Gender–Female          |  0.23 | 0.30 |  .02 |  0.75 | 677 |  .45   |     |           |
|         | Education–High School  |  0.08 | 0.75 |  .00 |  0.10 | 677 |  .92   |     |           |
|         | Education–Some College |  0.14 | 0.77 |  .01 |  0.18 | 677 |  .86   |     |           |
|         | Education–Bachelor     |  0.86 | 0.55 |  .09 |  1.57 | 677 |  .12   |     |           |
|         | Education–Master       |  1.12 | 0.64 |  .09 |  1.75 | 677 |  .08   |     |           |
|         | Education–Doctorate    |  1.05 | 0.69 |  .09 |  1.52 | 677 |  .13   |     |           |
|         | SATV                   |  0.01 | 0.00 |  .31 |  8.01 | 677 | \<.001 |     |           |
|         | SATQ                   |  0.02 | 0.00 |  .39 | 10.12 | 677 | \<.001 |     |           |

Table 5

Hierarchical Regression of ACT Scores With Model Fit in Columns

The variable names in these tables are formatted from the names in the
data (e.g., `age` becomes Age, and `SATV` stays SATV). Labels give
better ones without renaming the variables. Each variable is replaced by
its label in every term, so the levels of `education` are labeled
“Education–High School” and so on:

``` r

apa_parameters(
  list(lm1, lm2, lm3),
  labels = c(
    age = "Age (years)",
    education = "Education",
    SATV = "SAT Verbal",
    SATQ = "SAT Quantitative"
  )
)
```

| Model   | Variable               | B             | SE   | β    | t     | df  | p      |
|---------|------------------------|---------------|------|------|-------|-----|--------|
| Model 1 |                        |               |      |      |       |     |        |
|         | Constant               |  27.35        | 0.59 |      | 46.55 | 684 | \<.001 |
|         | Age (years)            |   0.06        | 0.02 |  .11 |  2.93 | 684 |  .003  |
|         | Gender–Female          |  −0.40        | 0.38 | −.04 | −1.03 | 684 |  .30   |
|         | R2                     |    .01        |      |      |       |     |        |
|         | F(2, 684)              |   4.90\*\*    |      |      |       |     |        |
| Model 2 |                        |               |      |      |       |     |        |
|         | Constant               |  27.54        | 0.80 |      | 34.47 | 679 | \<.001 |
|         | Age (years)            |   0.02        | 0.03 |  .03 |  0.60 | 679 |  .55   |
|         | Gender–Female          |  −0.57        | 0.38 | −.06 | −1.49 | 679 |  .14   |
|         | Education–High School  |  −0.24        | 0.97 | −.01 | −0.25 | 679 |  .81   |
|         | Education–Some College |  −0.78        | 1.00 | −.04 | −0.78 | 679 |  .44   |
|         | Education–Bachelor     |   0.86        | 0.71 |  .09 |  1.20 | 679 |  .23   |
|         | Education–Master       |   1.57        | 0.83 |  .13 |  1.89 | 679 |  .06   |
|         | Education–Doctorate    |   1.99        | 0.89 |  .17 |  2.25 | 679 |  .02   |
|         | R2                     |    .04        |      |      |       |     |        |
|         | ΔR2                    |    .02        |      |      |       |     |        |
|         | F(5, 677)              |   4.95\*\*\*  |      |      |       |     |        |
| Model 3 |                        |               |      |      |       |     |        |
|         | Constant               |   8.15        | 1.09 |      |  7.46 | 677 | \<.001 |
|         | Age (years)            |   0.05        | 0.02 |  .11 |  2.77 | 677 |  .006  |
|         | Gender–Female          |   0.23        | 0.30 |  .02 |  0.75 | 677 |  .45   |
|         | Education–High School  |   0.08        | 0.75 |  .00 |  0.10 | 677 |  .92   |
|         | Education–Some College |   0.14        | 0.77 |  .01 |  0.18 | 677 |  .86   |
|         | Education–Bachelor     |   0.86        | 0.55 |  .09 |  1.57 | 677 |  .12   |
|         | Education–Master       |   1.12        | 0.64 |  .09 |  1.75 | 677 |  .08   |
|         | Education–Doctorate    |   1.05        | 0.69 |  .09 |  1.52 | 677 |  .13   |
|         | SAT Verbal             |   0.01        | 0.00 |  .31 |  8.01 | 677 | \<.001 |
|         | SAT Quantitative       |   0.02        | 0.00 |  .39 | 10.12 | 677 | \<.001 |
|         | R2                     |    .43        |      |      |       |     |        |
|         | ΔR2                    |    .39        |      |      |       |     |        |
|         | F(2, 677)              | 231.40\*\*\*  |      |      |       |     |        |

Table 6

Hierarchical Regression of ACT Scores With Variable Labels

To use the same labels in every table, set them once with
`apa7_defaults(labels = )`, as described in [Getting
Started](https://wjschne.github.io/apa7/articles/apa7.html#variable-labels).

With `predictor_headings`, predictors go under headings (e.g., control
variables, or Level 1 and Level 2 predictors). Name the variables as
they are in the model. A factor brings all its levels:

``` r

apa_parameters(
  lm3,
  predictor_headings = list(
    Demographics = c("age", "gender"),
    Education = "education",
    `SAT Scores` = c("SATV", "SATQ")
  ),
  labels = c(SATV = "SAT Verbal", SATQ = "SAT Quantitative")
)
```

| Variable               | B    | SE   | β   | t(677) | p      |
|------------------------|------|------|-----|--------|--------|
| Constant               | 8.15 | 1.09 |     |  7.46  | \<.001 |
| Demographics           |      |      |     |        |        |
| Age                    | 0.05 | 0.02 | .11 |  2.77  |  .006  |
| Gender–Female          | 0.23 | 0.30 | .02 |  0.75  |  .45   |
| Education              |      |      |     |        |        |
| Education–High School  | 0.08 | 0.75 | .00 |  0.10  |  .92   |
| Education–Some College | 0.14 | 0.77 | .01 |  0.18  |  .86   |
| Education–Bachelor     | 0.86 | 0.55 | .09 |  1.57  |  .12   |
| Education–Master       | 1.12 | 0.64 | .09 |  1.75  |  .08   |
| Education–Doctorate    | 1.05 | 0.69 | .09 |  1.52  |  .13   |
| SAT Scores             |      |      |     |        |        |
| SAT Verbal             | 0.01 | 0.00 | .31 |  8.01  | \<.001 |
| SAT Quantitative       | 0.02 | 0.00 | .39 | 10.12  | \<.001 |

Table 7

Regression of ACT Scores With Predictors Under Headings

Headings and predictors are in the order of the list. The constant and
any predictors left out of the list go first. Lists of models can have
headings, too.

Models of different outcomes can also go in one list. They are not
nested, so the table has the fit of each model, without changes in fit
or tests, and the note says so. The names of the list label the models:

``` r

list(
  ACT = lm(ACT ~ age + gender, d),
  `SAT Verbal` = lm(SATV ~ age + gender, d),
  `SAT Quantitative` = lm(SATQ ~ age + gender, d)
) |>
  apa_parameters()
```

| Model            | Variable      | B      | SE    | β    | t     | df  | p      |
|------------------|---------------|--------|-------|------|-------|-----|--------|
| ACT              |               |        |       |      |       |     |        |
|                  | Constant      |  27.35 |  0.59 |      | 46.55 | 684 | \<.001 |
|                  | Age           |   0.06 |  0.02 |  .11 |  2.93 | 684 |  .003  |
|                  | Gender–Female |  −0.40 |  0.38 | −.04 | −1.03 | 684 |  .30   |
|                  | R2            |    .01 |       |      |       |     |        |
| SAT Verbal       |               |        |       |      |       |     |        |
|                  | Constant      | 628.48 | 13.86 |      | 45.34 | 684 | \<.001 |
|                  | Age           |  −0.51 |  0.46 | −.04 | −1.11 | 684 |  .27   |
|                  | Gender–Female |  −4.92 |  9.03 | −.02 | −0.54 | 684 |  .59   |
|                  | R2            |    .00 |       |      |       |     |        |
| SAT Quantitative |               |        |       |      |       |     |        |
|                  | Constant      | 647.74 | 13.96 |      | 46.40 | 684 | \<.001 |
|                  | Age           |  −0.46 |  0.46 | −.04 | −1.00 | 684 |  .32   |
|                  | Gender–Female | −40.08 |  9.09 | −.17 | −4.41 | 684 | \<.001 |
|                  | R2            |    .03 |       |      |       |     |        |

Table 8

Regressions of ACT and SAT Scores on Age and Gender

With `models = "columns"`, the models go side by side, so that readers
can compare each predictor across outcomes. To save more room,
`"Coefficient_SE"` puts each estimate and its standard error in one
cell:

``` r

list(
  ACT = lm(ACT ~ age + gender, d),
  `SAT Verbal` = lm(SATV ~ age + gender, d),
  `SAT Quantitative` = lm(SATQ ~ age + gender, d)
) |>
  apa_parameters(
    models = "columns",
    predictor_parameters = "Coefficient_SE",
    starred = "Coefficient"
  )
```

| Variable | ACT |  | SAT Verbal |  | SAT Quantitative |
|----|----|----|----|----|----|
|  | B (SE) |  | B (SE) |  | B (SE) |
| Constant | 27.35\*\*\* (0.59) |  | 628.48\*\*\* (13.86) |  | 647.74\*\*\* (13.96) |
| Age |  0.06\*\*    (0.02) |  |  −0.51     (0.46)  |  |  −0.46     (0.46)  |
| Gender–Female | −0.40     (0.38) |  |  −4.92     (9.03)  |  | −40.08\*\*\* (9.09)  |
| R2 |   .01     |  |    .00     |  |    .03     |

Table 9

Regressions of ACT and SAT Scores Side by Side

For confidence intervals instead of standard errors, `"Coefficient_CI"`
puts each estimate and its interval in one cell:

``` r

lm(ACT ~ age + gender, d) |>
  apa_parameters(predictor_parameters = c("Coefficient_CI", "p"))
```

| Variable      | B \[95% CI\]           | p      |
|---------------|------------------------|--------|
| Constant      | 27.35 \[26.20, 28.51\] | \<.001 |
| Age           |  0.06 \[ 0.02,  0.09\] |  .003  |
| Gender–Female | −0.40 \[−1.15,  0.36\] |  .30   |

Table 10

Regression of ACT Scores With Confidence Intervals

Nested models can go side by side, too, with the tests of the change in
fit below the coefficients.

For several models of each outcome, use a list of lists. Each outcome is
a heading over its models, and each model is compared only with the one
before it for the same outcome:

``` r

list(
  `SAT Verbal` = list(
    lm(SATV ~ age + gender, d),
    lm(SATV ~ age + gender + ACT, d)
  ),
  `SAT Quantitative` = list(
    lm(SATQ ~ age + gender, d),
    lm(SATQ ~ age + gender + ACT, d)
  )
) |>
  apa_parameters(
    models = "columns",
    predictor_parameters = "Coefficient_SE",
    starred = "Coefficient"
  )
```

| Variable | SAT Verbal |  |  |  | SAT Quantitative |  |  |
|----|----|----|----|----|----|----|----|
|  | Model 1 |  | Model 2 |  | Model 1 |  | Model 2 |
|  | B (SE) |  | B (SE) |  | B (SE) |  | B (SE) |
| Constant | 628.48\*\*\* (13.86) |  | 261.28\*\*\* (23.29) |  | 647.74\*\*\* (13.96) |  | 259.63\*\*\* (22.88) |
| Age |  −0.51     (0.46)  |  |  −1.27\*\*\* (0.38)  |  |  −0.46     (0.46)  |  |  −1.26\*\*\* (0.37)  |
| Gender–Female |  −4.92     (9.03)  |  |   0.39     (7.44)  |  | −40.08\*\*\* (9.09)  |  | −34.46\*\*\* (7.30)  |
| ACT |  |  |  13.42\*\*\* (0.74)  |  |  |  |  14.19\*\*\* (0.73)  |
| R2 |    .00     |  |    .33     |  |    .03     |  |    .38     |
| ΔR2 |  |  |    .32     |  |  |  |    .35     |
| F |   0.75     |  | 327.03\*\*\* |  |  10.12\*\*\* |  | 378.66\*\*\* |
| df | 2, 684 |  | 1, 683 |  | 2, 684 |  | 1, 683 |

Table 11

Two Models of Each of Two Outcomes

Without `models = "columns"`, each outcome is a heading with its models
in rows below it.

Lists of the same model in different samples (e.g., one model for men
and one for women) work the same way.

A regression with several outcomes (`lm(cbind(y1, y2) ~ x)`) gets a
block of coefficients for each outcome. See the [multivariate analysis
of variance
section](https://wjschne.github.io/apa7/articles/anova.html#multivariate-analysis-of-variance)
of the ANOVA article for an example, with multivariate tests of each
predictor.

### Equivalence tests

A nonsignificant coefficient is not evidence that the predictor has no
effect, and a significant one can be too small to matter. An equivalence
test asks whether a coefficient is within bounds that you consider
negligible ([Lakens, 2017](#ref-lakensEquivalenceTests2017);
[Schuirmann, 1987](#ref-schuirmannComparisonTwoOnesided1987)).
Predictors have different units, so name the bounds by predictor.
Suppose that, before seeing the data, we had decided that less than 0.1
ACT points per year of age and less than 1 point between genders are too
small to matter:

``` r

tbl_equivalence <- apa_parameters(
  lm1,
  equivalence = list(age = .1, gender = 1)
)
```

```` markdown
```{r}
#| label: tbl-lm-equivalence
#| apa7-width: landscape
#| tbl-cap: "Regression of ACT Scores on Age and Gender With Equivalence Tests"
#| apa-note: !expr 'apa_note(tbl_equivalence)'

tbl_equivalence
```
````

| Variable      | B     | 90% CI           | SE   | β    | t(684) | p      | pequiv |
|---------------|-------|------------------|------|------|--------|--------|--------|
| Constant      | 27.35 | \[26.38, 28.32\] | 0.59 |      | 46.55  | \<.001 |        |
| Age           |  0.06 | \[ 0.02,  0.09\] | 0.02 |  .11 |  2.93  |  .003  | .01    |
| Gender–Female | −0.40 | \[−1.03,  0.23\] | 0.38 | −.04 | −1.03  |  .30   | .06    |

Table 12

Regression of ACT Scores on Age and Gender With Equivalence Tests

*Note*. *p*_(equiv) is the larger *p*-value of two one-sided tests of
whether each coefficient is within its equivalence bounds ([Lakens,
2017](#ref-lakensEquivalenceTests2017); [Schuirmann,
1987](#ref-schuirmannComparisonTwoOnesided1987)), so a small value
supports equivalence. The bounds are −0.1 to 0.1 for Age and −1 to 1 for
Gender–Female. *N* = 687. CI = confidence interval; β = standardized
coefficient.

The coefficient of age is statistically significant, but *p*_(equiv)
shows that it is also smaller than 0.1 points per year. The difference
between genders is not significant, but it is not shown to be smaller
than 1 point, either, because its 90% confidence interval extends past
−1.

For models whose tables show odds ratios or other ratios, the bounds are
ratios (e.g., `equivalence = list(age = 1.25)` for odds ratios between
0.80 and 1.25). Equivalence tests work with `lm`, `glm`,
[`MASS::glm.nb`](https://rdrr.io/pkg/MASS/man/glm.nb.html),
[`lme4::lmer`](https://rdrr.io/pkg/lme4/man/lmer.html), and
[`lme4::glmer`](https://rdrr.io/pkg/lme4/man/glmer.html) models. For *t*
tests and correlations, see [Hypothesis
Tests](https://wjschne.github.io/apa7/articles/htest.html#equivalence-tests),
and for contrasts, see [Marginal
Means](https://wjschne.github.io/apa7/articles/marginal-means.html#equivalence-tests).

## Collinearity

`apa_collinearity` reports the variance inflation factor (*VIF*) and
tolerance of each predictor, as computed by
[`performance::check_collinearity`](https://easystats.github.io/performance/reference/check_collinearity.html).
In the third ACT model above, the two SAT scores are correlated, but not
enough to inflate their standard errors much:

``` r

apa_collinearity(lm3) |>
  apa_flextable(note = TRUE)
```

| Variable | VIF | 95% CI for VIF | Tolerance |
|----|----|----|----|
| Age | 1.78 | \[1.61, 1.92\] | .56 |
| Gender | 1.07 | \[1.03, 1.10\] | .93 |
| Education | 1.84 | \[1.67, 2.00\] | .54 |
| SATV | 1.74 | \[1.58, 1.88\] | .58 |
| SATQ | 1.79 | \[1.62, 1.93\] | .56 |
| Note. For Education, which has more than 1 df, VIF is the generalized VIF ([Fox](#ref-foxGeneralizedCollinearityDiagnostics1992)[ ](#ref-foxGeneralizedCollinearityDiagnostics1992)[&](#ref-foxGeneralizedCollinearityDiagnostics1992)[ ](#ref-foxGeneralizedCollinearityDiagnostics1992)[Monette,](#ref-foxGeneralizedCollinearityDiagnostics1992)[ ](#ref-foxGeneralizedCollinearityDiagnostics1992)[1992](#ref-foxGeneralizedCollinearityDiagnostics1992)). Tolerance = 1/VIF, the proportion of a predictor’s variance not explained by the other predictors. VIF = variance inflation factor; CI = confidence interval. |  |  |  |

Table 13

Collinearity Diagnostics of the Full Model of ACT Scores

Education has more than 1 degree of freedom, so its *VIF* is the
generalized *VIF*, and the note says so. Add `"SE_factor"` to `columns`
for *VIF*^(1/(2*df*)), which can be compared across terms with different
degrees of freedom. To bold large *VIF*s, set `flag` to your cutoff
(e.g., `flag = 5` or `flag = 10`). In models with interactions, the
*VIF*s of the interaction and its components are high in part because
product terms are correlated with their components, and the note
explains that this does not affect the test of the interaction.

``` r

lm(ACT ~ SATV * SATQ, data = d) |>
  apa_collinearity(flag = 10) |>
  apa_flextable(note = TRUE)
```

| Variable | VIF | 95% CI for VIF | Tolerance |
|----|----|----|----|
| SATV | 18.20 | \[16.26, 20.09\] | .05 |
| SATQ | 19.39 | \[17.32, 21.41\] | .05 |
| SATV × SATQ | 57.17 | \[51.06, 63.12\] | .02 |
| Note. The VIFs of interaction terms and their components are high partly because product terms are correlated with their components; this does not affect the tests of the interactions. Tolerance = 1/VIF, the proportion of a predictor’s variance not explained by the other predictors. VIF = variance inflation factor; CI = confidence interval. VIFs of 10 or more are bolded. |  |  |  |

Table 14

Collinearity Diagnostics With an Uncentered Interaction

With centered predictors, these *VIF*s are small, and the note leaves
this out.

``` r

lm(ACT ~ SATV * SATQ, data = datawizard::center(d)) |>
  apa_collinearity(flag = 10) |>
  apa_flextable(note = TRUE)
```

| Variable | VIF | 95% CI for VIF | Tolerance |
|----|----|----|----|
| SATV | 1.78 | \[1.63, 1.94\] | .56 |
| SATQ | 1.76 | \[1.61, 1.92\] | .57 |
| SATV × SATQ | 1.20 | \[1.13, 1.27\] | .84 |
| Note. Tolerance = 1/VIF, the proportion of a predictor’s variance not explained by the other predictors. VIF = variance inflation factor; CI = confidence interval. |  |  |  |

Table 15

Collinearity Diagnostics With a Centered Interaction

## Table Notes

A regression table often needs a note that defines its symbols and
explains its stars. `apa_parameters` records how each table was made,
and `apa_note` turns that record into note text. For the hierarchical
regression above, the note defines the standardized coefficient, the
change in *R*², and the *F* tests, and it explains the stars:

``` r

tbl_lm <- apa_parameters(list(lm1, lm2, lm3))
apa_note(tbl_lm)
```

    [1] "*N* = 687. &beta; = standardized coefficient; &Delta;*R*^2^ = change in *R*^2^; *F* = test of the change in fit from the previous model (for the first model, from a model with only a constant). ^\\* ^*p* ≤ .05. ^\\*\\* ^*p* ≤ .01. ^\\*\\*\\* ^*p* ≤ .001."

The note changes with the table. With robust standard errors (`vcov`)
and confidence intervals, it says which standard errors were used and
defines CI:

``` r

apa_parameters(
  lm3,
  predictor_parameters = c("Parameter", "Coefficient", "SE", "CI", "t", "df_error", "p"),
  vcov = "HC3"
) |>
  apa_note()
```

    [1] "Standard errors are heteroskedasticity-consistent (HC3). *N* = 687. CI = confidence interval."

For logistic regression, it defines the odds ratio. For count models, it
defines the incidence rate ratio, and for ordinal models, it says that
thresholds are not tested. For mixed models (`lme4`), it gives the
method used to approximate the degrees of freedom of the *t* tests
(Kenward–Roger by default).

``` r

glm1 <- glm(
  volunteer ~ extraversion + neuroticism + sex,
  data = carData::Cowles,
  family = binomial
)
apa_parameters(glm1, starred = "p") |>
  apa_note()
```

    [1] "*N* = 1,421. *OR* = odds ratio. ^\\* ^*p* ≤ .05. ^\\*\\* ^*p* ≤ .01. ^\\*\\*\\* ^*p* ≤ .001."

The text is in markdown and does not start with “*Note*.” because
apaquarto adds that. With
[apaquarto](https://wjschne.github.io/apaquarto/), use `apa_note` in the
`apa-note` chunk option with `!expr`. Chunk options are evaluated before
the chunk runs, so make the table in an earlier chunk (as `tbl_lm` was
made above) and display it in the chunk with the note. Write it as
[`apa7::apa_note`](https://wjschne.github.io/apa7/reference/apa_note.md),
because in documents with cached chunks, chunk options can be evaluated
before [`library(apa7)`](https://github.com/wjschne/apa7) takes effect:

```` markdown
```{r}
#| label: tbl-lm-note
#| apa7-width: landscape
#| tbl-cap: Hierarchical Regression Predicting ACT Scores
#| apa-note: !expr apa7::apa_note(tbl_lm)
tbl_lm
```
````

| Model   | Variable               | B             | SE   | β    | t     | df  | p      |
|---------|------------------------|---------------|------|------|-------|-----|--------|
| Model 1 |                        |               |      |      |       |     |        |
|         | Constant               |  27.35        | 0.59 |      | 46.55 | 684 | \<.001 |
|         | Age                    |   0.06        | 0.02 |  .11 |  2.93 | 684 |  .003  |
|         | Gender–Female          |  −0.40        | 0.38 | −.04 | −1.03 | 684 |  .30   |
|         | R2                     |    .01        |      |      |       |     |        |
|         | F(2, 684)              |   4.90\*\*    |      |      |       |     |        |
| Model 2 |                        |               |      |      |       |     |        |
|         | Constant               |  27.54        | 0.80 |      | 34.47 | 679 | \<.001 |
|         | Age                    |   0.02        | 0.03 |  .03 |  0.60 | 679 |  .55   |
|         | Gender–Female          |  −0.57        | 0.38 | −.06 | −1.49 | 679 |  .14   |
|         | Education–High School  |  −0.24        | 0.97 | −.01 | −0.25 | 679 |  .81   |
|         | Education–Some College |  −0.78        | 1.00 | −.04 | −0.78 | 679 |  .44   |
|         | Education–Bachelor     |   0.86        | 0.71 |  .09 |  1.20 | 679 |  .23   |
|         | Education–Master       |   1.57        | 0.83 |  .13 |  1.89 | 679 |  .06   |
|         | Education–Doctorate    |   1.99        | 0.89 |  .17 |  2.25 | 679 |  .02   |
|         | R2                     |    .04        |      |      |       |     |        |
|         | ΔR2                    |    .02        |      |      |       |     |        |
|         | F(5, 677)              |   4.95\*\*\*  |      |      |       |     |        |
| Model 3 |                        |               |      |      |       |     |        |
|         | Constant               |   8.15        | 1.09 |      |  7.46 | 677 | \<.001 |
|         | Age                    |   0.05        | 0.02 |  .11 |  2.77 | 677 |  .006  |
|         | Gender–Female          |   0.23        | 0.30 |  .02 |  0.75 | 677 |  .45   |
|         | Education–High School  |   0.08        | 0.75 |  .00 |  0.10 | 677 |  .92   |
|         | Education–Some College |   0.14        | 0.77 |  .01 |  0.18 | 677 |  .86   |
|         | Education–Bachelor     |   0.86        | 0.55 |  .09 |  1.57 | 677 |  .12   |
|         | Education–Master       |   1.12        | 0.64 |  .09 |  1.75 | 677 |  .08   |
|         | Education–Doctorate    |   1.05        | 0.69 |  .09 |  1.52 | 677 |  .13   |
|         | SATV                   |   0.01        | 0.00 |  .31 |  8.01 | 677 | \<.001 |
|         | SATQ                   |   0.02        | 0.00 |  .39 | 10.12 | 677 | \<.001 |
|         | R2                     |    .43        |      |      |       |     |        |
|         | ΔR2                    |    .39        |      |      |       |     |        |
|         | F(2, 677)              | 231.40\*\*\*  |      |      |       |     |        |

Table 16

Hierarchical Regression Predicting ACT Scores

*Note*. *N* = 687. β = standardized coefficient; Δ*R*² = change in *R*²;
*F* = test of the change in fit from the previous model (for the first
model, from a model with only a constant). ^(\* )*p* ≤ .05.
^(\*\* )*p* ≤ .01. ^(\*\*\* )*p* ≤ .001.

Without apaquarto (e.g., in a plain Quarto or R Markdown document, or a
table saved to Word with
[`flextable::save_as_docx`](https://davidgohel.github.io/flextable/reference/save_as_docx.html)),
`apa_flextable` can put the note below the table itself. With
`note = TRUE`, it uses the note from `apa_note`; a character string is
used as the note instead. The note is added after the column widths are
set, so a long note does not stretch the table.

``` r

apa_parameters(glm1, starred = "p") |>
  apa_flextable(note = TRUE)
```

| Variable | B | SE | OR | z | p |
|----|----|----|----|----|----|
| Constant | −1.12 | 0.25 | 0.33 | −4.48 | \<.001\*\*\* |
| Extraversion |  0.07 | 0.01 | 1.07 |  4.65 | \<.001\*\*\* |
| Neuroticism |  0.01 | 0.01 | 1.01 |  0.56 |  .58      |
| Sex–Male | −0.24 | 0.11 | 0.79 | −2.12 |  .03 \*   |
| Note. N = 1,421. OR = odds ratio. \* p ≤ .05. \*\* p ≤ .01. \*\*\* p ≤ .001. |  |  |  |  |  |

Table 17

Logistic Regression With a Generated Note

Do not use `note` with the `apa-note` chunk option, or the note will
appear twice.

The definitions come from the `abbreviation` slot of each column’s
format, so any column with a definition is defined in the note. Symbols
such as *SE* and *t* have no definition by default. To add one, or to
reword a definition, change the slot in the `column_formats` passed to
`apa_parameters` (or set it for every table with
`apa7_defaults(column_formats = cf)`):

``` r

cf <- column_formats()
cf$SE@abbreviation <- "standard error"
cf$Std_Coefficient@abbreviation <- "standardized regression coefficient"
apa_parameters(lm1, column_formats = cf) |>
  apa_note()
```

    [1] "*N* = 687. *SE* = standard error; &beta; = standardized regression coefficient."

The generated note is a starting point. Add your own sentences with
`add_note` in `apa_flextable` (e.g.,
`add_note = "Education was dummy coded with None as the reference group."`)
or `add` in `apa_note`, or use `collapse = NULL` to get one sentence per
element, so you can drop or reword sentences. `apa_note` reads an
attribute of the table that dplyr functions such as `mutate` and
`filter` keep but some operations (e.g., joins) drop, so call it on the
table that `apa_parameters` returned.

### Citations in notes

Some notes cite the articles that describe a method: for example, the
notes of meta-analysis tables cite the articles on trim and fill and the
multilevel *I*², and the notes of `lavaan` model comparisons cite the
article on the scaled *χ*² difference test. In the console, and in
documents without the references, the citations are written as text
(e.g., “(Duval & Tweedie, 2000)”), which you would add to the reference
list by hand.

To have the citations formatted and added to the reference list
automatically, write the references that come with apa7 to the
document’s folder in the setup chunk and list the file in the YAML
header:

``` r

apa7::apa7_write_bib("apa7.bib")
```

``` yaml
bibliography: [references.bib, apa7.bib]
```

In a Quarto project, the bibliography can also be set for the whole
project in `_quarto.yml` or for a folder in `_metadata.yml`, and apa7
finds it there.

When the document is rendered, `apa_note` writes each citation whose
reference is in the document’s bibliography as a Pandoc citation key
(e.g., `[@duvalTrimFillSimple2000]`), which Pandoc (or
[apaquarto](https://wjschne.github.io/apaquarto/)) turns into a citation
such as “(Duval & Tweedie, 2000)” and an entry in the reference list.
This works for notes in the `apa-note` chunk option and from
`apa_flextable(note = TRUE)`. The keys are those that the Better BibTeX
extension for Zotero makes, so references exported from Zotero work,
too.

To choose the form yourself, use `apa_note(tbl, citations = "keys")` or
`citations = "text"`, or set it for all notes with
`options(apa7.citations = "keys")`. Text is the right choice for tables
saved directly to Word (e.g., with
[`flextable::save_as_docx`](https://davidgohel.github.io/flextable/reference/save_as_docx.html)),
because Pandoc never sees them.

## Printing Options

The `apa7.print` option controls how the output of `apa_parameters`,
`apa_performance`, and `apa_performance_comparison` is displayed.

- `"auto"` (default): table in Quarto and R Markdown documents, tibble
  in the console.
- `"flextable"`: table everywhere.
- `"tibble"`: tibble everywhere.

``` r

options(apa7.print = "flextable")
```

To get the table with non-default settings, pass the output to
`apa_flextable`, which always returns a flextable.

## References

Fox, J., & Monette, G. (1992). Generalized collinearity diagnostics.
*Journal of the American Statistical Association*, *87*(417), 178–183.
<https://doi.org/10.1080/01621459.1992.10475190>

Lakens, D. (2017). Equivalence tests: A practical primer for *t* tests,
correlations, and meta-analyses. *Social Psychological and Personality
Science*, *8*(4), 355–362. <https://doi.org/10.1177/1948550617697177>

Schuirmann, D. J. (1987). A comparison of the two one-sided tests
procedure and the power approach for assessing the equivalence of
average bioavailability. *Journal of Pharmacokinetics and
Biopharmaceutics*, *15*(6), 657–680.
<https://doi.org/10.1007/BF01068419>
