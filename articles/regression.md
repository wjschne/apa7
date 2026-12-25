# Regression Analysis Tables

``` r

library(dplyr)
library(parameters)
library(performance)
library(apa7)
library(psych)
library(survival)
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
| Model 1 |                        |               |      |      |       |     |        |
|         | Constant               |  27.35        | 0.59 |      | 46.55 | 684 | \<.001 |
|         | Age                    |   0.06        | 0.02 |  .11 |  2.93 | 684 |  .003  |
|         | Gender–Female          |  −0.40        | 0.38 | −.04 | −1.03 | 684 |  .30   |
|         | R2                     |    .01        |      |      |       |     |        |
|         | F(2, 684)              |   4.90\*\*    |      |      |       |     |        |
| Model 2 |                        |               |      |      |       |     |        |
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
| Model 3 |                        |               |      |      |       |     |        |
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
| Model 1 |                        |       |      |      |       |     |        | .01 |           |
|         | Constant               | 27.35 | 0.59 |      | 46.55 | 684 | \<.001 |     |           |
|         | Age                    |  0.06 | 0.02 |  .11 |  2.93 | 684 |  .003  |     |           |
|         | Gender–Female          | −0.40 | 0.38 | −.04 | −1.03 | 684 |  .30   |     |           |
| Model 2 |                        |       |      |      |       |     |        | .04 | .02\*\*\* |
|         | Constant               | 27.54 | 0.80 |      | 34.47 | 679 | \<.001 |     |           |
|         | Age                    |  0.02 | 0.03 |  .03 |  0.60 | 679 |  .55   |     |           |
|         | Gender–Female          | −0.57 | 0.38 | −.06 | −1.49 | 679 |  .14   |     |           |
|         | Education–High School  | −0.24 | 0.97 | −.01 | −0.25 | 679 |  .81   |     |           |
|         | Education–Some College | −0.78 | 1.00 | −.04 | −0.78 | 679 |  .44   |     |           |
|         | Education–Bachelor     |  0.86 | 0.71 |  .09 |  1.20 | 679 |  .23   |     |           |
|         | Education–Master       |  1.57 | 0.83 |  .13 |  1.89 | 679 |  .06   |     |           |
|         | Education–Doctorate    |  1.99 | 0.89 |  .17 |  2.25 | 679 |  .02   |     |           |
| Model 3 |                        |       |      |      |       |     |        | .43 | .39\*\*\* |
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
| Model 1 |                        |               |      |      |       |     |        |
|         | Constant               |  27.35        | 0.59 |      | 46.55 | 684 | \<.001 |
|         | Age (years)            |   0.06        | 0.02 |  .11 |  2.93 | 684 |  .003  |
|         | Gender–Female          |  −0.40        | 0.38 | −.04 | −1.03 | 684 |  .30   |
|         | R2                     |    .01        |      |      |       |     |        |
|         | F(2, 684)              |   4.90\*\*    |      |      |       |     |        |
| Model 2 |                        |               |      |      |       |     |        |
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
| Model 3 |                        |               |      |      |       |     |        |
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

Table 7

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

Table 8

Regressions of ACT and SAT Scores Side by Side

Nested models can go side by side, too, with the tests of the change in
fit below the coefficients.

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
negligible ([Lakens, 2017](#ref-lakensEquivalenceTestsPractical2017);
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

Table 9

Regression of ACT Scores on Age and Gender With Equivalence Tests

*Note*. *p*_(equiv) is the larger *p*-value of two one-sided tests of
whether each coefficient is within its equivalence bounds ([Lakens,
2017](#ref-lakensEquivalenceTestsPractical2017); [Schuirmann,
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

Table 10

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

Table 11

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

Table 12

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

Table 13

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

Table 14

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

Table 15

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

Table 16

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

Table 17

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

Table 18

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

Table 19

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

Table 20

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

Table 21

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

Table 22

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

Table 23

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

Table 24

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

Table 25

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

Table 26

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

Table 27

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

Table 28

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

Table 29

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

Table 30

Fit of the Tobit Model of Extramarital Affairs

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

Table 31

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

Table 32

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

Table 33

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

Table 34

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

Table 35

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

Table 36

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

fit_bayes <- rstanarm::stan_glm(
  ACT ~ age + SATV + SATQ,
  data = d,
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
| Note. Estimates are posterior medians from a Bayesian linear regression fit with rstanarm ([Goodrich](#ref-goodrichRstanarmBayesianApplied2025)[ ](#ref-goodrichRstanarmBayesianApplied2025)[et](#ref-goodrichRstanarmBayesianApplied2025)[ ](#ref-goodrichRstanarmBayesianApplied2025)[al.,](#ref-goodrichRstanarmBayesianApplied2025)[ ](#ref-goodrichRstanarmBayesianApplied2025)[2025](#ref-goodrichRstanarmBayesianApplied2025)), with 2 chains of 2,000 iterations (1,000 of them warmup). Priors: Constant ~ Normal(28.55, 12.08); Age ~ Normal(0.00, 1.27); SATV ~ Normal(0.00, 0.11); SATQ ~ Normal(0.00, 0.10). Credible intervals are equal-tailed, and pd is the probability that the coefficient has the sign of its median ([Makowski](#ref-makowskiIndicesEffectExistence2019)[ ](#ref-makowskiIndicesEffectExistence2019)[et](#ref-makowskiIndicesEffectExistence2019)[ ](#ref-makowskiIndicesEffectExistence2019)[al.,](#ref-makowskiIndicesEffectExistence2019)[ ](#ref-makowskiIndicesEffectExistence2019)[2019](#ref-makowskiIndicesEffectExistence2019)). All R̂ ≤ 1.01 and all tail effective sample sizes ≥ 400. N = 687. Mdn = posterior median; CrI = credible interval; pd = probability of direction. |  |  |  |

Table 37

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
| Note. Estimates are posterior medians from a Bayesian linear regression fit with rstanarm ([Goodrich](#ref-goodrichRstanarmBayesianApplied2025)[ ](#ref-goodrichRstanarmBayesianApplied2025)[et](#ref-goodrichRstanarmBayesianApplied2025)[ ](#ref-goodrichRstanarmBayesianApplied2025)[al.,](#ref-goodrichRstanarmBayesianApplied2025)[ ](#ref-goodrichRstanarmBayesianApplied2025)[2025](#ref-goodrichRstanarmBayesianApplied2025)), with 2 chains of 2,000 iterations (1,000 of them warmup). Priors: Constant ~ Normal(298.51, 140.82); Days ~ Normal(0.00, 48.89). Credible intervals are equal-tailed, and pd is the probability that the coefficient has the sign of its median ([Makowski](#ref-makowskiIndicesEffectExistence2019)[ ](#ref-makowskiIndicesEffectExistence2019)[et](#ref-makowskiIndicesEffectExistence2019)[ ](#ref-makowskiIndicesEffectExistence2019)[al.,](#ref-makowskiIndicesEffectExistence2019)[ ](#ref-makowskiIndicesEffectExistence2019)[2019](#ref-makowskiIndicesEffectExistence2019)). All R̂ ≤ 1.01 and all tail effective sample sizes ≥ 400. N = 180 observations (Subject: 18 clusters). Mdn = posterior median; CrI = credible interval; pd = probability of direction; SD = standard deviation; r = correlation. |  |  |  |

Table 38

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

Table 39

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

Table 40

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

Table 41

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

| Effect | dfeffect | dferror | F | p |
|----|----|----|----|----|
| English learners (%) | 1 | 193 |   2.66 |  .10  |
| Free or reduced-price meals (%) | 1 | 193 | 207.51 | \<.001 |
| School type | 2 | 193 |  79.99 | \<.001 |
| Note. F tests are design-based Wald tests of each term (Type II) of a survey-weighted linear regression, fit with the survey package ([Lumley,](#ref-lumleyAnalysisComplexSurvey2004)[ ](#ref-lumleyAnalysisComplexSurvey2004)[2004](#ref-lumleyAnalysisComplexSurvey2004)). The survey design had 3 strata, independently sampled units, sampling weights, and a finite population correction. The tests use the design-based (Taylor series linearization) covariances of the coefficients and the design’s degrees of freedom. N = 200 (sum of weights = 6,194). |  |  |  |  |

Table 42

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

Table 43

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

Table 44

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

Table 45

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
```

    Registered S3 methods overwritten by 'ivreg':
      method              from
      anova.ivreg         AER
      hatvalues.ivreg     AER
      model.matrix.ivreg  AER
      predict.ivreg       AER
      print.ivreg         AER
      print.summary.ivreg AER
      summary.ivreg       AER
      terms.ivreg         AER
      update.ivreg        AER
      vcov.ivreg          AER 

``` r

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

Table 46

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

Table 47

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

Table 48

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

Table 49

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

Table 50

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

Table 51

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

Table 52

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

Table 53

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

Table 54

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
| Model 1 |                        |               |      |      |       |     |        |
|         | Constant               |  27.35        | 0.59 |      | 46.55 | 684 | \<.001 |
|         | Age                    |   0.06        | 0.02 |  .11 |  2.93 | 684 |  .003  |
|         | Gender–Female          |  −0.40        | 0.38 | −.04 | −1.03 | 684 |  .30   |
|         | R2                     |    .01        |      |      |       |     |        |
|         | F(2, 684)              |   4.90\*\*    |      |      |       |     |        |
| Model 2 |                        |               |      |      |       |     |        |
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
| Model 3 |                        |               |      |      |       |     |        |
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

Table 55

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

Table 56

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

The generated note is a starting point. Add to it with `paste` (e.g.,
`paste(apa_note(tbl_lm), "Education was dummy coded with None as the reference group.")`),
or use `collapse = NULL` to get one sentence per element, so you can
drop or reword sentences. `apa_note` reads an attribute of the table
that dplyr functions such as `mutate` and `filter` keep but some
operations (e.g., joins) drop, so call it on the table that
`apa_parameters` returned.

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

Cowles, M., & Davis, C. (1987). The subject matter of psychology:
Volunteers. *British Journal of Social Psychology*, *26*(2), 97–102.
<https://doi.org/10.1111/j.2044-8309.1987.tb00769.x>

Cox, D. R. (1972). Regression models and life-tables. *Journal of the
Royal Statistical Society: Series B (Methodological)*, *34*(2), 187–202.
<https://doi.org/10.1111/j.2517-6161.1972.tb00899.x>

Cribari-Neto, F., & Zeileis, A. (2010). Beta regression in R. *Journal
of Statistical Software*, *34*(2), 1–24.
<https://doi.org/10.18637/jss.v034.i02>

Davis, C. (1990). Body image and weight preoccupation: A comparison
between exercising and non-exercising women. *Appetite*, *15*(1), 13–21.
<https://doi.org/10.1016/0195-6663(90)90096-Q>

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

Fox, J., Kleiber, C., & Zeileis, A. (2026). *ivreg:
Instrumental-variables regression by ’2SLS’, ’2SM’, or ’2SMM’, with
diagnostics* (Version 0.6.8) \[Computer software\].
<https://doi.org/10.32614/CRAN.package.ivreg>

Fox, J., & Monette, G. (1992). Generalized collinearity diagnostics.
*Journal of the American Statistical Association*, *87*(417), 178–183.
<https://doi.org/10.1080/01621459.1992.10475190>

Goodrich, B., Gabry, J., Ali, I., & Brilleman, S. (2025). *rstanarm:
Bayesian applied regression modeling via Stan* (Version 2.32.2)
\[Computer software\]. <https://mc-stan.org/rstanarm/>

Harel, O. (2009). The estimation of R² and adjusted R² in incomplete
data sets using multiple imputation. *Journal of Applied Statistics*,
*36*(10), 1109–1118. <https://doi.org/10.1080/02664760802553000>

Heinze, G., & Schemper, M. (2002). A solution to the problem of
separation in logistic regression. *Statistics in Medicine*, *21*(16),
2409–2419. <https://doi.org/10.1002/sim.1047>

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

Lakens, D. (2017). Equivalence tests: A practical primer for *t* tests,
correlations, and meta-analyses. *Social Psychological and Personality
Science*, *8*(4), 355–362. <https://doi.org/10.1177/1948550617697177>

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

Rossi, P. H., Berk, R. A., & Lenihan, K. J. (1980). *Money, work, and
crime: Experimental evidence*. Academic Press.
<https://doi.org/10.1016/C2013-0-11412-2>

Rubin, D. B. (1987). *Multiple imputation for nonresponse in surveys*.
Wiley. <https://doi.org/10.1002/9780470316696>

Schuirmann, D. J. (1987). A comparison of the two one-sided tests
procedure and the power approach for assessing the equivalence of
average bioavailability. *Journal of Pharmacokinetics and
Biopharmaceutics*, *15*(6), 657–680.
<https://doi.org/10.1007/BF01068419>

Smithson, M., & Verkuilen, J. (2006). A better lemon squeezer?
Maximum-likelihood regression with beta-distributed dependent variables.
*Psychological Methods*, *11*(1), 54–71.
<https://doi.org/10.1037/1082-989X.11.1.54>

Stock, J. H., & Yogo, M. (2005). Testing for weak instruments in linear
IV regression. In D. W. K. Andrews & J. H. Stock (Eds.), *Identification
and inference for econometric models: Essays in honor of Thomas
Rothenberg* (pp. 80–108). Cambridge University Press.
<https://doi.org/10.1017/CBO9780511614491.006>

Tjur, T. (2009). Coefficients of determination in logistic regression
models—A new proposal: The coefficient of discrimination. *The American
Statistician*, *63*(4), 366–372.
<https://doi.org/10.1198/tast.2009.08210>

Tobin, J. (1958). Estimation of relationships for limited dependent
variables. *Econometrica*, *26*(1), 24–36.
<https://doi.org/10.2307/1907382>

van Buuren, S., & Groothuis-Oudshoorn, K. (2011). mice: Multivariate
imputation by chained equations in R. *Journal of Statistical Software*,
*45*(3), 1–67. <https://doi.org/10.18637/jss.v045.i03>

Venables, W. N., & Ripley, B. D. (2002). *Modern applied statistics with
S* (4th ed.). Springer. <https://www.stats.ox.ac.uk/pub/MASS4/>

Wei, L. J. (1992). The accelerated failure time model: A useful
alternative to the Cox regression model in survival analysis.
*Statistics in Medicine*, *11*(14–15), 1871–1879.
<https://doi.org/10.1002/sim.4780111409>

Wong, P. P., Monette, G., & Weiner, N. I. (2001). Mathematical models of
cognitive recovery. *Brain Injury*, *15*(6), 519–530.
<https://doi.org/10.1080/02699050116774>

Yohai, V. J. (1987). High breakdown-point and high efficiency robust
estimates for regression. *The Annals of Statistics*, *15*(2), 642–656.
<https://doi.org/10.1214/aos/1176350366>
