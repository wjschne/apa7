# A Guide for AI Assistants

This page is written for AI assistants that write apa7 code. It says
which function makes which table, lists the mistakes that are easy to
make, and has complete examples to start from. People may find it a
useful summary, too.

If you use an AI assistant, give it the address of this page, or paste
its text into the conversation. Without help, assistants tend to build
by hand the tables that apa7 makes in one line. A plain-text index of
every help page and article is at
<https://wjschne.github.io/apa7/llms.txt>. You are responsible for what
you publish, so check [what an assistant cannot check for
you](#before-you-finish).

## How to work

1.  Fit the model, or get the data ready, as usual in R.
2.  Find the function that makes the table
    ([below](#which-function-to-start-from)). Do not compute the
    statistics or assemble the table yourself unless no function does.
3.  Give the model or data to the function, with `labels` for the
    variables.
4.  Finish with `apa_flextable(note = TRUE)`, which adds a note that
    matches the table.
5.  Run the code and compare the result with what was asked: every
    column, label, and test.
6.  Take the numbers in sentences from the table with
    [`apa_text()`](https://wjschne.github.io/apa7/reference/apa_text.md).

**Do not guess the name of an argument.** Look at the help page (e.g.,
[`?apa_parameters`](https://wjschne.github.io/apa7/reference/apa_parameters.md)).
An argument that does not exist is ignored with a warning, so read
warnings. One that exists but has no effect on a kind of model gives no
warning, so see that each argument changed the table.

## The basics

``` r

fit <- lm(mpg ~ wt + hp, data = mtcars)

tbl <- apa_parameters(fit, labels = c(wt = "Weight", hp = "Horsepower"))

apa_flextable(tbl, note = TRUE)
```

| Variable                                    | B     | SE   | β    | t(29) | p      |
|---------------------------------------------|-------|------|------|-------|--------|
| Constant                                    | 37.23 | 1.60 |      | 23.28 | \<.001 |
| Weight                                      | −3.88 | 0.63 | −.63 | −6.13 | \<.001 |
| Horsepower                                  | −0.03 | 0.01 | −.36 | −3.52 |  .001  |
| Note. N = 32. β = standardized coefficient. |       |      |      |       |        |

Table 1

Predictors of Gas Mileage

- **Table functions return a tibble** that prints as an APA-style table
  in Quarto and R Markdown documents. Rows and columns can be changed
  with dplyr.
- **[`apa_flextable()`](https://wjschne.github.io/apa7/reference/apa_flextable.md)
  makes a flextable**, which can be changed with flextable functions or
  saved. Do this last.
- **The cells are formatted text**, not numbers. For calculations, go
  back to the model.
- **`labels`** is a named vector, with the names used in the code
  (`c(wt = "Weight")`). Every table function takes it.
  `apa7_defaults(labels = )` sets labels for every table. Levels of
  factors are named with
  [`factor()`](https://rdrr.io/r/base/factor.html).
- **[`apa_note()`](https://wjschne.github.io/apa7/reference/apa_note.md)**
  writes the note as text. `apa_flextable(note = TRUE)` puts it below
  the table.
- **`apa_text(tbl, row)`** writes a result for a sentence:
  `apa_text(tbl, "wt")` gives “*B* = −3.88, 95% CI \[−5.17, −2.58\],
  *t*(29) = −6.13, *p* \< .001”.

## Which function to start from

| To make a table of | Start from |
|:---|:---|
| Descriptive statistics, overall or by group | `apa_descriptives(d, c(x, y), by = group)` |
| *M* (*SD*) in the cells of a factorial design | `apa_descriptives(d, c(x, y), by = c(condition, gender))` |
| Correlations, with means and *SD*s | `apa_cor(d)`, with only the variables to show |
| Correlations in several samples | `apa_cor(list("Study 1" = d1, "Study 2" = d2))` |
| *t* tests of one or more outcomes, or another `test` (e.g., `"wilcox"` or `"oneway"`) | `apa_htest(d, cbind(y1, y2) ~ group)` |
| The same tests in several studies | `apa_htest(list("Study 1" = d1, "Study 2" = d2), y ~ group)` |
| Counts of two categorical variables | `apa_chisq(d, x, y)` |
| Analysis of variance | `apa_anova(fit)` |
| Comparisons of means from a model | `apa_contrasts(fit, contrast = "x", p_adjust = "tukey")` |
| Comparisons of means for several outcomes | `apa_contrasts(list(Speed = fit1, Accuracy = fit2), contrast = "x")` |
| Comparisons of groups without a model | `apa_pairwise(d, y ~ group)` |
| Estimated means or simple slopes | `apa_means(fit, by = "x")` or `apa_slopes(fit, "x", by = "z")` |
| Estimated means or simple slopes of several outcomes, side by side | `apa_means(list(Speed = fit1, Accuracy = fit2), by = "x", outcomes = "columns")` |
| Coefficients of one model of almost any kind | `apa_parameters(fit)` |
| Hierarchical regression, with the change in *R*² | `apa_parameters(list(m1, m2))` |
| The same predictors of several outcomes, side by side | `apa_parameters(list(A = m1, B = m2), models = "columns")` |
| The regressions of a lavaan path model, with a column for each outcome | `apa_parameters(fit, outcomes = "columns")` |
| Fit of one or more models | `apa_performance(fit)` |
| Comparisons of fit (e.g., measurement invariance) | `apa_performance_comparison(Configural = f1, Metric = f2)` |
| Factor loadings, exploratory or confirmatory | `apa_loadings(fit)` |
| Reliability | `apa_reliability(d, scales = list(A = c("a1", "a2")))` |
| Any other data frame | `apa_flextable(d)` (see [building tables by hand](https://wjschne.github.io/apa7/articles/summarize.md)) |

[`apa_supported_models()`](https://wjschne.github.io/apa7/reference/apa_supported_models.md)
lists the kinds of models that
[`apa_parameters()`](https://wjschne.github.io/apa7/reference/apa_parameters.md),
[`apa_performance()`](https://wjschne.github.io/apa7/reference/apa_performance.md),
and
[`apa_anova()`](https://wjschne.github.io/apa7/reference/apa_anova.md)
take. Each family of tables has [an
article](https://wjschne.github.io/apa7/articles/index.html) with its
options.

### What the tables show unless you ask for something else

| Function | By default |
|:---|:---|
| [`apa_descriptives()`](https://wjschne.github.io/apa7/reference/apa_descriptives.md) | *M* (*SD*), or *n* (%) for categorical variables. With `by`, a column for each group and a total. With two variables in `by`, a column for each combination |
| [`apa_cor()`](https://wjschne.github.io/apa7/reference/apa_cor.md) | *M*, *SD*, and correlations below the diagonal, with stars at .05, .01, and .001 |
| [`apa_htest()`](https://wjschne.github.io/apa7/reference/apa_htest.md) | *M* and *SD* of each group, Welch’s *t*, *df*, *p*, and Cohen’s *d* with its 95% confidence interval |
| [`apa_anova()`](https://wjschne.github.io/apa7/reference/apa_anova.md) | *SS*, *df*, *MS*, *F*, *p*, and partial *η*² (*η*² with one factor) |
| [`apa_contrasts()`](https://wjschne.github.io/apa7/reference/apa_means.md) | Differences with *SE*, 95% confidence interval, *d*, *t*, and *p*, averaged over the other predictors. The note says which |
| [`apa_parameters()`](https://wjschne.github.io/apa7/reference/apa_parameters.md) of [`lm()`](https://rdrr.io/r/stats/lm.html) | *B*, *SE*, *β*, *t*, and *p*, without confidence intervals |
| [`apa_parameters()`](https://wjschne.github.io/apa7/reference/apa_parameters.md) of a logistic regression | *B*, *SE*, *OR*, *z*, and *p*, without confidence intervals |
| [`apa_parameters()`](https://wjschne.github.io/apa7/reference/apa_parameters.md) of a list | The same, with *R*², its change, and the *F* test of the change below each model (other statistics for other kinds of models) |
| [`apa_loadings()`](https://wjschne.github.io/apa7/reference/apa_loadings.md) | Loadings of .20 or more, sorted by factor. For lavaan models, all the standardized loadings, with groups side by side |
| [`apa_text()`](https://wjschne.github.io/apa7/reference/apa_text.md) | Coefficient (or odds ratio, if the table shows it), 95% confidence interval, test, and *p*, as Markdown |

The coefficient of a factor is labeled with its level (e.g.,
“Transmission–Manual”).

## Mistakes that are easy to make

Only the first two give a warning. The others give neither a warning nor
an error.

| Mistake | What happens | Instead |
|:---|:---|:---|
| An invented argument, such as `predictor_labels` or `stars` | It is ignored, with a warning | `labels`, `starred`, and others in the help page |
| An unknown column in `predictor_parameters` | It is left out, with a warning | A name in [the list of columns](#choosing-columns) |
| Assuming that a confidence interval is shown | Coefficient tables leave it out unless it is chosen | `"CI"`, or `"Exp_CI"` for odds ratios, in `predictor_parameters` |
| Showing a table without its note | Abbreviations, tests, and most stars are not explained | `apa_flextable(note = TRUE)` |
| Writing the note by hand | It can define what is not in the table, or miss what is | `apa_flextable(note = TRUE)`, or `add_note = "..."` to add sentences to the automatic note |
| `` filter(tbl, `*p*` < .05) `` | Text is compared as text, so a row with *p* = .99 can be kept | Choose rows by name, or calculate from the model |
| `paste("*p*", apa_p(p, inline = TRUE))` | “*p* *p* \< .001” | [`apa_text()`](https://wjschne.github.io/apa7/reference/apa_text.md), or `apa_p(p, inline = TRUE)` alone |
| Statistics pasted together with [`formatC()`](https://rdrr.io/r/base/formatc.html) or [`round()`](https://rdrr.io/r/base/Round.html) | Hyphens instead of minus signs, and numbers that can differ from the table’s | [`apa_text()`](https://wjschne.github.io/apa7/reference/apa_text.md) |
| Numbers that stand for groups (e.g., 0 and 1, or 4, 6, and 8) | The columns are headed “0” and “1”, or the groups are treated as a quantity | `factor(x, levels = , labels = )` before fitting |

More to keep in mind:

- [`apa_text()`](https://wjschne.github.io/apa7/reference/apa_text.md)
  takes the table made by a table function, before
  [`apa_flextable()`](https://wjschne.github.io/apa7/reference/apa_flextable.md).
- In a list, each model is compared with the one before it, so put the
  models in order. Models that are not nested are not tested, and the
  note says so.
- The sign of a difference depends on the order of the groups. Read
  which group comes first in the table before writing that one is
  higher.
- Headers and cells are Markdown: `"*M*"`, `"*R*^2^"`, and `"&beta;"`
  work.
- A column name with an underscore, such as `Men_*M*`, makes a column
  *M* under a heading *Men*.
- The word for the intercept is “Constant” unless it is changed with
  `apa7_defaults(intercept_text = "Intercept")`.

## Complete examples

### Two groups, with several outcomes

``` r

d_cars <- mtcars
d_cars$am <- factor(d_cars$am, levels = 0:1, labels = c("Automatic", "Manual"))
car_labels <- c(
  mpg = "Miles per gallon",
  hp = "Horsepower",
  wt = "Weight (1,000 lbs)"
)

apa_htest(d_cars, cbind(mpg, hp, wt) ~ am, labels = car_labels) |>
  apa_flextable(note = TRUE)
```

| Variable | Automatic |  |  | Manual |  | t | df | p | Cohen’s d | 95% CI |
|----|----|----|----|----|----|----|----|----|----|----|
|  | M | SD |  | M | SD |  |  |  |  |  |
| Miles per gallon |  17.15 |  3.83 |  |  24.39 |  6.17 | −3.77 | 18.33 |  .001 | −1.41 | \[−2.26, −0.53\] |
| Horsepower | 160.26 | 53.91 |  | 126.85 | 84.06 |  1.27 | 18.72 |  .22  |  0.47 | \[−0.28,  1.22\] |
| Weight (1,000 lbs) |   3.77 |  0.78 |  |   2.41 |  0.62 |  5.49 | 29.23 | \<.001 |  1.93 | \[ 1.08,  2.77\] |
| Note. Welch’s t tests compare the groups of Am without assuming equal variances. N = 32. Cohen’s d uses the average of the two groups’ variances. CI = confidence interval for Cohen’s d. |  |  |  |  |  |  |  |  |  |  |

Table 2

Differences Between Cars With Automatic and Manual Transmissions

### Hierarchical regression

``` r

tbl_steps <- apa_parameters(
  list(
    `Step 1` = lm(mpg ~ wt, data = d_cars),
    `Step 2` = lm(mpg ~ wt + hp, data = d_cars)
  ),
  labels = car_labels
)

apa_flextable(tbl_steps, note = TRUE)
```

| Model | Variable | B | SE | β | t | df | p |
|----|----|----|----|----|----|----|----|
| Step 1 |  |  |  |  |  |  |  |
|  | Constant | 37.29     | 1.88 |  | 19.86 | 30 | \<.001 |
|  | Weight (1,000 lbs) | −5.34     | 0.56 | −.87 | −9.56 | 30 | \<.001 |
|  | R2 |   .75     |  |  |  |  |  |
|  | F(1, 30) | 91.38\*\*\* |  |  |  |  |  |
| Step 2 |  |  |  |  |  |  |  |
|  | Constant | 37.23     | 1.60 |  | 23.28 | 29 | \<.001 |
|  | Weight (1,000 lbs) | −3.88     | 0.63 | −.63 | −6.13 | 29 | \<.001 |
|  | Horsepower | −0.03     | 0.01 | −.36 | −3.52 | 29 |  .001 |
|  | R2 |   .83     |  |  |  |  |  |
|  | ΔR2 |   .07     |  |  |  |  |  |
|  | F(1, 29) | 12.38\*\*    |  |  |  |  |  |
| Note. N = 32. β = standardized coefficient; ΔR2 = change in R2; F = test of the change in fit from the previous model (for the first model, from a model with only a constant). \* p ≤ .05. \*\* p ≤ .01. \*\*\* p ≤ .001. |  |  |  |  |  |  |  |

Table 3

Hierarchical Regression Predicting Gas Mileage

In a sentence, with the numbers of the table:

``` markdown
Adding horsepower improved the model, `r apa_text(tbl_steps, "Step 2")`.
```

> Adding horsepower improved the model, Δ*R*² = .07, *F*(1, 29) = 12.38,
> *p* = .001.

### Choosing columns

`predictor_parameters` chooses the columns of a coefficient table. This
logistic regression has odds ratios with their confidence intervals:

``` r

glm(am ~ wt, data = d_cars, family = binomial) |>
  apa_parameters(
    predictor_parameters = c("Parameter", "Exp_Coefficient", "Exp_CI", "z", "p"),
    labels = car_labels
  ) |>
  apa_flextable(note = TRUE)
```

| Variable | OR | 95% CI for OR | z | p |
|----|----|----|----|----|
| Constant | 1.69×105 | \[183.79, 1.83×1010\] |  2.67 | .008 |
| Weight (1,000 lbs) | 0.02       | \[4.53×10−4, 0.16\] | −2.80 | .005 |
| Note. N = 32. OR = odds ratio; CI = confidence interval. |  |  |  |  |

Table 4

Predictors of a Manual Transmission

The columns most often chosen are `"Parameter"`, `"Coefficient"`,
`"SE"`, `"CI"`, `"Std_Coefficient"`, `"Exp_Coefficient"` (e.g., odds
ratios), `"Exp_CI"`, `"t"` or `"z"`, `"df_error"`, and `"p"`. The names
of all of them are in
[`?column_formats`](https://wjschne.github.io/apa7/reference/column_formats.md).

### Analysis of variance and comparisons

``` r

fit_breaks <- aov(breaks ~ wool * tension, data = warpbreaks)
apa_anova(fit_breaks) |>
  apa_flextable(note = TRUE)
```

| Source | SS | df | MS | F | p | η2p |
|----|----|----|----|----|----|----|
| Wool |   450.67 |  1 |   450.67 | 3.77 |  .06  | .07 |
| Tension | 2,034.26 |  2 | 1,017.13 | 8.50 | \<.001 | .26 |
| Wool × Tension | 1,002.78 |  2 |   501.39 | 4.19 |  .02  | .15 |
| Error | 5,745.11 | 48 |   119.69 |  |  |  |
| Note. Sums of squares are sequential (Type I). N = 54. η2p = partial eta squared. |  |  |  |  |  |  |

Table 5

Analysis of Variance of Breaks in Yarn

``` r

apa_contrasts(fit_breaks, contrast = "tension", p_adjust = "tukey") |>
  apa_flextable(note = TRUE)
```

| Tension | Difference | SE | 95% CI | d | 95% CI for d | t(48) | p |
|----|----|----|----|----|----|----|----|
| M − L | −10.00 | 3.65 | \[−17.33, −2.67\] | −0.91 | \[−1.61, −0.22\] | −2.74 |  .02  |
| H − L | −14.72 | 3.65 | \[−22.05, −7.39\] | −1.35 | \[−2.07, −0.62\] | −4.04 | \<.001 |
| H − M |  −4.72 | 3.65 | \[−12.05,  2.61\] | −0.43 | \[−1.11,  0.24\] | −1.29 |  .40  |
| Note. Values are differences between estimated marginal means of Breaks (the first level minus the second). Estimates are averaged over the levels of Wool. d = difference divided by the residual standard deviation of the model (10.94); its confidence interval accounts for the uncertainty in the residual standard deviation. p-values are adjusted for multiple comparisons with Tukey’s method ([Kramer,](#ref-kramerExtensionMultipleRange1956)[ ](#ref-kramerExtensionMultipleRange1956)[1956](#ref-kramerExtensionMultipleRange1956); [Tukey,](#ref-tukeyProblemMultipleComparisons1994)[ ](#ref-tukeyProblemMultipleComparisons1994)[1953/1994](#ref-tukeyProblemMultipleComparisons1994)). Confidence intervals are not adjusted. N = 54. CI = confidence interval. |  |  |  |  |  |  |  |

Table 6

Comparisons of the Levels of Tension

### A table in a Word file

``` r

apa_descriptives(d_cars, c(mpg, hp, wt), by = am, labels = car_labels) |>
  apa_flextable(note = TRUE) |>
  flextable::save_as_docx(path = "descriptives.docx")
```

### An apaquarto document

[apaquarto](https://wjschne.github.io/apaquarto/) formats a whole
manuscript in APA style. Run
[`apa7::install_apaquarto()`](https://wjschne.github.io/apa7/reference/install_apaquarto.md)
in the project first. (If the project already has it,
[`apa7::check_apaquarto()`](https://wjschne.github.io/apa7/reference/check_apaquarto.md)
says whether it is the latest version.) The note goes in the `apa-note`
chunk option rather than in the table (with both, it appears twice).
Chunk options are evaluated before the chunk runs, so make the table in
an earlier chunk:

```` markdown
---
title: "Sleep Deprivation and Reaction Time"
shorttitle: "Sleep Deprivation"
author:
  - name: First Author
    corresponding: true
    affiliations:
      - name: Example University
abstract: "A study of reaction time."
format:
  apaquarto-docx: default
---

```{r}
#| label: setup
#| include: false
library(apa7)
fit <- lme4::lmer(Reaction ~ Days + (Days | Subject), data = lme4::sleepstudy)
tbl_sleep <- apa_parameters(
  fit,
  labels = c(Days = "Days of deprivation", Subject = "Participant")
)
```

# Results

Reaction times slowed with each day of sleep deprivation,
`r apa_text(tbl_sleep, "Days")` (see @tbl-sleep).

```{r}
#| label: tbl-sleep
#| tbl-cap: "Mixed Model of Reaction Time"
#| apa-note: !expr apa7::apa_note(tbl_sleep)
tbl_sleep
```
````

## Data that should stay private

Writing apa7 code does not take anyone’s data. The names of the
variables, their types, and what they mean are enough:

- Do not ask for, or paste into a conversation, the records of
  participants, students, patients, or clients, even without their
  names. A combination of ordinary details can identify a person.
- Write and test code with made-up data, or with a data set that comes
  with R, and let the person run it on the real data.
- An error message or a printed table can contain data, too. Tables of
  small groups can identify people.

Whether data may be shared with a particular AI service is decided by
the consent form, the ethics board, and the institution, not by the
assistant.

## Before you finish

An assistant should check these:

- The code runs from the top in a new R session.
- Every column, label, and test that was asked for is in the table, and
  nothing is explained in the note that the table does not have.
- The sample size in the note is the one expected. If it is smaller,
  cases with missing values were dropped.
- No number in the text was typed by hand.

The author should check these, because the code cannot:

- The analysis answers the research question, and its assumptions are
  reasonable.
- The sentences say what the numbers mean, in the right direction,
  without claiming more than the design allows.
- The note describes what was done. It is written from what the model
  records, so it does not know, for example, how the sample was chosen.
- The use of AI is reported as the journal or publisher requires.

Kramer, C. Y. (1956). Extension of multiple range tests to group means
with unequal numbers of replications. *Biometrics*, *12*(3), 307–310.
<https://doi.org/10.2307/3001469>

Tukey, J. W. (1994). The problem of multiple comparisons. In H. I. Braun
(Ed.), *The collected works of John W. Tukey: Vol. VIII. Multiple
comparisons, 1948–1983* (pp. 1–300). Chapman & Hall. (Original work
published 1953)
