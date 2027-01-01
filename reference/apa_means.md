# Estimated marginal means, contrasts, and slopes tables

Makes APA-style tables of estimated marginal means, contrasts between
them (e.g., pairwise comparisons after an ANOVA), and simple slopes
(e.g., to probe a moderation effect), computed with the
[modelbased](https://easystats.github.io/modelbased/) package.

## Usage

``` r
apa_means(
  fit,
  by = NULL,
  ...,
  letters = FALSE,
  letters_alpha = 0.05,
  p_adjust = "none",
  outcomes = c("rows", "columns"),
  starred = NA,
  bolded = NA,
  column_formats = NULL,
  format_variable_names = TRUE,
  labels = NULL
)

apa_contrasts(
  fit,
  contrast = NULL,
  by = NULL,
  ...,
  effect_size = NULL,
  sd = NULL,
  equivalence = NULL,
  equivalence_units = c("raw", "sd"),
  contrasts = c("rows", "columns"),
  starred = NA,
  bolded = NA,
  column_formats = NULL,
  format_variable_names = TRUE,
  labels = NULL
)

apa_slopes(
  fit,
  trend = NULL,
  by = NULL,
  ...,
  johnson_neyman = NULL,
  outcomes = c("rows", "columns"),
  starred = NA,
  bolded = NA,
  column_formats = NULL,
  format_variable_names = TRUE,
  labels = NULL
)
```

## Arguments

- fit:

  a model, or output of
  [`modelbased::estimate_means()`](https://easystats.github.io/modelbased/reference/estimate_means.html)
  (for `apa_means()`),
  [`modelbased::estimate_contrasts()`](https://easystats.github.io/modelbased/reference/estimate_contrasts.html)
  (for `apa_contrasts()`), or
  [`modelbased::estimate_slopes()`](https://easystats.github.io/modelbased/reference/estimate_slopes.html)
  (for `apa_slopes()`). `apa_means()` and `apa_contrasts()` also take
  `emmGrid` objects from the emmeans package, and all three take the
  output of the marginaleffects package (see Details). Can also be a
  list of any of these, one for each of several outcomes (e.g.,
  `list(Speed = fit1, Accuracy = fit2)`; see **Several outcomes**).

- by:

  variables whose levels (or values) the estimates are computed at
  (e.g., `by = Species`, `by = c(am, cyl)`, `by = "hp=[sd]"`, or
  `by = list(hp = "[sd]")`). Variable names can be quoted or unquoted,
  but values (e.g., `"hp=[fivenum]"`) must be quoted. In `apa_means()`
  and `apa_slopes()`, the last variable labels the rows and the others
  get heading rows; in `apa_contrasts()`, all of them get heading rows.
  Passed to the modelbased function.

- ...:

  other arguments passed to the modelbased function when `fit` is a
  model (e.g., `p_adjust = "holm"`, `predict = "link"`, or
  `estimate = "average"`)

- letters:

  in `apa_means()`, whether to mark which means differ with superscript
  letters (see **Letters**). The default is `FALSE`. Needs a model.

- letters_alpha:

  in `apa_means()`, the significance level of the tests that `letters`
  shows. The default is .05. It does not depend on `ci`.

- p_adjust:

  in `apa_means()`, how the *p*-values of the tests that `letters` shows
  are adjusted for multiple comparisons (e.g., `"tukey"` or `"holm"`),
  as in
  [`modelbased::estimate_contrasts()`](https://easystats.github.io/modelbased/reference/estimate_contrasts.html).
  The default is `"none"`. In `apa_contrasts()`, `p_adjust` is given in
  `...`.

- outcomes:

  in `apa_means()` and `apa_slopes()` with a list of models, whether the
  outcomes are in `"rows"` (default), under headings, or side by side in
  `"columns"`

- starred:

  columns to which significance stars are added (e.g., `"p"` or
  `"Estimate"`)

- bolded:

  columns that are bolded when *p* \\\le\\ .05

- column_formats:

  [`column_formats()`](https://wjschne.github.io/apa7/reference/column_formats.md)
  object. If `NULL` (default), the defaults are used. The estimate
  column is named `"Estimate"`.

- format_variable_names:

  if `TRUE` (default), variable names are formatted (e.g.,
  `"Sepal.Length"` becomes "Sepal length"). Factor levels are shown as
  they are.

- labels:

  named character vector of variable labels, named by the variables
  (e.g., `c(negemot = "Negative emotions")`), used as written in the
  table, headings, and note, whether or not other names are formatted.
  They are added to the default labels set with
  [`apa7_defaults()`](https://wjschne.github.io/apa7/reference/apa7_defaults.md)
  (`labels`, or the `labels` of `column_formats`), and replace them for
  the variables they name.

- contrast:

  variable whose levels (or values) are compared (e.g.,
  `contrast = cyl`), quoted or unquoted. Passed to
  [`modelbased::estimate_contrasts()`](https://easystats.github.io/modelbased/reference/estimate_contrasts.html).

- effect_size:

  in `apa_contrasts()`, whether to add Cohen's *d* and its confidence
  interval. If `NULL` (default), *d* is added when it can be computed
  (models of continuous outcomes with an identity link, such as
  [`lm()`](https://rdrr.io/r/stats/lm.html), or any model when `sd` is
  given). If `TRUE`, an error is given when it cannot be computed.

- sd:

  in `apa_contrasts()`, the standard deviation that differences are
  divided by to compute Cohen's *d*. If `NULL` (default), the model's
  residual standard deviation is used (not for mixed models or emmeans
  output).

- equivalence:

  in `apa_contrasts()`, equivalence bounds: a single number *x* for
  \\-x\\ and \\x\\ (for ratios, 1/*x* and *x*), or two numbers for the
  lower and upper bounds (e.g., `c(-1, 3)`). `NULL` (default) means no
  equivalence tests. See **Equivalence tests**.

- equivalence_units:

  units of the bounds: `"raw"` (default) for the units of the
  differences, or `"sd"` for standard deviations (i.e., bounds of
  Cohen's *d*)

- contrasts:

  in `apa_contrasts()` with a list of models, whether the contrasts are
  in `"rows"` (default) or side by side in `"columns"` (not with `by`)

- trend:

  continuous predictor whose slopes are estimated (e.g., `trend = wt`),
  quoted or unquoted. For the slopes of a curve (e.g.,
  `y ~ x + I(x^2)`), put the predictor in `by`, too, with the values at
  which its slope is estimated (e.g.,
  `trend = "x", by = "x = c(1, 5, 10)"`). Passed to
  [`modelbased::estimate_slopes()`](https://easystats.github.io/modelbased/reference/estimate_slopes.html).

- johnson_neyman:

  in `apa_slopes()`, whether the note gives the Johnson-Neyman
  intervals. If `NULL` (default), they are given when they can be
  computed (see Details). If `TRUE`, an error is given when they cannot
  be computed.

## Value

`apa7_tbl` (tibble)

## Details

`fit` is either a model or the output of
[`modelbased::estimate_means()`](https://easystats.github.io/modelbased/reference/estimate_means.html),
[`modelbased::estimate_contrasts()`](https://easystats.github.io/modelbased/reference/estimate_contrasts.html),
or
[`modelbased::estimate_slopes()`](https://easystats.github.io/modelbased/reference/estimate_slopes.html).
With a model, `by`, `contrast`, `trend`, and the arguments in `...`
(e.g., `p_adjust`) are passed to the modelbased function, so
`apa_contrasts(fit, contrast = "group", p_adjust = "holm")` is the same
as
`apa_contrasts(modelbased::estimate_contrasts(fit, contrast = "group", p_adjust = "holm"))`.

`apa_means()` and `apa_contrasts()` also take the output of the
[emmeans](https://rvlenth.github.io/emmeans/) package:
[`emmeans::emmeans()`](https://rvlenth.github.io/emmeans/reference/emmeans.html)
for means, and [`pairs()`](https://rdrr.io/r/graphics/pairs.html) or
[`emmeans::contrast()`](https://rvlenth.github.io/emmeans/reference/contrast.html)
for contrasts. From `emmeans::emmeans(fit, pairwise ~ group)`, which has
both, each function takes its part. The table keeps the choices made in
emmeans: the scale (`type = "response"` gives contrasts of models with a
log or logit link as ratios or odds ratios), the confidence level, and
the adjustment for multiple comparisons, which emmeans applies to the
confidence intervals as well as the *p*-values.
[`apa_note()`](https://wjschne.github.io/apa7/reference/apa_note.md)
names the methods that were used, which can differ from the one asked
for (e.g., with Holm's method, emmeans adjusts the intervals with the
Bonferroni correction). emmeans output does not include the model, so
Cohen's *d* is shown only when `sd` is given, and variables are labeled
only by `labels` (not by the `"label"` attributes of the data). Output
of
[`emmeans::emtrends()`](https://rvlenth.github.io/emmeans/reference/emtrends.html)
and
[`emmeans::eff_size()`](https://rvlenth.github.io/emmeans/reference/eff_size.html),
one-sided tests, and equivalence tests are not supported.

The functions also take the output of the
[marginaleffects](https://marginaleffects.com/) package: `predictions()`
and `avg_predictions()` in `apa_means()`, `comparisons()` and
`avg_comparisons()` in `apa_contrasts()`, and `slopes()` and
`avg_slopes()` in `apa_slopes()`. Tests of hypotheses go in
`apa_contrasts()`: estimates computed with a `hypothesis` (e.g.,
`hypothesis = ~pairwise`), and the output of `hypotheses()`, which can
also adjust the tests for multiple comparisons (e.g.,
`hypotheses(x, multcomp = "holm")`). The names of `hypothesis` label its
equations. In equations such as `"b1 = b2"`, the table names the
estimates only when they are tested with `hypotheses()`, which keeps
them. Comparisons are in parentheses after the variable when the table
has several variables (e.g., "Treatment (1 \\-\\ 0)"). Variables in `by`
or `datagrid()` get heading rows, except that slopes of a single
variable are labeled by the values of the last one. The estimates and
tests are those of marginaleffects, which uses the normal distribution
(*z*) even for [`lm()`](https://rdrr.io/r/stats/lm.html) models, unless
the degrees of freedom are set (e.g.,
`avg_slopes(fit, df = insight::get_df(fit))` gives *t* tests, as in
`apa_slopes(fit, trend = "x")`).
[`apa_note()`](https://wjschne.github.io/apa7/reference/apa_note.md)
says so, and also which cases the estimates were averaged over, the
values at which other predictors were held, and whether standard errors
are robust. Cohen's *d* is added only for differences between levels of
categorical variables, unless `effect_size = TRUE` or `sd` is given.

Ratios from marginaleffects go in `apa_contrasts()`: risk ratios (*RR*)
and other ratios of averages
(`comparison = "lnratioavg", transform = "exp"`), odds ratios
(`comparison = "lnoravg", transform = "exp"`, or
`type = "link", transform = "exp"` for models with a logit link), and
ratios of predictions (`hypothesis = ratio ~ pairwise`). With
`comparison = "ratio"`, marginaleffects tests whether ratios are 0, not
1, so the table leaves out those tests, with a warning. The categories
of the outcome of ordinal and multinomial models (e.g.,
[`MASS::polr()`](https://rdrr.io/pkg/MASS/man/polr.html),
[`ordinal::clm()`](https://rdrr.io/pkg/ordinal/man/clm.html), and
[`nnet::multinom()`](https://rdrr.io/pkg/nnet/man/multinom.html)) get
heading rows, or label the rows when there is nothing else to label
them. Elasticities, other transformed estimates, models with several
outcomes, joint tests, equivalence tests, and the intervals of
`inferences()` are not supported. Models with variable names that are
not syntactic (e.g., `` `Partner Status` ``) give an error, because
marginaleffects computes wrong standard errors for them.

Rows are labeled by the levels of the last focal variable (in
`apa_means()`), by the levels compared (in `apa_contrasts()`, e.g., "6
\\-\\ 4"), or by the levels of the moderator (in `apa_slopes()`). Any
other variables in `by` get heading rows, with the rows below them
indented. Numeric levels (e.g., values of a continuous moderator) are
rounded to 2 decimals.

Ordinal and multinomial models (e.g.,
[`MASS::polr()`](https://rdrr.io/pkg/MASS/man/polr.html),
[`ordinal::clm()`](https://rdrr.io/pkg/ordinal/man/clm.html), and
[`nnet::multinom()`](https://rdrr.io/pkg/nnet/man/multinom.html)) have
estimates for each category of the outcome. Each category is a heading
over its rows, or has a row of its own when there is one slope for each.
`apa_contrasts()` compares levels within each category, and `p_adjust`
adjusts for the comparisons that are shown.

If `contrast` is a numeric variable without values (e.g.,
`contrast = "x"`, not `contrast = "x=[sd]"`) and `by` is given,
`apa_contrasts()` compares the slopes of that variable across the levels
of `by`. Contrasts that are not between two levels (e.g.,
`comparison = "poly"`, or `"b1=b2"`) have the names that modelbased
gives them.

With `transform = TRUE` and a model of a logarithm (e.g.,
`lm(log(y) ~ x)`), `apa_means()` shows means on the original scale of
the outcome, `apa_contrasts()` shows ratios of those means (e.g., "6 /
4"), and `apa_slopes()` shows the factor by which the outcome is
multiplied for a one-unit increase in the predictor. The tests are those
of the log scale. For `log(y + 1)`, use `transform = exp` to show ratios
of `y + 1`. In models with a log or logit link,
`predict = "link", transform = exp` gives ratios or odds ratios.
Differences and slopes of other transformations (e.g., `sqrt(y)`) cannot
be transformed back.

Values set with a modelbased shortcut are named, with the value in
parentheses: `"x=[sd]"` (or `"x=[meansd]"`) gives "\\-\\1*SD*", "*M*",
and "+1*SD*"; `"x=[mad]"` gives "\\-\\1*MAD*", "*Mdn*", and "+1*MAD*";
`"x=[fivenum]"` gives "Min", "*Q*~1~", "*Mdn*", "*Q*~3~", and "Max";
`"x=[quartiles]"` gives "*Q*~1~", "*Mdn*", and "*Q*~3~"; and
`"x=[minmax]"` gives "Min" and "Max". Contrasts between such values
(e.g., `contrast = "x=[sd]"`) are labeled by name (e.g., "+1*SD* \\-\\
*M*"), and the note gives the values. With a model, a numeric variable
named in `by` without values (e.g., `by = "x"`) is set to its mean and 1
*SD* above and below it, as with `by = "x=[sd]"` (rather than the
modelbased default of 10 values, which suits plots better than tables).

[`apa_note()`](https://wjschne.github.io/apa7/reference/apa_note.md)
says what the values are, how the other predictors were held constant,
on which scale the estimates are (for models with a link function, such
as logistic regression), which level was subtracted from which, and how
*p*-values were adjusted for multiple comparisons.

In `apa_contrasts()`, contrasts from models of continuous outcomes with
an identity link (e.g., [`lm()`](https://rdrr.io/r/stats/lm.html) and
[`aov()`](https://rdrr.io/r/stats/aov.html)) get Cohen's *d* with its
confidence interval: each difference divided by the model's residual
standard deviation (\\\hat{\sigma}\\), as in
[`emmeans::eff_size()`](https://rvlenth.github.io/emmeans/reference/eff_size.html).
The interval accounts for the uncertainty in \\\hat{\sigma}\\. For mixed
models, there is no single right standard deviation to divide by, so *d*
is shown only when it is given with `sd` (e.g., the square root of the
sum of the variance components and the residual variance). *d* is not
computed for logistic and other generalized linear models.

In `apa_slopes()`, when the slope of `trend` depends on a single
continuous moderator in `by` through a two-way interaction (e.g.,
`lm(y ~ x * m)`), the note gives the Johnson-Neyman intervals (Johnson &
Neyman, 1936): the values of the moderator, within its observed range,
at which the slope is significant. The boundaries are computed exactly
from the coefficients and their covariance matrix (the values of the
moderator at which the slope's test statistic equals its critical
value), with *t* and the residual degrees of freedom for
[`lm()`](https://rdrr.io/r/stats/lm.html) models and for generalized
linear models whose dispersion is estimated (e.g., Gamma), and the
normal distribution for other models (e.g., mixed models, and logistic
and Poisson regression). For models with a link function (e.g.,
[`glm()`](https://rdrr.io/r/stats/glm.html),
[`lme4::glmer()`](https://rdrr.io/pkg/lme4/man/glmer.html), and
[`glmmTMB::glmmTMB()`](https://rdrr.io/pkg/glmmTMB/man/glmmTMB.html)),
the intervals are computed on the link scale (e.g., log odds), where the
slope depends linearly on the moderator, and the note says so. The
slopes in the table may be on the response scale, where their tests can
differ. The intervals are not computed for models with several linear
predictors (e.g., ordinal, multinomial, or zero-inflated models), or
when the slope also depends on other variables (e.g., a three-way
interaction).

Bayesian models are not yet supported.

## Several outcomes

All three functions take a list of models, one for each outcome. Each
outcome is a heading over its rows, or has a row of its own if there is
only one contrast or one slope. The outcomes have the names of the list,
or else the names of the models' outcomes.

In `apa_means()` and `apa_slopes()`, `outcomes = "columns"` puts the
outcomes side by side, with only the mean and its standard error, or the
slope, its standard error, and its *p*-value. The models must then have
the same rows. If values such as 1 *SD* above the mean differ because
the outcomes have different cases, the note gives the values for each
outcome. In `apa_contrasts()`, `contrasts = "columns"` puts the
contrasts side by side, with a row for each outcome, and shows only the
difference, *d*, and the *p*-value.

The estimates and tests are those of each model alone. `p_adjust`
adjusts within each outcome, not for the number of outcomes, and
`letters` compares means within each outcome, as the note says. The
models must have estimates of the same kind (e.g., not means in one and
probabilities in another). In
[`apa_text()`](https://wjschne.github.io/apa7/reference/apa_text.md),
name the outcome first (e.g., `c("Speed", "B - A")`).

## Letters

With `letters = TRUE`, `apa_means()` puts superscript letters after the
means. Two means that share a letter do not differ significantly (*p* \>
`letters_alpha`), and two means that do not share a letter do. The tests
are those of `apa_contrasts()` with the same arguments, where the last
variable in `by` is the `contrast`. Means are compared only with the
others under the same heading, and the letters start again at a under
each heading. The tests are not adjusted for multiple comparisons unless
`p_adjust` is given. With headings, `p_adjust = "tukey"` adjusts for the
comparisons under each heading, and most other methods (e.g., `"holm"`)
adjust for all of the comparisons in the table.

Sharing a letter does not show that two means are equal. To show that a
difference is too small to matter, use an equivalence test. Letters are
not available for continuous variables or for models with outcome
categories (e.g., ordinal and multinomial models).

## Equivalence tests

With `equivalence`, `apa_contrasts()` adds a test of whether each
difference is too small to matter: two one-sided tests (Schuirmann,
1987; Lakens, 2017) of whether it is above the lower bound and below the
upper bound. The column *p*~equiv~ has the larger of their two
*p*-values, so a small value supports equivalence. Choose the bounds
before seeing the data. The bounds apply to every contrast, so the
contrasts must be of one variable.

The bounds are in the units of the differences. For ratios (e.g., odds
ratios), they are ratios: `1.25` means ratios between 1/1.25 = 0.80 and
1.25, tested on the log scale. With `equivalence_units = "sd"`, they are
multiplied by the standard deviation that Cohen's *d* uses (the residual
standard deviation, or `sd`), and the interval of *d* is that of the
difference divided by it. These tests are approximate when the standard
deviation is estimated from the data. With bounds in raw units, *d* is
shown only with `effect_size = TRUE` or `sd`.

The confidence intervals are 90% intervals, unless `ci` is given, also
when `fit` is output of modelbased, emmeans, or marginaleffects. A 90%
interval is inside the bounds exactly when *p*~equiv~ is less than .05.
Neither the equivalence tests nor these intervals are adjusted for
multiple comparisons, even when the other *p*-values are. Showing that
all of the differences are too small to matter needs no adjustment, but
claims about some of them do.

## References

Benjamini, Y., & Hochberg, Y. (1995). Controlling the false discovery
rate: A practical and powerful approach to multiple testing. *Journal of
the Royal Statistical Society: Series B (Methodological), 57*(1),
289–300.
[doi:10.1111/j.2517-6161.1995.tb02031.x](https://doi.org/10.1111/j.2517-6161.1995.tb02031.x)

Holm, S. (1979). A simple sequentially rejective multiple test
procedure. *Scandinavian Journal of Statistics, 6*(2), 65–70.

Johnson, P. O., & Neyman, J. (1936). Tests of certain linear hypotheses
and their application to some educational problems. *Statistical
Research Memoirs, 1*, 57–93.

Kramer, C. Y. (1956). Extension of multiple range tests to group means
with unequal numbers of replications. *Biometrics, 12*(3), 307–310.
[doi:10.2307/3001469](https://doi.org/10.2307/3001469)

Lakens, D. (2017). Equivalence tests: A practical primer for *t* tests,
correlations, and meta-analyses. *Social Psychological and Personality
Science, 8*(4), 355–362.
[doi:10.1177/1948550617697177](https://doi.org/10.1177/1948550617697177)

Schuirmann, D. J. (1987). A comparison of the two one-sided tests
procedure and the power approach for assessing the equivalence of
average bioavailability. *Journal of Pharmacokinetics and
Biopharmaceutics, 15*(6), 657–680.
[doi:10.1007/BF01068419](https://doi.org/10.1007/BF01068419)

Tukey, J. W. (1994). The problem of multiple comparisons. In H. I. Braun
(Ed.), *The collected works of John W. Tukey: Vol. VIII. Multiple
comparisons, 1948–1983* (pp. 1–300). Chapman & Hall.

## Examples

``` r
if (requireNamespace("modelbased", quietly = TRUE) &&
    requireNamespace("marginaleffects", quietly = TRUE)) {
  fit <- lm(Sepal.Width ~ Species * Sepal.Length, data = iris)

  # Means of each species, with sepal length held at its mean
  apa_means(fit, by = "Species")

  # Letters show which species differ
  apa_means(fit, by = "Species", letters = TRUE, p_adjust = "tukey")

  # Pairwise comparisons, with Holm-adjusted p-values
  apa_contrasts(fit, contrast = "Species", p_adjust = "holm")

  # Do any two species differ by less than 0.5?
  apa_contrasts(fit, contrast = "Species", equivalence = .5)

  # Contrasts of two outcomes, in rows and side by side
  fits <- list(
    lm(Sepal.Width ~ Species, data = iris),
    lm(Sepal.Length ~ Species, data = iris)
  )
  apa_contrasts(fits, contrast = "Species")
  apa_contrasts(fits, contrast = "Species", contrasts = "columns")

  # Means of two outcomes, side by side
  apa_means(fits, by = "Species", outcomes = "columns")

  # Simple slopes of sepal length in each species
  apa_slopes(fit, trend = "Sepal.Length", by = "Species")

  # The output of modelbased works, too
  modelbased::estimate_contrasts(fit, contrast = "Species") |>
    apa_contrasts() |>
    apa_note()
}
#> [1] "Values are differences between estimated marginal means of Sepal width (the first level minus the second). Sepal length is held at its mean (5.84). *d* = difference divided by the residual standard deviation of the model (0.27); its confidence interval accounts for the uncertainty in the residual standard deviation. *p*-values are not adjusted for multiple comparisons. *N* = 150. CI = confidence interval."

# The output of emmeans works, too
if (requireNamespace("emmeans", quietly = TRUE)) {
  fit <- lm(Sepal.Width ~ Species + Sepal.Length, data = iris)
  means <- emmeans::emmeans(fit, "Species")
  apa_means(means)
  apa_contrasts(pairs(means))
}
#> # A tibble: 3 × 6
#>   Species                Difference `*SE*` `95% CI`      `*t*(146)` `*p*`
#>   <chr>                  <chr>      <chr>  <chr>         <chr>      <chr>
#> 1 setosa − versicolor    0.98       0.07   [ 0.81, 1.15] 13.64      <.001
#> 2 setosa − virginica     1.01       0.09   [ 0.79, 1.23] 10.80      <.001
#> 3 versicolor − virginica 0.02       0.07   [−0.13, 0.18]  0.37       .93 

# Average slopes and comparisons from marginaleffects
if (requireNamespace("marginaleffects", quietly = TRUE)) {
  fit <- glm(am ~ wt + vs, family = binomial, data = mtcars)
  apa_slopes(marginaleffects::avg_slopes(fit))
  apa_contrasts(marginaleffects::avg_comparisons(fit, variables = "vs"))

  # Predictions, and tests of the differences between them
  predictions <- marginaleffects::avg_predictions(fit, by = "vs")
  apa_means(predictions)
  apa_contrasts(marginaleffects::hypotheses(predictions, ~pairwise))

  # Risk ratios
  apa_contrasts(marginaleffects::avg_comparisons(
    fit,
    variables = "vs",
    comparison = "lnratioavg",
    transform = "exp"
  ))
}
#> # A tibble: 1 × 4
#>   Vs    `*RR*` `95% CI`     `*p*`
#>   <chr> <chr>  <chr>        <chr>
#> 1 1 / 0 0.53   [0.34, 0.84] .007 
```
