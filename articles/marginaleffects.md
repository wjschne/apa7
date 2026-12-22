# Average Slopes, Risk Ratios, and Predictions From marginaleffects

``` r

library(apa7)
library(marginaleffects)
library(dplyr)
apa7_defaults(font_family = "Open Sans", line_spacing = 1.5)
```

The coefficients of a logistic or ordinal regression are hard to
interpret, because they are on a scale (log odds) that few readers think
in. The [marginaleffects](https://marginaleffects.com/) package
([Arel-Bundock et al.,
2024](#ref-arel-bundockHowInterpretStatistical2024)) turns such models
into quantities that are easier to explain: how much the probability of
an outcome changes with a predictor, how many times as likely one group
is as another, and what the model predicts for each group. Three apa7
functions put its output in APA-style tables:

| Function | Table | marginaleffects functions |
|----|----|----|
| `apa_slopes` | Slopes, and differences for categorical predictors | `avg_slopes`, `slopes` |
| `apa_contrasts` | Differences, ratios, and tests of hypotheses | `avg_comparisons`, `comparisons`, `hypotheses` |
| `apa_means` | Predicted probabilities and means | `avg_predictions`, `predictions` |

These are the same functions that make tables from a model or from the
modelbased and emmeans packages (see [*Estimated Marginal Means,
Contrasts, and Simple
Slopes*](https://wjschne.github.io/apa7/articles/marginal-means.md)).
The note of each table says what the values are, which cases they were
averaged over, and which scale the tests were done on.

## Logistic Regression

In the `Cowles` data from the carData package ([Cowles & Davis,
1987](#ref-cowlesSubjectMatterPsychology1987)), 1,421 students were
asked to volunteer for a psychological study. Is volunteering related to
gender, extraversion, and neuroticism?

``` r

d_volunteer <- carData::Cowles |>
  transmute(
    Volunteered = as.numeric(volunteer == "yes"),
    Gender = factor(sex,
                    levels = c("male", "female"),
                    labels = c("Men", "Women")),
    Extraversion = extraversion,
    Neuroticism = neuroticism
  )

fit_volunteer <- glm(
  Volunteered ~ Gender + Extraversion + Neuroticism,
  data = d_volunteer,
  family = binomial
)
```

### Average slopes

An average slope is how much the predicted probability changes per unit
of a predictor, averaged over everyone in the sample. For a categorical
predictor, it is the difference between two groups:

``` r

avg_slopes(fit_volunteer) |>
  apa_slopes() |>
  apa_flextable(note = TRUE)
```

| Predictor | Estimate | SE | 95% CI | z | p |
|----|----|----|----|----|----|
| Extraversion | 0.02 | 0.00 | \[0.01, 0.02\] | 4.79 | \<.001 |
| Gender (Women − Men) | 0.06 | 0.03 | \[0.00, 0.11\] | 2.12 |  .03  |
| Neuroticism | 0.00 | 0.00 | \[0.00, 0.01\] | 0.56 |  .58  |
| Note. Values are average slopes (the rate of change in the predicted probability of Volunteered per unit of the predictor) and, for comparisons in parentheses, average differences in the predicted probability of Volunteered (the first value minus the second). Estimates were computed for each case and then averaged over the 1,421 observations in the sample. CI = confidence interval. |  |  |  |  |  |

Table 1

Average Slopes of Predictors of Volunteering

Women’s probability of volunteering was about 6 percentage points higher
than that of men with the same personality scores. The probability also
rose by about 2 percentage points with each point of extraversion.

### Risk ratios

Differences in probability say how many more people volunteer. Ratios
say how many times as likely they are to volunteer. To compute risk
ratios, ask `avg_comparisons` for the logarithm of the ratio, and
transform it back with `"exp"`:

``` r

avg_comparisons(
  fit_volunteer,
  comparison = "lnratioavg",
  transform = "exp"
) |>
  apa_contrasts() |>
  apa_flextable(note = TRUE)
```

| Predictor | RR | 95% CI | p |
|----|----|----|----|
| Extraversion (+1) | 1.04 | \[1.02, 1.05\] | \<.001 |
| Gender (Women / Men) | 1.14 | \[1.01, 1.30\] |  .04  |
| Neuroticism (+1) | 1.00 | \[0.99, 1.02\] |  .57  |
| Note. Values are ratios of average predicted probabilities of Volunteered. +1 = 1-unit increase in the predictor. Predictions were computed for each case and then averaged over the 1,421 observations in the sample, before the ratios were computed. Ratios and their confidence intervals are back-transformed from the log scale, on which the tests were done. p-values are not adjusted for multiple comparisons. RR = risk ratio; CI = confidence interval. |  |  |  |

Table 2

Risk Ratios of Predictors of Volunteering

Women were 1.14 times as likely as men to volunteer. The same ratio can
come from a small or a large difference (e.g., .57 vs. .50, or .057
vs. .050), so it is good practice to report the probabilities or their
difference, too.

> **Use log ratios for tests**
>
> With `comparison = "ratio"`, marginaleffects tests whether each ratio
> is 0. No difference between groups is a ratio of 1, so those
> *p*-values do not say whether the groups differ. For example, the risk
> ratio of neuroticism above is 1.00, with *p* = .57. With
> `comparison = "ratio"`, its *p*-value would be less than .001.
> `apa_contrasts` therefore leaves out these tests, with a warning. Use
> `comparison = "lnratioavg"` with `transform = "exp"`, as above.

### Odds ratios

With `type = "link"`, the ratios are the odds ratios of the model, which
hold the other predictors constant:

``` r

avg_comparisons(fit_volunteer, type = "link", transform = "exp") |>
  apa_contrasts() |>
  apa_flextable(note = TRUE)
```

| Predictor | OR | 95% CI | p |
|----|----|----|----|
| Extraversion (+1) | 1.07 | \[1.04, 1.10\] | \<.001 |
| Gender (Women / Men) | 1.27 | \[1.02, 1.57\] |  .03  |
| Neuroticism (+1) | 1.01 | \[0.98, 1.03\] |  .58  |
| Note. Values are odds ratios for Volunteered, computed from average differences in the logit. +1 = 1-unit increase in the predictor. Differences were computed for each case and then averaged over the 1,421 observations in the sample, before they were exponentiated. Ratios and their confidence intervals are back-transformed from the log scale, on which the tests were done. p-values are not adjusted for multiple comparisons. OR = odds ratio; CI = confidence interval. |  |  |  |

Table 3

Odds Ratios of Predictors of Volunteering

For a model without interactions, these are the exponentiated
coefficients, which `apa_parameters(fit_volunteer, exponentiate = TRUE)`
also shows. An odds ratio is not a risk ratio: when an outcome is
common, as here, the odds ratio is farther from 1.

With `comparison = "lnoravg"`, odds ratios are instead computed from the
average predicted probabilities. The two kinds of odds ratios generally
differ, and the note says which one a table has.

## Comparing Groups

The `anorexia` data set in the MASS package ([Hand et al.,
1994](#ref-handHandbookSmallData1994)) has the weights of 72 young women
with anorexia before and after cognitive behavioral therapy, family
therapy, or no therapy (control). What would the probability of gaining
weight be if everyone had received each treatment? The `variables`
argument of `avg_predictions` gives every case each treatment in turn,
keeping the case’s own weight before treatment:

``` r

d_anorexia <- MASS::anorexia |>
  transmute(
    Gained = as.integer(Postwt > Prewt),
    Treatment = factor(Treat,
                       levels = c("Cont", "CBT", "FT"),
                       labels = c("Control", "Cognitive behavioral", "Family")),
    Baseline = Prewt
  )

fit_gain <- glm(
  Gained ~ Treatment + Baseline,
  data = d_anorexia,
  family = binomial
)

predicted <- avg_predictions(fit_gain, variables = "Treatment")

apa_means(predicted) |>
  apa_flextable(note = TRUE)
```

| Treatment | Probability | SE | 95% CI |
|----|----|----|----|
| Control | .42 | .10 | \[.23, .60\] |
| Cognitive behavioral | .62 | .09 | \[.45, .80\] |
| Family | .77 | .10 | \[.57, .97\] |
| Note. Values are average predicted probabilities of Gained. Each case was given each value of Treatment, and predictions were averaged over the 72 observations in the sample. CI = confidence interval. |  |  |  |

Table 4

Average Predicted Probabilities of Gaining Weight by Treatment

With `by = "Treatment"` instead, the predictions for each treatment are
averaged over only the women who received it.

To test the differences between the treatments, give the predictions to
`hypotheses`, which can also adjust the tests for multiple comparisons:

``` r

hypotheses(predicted, ~ pairwise, multcomp = "holm") |>
  apa_contrasts() |>
  apa_flextable(note = TRUE)
```

| Treatment | Difference | SE | 95% CI | z | p |
|----|----|----|----|----|----|
| Cognitive behavioral − Control | .21 | .13 | \[−.10, .52\] | 1.58 | .23 |
| Family − Control | .35 | .14 | \[ .03, .68\] | 2.53 | .03 |
| Family − Cognitive behavioral | .15 | .13 | \[−.17, .46\] | 1.09 | .28 |
| Note. Values are differences (the first minus the second) between average predicted probabilities of Gained. Each case was given each value of Treatment, and predictions were averaged over the 72 observations in the sample. p-values are adjusted for multiple comparisons with Holm’s method ([Holm,](#ref-holmSimpleSequentiallyRejective1979)[ ](#ref-holmSimpleSequentiallyRejective1979)[1979](#ref-holmSimpleSequentiallyRejective1979)). Confidence intervals are simultaneous (adjusted with the single-step method). CI = confidence interval. |  |  |  |  |  |

Table 5

Differences in the Probability of Gaining Weight Between Treatments

The probability of gaining weight was higher after family therapy than
without therapy. The other differences were not significant. The note
names the adjustment of the *p*-values and says that the confidence
intervals are adjusted with a different method.

## Ordinal Outcomes

Models of ordinal and multinomial outcomes, such as
[`MASS::polr`](https://rdrr.io/pkg/MASS/man/polr.html),
[`ordinal::clm`](https://rdrr.io/pkg/ordinal/man/clm.html), and
[`nnet::multinom`](https://rdrr.io/pkg/nnet/man/multinom.html), predict
a probability for each category of the outcome. In the `WVS` data from
the carData package, 5,381 people in four countries said whether their
government was doing too little, about the right amount, or too much for
people in poverty ([Fox & Andersen,
2006](#ref-foxEffectDisplaysMultinomial2006)). Each category gets a
heading:

``` r

d_poverty <- carData::WVS |>
  transmute(
    Opinion = poverty,
    Country = country,
    Decades = age / 10,
    Degree = factor(degree, labels = c("No", "Yes"))
  )

fit_poverty <- MASS::polr(
  Opinion ~ Country + Decades + Degree,
  data = d_poverty,
  Hess = TRUE
)

avg_predictions(fit_poverty, variables = "Country") |>
  apa_means() |>
  apa_flextable(note = TRUE)
```

| Country | Probability | SE | 95% CI |
|----|----|----|----|
| Opinion: Too Little |  |  |  |
|  Australia | .49 | .01 | \[.47, .51\] |
|  Norway | .57 | .01 | \[.54, .59\] |
|  Sweden | .63 | .01 | \[.60, .66\] |
|  USA | .34 | .01 | \[.32, .37\] |
| Opinion: About Right |  |  |  |
|  Australia | .36 | .01 | \[.34, .38\] |
|  Norway | .32 | .01 | \[.30, .34\] |
|  Sweden | .28 | .01 | \[.26, .30\] |
|  USA | .41 | .01 | \[.40, .43\] |
| Opinion: Too Much |  |  |  |
|  Australia | .15 | .01 | \[.13, .16\] |
|  Norway | .11 | .01 | \[.10, .13\] |
|  Sweden | .09 | .01 | \[.08, .10\] |
|  USA | .24 | .01 | \[.22, .26\] |
| Note. Values are average predicted probabilities of each category of Opinion. Each case was given each value of Country, and predictions were averaged over the 5,381 observations in the sample. CI = confidence interval. |  |  |  |

Table 6

Average Predicted Probabilities of Opinions About Government Action on
Poverty by Country

Most people in Norway and Sweden thought that their government was doing
too little, compared with about a third of people in the United States.

A single coefficient for age describes the whole model, but its slope
differs across the categories. The slopes sum to 0, because people who
are less likely to choose one category are more likely to choose
another:

``` r

avg_slopes(fit_poverty, variables = "Decades") |>
  apa_slopes(labels = c(Decades = "Age in Decades")) |>
  apa_flextable(note = TRUE)
```

| Opinion | Slope | SE | 95% CI | z | p |
|----|----|----|----|----|----|
| Too Little | −0.03 | 0.00 | \[−0.03, −0.02\] | −7.60 | \<.001 |
| About Right |  0.01 | 0.00 | \[ 0.01,  0.02\] |  7.49 | \<.001 |
| Too Much |  0.01 | 0.00 | \[ 0.01,  0.02\] |  7.40 | \<.001 |
| Note. Values are average slopes of Age in Decades (the rate of change in the predicted probability of each category of Opinion per unit of Age in Decades). Estimates were computed for each case and then averaged over the 5,381 observations in the sample. CI = confidence interval. |  |  |  |  |  |

Table 7

Average Slopes of Age for Each Opinion About Government Action on
Poverty

Older people were less likely to think that their government was doing
too little.

## Options and Limits

- **Variable names:** marginaleffects computes wrong standard errors for
  models with variable names that contain spaces or other special
  characters (e.g., `` `Partner Status` ``), so apa7 stops with an
  error. Fit the model with simple names, and give the names for the
  table with `labels`, as in [Table 7](#tbl-ordinal-slopes).
- ***t* tests:** marginaleffects uses the normal distribution (*z*) even
  for `lm` models. Set the degrees of freedom to get *t* tests (e.g.,
  `avg_slopes(fit, df = insight::get_df(fit))`).
- **Robust standard errors:** the `vcov` argument works as usual (e.g.,
  `avg_slopes(fit, vcov = "HC3")`), and the note says which standard
  errors were used.
- **Not supported:** Bayesian models, elasticities, equivalence tests,
  joint tests, bootstrap intervals from `inferences`, and models with
  several outcomes.

## References

Arel-Bundock, V., Greifer, N., & Heiss, A. (2024). How to interpret
statistical models using marginaleffects for R and Python. *Journal of
Statistical Software*, *111*(9), 1–32.
<https://doi.org/10.18637/jss.v111.i09>

Cowles, M., & Davis, C. (1987). The subject matter of psychology:
Volunteers. *British Journal of Social Psychology*, *26*(2), 97–102.
<https://doi.org/10.1111/j.2044-8309.1987.tb00769.x>

Fox, J., & Andersen, R. (2006). Effect displays for multinomial and
proportional-odds logit models. *Sociological Methodology*, *36*(1),
225–255. <https://doi.org/10.1111/j.1467-9531.2006.00180.x>

Hand, D. J., Daly, F., McConway, K. J., Lunn, A. D., & Ostrowski, E.
(1994). *A handbook of small data sets*. Chapman & Hall.

Holm, S. (1979). A simple sequentially rejective multiple test
procedure. *Scandinavian Journal of Statistics*, *6*(2), 65–70.
<https://www.jstor.org/stable/4615733>
