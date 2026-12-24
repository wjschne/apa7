# Agreement Between Raters: Kappa and Intraclass Correlations

``` r

library(apa7)
library(dplyr)
library(tidyr)
apa7_defaults(font_family = "Open Sans", line_spacing = 1.5)
```

When people score essays, code interviews, or observe classrooms,
readers want to know whether another person would have given the same
ratings.
[`apa_agreement()`](https://wjschne.github.io/apa7/reference/apa_agreement.md)
makes a table of how well the raters agreed:

| Ratings            | Raters    | Statistic                          |
|--------------------|-----------|------------------------------------|
| Categories         | 2         | Cohen’s *κ*                        |
| Ordered categories | 2         | Cohen’s *κ* with quadratic weights |
| Categories         | 3 or more | Fleiss’ *κ*                        |
| Numbers            | 2 or more | Intraclass correlation (ICC)       |

For the reliability of a scale made of several items, see
[*Reliability*](https://wjschne.github.io/apa7/articles/reliability.md).

## Categories and Numbers

The data need one row per rated case and one column per rater of each
variable. These simulated data are from two observers who watched the
same 60 lessons. They classified the format of each lesson, judged the
level of off-task behavior, and rated engagement from 0 to 100.

``` r

set.seed(7)
n_lessons <- 60
behavior_levels <- c("None", "Some", "Frequent")

# What each observer records is the truth with some error
observe_format <- function(x) {
  other <- sample(c("Lecture", "Group work", "Seatwork"), length(x), replace = TRUE)
  if_else(runif(length(x)) < .85, x, other)
}
observe_behavior <- function(x) {
  cut(x + rnorm(length(x), sd = .5), c(-Inf, -.5, .8, Inf),
      labels = behavior_levels, ordered_result = TRUE)
}

format_true <- sample(c("Lecture", "Group work", "Seatwork"), n_lessons,
                      replace = TRUE, prob = c(.5, .3, .2))
behavior_true <- rnorm(n_lessons)
engagement_true <- rnorm(n_lessons, 60, 12)

d_lessons <- tibble(
  format_1 = observe_format(format_true),
  format_2 = observe_format(format_true),
  off_task_1 = observe_behavior(behavior_true),
  off_task_2 = observe_behavior(behavior_true),
  engagement_1 = round(engagement_true + rnorm(n_lessons, 0, 6)),
  engagement_2 = round(engagement_true + rnorm(n_lessons, 5, 6))
)
```

Name each variable and select its columns:

``` r

tbl_lessons <- apa_agreement(
  d_lessons,
  ratings = list(
    `Lesson format` = starts_with("format"),
    `Off-task behavior` = starts_with("off_task"),
    Engagement = starts_with("engagement")
  )
)

apa_flextable(tbl_lessons, note = TRUE)
```

| Variable | Agreement | κ | ICC | 95% CI |
|----|----|----|----|----|
| Lesson format | 80% | .68 |  | \[.52, .84\] |
| Off-task behavior | 63% | .64 |  | \[.49, .80\] |
| Engagement |  |  | .75 | \[.49, .87\] |
| Note. Agreement on categories is measured by Cohen’s κ ([Cohen,](#ref-cohenCoefficientAgreementNominal1960)[ ](#ref-cohenCoefficientAgreementNominal1960)[1960](#ref-cohenCoefficientAgreementNominal1960)) for Lesson format; weighted κ with quadratic weights ([Cohen,](#ref-cohenWeightedKappaNominal1968)[ ](#ref-cohenWeightedKappaNominal1968)[1968](#ref-cohenWeightedKappaNominal1968)) for Off-task behavior. Confidence intervals of κ are based on large-sample standard errors ([Fleiss](#ref-fleissLargeSampleStandard1969)[ ](#ref-fleissLargeSampleStandard1969)[et](#ref-fleissLargeSampleStandard1969)[ ](#ref-fleissLargeSampleStandard1969)[al.,](#ref-fleissLargeSampleStandard1969)[ ](#ref-fleissLargeSampleStandard1969)[1969](#ref-fleissLargeSampleStandard1969)). The ICC is for the absolute agreement of single ratings in a two-way random-effects model, ICC(2,1) ([McGraw](#ref-mcgrawFormingInferencesIntraclass1996)[ ](#ref-mcgrawFormingInferencesIntraclass1996)[&](#ref-mcgrawFormingInferencesIntraclass1996)[ ](#ref-mcgrawFormingInferencesIntraclass1996)[Wong,](#ref-mcgrawFormingInferencesIntraclass1996)[ ](#ref-mcgrawFormingInferencesIntraclass1996)[1996](#ref-mcgrawFormingInferencesIntraclass1996); [Shrout](#ref-shroutIntraclassCorrelationsUses1979)[ ](#ref-shroutIntraclassCorrelationsUses1979)[&](#ref-shroutIntraclassCorrelationsUses1979)[ ](#ref-shroutIntraclassCorrelationsUses1979)[Fleiss,](#ref-shroutIntraclassCorrelationsUses1979)[ ](#ref-shroutIntraclassCorrelationsUses1979)[1979](#ref-shroutIntraclassCorrelationsUses1979)). Agreement is the percentage of cases that both raters put in the same category. Each case was rated by 2 raters. N = 60 cases. ICC = intraclass correlation coefficient; CI = confidence interval. |  |  |  |  |

Table 1

Agreement Between Two Observers of 60 Lessons

Each variable gets the statistic that suits its type: *κ* ([Cohen,
1960](#ref-cohenCoefficientAgreementNominal1960)) for the text in
`format`, weighted *κ* ([Cohen,
1968](#ref-cohenWeightedKappaNominal1968)) for the ordered factors in
`off_task`, and the ICC for the numbers in `engagement`.

Why not report only the percentage of agreement? Two observers who guess
would still agree some of the time, and often if one category is common.
*κ* is the agreement beyond what the observers’ own rates of using each
category would produce by chance: 0 is chance, and 1 is perfect
agreement.

[`apa_text()`](https://wjschne.github.io/apa7/reference/apa_text.md)
writes a result in a sentence. The observers’ ratings of engagement were
similar, ICC = .75, 95% CI \[.49, .87\].

### Categories coded as numbers

Categories are often stored as numbers (e.g., 1 = lecture, 2 = group
work). They look like numeric ratings, so they would get an ICC. Convert
them to factors, or use `statistic = "kappa"`.

### Ordered categories

Confusing “None” with “Frequent” is a worse disagreement than confusing
“None” with “Some”. Weighted *κ* takes this into account, but it needs
to know the order, so make the columns ordered factors with the levels
in order, as `ordered_result = TRUE` did above. With
`weights = "linear"`, a disagreement by two categories counts twice as
much as a disagreement by one. With the default quadratic weights, it
counts four times as much. `weights = "none"` ignores the order.

## Which Intraclass Correlation?

There are several ICCs, and they can differ a good deal ([McGraw & Wong,
1996](#ref-mcgrawFormingInferencesIntraclass1996); [Shrout & Fleiss,
1979](#ref-shroutIntraclassCorrelationsUses1979)). Two questions decide
which one to use.

**Does it matter if one rater is stricter than another?** If the ratings
themselves will be used, it does, and the ICC should be for *agreement*
(the default). If only the order of the cases matters, use
`icc = "consistency"`. In these data, the second observer tends to give
higher ratings, so consistency is higher than agreement:

``` r

apa_agreement(
  d_lessons,
  ratings = list(Engagement = starts_with("engagement")),
  icc = "consistency"
) |>
  apa_flextable(note = TRUE)
```

| Variable | ICC | 95% CI |
|----|----|----|
| Engagement | .81 | \[.69, .88\] |
| Note. The ICC is for the consistency of single ratings in a two-way mixed-effects model, ICC(3,1) ([McGraw](#ref-mcgrawFormingInferencesIntraclass1996)[ ](#ref-mcgrawFormingInferencesIntraclass1996)[&](#ref-mcgrawFormingInferencesIntraclass1996)[ ](#ref-mcgrawFormingInferencesIntraclass1996)[Wong,](#ref-mcgrawFormingInferencesIntraclass1996)[ ](#ref-mcgrawFormingInferencesIntraclass1996)[1996](#ref-mcgrawFormingInferencesIntraclass1996); [Shrout](#ref-shroutIntraclassCorrelationsUses1979)[ ](#ref-shroutIntraclassCorrelationsUses1979)[&](#ref-shroutIntraclassCorrelationsUses1979)[ ](#ref-shroutIntraclassCorrelationsUses1979)[Fleiss,](#ref-shroutIntraclassCorrelationsUses1979)[ ](#ref-shroutIntraclassCorrelationsUses1979)[1979](#ref-shroutIntraclassCorrelationsUses1979)). Each case was rated by 2 raters. N = 60 cases. ICC = intraclass correlation coefficient; CI = confidence interval. |  |  |

Table 2

Consistency of Two Observers’ Ratings of Engagement

If each case was rated by different raters, their strictness cannot be
separated from differences between cases. Use `icc = "oneway"`.

**Will the analysis use one rater’s ratings or their mean?** The
default, `unit = "single"`, is for the ratings of one rater. Use it if,
for example, two raters scored some of the essays to check their
agreement and then one rater scored the rest. The mean of several raters
is more dependable than one rater. If the analysis uses the mean, use
`unit = "average"`, as in the next section.

## Three or More Raters

In the `wine` data from the ordinal package, nine judges rated the
bitterness of eight bottles of wine, both on a continuous scale and in
five categories. The data have one row per rating, so they need
reshaping:

``` r

d_wine <- ordinal::wine |>
  select(bottle, judge, response, rating) |>
  pivot_wider(names_from = judge, values_from = c(response, rating))
```

``` r

apa_agreement(
  d_wine,
  ratings = list(
    `Bitterness (scale)` = starts_with("response"),
    `Bitterness (category)` = starts_with("rating")
  )
) |>
  apa_flextable(note = TRUE)
```

| Variable | Agreement | κ | ICC | 95% CI |
|----|----|----|----|----|
| Bitterness (scale) |  |  | .45 | \[ .21, .79\] |
| Bitterness (category) | 30% | .04 |  | \[−.05, .13\] |
| Note. Agreement on categories is measured by Fleiss’ κ ([Fleiss,](#ref-fleissMeasuringNominalScale1971)[ ](#ref-fleissMeasuringNominalScale1971)[1971](#ref-fleissMeasuringNominalScale1971)). The order of the categories of Bitterness (category) is ignored. Confidence intervals of κ are based on large-sample standard errors ([Gwet,](#ref-gwetVarianceEstimationNominalscale2008)[ ](#ref-gwetVarianceEstimationNominalscale2008)[2008](#ref-gwetVarianceEstimationNominalscale2008)). The ICC is for the absolute agreement of single ratings in a two-way random-effects model, ICC(2,1) ([McGraw](#ref-mcgrawFormingInferencesIntraclass1996)[ ](#ref-mcgrawFormingInferencesIntraclass1996)[&](#ref-mcgrawFormingInferencesIntraclass1996)[ ](#ref-mcgrawFormingInferencesIntraclass1996)[Wong,](#ref-mcgrawFormingInferencesIntraclass1996)[ ](#ref-mcgrawFormingInferencesIntraclass1996)[1996](#ref-mcgrawFormingInferencesIntraclass1996); [Shrout](#ref-shroutIntraclassCorrelationsUses1979)[ ](#ref-shroutIntraclassCorrelationsUses1979)[&](#ref-shroutIntraclassCorrelationsUses1979)[ ](#ref-shroutIntraclassCorrelationsUses1979)[Fleiss,](#ref-shroutIntraclassCorrelationsUses1979)[ ](#ref-shroutIntraclassCorrelationsUses1979)[1979](#ref-shroutIntraclassCorrelationsUses1979)). Agreement is the percentage of pairs of raters who chose the same category, averaged across cases. Each case was rated by 9 raters. N = 8 cases. ICC = intraclass correlation coefficient; CI = confidence interval. |  |  |  |  |

Table 3

Agreement of Nine Judges on the Bitterness of Eight Wines

Fleiss’ *κ* ([Fleiss, 1971](#ref-fleissMeasuringNominalScale1971))
treats every disagreement alike, even one between neighboring
categories, so it is low here. The ICC of the continuous ratings is a
better summary of these judgments. With only eight bottles, its interval
is wide.

The mean of the nine judges is much more reliable than any one judge:

``` r

apa_agreement(
  d_wine,
  ratings = list(`Bitterness (scale)` = starts_with("response")),
  unit = "average"
) |>
  apa_flextable(note = TRUE)
```

| Variable | ICC | 95% CI |
|----|----|----|
| Bitterness (scale) | .88 | \[.71, .97\] |
| Note. The ICC is for the absolute agreement of the mean of the raters’ ratings in a two-way random-effects model, ICC(2,k) ([McGraw](#ref-mcgrawFormingInferencesIntraclass1996)[ ](#ref-mcgrawFormingInferencesIntraclass1996)[&](#ref-mcgrawFormingInferencesIntraclass1996)[ ](#ref-mcgrawFormingInferencesIntraclass1996)[Wong,](#ref-mcgrawFormingInferencesIntraclass1996)[ ](#ref-mcgrawFormingInferencesIntraclass1996)[1996](#ref-mcgrawFormingInferencesIntraclass1996); [Shrout](#ref-shroutIntraclassCorrelationsUses1979)[ ](#ref-shroutIntraclassCorrelationsUses1979)[&](#ref-shroutIntraclassCorrelationsUses1979)[ ](#ref-shroutIntraclassCorrelationsUses1979)[Fleiss,](#ref-shroutIntraclassCorrelationsUses1979)[ ](#ref-shroutIntraclassCorrelationsUses1979)[1979](#ref-shroutIntraclassCorrelationsUses1979)). Each case was rated by 9 raters. N = 8 cases. ICC = intraclass correlation coefficient; CI = confidence interval. |  |  |

Table 4

Agreement of the Mean Rating of Nine Judges

## Options and Limits

- **Missing ratings:** each variable uses the cases that all of its
  raters rated, and the note gives their number.
- **No *p* values:** they would only show that agreement is better than
  chance, which is a low bar. The confidence interval shows how well the
  agreement is known.
- **No verdicts:** labels such as “substantial agreement” are
  conventions that ignore the number of categories, how common each one
  is, and what the ratings are for.
- **Dashes:** *κ* and the ICC are undefined when all of the ratings are
  the same. When the standard error is 0 (e.g., with perfect agreement),
  there is no confidence interval.
- `percent = FALSE` leaves out the percentage of agreement, and
  `ci = .90` changes the confidence level.
- **Not supported:** Krippendorff’s α, Gwet’s AC1, and comparisons of
  agreement between groups.

## References

Cohen, J. (1960). A coefficient of agreement for nominal scales.
*Educational and Psychological Measurement*, *20*(1), 37–46.
<https://doi.org/10.1177/001316446002000104>

Cohen, J. (1968). Weighted kappa: Nominal scale agreement provision for
scaled disagreement or partial credit. *Psychological Bulletin*,
*70*(4), 213–220. <https://doi.org/10.1037/h0026256>

Fleiss, J. L. (1971). Measuring nominal scale agreement among many
raters. *Psychological Bulletin*, *76*(5), 378–382.
<https://doi.org/10.1037/h0031619>

Fleiss, J. L., Cohen, J., & Everitt, B. S. (1969). Large sample standard
errors of kappa and weighted kappa. *Psychological Bulletin*, *72*(5),
323–327. <https://doi.org/10.1037/h0028106>

Gwet, K. L. (2008). Variance estimation of nominal-scale inter-rater
reliability with random selection of raters. *Psychometrika*, *73*(3),
407–430. <https://doi.org/10.1007/s11336-007-9054-8>

McGraw, K. O., & Wong, S. P. (1996). Forming inferences about some
intraclass correlation coefficients. *Psychological Methods*, *1*(1),
30–46. <https://doi.org/10.1037/1082-989X.1.1.30>

Shrout, P. E., & Fleiss, J. L. (1979). Intraclass correlations: Uses in
assessing rater reliability. *Psychological Bulletin*, *86*(2), 420–428.
<https://doi.org/10.1037/0033-2909.86.2.420>
