# Analysis of Variance Tables

``` r

library(dplyr)
library(apa7)
library(afex)
library(car)
library(ggplot2)
library(forcats)

apa7_defaults(font_family = my_font, line_spacing = 1.5)

# Mean and 95% confidence interval, as ggplot2::mean_cl_normal() computes
# them, but without needing the Hmisc package
mean_ci <- function(x) {
  x <- x[!is.na(x)]
  m <- mean(x)
  half <- qt(.975, length(x) - 1) * sd(x) / sqrt(length(x))
  data.frame(y = m, ymin = m - half, ymax = m + half)
}
```

The `apa_anova` function makes APA-style analysis of variance (ANOVA)
source tables. Like `apa_parameters`, it relies on the
[easystats](https://easystats.github.io/easystats/) packages to do the
computing:
[`parameters::model_parameters`](https://easystats.github.io/parameters/reference/model_parameters.html)
gets the sums of squares, *F* tests, and *p*-values, and the effectsize
package computes effect sizes and their confidence intervals. The
workflow is the same as for regression tables:

1.  Fit a model with `aov`, `lm`, one of the `afex` functions
    (`aov_car`, `aov_ez`, `aov_4`, or `mixed`), or
    [`lme4::lmer`](https://rdrr.io/pkg/lme4/man/lmer.html).
2.  `apa_anova` converts the fit object into a tibble.
3.  In Quarto and R Markdown documents, the tibble is displayed as an
    APA-style table automatically. Pass it to `apa_flextable` to
    customize the table or save it.

`apa_anova` accepts:

| Object | Example |
|----|----|
| Between-subjects models | `aov(y ~ a * b, data)`, `lm(y ~ a * b, data)` |
| Repeated-measures models with error strata | `aov(y ~ a * b + Error(id / b), data)` |
| `afex` models | `afex::aov_ez("id", "y", data, between = "a", within = "b")` |
| Linear mixed models | `lme4::lmer(y ~ a * b + (1 | id), data)`, `lmerTest::lmer(...)` |
| afex mixed models | `afex::mixed(y ~ a * b + (1 | id), data)` |
| ANOVA tables | `anova(fit)`, `car::Anova(fit, type = 2)`, `anova(lmerTest_fit)` |

## Between-Subjects Designs

### A one-way design

In the `Friendly` data set from the carData package ([Friendly &
Franklin, 1980](#ref-friendlyInteractivePresentationMultitrial1980)), 30
participants learned a list of 40 words over several trials, 10 in each
of three presentation formats: standard free recall, a format in which
the words a participant had already recalled were presented before the
other words, and a format in which they were mixed in with the other
words. Does the number of words recalled on the final trial differ by
presentation format?

``` r

d_recall <- carData::Friendly |>
  mutate(
    condition = factor(
      condition,
      levels = c("SFR", "Before", "Meshed"),
      labels = c("Standard", "Recalled Words First", "Recalled Words Mixed In")
    )
  ) |>
  rename(
    `Presentation Format` = condition,
    `Words Recalled` = correct
  )

fit_recall <- aov(`Words Recalled` ~ `Presentation Format`, data = d_recall)
```

Code

``` r

d_recall |> 
  ggplot(aes(`Presentation Format`, `Words Recalled`, color = `Presentation Format`)) + 
  stat_summary(geom = "pointrange", fun.data = mean_ci, position = position_nudge(.1)) +
  stat_summary(fun = mean, geom = "text", aes(label = after_stat(y)), position = position_nudge(.15), hjust = 0, family = my_font) +
  ggbeeswarm::geom_beeswarm(alpha = .5, pch = 16) + 
  theme_minimal(base_family = my_font, base_size = 16) +
  theme(legend.position = "none") + 
  scale_color_viridis_d(begin = .2, end = .7)
```

![](anova_files/figure-html/fig-friendly-1.png)

Figure 1

Mean Number of Words Recalled by Presentation Format

``` r

apa_anova(fit_recall)
```

| Source              | SS     | df  | MS     | F    | p   | η2  |
|---------------------|--------|-----|--------|------|-----|-----|
| Presentation Format | 264.60 |  2  | 132.30 | 4.34 | .02 | .24 |
| Error               | 822.90 | 27  |  30.48 |      |     |     |

Table 1

One-Way ANOVA Table

The table has a row for each effect and a row for the error term (the
residuals). Its columns are the sums of squares (*SS*), degrees of
freedom (*df*), mean squares (*MS*), the *F* test with its *p*-value,
and eta squared (*η*²). The default effect size is partial *η*², but in
a one-way design, partial and non-partial *η*² are the same, so the
column is labeled *η*².

In the console, `apa_anova` prints as an ordinary tibble, so you can
inspect it or post-process it with dplyr. Here `as_tibble` is used to
show that tibble in this document.

``` r

apa_anova(fit_recall) |>
  tibble::as_tibble()
```

    # A tibble: 2 × 7
      Source              `*SS*` `*df*` `*MS*` `*F*`  `*p*` `*&eta;*^2^`
      <chr>               <chr>  <chr>  <chr>  <chr>  <chr> <chr>
    1 Presentation Format 264.60  2     132.30 "4.34" ".02" ".24"
    2 Error               822.90 27      30.48 ""     ""    ""          

Table 2

The One-Way ANOVA Table as a Tibble

In follow-up tests using `apa_contrast`, we can see that performance was
lower in the standard condition, compared to the other conditions, which
had equal means:

``` r

apa_contrasts(fit_recall, 
              contrast = `Presentation Format`, 
              p_adjust = "tukey",
              effect_size = FALSE) |> 
  mutate(`Presentation Format` = stringr::str_remove(
    `Presentation Format`, 
    "Recalled Words ")) |> 
  apa_flextable(note = TRUE)
```

| Presentation Format | Difference | SE | 95% CI | t(27) | p |
|----|----|----|----|----|----|
| First − Standard | 6.30 | 2.47 | \[ 1.23, 11.37\] | 2.55 |  .04 |
| Mixed In − Standard | 6.30 | 2.47 | \[ 1.23, 11.37\] | 2.55 |  .04 |
| Mixed In − Recalled Words First | 0.00 | 2.47 | \[−5.07,  5.07\] | 0.00 | \>.99 |
| Note. Values are differences between estimated marginal means of Words Recalled (the first level minus the second). p-values are adjusted for multiple comparisons with Tukey’s method ([Kramer,](#ref-kramerExtensionMultipleRange1956)[ ](#ref-kramerExtensionMultipleRange1956)[1956](#ref-kramerExtensionMultipleRange1956); [Tukey,](#ref-tukeyProblemMultipleComparisons1994)[ ](#ref-tukeyProblemMultipleComparisons1994)[1953/1994](#ref-tukeyProblemMultipleComparisons1994)). Confidence intervals are not adjusted. N = 30. CI = confidence interval. |  |  |  |  |  |

Table 3

Pairwise Comparisons of Words Recalled Between Presentation Formats

### A factorial design

The `Adler` data set from the carData package comes from a study of
experimenter expectancy effects ([Adler,
1973](#ref-adlerImpactPriorSets1973)), in a simplified version from
Erickson and Nosanchuk ([1977](#ref-ericksonUnderstandingData1977)).
Experimenters collected ratings of how successful people in photographs
appeared to be. The photographs had been chosen because the people in
them looked neither especially successful nor unsuccessful. Before
collecting the data, the experimenters were told to expect either high
or low ratings, and they were told to get good data, to get scientific
data, or were given no such instruction. The outcome is the average
success rating each experimenter obtained.

``` r

d_adler <- carData::Adler |>
  mutate(
    instruction = factor(
      instruction,
      levels = c("none", "good", "scientific"),
      labels = c("None", "Get Good Data", "Get Scientific Data")
    ),
    expectation = factor(
      expectation,
      levels = c("low", "high"),
      labels = c("Low Ratings", "High Ratings")
    )
  ) |>
  rename(
    Instruction = instruction,
    `Expected Ratings` = expectation,
    `Success Rating` = rating
  )
```

``` r

d_adler |> 
  ggplot(aes(`Expected Ratings` , `Success Rating`, color = `Expected Ratings`)) + 
  # geom_violin() +
  stat_summary(fun.data = mean_ci, position = position_nudge(.15)) +
  stat_summary(fun = mean, geom = "text", aes(label = after_stat(y) |> signs::signs(accuracy = .1)), position = position_nudge(.25), hjust = 0, family = my_font, size = .8 * 14 / ggplot2::.pt) +
  ggbeeswarm::geom_beeswarm(alpha = .5, pch = 16) + 
  theme_light(base_family = my_font, base_size = 14) +
  theme(legend.position = "none") + 
  scale_color_viridis_d(begin = .2, end = .7) + 
  facet_grid(cols = vars(Instruction), labeller = "label_both") + 
  scale_y_continuous(labels = signs::signs)
```

![](anova_files/figure-html/fig-adler-1.png)

Figure 2

Mean Success Ratings Across Expected Ratings and Instructions

The factorial model tests both main effects and their interaction.
Interaction terms are labeled with a multiplication sign (e.g.,
Instruction × Expected Ratings).

``` r

fit_adler <- aov(`Success Rating` ~ Instruction * `Expected Ratings`, data = d_adler)
apa_anova(fit_adler)
```

| Source                         | SS        | df  | MS       | F     | p      | η2p |
|--------------------------------|-----------|-----|----------|-------|--------|-----|
| Instruction                    |    336.13 |   2 |   168.06 |  1.15 |  .32   | .02 |
| Expected Ratings               |    222.45 |   1 |   222.45 |  1.52 |  .22   | .01 |
| Instruction × Expected Ratings |  5,329.69 |   2 | 2,664.84 | 18.25 | \<.001 | .26 |
| Error                          | 14,890.50 | 102 |   145.99 |       |        |     |

Table 4

Analysis of Variance of Success Ratings by Instruction and Expected
Ratings

### Choosing columns

The `anova_parameters` argument selects the columns and their order.
`"Effect_Size"` stands for whichever effect size is selected (see
below), and `"CI"` adds its confidence interval. Columns are labeled by
`apa_anova` automatically.

``` r

apa_anova(
  fit_adler,
  anova_parameters = c("Parameter", "df", "F", "p", "Effect_Size")
)
```

| Source                         | df  | F     | p      | η2p |
|--------------------------------|-----|-------|--------|-----|
| Instruction                    |   2 |  1.15 |  .32   | .02 |
| Expected Ratings               |   1 |  1.52 |  .22   | .01 |
| Instruction × Expected Ratings |   2 | 18.25 | \<.001 | .26 |
| Error                          | 102 |       |        |     |

Table 5

Analysis of Variance of Success Ratings With Selected Columns

To mark significant effects, `starred` adds significance stars to a
column, and `bolded` bolds the values of a column when the effect is
significant. Columns are named as in `anova_parameters` (e.g.,
`"Parameter"` for the Source column).

``` r

apa_anova(fit_adler, starred = "F")
```

| Source                         | SS        | df  | MS       | F           | p      | η2p |
|--------------------------------|-----------|-----|----------|-------------|--------|-----|
| Instruction                    |    336.13 |   2 |   168.06 |  1.15       |  .32   | .02 |
| Expected Ratings               |    222.45 |   1 |   222.45 |  1.52       |  .22   | .01 |
| Instruction × Expected Ratings |  5,329.69 |   2 | 2,664.84 | 18.25\*\*\* | \<.001 | .26 |
| Error                          | 14,890.50 | 102 |   145.99 |             |        |     |

Table 6

Analysis of Variance of Success Ratings With Significance Stars

## Effect Sizes

### Choosing an effect size

By default, `apa_anova` displays partial eta squared (*η*²_(p)), the
most commonly reported effect size in psychology. Partial *η*² is the
proportion of variance explained by an effect after the variance
explained by the other effects is set aside. Other effect sizes are
available with the `effect_size`, `partial`, and `generalized`
arguments:

| Arguments                                 | Effect size                 |
|-------------------------------------------|-----------------------------|
| `effect_size = "eta"` (default)           | partial *η*² (*η*²_(p))     |
| `effect_size = "eta", partial = FALSE`    | *η*²                        |
| `effect_size = "eta", generalized = TRUE` | generalized *η*² (*η*²_(G)) |
| `effect_size = "omega"`                   | partial *ω*² (*ω*²_(p))     |
| `effect_size = "omega", partial = FALSE`  | *ω*²                        |
| `effect_size = "epsilon"`                 | partial *ε*² (*ε*²_(p))     |
| `effect_size = NULL`                      | no effect size              |

*η*² overestimates the population effect size in small samples. *ω*² and
*ε*² are less biased, so they are good choices for small samples.

``` r

apa_anova(fit_adler, effect_size = "omega")
```

| Source                         | SS        | df  | MS       | F     | p      | ω2p |
|--------------------------------|-----------|-----|----------|-------|--------|-----|
| Instruction                    |    336.13 |   2 |   168.06 |  1.15 |  .32   | .00 |
| Expected Ratings               |    222.45 |   1 |   222.45 |  1.52 |  .22   | .00 |
| Instruction × Expected Ratings |  5,329.69 |   2 | 2,664.84 | 18.25 | \<.001 | .24 |
| Error                          | 14,890.50 | 102 |   145.99 |       |        |     |

Table 7

Analysis of Variance of Success Ratings With Partial Omega Squared

Generalized *η*²([Olejnik & Algina,
2003](#ref-olejnikGeneralizedEtaOmega2003)) is comparable across designs
with different numbers of between- and within-subjects factors, which
makes it useful for meta-analysis and for comparing studies. It is the
default effect size in afex.

### Confidence intervals

APA style recommends reporting confidence intervals for effect sizes.
Add `"CI"` to `anova_parameters` to show them.

``` r

apa_anova(
  fit_adler,
  anova_parameters = c(
    "Parameter", "df", "F", "p", "Effect_Size", "CI"
  ),
  ci = 0.90
)
```

| Source                         | df  | F     | p      | η2p | 90% CI       |
|--------------------------------|-----|-------|--------|-----|--------------|
| Instruction                    |   2 |  1.15 |  .32   | .02 | \[.00, .08\] |
| Expected Ratings               |   1 |  1.52 |  .22   | .01 | \[.00, .08\] |
| Instruction × Expected Ratings |   2 | 18.25 | \<.001 | .26 | \[.14, .37\] |
| Error                          | 102 |       |        |     |              |

Table 8

Analysis of Variance of Success Ratings With 90% Confidence Intervals
for Partial Eta Squared

Intervals are two-sided. Because *F* tests are one-sided, a 90% interval
is a natural companion to an *F* test with *α* = .05: the interval
excludes 0 if and only if the *F* test is significant ([Steiger,
2004](#ref-steigerTestEffectSize2004)). Its lower bound is 0 when the
test is not significant. Set `ci = 0.95` for 95% intervals.

Intervals are not shown for generalized *η*², because the intervals
computed by effectsize for it can exclude the point estimate. If you
request them, `apa_anova` gives a warning and leaves them out. The same
is true of *ω*² in repeated-measures designs, whose denominator includes
the differences between subjects. Use partial *η*² or *ε*² instead.

## Unbalanced Designs and Types of Sums of Squares

When cell sizes are unequal, the effects in a factorial design are
correlated, and the sums of squares depend on how the variance they
share is divided. In the `Moore` data set from the carData package,
participants were paired with a partner of high or low status, and the
number of times they conformed to their partner’s judgments was
recorded. Participants’ authoritarianism was classified as low, medium,
or high. The cell sizes are unequal:

``` r

d_moore <- carData::Moore |>
  mutate(
    fcategory = factor(fcategory, 
                       levels = c("low", "medium", "high"),
                       labels = c("Low", "Medium", "High")),
    partner.status = factor(partner.status, 
                            levels = c("low", "high"),
                            labels = c("Low", "High"))
  ) |>
  rename(
    Authoritarianism = fcategory,
    `Authoritarianism Score` = fscore,
    `Partner Status` = partner.status
  )

table(d_moore$Authoritarianism, d_moore$`Partner Status`)
```

```

         Low High
  Low     10    5
  Medium   4   11
  High     8    7
```

``` r

d_moore |> 
  # rename(`Participant Authoritarianism` = Authoritarianism) |> 
  ggplot(aes(`Partner Status` , conformity, color = `Partner Status`)) + 
  # geom_violin() +
  stat_summary(fun.data = mean_ci, position = position_nudge(.15)) +
  stat_summary(fun = mean, geom = "text", aes(label = after_stat(y) |> signs::signs(accuracy = .1)), position = position_nudge(.25), hjust = 0, family = my_font, size = .8 * 14 / ggplot2::.pt) +
  ggbeeswarm::geom_beeswarm(alpha = .5, pch = 16) + 
  theme_light(base_family = my_font, base_size = 14) +
  theme(legend.position = "none") + 
  scale_color_viridis_d(begin = .2, end = .7) + 
  facet_grid(cols = vars(`Authoritarianism`), labeller = "label_both") + 
  scale_y_continuous("Conformity", labels = signs::signs) 
```

![](anova_files/figure-html/fig-moore-1.png)

Figure 3

Mean Conformity Across Participant and Partner Authoritarianism

By default, `apa_anova` uses Type 1 (sequential) sums of squares, as
`anova` and `summary.aov` do. Each effect is adjusted only for the
effects entered before it, so the results depend on the order of the
terms in the formula.

``` r

fit_moore <- lm(conformity ~ Authoritarianism * `Partner Status`, data = d_moore)
apa_anova(fit_moore)
```

| Source                            | SS     | df  | MS     | F     | p    | η2p |
|-----------------------------------|--------|-----|--------|-------|------|-----|
| Authoritarianism                  |   3.73 |  2  |   1.87 |  0.09 | .92  | .00 |
| Partner Status                    | 212.21 |  1  | 212.21 | 10.12 | .003 | .21 |
| Authoritarianism × Partner Status | 175.49 |  2  |  87.74 |  4.18 | .02  | .18 |
| Error                             | 817.76 | 39  |  20.97 |       |      |     |

Table 9

Analysis of Variance of Conformity by Authoritarianism and Partner
Status (Type 1 Sums of Squares)

Set `type = 2` or `type = 3` for Type 2 or Type 3 sums of squares, which
are computed with
[`car::Anova`](https://rdrr.io/pkg/car/man/Anova.html). Type 2 tests
adjust each main effect for the other main effects but not for the
interaction, which is appropriate when the interaction is negligible.

``` r

apa_anova(fit_moore, type = 2)
```

| Source                            | SS     | df  | MS     | F     | p    | η2p |
|-----------------------------------|--------|-----|--------|-------|------|-----|
| Authoritarianism                  |  11.61 |  2  |   5.81 |  0.28 | .76  | .01 |
| Partner Status                    | 212.21 |  1  | 212.21 | 10.12 | .003 | .21 |
| Authoritarianism × Partner Status | 175.49 |  2  |  87.74 |  4.18 | .02  | .18 |
| Error                             | 817.76 | 39  |  20.97 |       |      |     |

Table 10

Analysis of Variance of Conformity by Authoritarianism and Partner
Status (Type 2 Sums of Squares)

Type 3 tests adjust each effect for all other effects, including
interactions. Type 3 tests are meaningful only when factors are coded
with contrasts that sum to zero (e.g., `contr.sum`), not with R’s
default treatment contrasts, so set the contrasts before fitting the
model:

``` r

fit_moore_sum <- lm(
  conformity ~ Authoritarianism * `Partner Status`,
  data = d_moore,
  contrasts = list(Authoritarianism = contr.sum, `Partner Status` = contr.sum)
)
apa_anova(fit_moore_sum, type = 3)
```

| Source                            | SS     | df  | MS     | F     | p    | η2p |
|-----------------------------------|--------|-----|--------|-------|------|-----|
| Authoritarianism                  |  36.02 |  2  |  18.01 |  0.86 | .43  | .04 |
| Partner Status                    | 239.56 |  1  | 239.56 | 11.42 | .002 | .23 |
| Authoritarianism × Partner Status | 175.49 |  2  |  87.74 |  4.18 | .02  | .18 |
| Error                             | 817.76 | 39  |  20.97 |       |      |     |

Table 11

Analysis of Variance of Conformity by Authoritarianism and Partner
Status (Type 3 Sums of Squares)

A table from [`car::Anova`](https://rdrr.io/pkg/car/man/Anova.html) or
`anova` can also be passed to `apa_anova` directly. It already has a
type of sums of squares, so the `type` argument is not needed.

``` r

car::Anova(fit_moore, type = 2) |>
  apa_anova()
```

| Source                            | SS     | df  | MS     | F     | p    | η2p |
|-----------------------------------|--------|-----|--------|-------|------|-----|
| Authoritarianism                  |  11.61 |  2  |   5.81 |  0.28 | .76  | .01 |
| Partner Status                    | 212.21 |  1  | 212.21 | 10.12 | .003 | .21 |
| Authoritarianism × Partner Status | 175.49 |  2  |  87.74 |  4.18 | .02  | .18 |
| Error                             | 817.76 | 39  |  20.97 |       |      |     |

Table 12

Type 2 Analysis of Variance of Conformity Computed With
[`car::Anova`](https://rdrr.io/pkg/car/man/Anova.html)

``` r

apa_contrasts(fit_moore, contrast = `Partner Status`, by = Authoritarianism, effect_size = FALSE) |> 
  apa_flextable(note = TRUE)
```

    Warning: Looks like you are using syntactically invalid variable names, quoted in
      backticks: `Partner Status`. This may result in unexpected behaviour.
      Please rename your variables (e.g., `Partner.Status` instead of `Partner
      Status`) and fit the model again.

| Partner Status | Difference | SE | 95% CI | t(39) | p |
|----|----|----|----|----|----|
| Authoritarianism: Low |  |  |  |  |  |
| High − Low |  8.50 | 2.51 | \[ 3.43, 13.57\] |  3.39 | .002 |
| Authoritarianism: Medium |  |  |  |  |  |
| High − Low |  7.02 | 2.67 | \[ 1.61, 12.43\] |  2.63 | .01  |
| Authoritarianism: High |  |  |  |  |  |
| High − Low | −0.77 | 2.37 | \[−5.56,  4.03\] | −0.32 | .75  |
| Note. Values are differences between estimated marginal means of Conformity (the first level minus the second). p-values are not adjusted for multiple comparisons. N = 45. CI = confidence interval. |  |  |  |  |  |

Table 13

Effect of Partner Status on Conformity at Each Level of Authoritarianism

## Analysis of Covariance

An analysis of covariance (ANCOVA) is an ANOVA with one or more
continuous covariates. Fit it with `lm` or `aov`. Here, partner status
is tested while controlling for participants’ authoritarianism scores.
Type 2 sums of squares adjust each effect for the other, regardless of
the order of the terms.

``` r

fit_ancova <- lm(conformity ~ `Authoritarianism Score` + `Partner Status`, data = d_moore)
apa_anova(fit_ancova, type = 2)
```

| Source                 | SS       | df  | MS     | F    | p    | η2p |
|------------------------|----------|-----|--------|------|------|-----|
| Authoritarianism Score |     0.63 |  1  |   0.63 | 0.03 | .87  | .00 |
| Partner Status         |   204.83 |  1  | 204.83 | 8.57 | .006 | .17 |
| Error                  | 1,004.24 | 42  |  23.91 |      |      |     |

Table 14

Analysis of Covariance of Conformity by Partner Status, Controlling for
Authoritarianism Score

## Multivariate Analysis of Variance

A multivariate analysis of variance (MANOVA) tests effects on several
outcomes at once. In the `Baumann` data set from the carData package, 66
children were randomly assigned to one of three methods of teaching
reading comprehension, and their comprehension was measured with three
tests after instruction ([Baumann et al.,
1992](#ref-baumannEffectThinkAloudInstruction1992)). Fit the model with
[`manova()`](https://rdrr.io/r/stats/manova.html), with the outcomes in
[`cbind()`](https://rdrr.io/r/base/cbind.html):

``` r

d_baumann <- carData::Baumann |>
  rename(
    Method = group,
    Pretest = pretest.1,
    `Error Detection` = post.test.1,
    `Comprehension Questions` = post.test.2,
    `Cloze Test` = post.test.3
  ) |>
  mutate(Method = factor(Method, labels = c("Basal", "DRTA", "Strategy")))

fit_manova <- manova(
  cbind(`Error Detection`, `Comprehension Questions`, `Cloze Test`) ~ Method,
  data = d_baumann
)
apa_anova(fit_manova)
```

| Effect | V    | F    | df1 | df2 | p      | η2p |
|--------|------|------|-----|-----|--------|-----|
| Method | 0.41 | 5.30 | 6   | 124 | \<.001 | .20 |

Table 15

Multivariate Analysis of Variance of Reading Comprehension by
Instructional Method

The table shows Pillai’s trace (*V*), the default in
[`summary.manova()`](https://rdrr.io/r/stats/summary.manova.html) and
[`car::Anova()`](https://rdrr.io/pkg/car/man/Anova.html), with its
approximate *F* test and partial *η*². Use `test = "Wilks"`,
`"Hotelling-Lawley"`, or `"Roy"` for the other statistics. The note
names the statistic and the outcomes:

``` r

apa_note(apa_anova(fit_manova))
```

```
[1] "Multivariate tests of Error Detection, Comprehension Questions, and Cloze Test, with approximate *F* tests. *N* = 66. *&eta;*^2^~p~ is computed from the approximate *F* and its degrees of freedom. Sums of squares are sequential (Type I). *V* = Pillai's trace [@pillaiNewTestCriteria1955]; *&eta;*^2^~p~ = partial eta squared."
```

### Multivariate analysis of covariance

To control for a covariate, fit the model with
[`lm()`](https://rdrr.io/r/stats/lm.html). As with univariate models,
`type = 2` or `type = 3` gives tests from
[`car::Anova()`](https://rdrr.io/pkg/car/man/Anova.html), and
[`car::Anova()`](https://rdrr.io/pkg/car/man/Anova.html) tables can be
passed to
[`apa_anova()`](https://wjschne.github.io/apa7/reference/apa_anova.md)
directly:

``` r

fit_mancova <- lm(
  cbind(`Error Detection`, `Comprehension Questions`, `Cloze Test`) ~ Method + Pretest,
  data = d_baumann
)
apa_anova(fit_mancova, type = 2, test = "Wilks")
```

| Effect  | Λ   | F     | df1 | df2 | p      | η2p |
|---------|-----|-------|-----|-----|--------|-----|
| Method  | .54 |  7.14 | 6   | 120 | \<.001 | .26 |
| Pretest | .48 | 21.48 | 3   |  60 | \<.001 | .52 |

Table 16

Multivariate Analysis of Covariance of Reading Comprehension by
Instructional Method, Controlling for Pretest Scores

[`apa_parameters()`](https://wjschne.github.io/apa7/reference/apa_parameters.md)
gives the coefficients of each outcome’s regression, under a heading for
each outcome (or side by side, with `outcomes = "columns"`). The
coefficients and their tests are those of separate regressions, so the
note says that they do not take the correlations among the outcomes into
account:

``` r

apa_parameters(fit_mancova)
```

| Variable                | B     | SE   | β   | t(62) | p      |
|-------------------------|-------|------|-----|-------|--------|
| Error Detection         |       |      |     |       |        |
| Constant                | −0.60 | 1.18 |     | −0.50 |  .62   |
| Method–DRTA             |  3.63 | 0.74 | .51 |  4.93 | \<.001 |
| Method–Strategy         |  2.04 | 0.74 | .29 |  2.73 |  .008  |
| Pretest                 |  0.69 | 0.10 | .62 |  6.83 | \<.001 |
| Comprehension Questions |       |      |     |       |        |
| Constant                |  3.94 | 1.15 |     |  3.44 |  .001  |
| Method–DRTA             |  0.80 | 0.71 | .14 |  1.12 |  .27   |
| Method–Strategy         |  3.03 | 0.72 | .55 |  4.19 | \<.001 |
| Pretest                 |  0.15 | 0.10 | .17 |  1.55 |  .13   |
| Cloze Test              |       |      |     |       |        |
| Constant                | 40.95 | 3.11 |     | 13.19 | \<.001 |
| Method–DRTA             |  5.69 | 1.93 | .41 |  2.95 |  .005  |
| Method–Strategy         |  3.24 | 1.95 | .23 |  1.66 |  .10   |
| Pretest                 |  0.01 | 0.27 | .00 |  0.03 |  .97   |

Table 17

Regression of Each Reading Comprehension Measure on Instructional Method
and Pretest Scores

Lists of nested multivariate models are compared with multivariate tests
of the added terms: the approximate *F* of Pillai’s trace, from
[`anova()`](https://rdrr.io/r/stats/anova.html). Here, the instructional
method is added to a model with only the pretest:

``` r

fit_pretest <- lm(
  cbind(`Error Detection`, `Comprehension Questions`, `Cloze Test`) ~ Pretest,
  data = d_baumann
)
apa_parameters(list(`Model 1` = fit_pretest, `Model 2` = fit_mancova)) |> 
  apa_flextable(note = TRUE)
```

| Model | Variable | B | SE | β | t | df | p |
|----|----|----|----|----|----|----|----|
| Model 1 |  |  |  |  |  |  |  |
|  | Error Detection |  |  |  |  |  |  |
|  |  Constant |  1.85     | 1.19 |  |  1.56 | 64 |  .12  |
|  |  Pretest |  0.64     | 0.12 |  .57 |  5.49 | 64 | \<.001 |
|  | Comprehension Questions |  |  |  |  |  |  |
|  |  Constant |  5.95     | 1.11 |  |  5.35 | 64 | \<.001 |
|  |  Pretest |  0.08     | 0.11 |  .09 |  0.71 | 64 |  .48  |
|  | Cloze Test |  |  |  |  |  |  |
|  |  Constant | 44.82     | 2.81 |  | 15.94 | 64 | \<.001 |
|  |  Pretest | −0.08     | 0.27 | −.04 | −0.30 | 64 |  .77  |
|  | F(3, 62) | 16.17\*\*\* |  |  |  |  |  |
| Model 2 |  |  |  |  |  |  |  |
|  | Error Detection |  |  |  |  |  |  |
|  |  Constant | −0.60     | 1.18 |  | −0.50 | 62 |  .62  |
|  |  Method–DRTA |  3.63     | 0.74 |  .51 |  4.93 | 62 | \<.001 |
|  |  Method–Strategy |  2.04     | 0.74 |  .29 |  2.73 | 62 |  .008 |
|  |  Pretest |  0.69     | 0.10 |  .62 |  6.83 | 62 | \<.001 |
|  | Comprehension Questions |  |  |  |  |  |  |
|  |  Constant |  3.94     | 1.15 |  |  3.44 | 62 |  .001 |
|  |  Method–DRTA |  0.80     | 0.71 |  .14 |  1.12 | 62 |  .27  |
|  |  Method–Strategy |  3.03     | 0.72 |  .55 |  4.19 | 62 | \<.001 |
|  |  Pretest |  0.15     | 0.10 |  .17 |  1.55 | 62 |  .13  |
|  | Cloze Test |  |  |  |  |  |  |
|  |  Constant | 40.95     | 3.11 |  | 13.19 | 62 | \<.001 |
|  |  Method–DRTA |  5.69     | 1.93 |  .41 |  2.95 | 62 |  .005 |
|  |  Method–Strategy |  3.24     | 1.95 |  .23 |  1.66 | 62 |  .10  |
|  |  Pretest |  0.01     | 0.27 |  .00 |  0.03 | 62 |  .97  |
|  | F(6, 122) |  7.09\*\*\* |  |  |  |  |  |
| Note. Coefficients are from separate regressions of Error Detection, Comprehension Questions, and Cloze Test on the same predictors, so their tests do not take the correlations among the outcomes into account. N = 66. β = standardized coefficient; F = approximate F of Pillai’s trace ([Pillai,](#ref-pillaiNewTestCriteria1955)[ ](#ref-pillaiNewTestCriteria1955)[1955](#ref-pillaiNewTestCriteria1955)), a multivariate test of the change in fit from the previous model (for the first model, from a model with only a constant). \* p ≤ .05. \*\* p ≤ .01. \*\*\* p ≤ .001. |  |  |  |  |  |  |  |

Table 18

Hierarchical Multivariate Regression of Reading Comprehension

[`apa_performance()`](https://wjschne.github.io/apa7/reference/apa_performance.md)
gives each outcome’s *R*²:

``` r

apa_performance(fit_mancova)
```

| Outcome                 | R2  | adjR2 | σe   |
|-------------------------|-----|-------|------|
| Error Detection         | .51 | .49   | 2.43 |
| Comprehension Questions | .24 | .20   | 2.35 |
| Cloze Test              | .12 | .08   | 6.36 |

Table 19

Fit of the Regression of Each Reading Comprehension Measure

### Univariate follow-ups

With `univariate = TRUE`, the table shows the ANOVA of each outcome
under its own heading. These tests are not protected by the multivariate
test, so control their error rate yourself (e.g., by testing each at .05
/ 3).

``` r

apa_anova(fit_manova, univariate = TRUE)
```

| Source                  | SS       | df  | MS     | F    | p      | η2  |
|-------------------------|----------|-----|--------|------|--------|-----|
| Error Detection         |          |     |        |      |        |     |
| Method                  | 108.12   |  2  | 54.06  | 5.32 | .007   | .14 |
| Error                   | 640.50   | 63  | 10.17  |      |        |     |
| Comprehension Questions |          |     |        |      |        |     |
| Method                  |  95.12   |  2  | 47.56  | 8.41 | \<.001 | .21 |
| Error                   | 356.41   | 63  |  5.66  |      |        |     |
| Cloze Test              |          |     |        |      |        |     |
| Method                  |   357.30 |  2  | 178.65 | 4.48 | .02    | .12 |
| Error                   | 2,511.68 | 63  |  39.87 |      |        |     |

Table 20

Univariate Analyses of Variance of Each Reading Comprehension Measure by
Instructional Method

## Repeated-Measures Designs

### Error strata with `aov`

In the `obk.long` data set from the afex package ([O’Brien & Kaiser,
1985](#ref-obrienMANOVAMethodAnalyzing1985)), 16 participants in three
treatment groups were measured before treatment, after treatment, and at
follow-up. Each phase had five measurements, which we average here.

``` r

d_obk <- obk.long |>
  mutate(phase = factor(phase, levels = c("pre", "post", "fup"), labels = c("Pre", "Post", "Follow-Up")),
         treatment = fct_relabel(treatment, stringr::str_to_title)) |>
  summarise(value = mean(value), .by = c(id, treatment, phase)) |>
  rename(Treatment = treatment, Phase = phase)
```

``` r

d_obk |> 
 ggplot(aes(Phase, value, color = Treatment )) + 
  # geom_violin() +
  stat_summary(fun.data = mean_ci, position = position_nudge(.15)) +
  stat_summary(fun = mean, geom = "text", aes(label = after_stat(y) |> signs::signs(accuracy = .1)), position = position_nudge(.25), hjust = 0, family = my_font, size = .8 * 14 / ggplot2::.pt) +
  ggbeeswarm::geom_beeswarm(alpha = .5, pch = 16) + 
  theme_light(base_family = my_font, base_size = 14) +
  theme(legend.position = "none") + 
  scale_color_viridis_d(begin = .2, end = .7) + 
  facet_grid(cols = vars(Treatment), labeller = "label_both") + 
  scale_y_continuous("Conformity", labels = signs::signs) 
```

![](anova_files/figure-html/fig-obk-1.png)

Figure 4

caption

In base R, a mixed design with a between-subjects factor (treatment) and
a within-subjects factor (phase) is fit with `aov` and an `Error` term.
Each error stratum has its own error term. `apa_anova` introduces each
stratum with a heading row and indents its effects.

``` r

fit_obk_aov <- aov(value ~ Treatment * Phase + Error(id / Phase), data = d_obk)
apa_anova(fit_obk_aov)
```

| Source            | SS    | df  | MS    | F     | p      | η2p |
|-------------------|-------|-----|-------|-------|--------|-----|
| Between subjects  |       |     |       |       |        |     |
| Treatment         | 37.35 |  2  | 18.67 |  2.91 |  .09   | .31 |
| Error             | 83.32 | 13  |  6.41 |       |        |     |
| Within subjects   |       |     |       |       |        |     |
| Phase             | 33.50 |  2  | 16.75 | 23.63 | \<.001 | .65 |
| Treatment × Phase | 15.40 |  4  |  3.85 |  5.43 |  .003  | .46 |
| Error             | 18.43 | 26  |  0.71 |       |        |     |

Table 21

Mixed Analysis of Variance of Treatment and Phase With Error Strata

With `aov`, sums of squares are Type 1, and no correction is made for
violations of sphericity.

### afex models

The afex package fits repeated-measures ANOVAs with Type 3 sums of
squares and corrects the degrees of freedom of within-subjects effects
for violations of sphericity (Greenhouse–Geisser by default). In afex
models, each effect has its own error term, so the table shows the
degrees of freedom of each effect and its error term (*df*_(effect) and
*df*_(error)) and the mean squared error (*MSE*), as afex’s `nice`
function does. As in afex, generalized *η*² is the default effect size.

``` r

fit_obk <- aov_ez(
  id = "id",
  dv = "value",
  data = d_obk,
  between = "Treatment",
  within = "Phase"
)
apa_anova(fit_obk)
```

| Effect            | dfeffect | dferror | MSE  | F     | p      | η2G |
|-------------------|----------|---------|------|-------|--------|-----|
| Treatment         | 2.00     | 13.00   | 6.41 |  2.91 |  .09   | .27 |
| Phase             | 1.74     | 22.64   | 0.81 | 19.29 | \<.001 | .21 |
| Treatment × Phase | 3.48     | 22.64   | 0.81 |  5.43 |  .004  | .13 |

Table 22

Mixed Analysis of Variance of Treatment and Phase Fit With afex

The degrees of freedom of the within-subjects effects are not whole
numbers because they have been corrected for sphericity. To report
partial *η*² with confidence intervals instead:

``` r

apa_anova(
  fit_obk,
  generalized = FALSE,
  anova_parameters = c(
    "Parameter", "df", "df_error", "F", "p", "Effect_Size", "CI"
  ),
  ci = 0.90
)
```

| Effect            | dfeffect | dferror | F     | p      | η2p | 90% CI       |
|-------------------|----------|---------|-------|--------|-----|--------------|
| Treatment         | 2.00     | 13.00   |  2.91 |  .09   | .31 | \[.00, .56\] |
| Phase             | 1.74     | 22.64   | 19.29 | \<.001 | .60 | \[.37, .72\] |
| Treatment × Phase | 3.48     | 22.64   |  5.43 |  .004  | .46 | \[.15, .61\] |

Table 23

Mixed Analysis of Variance of Treatment and Phase With Partial Eta
Squared and 90% Confidence Intervals

The sphericity correction is set when the model is fit or printed in
afex (e.g., `afex_options(correction_aov = "none")`).

### Linear mixed models

Repeated-measures ANOVAs need complete data from every participant, and
they average over repeated measurements within each cell. Linear mixed
models fit with [`lme4::lmer`](https://rdrr.io/pkg/lme4/man/lmer.html)
have neither requirement. Here the same O’Brien and Kaiser data are
analyzed without averaging the five measurements within each phase, with
a random intercept for each participant:

``` r

d_obk_trials <- obk.long |>
  mutate(phase = factor(phase, levels = c("pre", "post", "fup"))) |>
  rename(Treatment = treatment, Phase = phase)

fit_obk_lmer <- lme4::lmer(
  value ~ Treatment * Phase + (1 | id),
  data = d_obk_trials
)
apa_anova(fit_obk_lmer)
```

| Effect            | dfeffect | dferror | F     | p      |
|-------------------|----------|---------|-------|--------|
| Treatment         | 2        |  13.00  |  2.91 |  .09   |
| Phase             | 2        | 218.00  | 36.71 | \<.001 |
| Treatment × Phase | 4        | 218.00  | 10.33 | \<.001 |

Table 24

*F* Tests of Treatment and Phase in a Linear Mixed Model

The *F* tests come from the
[lmerTest](https://cran.r-project.org/package=lmerTest) package, which
must be installed. Models fit with
[`lme4::lmer`](https://rdrr.io/pkg/lme4/man/lmer.html) are converted for
lmerTest automatically, and models fit with
[`lmerTest::lmer`](https://rdrr.io/pkg/lmerTest/man/lmer.html) are used
as they are. Mixed models have no simple error terms, so each test’s
denominator degrees of freedom (*df*_(error)) are approximated. By
default, the approximation is Kenward–Roger’s (which requires the
pbkrtest package), as in `apa_parameters`, so tables of the same model’s
*F* tests and coefficients use the same approximation. Satterthwaite’s
approximation, lmerTest’s default, is faster for large data sets, so it
is the default with more than 2,000 rows of data:

``` r

tbl_obk_lmer <- apa_anova(fit_obk_lmer, ddf = "Satterthwaite")
apa_note(tbl_obk_lmer)
```

```
[1] "*F* tests of fixed effects are Type III. Denominator degrees of freedom are Satterthwaite approximations [@satterthwaiteApproximateDistributionEstimates1946]. *N* = 240 observations (Id: 16 clusters)."
```

Tests are Type 3 by default, as in lmerTest. lmerTest’s Type 3 tests do
not depend on how factors are coded, so sum-to-zero contrasts are not
needed. Use `type = 2` or `type = 1` for other types.

Sums of squares and effect sizes have no agreed-upon definitions in
mixed models, so they are not shown by default. When a partial effect
size is requested, it is computed from *F* and its degrees of freedom
(e.g.,
[`effectsize::F_to_eta2`](https://easystats.github.io/effectsize/reference/F_to_eta2.html)),
and the note says that it only approximates the effect size:

``` r

apa_anova(
  fit_obk_lmer,
  effect_size = "eta",
  anova_parameters = c(
    "Parameter", "df", "df_error", "F", "p", "Effect_Size", "CI"
  )
) |>
  apa_flextable(note = TRUE)
```

| Effect | dfeffect | dferror | F | p | η2p | 95% CI |
|----|----|----|----|----|----|----|
| Treatment | 2 |  13.00 |  2.91 |  .09  | .31 | \[.00, .60\] |
| Phase | 2 | 218.00 | 36.71 | \<.001 | .25 | \[.16, .34\] |
| Treatment × Phase | 4 | 218.00 | 10.33 | \<.001 | .16 | \[.07, .24\] |
| Note. F tests of fixed effects are Type III. Denominator degrees of freedom are Kenward–Roger approximations ([Kenward](#ref-kenwardSmallSampleInference1997)[ ](#ref-kenwardSmallSampleInference1997)[&](#ref-kenwardSmallSampleInference1997)[ ](#ref-kenwardSmallSampleInference1997)[Roger,](#ref-kenwardSmallSampleInference1997)[ ](#ref-kenwardSmallSampleInference1997)[1997](#ref-kenwardSmallSampleInference1997)). η2p is computed from F and its degrees of freedom, which only approximates it in mixed models. N = 240 observations (Id: 16 clusters). η2p = partial eta squared; CI = confidence interval. |  |  |  |  |  |  |

Table 25

*F* Tests of Treatment and Phase in a Linear Mixed Model With Partial
Eta Squared

ANOVA tables made by lmerTest’s `anova` function are displayed the same
way, with the type of tests and the degrees-of-freedom method read from
the table (e.g., `apa_anova(anova(lmerTest_fit, type = 2))`).
Generalized linear mixed models
([`lme4::glmer`](https://rdrr.io/pkg/lme4/man/glmer.html)) have no *F*
tests. Use `apa_parameters` for them, as described in the [multilevel
article](https://wjschne.github.io/apa7/articles/multilevel.md).

### Mixed models fit with afex

[`afex::mixed`](https://rdrr.io/pkg/afex/man/mixed.html) fits the same
models and tests each effect with its own choice of method. `apa_anova`
reads the type and method of the tests from the model, so set them when
fitting it. With afex’s default, Satterthwaite’s approximation
(`method = "S"`), or with Kenward–Roger’s (`method = "KR"`), the table
is the same as for lmerTest models:

``` r

fit_obk_mixed <- mixed(
  value ~ Treatment * Phase + (1 | id),
  data = d_obk_trials,
  progress = FALSE
)
apa_anova(fit_obk_mixed) |>
  apa_flextable(note = TRUE)
```

| Effect | dfeffect | dferror | F | p |
|----|----|----|----|----|
| Treatment | 2 |  13.00 |  2.91 |  .09  |
| Phase | 2 | 218.00 | 36.71 | \<.001 |
| Treatment × Phase | 4 | 218.00 | 10.33 | \<.001 |
| Note. F tests of fixed effects are Type III. Denominator degrees of freedom are Satterthwaite approximations ([Satterthwaite,](#ref-satterthwaiteApproximateDistributionEstimates1946)[ ](#ref-satterthwaiteApproximateDistributionEstimates1946)[1946](#ref-satterthwaiteApproximateDistributionEstimates1946)). N = 240 observations (Id: 16 clusters). |  |  |  |  |

Table 26

*F* Tests of Treatment and Phase in a Linear Mixed Model Fit With afex

With likelihood ratio tests (`method = "LRT"`), each effect is tested by
comparing the model with a model without that effect, and the table
shows *χ*², its *df*, and *p*. Likelihood ratio tests and parametric
bootstrap tests (`method = "PB"`, whose note gives the number of
bootstrap samples) are also the methods afex offers for generalized
linear mixed models (e.g., `family = binomial`):

``` r

fit_obk_lrt <- mixed(
  value ~ Treatment * Phase + (1 | id),
  data = d_obk_trials,
  method = "LRT",
  progress = FALSE
)
apa_anova(fit_obk_lrt) |>
  apa_flextable(note = TRUE)
```

| Effect | df | χ2 | p |
|----|----|----|----|
| Treatment | 2 |  5.93 |  .05  |
| Phase | 2 | 65.02 | \<.001 |
| Treatment × Phase | 4 | 38.89 | \<.001 |
| Note. Fixed effects are tested with Type III likelihood ratio tests. N = 240 observations (Id: 16 clusters). |  |  |  |

Table 27

Likelihood Ratio Tests of Treatment and Phase in a Linear Mixed Model

Effect sizes computed from *F* are available only for *F* tests. For
coefficients and fit statistics, fit the same model with
[`lme4::lmer`](https://rdrr.io/pkg/lme4/man/lmer.html) and use
`apa_parameters` and `apa_performance`.

## Customizing ANOVA Tables

### Notes

The table does not say which type of sums of squares or which sphericity
correction was used, so say so in a table note. `apa_anova` records how
the table was made, and `apa_note` turns that record into note text:

``` r

tbl_moore <- apa_anova(fit_moore, type = 2)
apa_note(tbl_moore)
```

```
[1] "Type II sums of squares. *N* = 45. *&eta;*^2^~p~ = partial eta squared."
```

The note says which type of sums of squares was used and defines the
effect size. For afex models, it also says which effects have
sphericity-corrected degrees of freedom. afex corrects only effects that
involve a within-subjects factor with more than two levels, so the note
names those factors:

``` r

tbl_obk <- apa_anova(fit_obk, starred = "F")
apa_note(tbl_obk)
```

```
[1] "Type III sums of squares. Degrees of freedom and *p*-values for effects involving Phase are Greenhouse–Geisser corrected [@greenhouseMethodsAnalysisProfile1959]. *N* = 48 observations (Id: 16 clusters). *MSE* = mean square error; *&eta;*^2^~G~ = generalized eta squared [@olejnikGeneralizedEtaOmega2003]. ^\\* ^*p* ≤ .05. ^\\*\\* ^*p* ≤ .01. ^\\*\\*\\* ^*p* ≤ .001."
```

When stars or bold values are used, the note explains them, after the
general notes as APA style requires. The text is in markdown, and it
does not start with “*Note*.” because apaquarto adds that.

With [apaquarto](https://wjschne.github.io/apaquarto/), use `apa_note`
in the `apa-note` chunk option with `!expr`. Chunk options are evaluated
before the chunk runs, so make the table in an earlier chunk (as
`tbl_obk` was made above) and display it in the chunk with the note.
Write it as
[`apa7::apa_note`](https://wjschne.github.io/apa7/reference/apa_note.md),
because in documents with cached chunks, chunk options can be evaluated
before [`library(apa7)`](https://github.com/wjschne/apa7) takes effect:

```` markdown
```{r}
#| label: tbl-obk
#| tbl-cap: Mixed ANOVA of Treatment and Phase
#| apa-note: !expr apa7::apa_note(tbl_obk)
tbl_obk
```
````

| Effect            | dfeffect | dferror | MSE  | F            | p      | η2G |
|-------------------|----------|---------|------|--------------|--------|-----|
| Treatment         | 2.00     | 13.00   | 6.41 |  2.91        |  .09   | .27 |
| Phase             | 1.74     | 22.64   | 0.81 | 19.29\*\*\*  | \<.001 | .21 |
| Treatment × Phase | 3.48     | 22.64   | 0.81 |  5.43\*\*    |  .004  | .13 |

Table 28

Mixed ANOVA of Treatment and Phase

*Note*. Type III sums of squares. Degrees of freedom and *p*-values for
effects involving Phase are Greenhouse–Geisser corrected ([Greenhouse &
Geisser, 1959](#ref-greenhouseMethodsAnalysisProfile1959)). *N* = 48
observations (Id: 16 clusters). *MSE* = mean square error;
*η*²_(G) = generalized eta squared ([Olejnik & Algina,
2003](#ref-olejnikGeneralizedEtaOmega2003)). ^(\* )*p* ≤ .05.
^(\*\* )*p* ≤ .01. ^(\*\*\* )*p* ≤ .001.

Without apaquarto, `apa_flextable(tbl, note = TRUE)` puts the same note
below the table (or pass your own text as `note`). Do not combine it
with the `apa-note` chunk option, or the note will appear twice.

The generated note is a starting point. To add your own sentences, use
`add` (e.g., `apa_note(tbl_obk, add = "Outliers were removed.")`), or
`add_note` in `apa_flextable`. They go before the definitions of
abbreviations and the meaning of stars. With `collapse = NULL`,
`apa_note` returns one sentence per element, so you can drop or reword
sentences.

`apa_note` reads an attribute of the table. dplyr functions such as
`mutate` and `filter` keep it, but some operations (e.g., joins) drop
it, so call `apa_note` on the table that `apa_anova` returned.

### Labels and post-processing

Code-like variable names are split into words in sentence case (e.g.,
`reading_comp` would become Reading comp, and `correct` would become
Correct), and names that are already written for display are kept. For
better labels, rename the variables before fitting the model, as was
done for the Moore data above. Because the output is a tibble, you can
also change the labels afterward.

Further formatting is available with `apa_flextable`.

``` r

apa_anova(fit_adler) |>
  apa_flextable()
```

| Source                         | SS        | df  | MS       | F     | p      | η2p |
|--------------------------------|-----------|-----|----------|-------|--------|-----|
| Instruction                    |    336.13 |   2 |   168.06 |  1.15 |  .32   | .02 |
| Expected Ratings               |    222.45 |   1 |   222.45 |  1.52 |  .22   | .01 |
| Instruction × Expected Ratings |  5,329.69 |   2 | 2,664.84 | 18.25 | \<.001 | .26 |
| Error                          | 14,890.50 | 102 |   145.99 |       |        |     |

Table 29

Analysis of Variance of Success Ratings Formatted With `apa_flextable`

### Model comparisons

`apa_anova` makes source tables. To compare nested models (e.g.,
`anova(m1, m2)`), use `apa_performance_comparison` or pass a list of
models to `apa_parameters`, as described in the [regression
article](https://wjschne.github.io/apa7/articles/regression.md).

### Using `apa_parameters`

`apa_parameters` returns the same table for `aov` and afex models, so
`apa_parameters(fit)` and `apa_anova(fit)` are interchangeable for these
models. To display the regression coefficients of an ANOVA model, fit it
with `lm` and use `apa_parameters`. For linear mixed models, the two
functions show different things: `apa_anova` tests each effect as a
whole, and `apa_parameters` shows the fixed-effect coefficients and the
random effects.

## References

Adler, N. E. (1973). Impact of prior sets given experimenters and
subjects on the experimenter expectancy effect. *Sociometry*, *36*(1),
113–126. <https://doi.org/10.2307/2786286>

Baumann, J. F., Seifert-Kessell, N., & Jones, L. A. (1992). Effect of
think-aloud instruction on elementary students’ comprehension monitoring
abilities. *Journal of Reading Behavior*, *24*(2), 143–172.
<https://doi.org/10.1080/10862969209547770>

Erickson, B. H., & Nosanchuk, T. A. (1977). *Understanding data*.
McGraw-Hill Ryerson.

Friendly, M., & Franklin, P. (1980). Interactive presentation in
multitrial free recall. *Memory & Cognition*, *8*(3), 265–270.
<https://doi.org/10.3758/BF03197614>

Greenhouse, S. W., & Geisser, S. (1959). On methods in the analysis of
profile data. *Psychometrika*, *24*(2), 95–112.
<https://doi.org/10.1007/BF02289823>

Kenward, M. G., & Roger, J. H. (1997). Small sample inference for fixed
effects from restricted maximum likelihood. *Biometrics*, *53*(3),
983–997. <https://doi.org/10.2307/2533558>

Kramer, C. Y. (1956). Extension of multiple range tests to group means
with unequal numbers of replications. *Biometrics*, *12*(3), 307–310.
<https://doi.org/10.2307/3001469>

O’Brien, R. G., & Kaiser, M. K. (1985). MANOVA method for analyzing
repeated measures designs: An extensive primer. *Psychological
Bulletin*, *97*(2), 316–333.
<https://doi.org/10.1037/0033-2909.97.2.316>

Olejnik, S., & Algina, J. (2003). Generalized eta and omega squared
statistics: Measures of effect size for some common research designs.
*Psychological Methods*, *8*(4), 434–447.
<https://doi.org/10.1037/1082-989X.8.4.434>

Pillai, K. C. S. (1955). Some new test criteria in multivariate
analysis. *The Annals of Mathematical Statistics*, *26*(1), 117–121.
<https://doi.org/10.1214/aoms/1177728599>

Satterthwaite, F. E. (1946). An approximate distribution of estimates of
variance components. *Biometrics Bulletin*, *2*(6), 110–114.
<https://doi.org/10.2307/3002019>

Steiger, J. H. (2004). Beyond the *F* test: Effect size confidence
intervals and tests of close fit in the analysis of variance and
contrast analysis. *Psychological Methods*, *9*(2), 164–182.
<https://doi.org/10.1037/1082-989X.9.2.164>

Tukey, J. W. (1994). The problem of multiple comparisons. In H. I. Braun
(Ed.), *The collected works of John W. Tukey: Vol. VIII. Multiple
comparisons, 1948–1983* (pp. 1–300). Chapman & Hall. (Original work
published 1953)
