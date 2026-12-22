# Post Hoc Comparisons

``` r

library(dplyr)
library(apa7)
library(tidyr)

apa7_defaults(font_family = my_font, line_spacing = 1.5)
```

An omnibus test of three or more groups, such as a one-way analysis of
variance, says whether the groups differ somewhere, but not which groups
differ from which. Post hoc comparisons answer that question by
comparing every pair of groups. The `apa_pairwise` function makes an
APA-style table of these comparisons, with one row per pair: the
difference and its confidence interval, the test statistic, the
*p*-value adjusted for multiple comparisons, and an effect size with its
confidence interval.

Each kind of comparison follows one of the omnibus tests of `apa_htest`
(see [Hypothesis
Tests](https://wjschne.github.io/apa7/articles/htest.md)):

| Omnibus test in `apa_htest` | Comparisons in `apa_pairwise` | Default effect size |
|----|----|----|
| One-way analysis of variance (`test = "oneway"`) | Welch’s or Student’s *t* tests (`test = "t"`, the default) | Cohen’s *d* |
| Kruskal–Wallis test (`test = "kruskal"`) | Wilcoxon rank-sum tests (`test = "wilcoxon"`) or Dunn’s tests (`test = "dunn"`) | Rank-biserial *r* |
| Friedman test (`test = "friedman"`) | Wilcoxon signed-rank tests (`test = "wilcoxon"`) | Rank-biserial *r* |
| Repeated-measures analysis of variance (e.g., with [`apa_anova`](https://wjschne.github.io/apa7/articles/anova.md)) | Paired *t* tests (`test = "t"`) | *d*_(av) |
| Robust analysis of variance (`test = "t1way"` or `"rmanova"`) | Yuen’s tests of trimmed means (`test = "yuen"`) | Robust *d*_(R) |

The formula has the same form as in `apa_htest`: `outcome ~ group`
compares independent groups, and `outcome ~ condition | id` compares
conditions measured on the same people. Differences are the first group
(in factor level order) minus the second.

## Comparing Independent Groups

### After a one-way analysis of variance

In the studies in the `affect` data set in the psychTools package
([Rafaeli & Revelle, 2006](#ref-rafaeliPrematureConsensusAre2006)),
participants were randomly assigned to watch one of four film clips: a
sad documentary, a horror film (*Halloween*), a neutral nature film, or
a comedy. Their mood was measured afterward.

``` r

d_films <- psychTools::affect |>
  transmute(
    Film = factor(Film, levels = 1:4, labels = c("Sad", "Fear", "Neutral", "Humor")),
    `Positive Affect` = PA2,
    `Negative Affect` = NA2
  )
```

Welch’s one-way analysis of variance shows that positive affect differed
across the films:

``` r

apa_htest(d_films, `Positive Affect` ~ Film, test = "oneway")
```

| Variable | Sad |  |  | Fear |  |  | Neutral |  |  | Humor |  | F | df1 | df2 | p | η2 | 95% CI |
|----|----|----|----|----|----|----|----|----|----|----|----|----|----|----|----|----|----|
|  | M | SD |  | M | SD |  | M | SD |  | M | SD |  |  |  |  |  |  |
| Positive Affect | 7.27 | 5.93 |  | 8.08 | 6.18 |  | 8.75 | 6.45 |  | 11.75 | 6.31 | 8.23 | 3 | 180.78 | \<.001 | .12 | \[.04, .20\] |

Table 1

Welch’s One-Way Analysis of Variance of Positive Affect After Four Films

Which films differed from which? By default, `apa_pairwise` compares
every pair of films with Welch’s *t* test, which does not assume equal
variances:

``` r

tbl_t <- apa_pairwise(d_films, `Positive Affect` ~ Film)
```

```` markdown
```{r}
#| label: tbl-pairwise-t
#| apa7-width: landscape
#| tbl-cap: "Welch's *t* Tests Comparing Positive Affect After Each Pair of Films"
#| apa-note: !expr 'apa_note(tbl_t)'
tbl_t
```
````

| Film | Difference | SE | 95% CI | Cohen’s d | 95% CI for Cohen’s d | t | df | p |
|----|----|----|----|----|----|----|----|----|
| Sad − Fear | −0.81 | 0.96 | \[−2.70,  1.08\] | −0.13 | \[−0.44,  0.18\] | −0.85 | 157.28 |  .49  |
| Sad − Neutral | −1.49 | 0.96 | \[−3.37,  0.40\] | −0.24 | \[−0.54,  0.06\] | −1.56 | 165.41 |  .36  |
| Sad − Humor | −4.49 | 0.95 | \[−6.36, −2.62\] | −0.73 | \[−1.05, −0.42\] | −4.74 | 164.57 | \<.001 |
| Fear − Neutral | −0.68 | 0.99 | \[−2.63,  1.28\] | −0.11 | \[−0.41,  0.20\] | −0.68 | 160.68 |  .49  |
| Fear − Humor | −3.68 | 0.98 | \[−5.62, −1.74\] | −0.59 | \[−0.90, −0.27\] | −3.74 | 159.54 |  .001 |
| Neutral − Humor | −3.00 | 0.98 | \[−4.94, −1.06\] | −0.47 | \[−0.78, −0.16\] | −3.06 | 166.99 |  .01  |

Table 2

Welch’s *t* Tests Comparing Positive Affect After Each Pair of Films

*Note*. Values are differences between the means of Positive Affect in
the groups of Film (the first group minus the second). Each pair of
groups is compared with Welch’s *t* test. Confidence intervals are not
adjusted for multiple comparisons. Cohen’s *d* uses the average of the
two groups’ variances. *p*-values are adjusted for multiple comparisons
with Hochberg’s method ([Hochberg,
1988](#ref-hochbergSharperBonferroniProcedure1988)). *N* = 330.
CI = confidence interval.

Four films make six pairs. The *p*-values are adjusted for these six
comparisons, by default with Hochberg’s
([1988](#ref-hochbergSharperBonferroniProcedure1988)) method (see
[Adjusting *p*-values](#adjusting-p-values)). The confidence intervals
of the differences and of Cohen’s *d* are not adjusted, and the note
says so. As in `apa_htest`, Cohen’s *d* for Welch’s tests divides the
difference by the square root of the average of the two groups’
variances.

People felt the most positive after the comedy and the least after the
sad film. Welch’s tests have degrees of freedom that differ from row to
row, so they get their own column (*df*). With `var_equal = TRUE`, the
pairs are compared with Student’s *t* tests, and Cohen’s *d* uses the
pooled standard deviation. Student’s tests have *n*₁ + *n*₂ − 2 degrees
of freedom, so they also differ from row to row unless the groups are
the same size; when every pair has the same degrees of freedom, they
appear in the column header instead (e.g., *t*(15) in the paired tests
below).

``` r

tbl_student <- apa_pairwise(d_films, `Positive Affect` ~ Film, var_equal = TRUE)
```

``` r

tbl_student
```

| Film | Difference | SE | 95% CI | Cohen’s d | 95% CI for Cohen’s d | t | df | p |
|----|----|----|----|----|----|----|----|----|
| Sad − Fear | −0.81 | 0.95 | \[−2.70,  1.07\] | −0.13 | \[−0.44,  0.18\] | −0.85 | 159 |  .50  |
| Sad − Neutral | −1.49 | 0.96 | \[−3.37,  0.40\] | −0.24 | \[−0.54,  0.06\] | −1.55 | 166 |  .37  |
| Sad − Humor | −4.49 | 0.95 | \[−6.36, −2.62\] | −0.73 | \[−1.04, −0.42\] | −4.73 | 165 | \<.001 |
| Fear − Neutral | −0.68 | 0.99 | \[−2.63,  1.28\] | −0.11 | \[−0.41,  0.20\] | −0.68 | 161 |  .50  |
| Fear − Humor | −3.68 | 0.98 | \[−5.62, −1.74\] | −0.59 | \[−0.90, −0.27\] | −3.74 | 160 |  .001 |
| Neutral − Humor | −3.00 | 0.98 | \[−4.94, −1.06\] | −0.47 | \[−0.78, −0.16\] | −3.06 | 167 |  .01  |

Table 3

Student’s *t* Tests Comparing Positive Affect After Each Pair of Films

*Note*. Values are differences between the means of Positive Affect in
the groups of Film (the first group minus the second). Each pair of
groups is compared with Student’s *t* test. Confidence intervals are not
adjusted for multiple comparisons. Cohen’s *d* uses the pooled standard
deviation. *p*-values are adjusted for multiple comparisons with
Hochberg’s method ([Hochberg,
1988](#ref-hochbergSharperBonferroniProcedure1988)). *N* = 330.
CI = confidence interval.

To use Hedges’ *g*, a version of Cohen’s *d* with a small-sample
correction, set `effect_size = "hedges_g"`. To leave out the effect
size, set `effect_size = "none"`.

### After a Kruskal–Wallis test

When the outcomes are ranks or the data are far from normal, a
Kruskal–Wallis test compares the groups, and Wilcoxon rank-sum tests
compare each pair. These tests have no difference column: each row shows
the test statistic (*W*), its *p*-value, and the rank-biserial
correlation (*r*_(rb)) with its confidence interval.

``` r

tbl_wilcoxon <- apa_pairwise(d_films, `Negative Affect` ~ Film, test = "wilcoxon")
```

``` r

tbl_wilcoxon
```

| Film            | W        | p      | rrb | 95% CI for rrb |
|-----------------|----------|--------|-----|----------------|
| Sad − Fear      | 4,520.50 | \<.001 | .40 | \[.24, .54\]   |
| Sad − Neutral   | 5,909.50 | \<.001 | .68 | \[.57, .76\]   |
| Sad − Humor     | 6,259.50 | \<.001 | .80 | \[.72, .85\]   |
| Fear − Neutral  | 4,541.00 | \<.001 | .37 | \[.21, .51\]   |
| Fear − Humor    | 4,971.00 | \<.001 | .52 | \[.38, .64\]   |
| Neutral − Humor | 4,201.50 |  .04   | .18 | \[.00, .34\]   |

Table 4

Wilcoxon Rank-Sum Tests Comparing Negative Affect After Each Pair of
Films

*Note*. Each pair of groups of Film is compared on Negative Affect with
a Wilcoxon rank-sum test. Confidence intervals for *r*_(rb) are not
adjusted for multiple comparisons. *p*-values are adjusted for multiple
comparisons with Hochberg’s method ([Hochberg,
1988](#ref-hochbergSharperBonferroniProcedure1988)). *N* = 330.
*r*_(rb) = rank-biserial correlation.

A rank-biserial correlation is the proportion of pairs of people in
which the person from the first group has the higher score, minus the
proportion in which the person from the second group does. Positive
values mean that the first group tended to be higher. People felt far
more negative after the sad film and the horror film than after the
neutral film and the comedy.

Dunn’s tests ([Dunn, 1964](#ref-dunnMultipleComparisonsUsing1964)) are
the other common choice after a Kruskal–Wallis test. Wilcoxon tests rank
each pair’s scores separately, but Dunn’s tests rank everyone’s scores
together, once, as the Kruskal–Wallis test does, and compare each pair’s
mean ranks with a *z* test. Positive *z* values mean that the first
group has the higher mean rank.

``` r

tbl_dunn <- apa_pairwise(d_films, `Negative Affect` ~ Film, test = "dunn")
```

``` r

tbl_dunn
```

| Film            | z    | p      | rrb | 95% CI for rrb |
|-----------------|------|--------|-----|----------------|
| Sad − Fear      | 3.81 | \<.001 | .40 | \[.24, .54\]   |
| Sad − Neutral   | 7.74 | \<.001 | .68 | \[.57, .76\]   |
| Sad − Humor     | 9.48 | \<.001 | .80 | \[.72, .85\]   |
| Fear − Neutral  | 3.79 | \<.001 | .37 | \[.21, .51\]   |
| Fear − Humor    | 5.51 | \<.001 | .52 | \[.38, .64\]   |
| Neutral − Humor | 1.77 |  .08   | .18 | \[.00, .34\]   |

Table 5

Dunn’s Tests Comparing Negative Affect After Each Pair of Films

*Note*. Each pair of groups of Film is compared on the mean ranks of
Negative Affect with Dunn’s test ([Dunn,
1964](#ref-dunnMultipleComparisonsUsing1964)), which ranks all the
groups together, with the standard error corrected for ties. Positive
*z* values mean that the first group has the higher mean rank. *r*_(rb)
uses only the two groups’ observations, and its confidence intervals are
not adjusted for multiple comparisons. *p*-values are adjusted for
multiple comparisons with Hochberg’s method ([Hochberg,
1988](#ref-hochbergSharperBonferroniProcedure1988)). *N* = 330.
*r*_(rb) = rank-biserial correlation.

Because the ranks come from all the groups, a pair’s *z* depends a
little on the other groups, and the rank-biserial correlation, which
uses only the two groups’ scores, need not match it exactly. Choose one
kind of test before looking at the results, and report it.

### Several outcomes

Several outcomes on the left side of the formula, joined with `+`, each
get a heading row with their pairs indented below it. The *p*-values are
adjusted within each outcome (for each outcome’s six pairs here), so
each outcome’s rows are the same as they would be in a table of that
outcome alone.

``` r

tbl_both <- apa_pairwise(d_films, `Positive Affect` + `Negative Affect` ~ Film)
```

``` r

tbl_both
```

| Film | Difference | SE | 95% CI | Cohen’s d | 95% CI for Cohen’s d | t | df | p |
|----|----|----|----|----|----|----|----|----|
| Positive Affect |  |  |  |  |  |  |  |  |
|  Sad − Fear | −0.81 | 0.96 | \[−2.70,  1.08\] | −0.13 | \[−0.44,  0.18\] | −0.85 | 157.28 |  .49  |
|  Sad − Neutral | −1.49 | 0.96 | \[−3.37,  0.40\] | −0.24 | \[−0.54,  0.06\] | −1.56 | 165.41 |  .36  |
|  Sad − Humor | −4.49 | 0.95 | \[−6.36, −2.62\] | −0.73 | \[−1.05, −0.42\] | −4.74 | 164.57 | \<.001 |
|  Fear − Neutral | −0.68 | 0.99 | \[−2.63,  1.28\] | −0.11 | \[−0.41,  0.20\] | −0.68 | 160.68 |  .49  |
|  Fear − Humor | −3.68 | 0.98 | \[−5.62, −1.74\] | −0.59 | \[−0.90, −0.27\] | −3.74 | 159.54 |  .001 |
|  Neutral − Humor | −3.00 | 0.98 | \[−4.94, −1.06\] | −0.47 | \[−0.78, −0.16\] | −3.06 | 166.99 |  .01  |
| Negative Affect |  |  |  |  |  |  |  |  |
|  Sad − Fear |  3.29 | 0.83 | \[ 1.66,  4.93\] |  0.63 | \[ 0.31,  0.94\] |  3.97 | 158.86 | \<.001 |
|  Sad − Neutral |  5.77 | 0.74 | \[ 4.31,  7.23\] |  1.21 | \[ 0.87,  1.54\] |  7.81 | 154.14 | \<.001 |
|  Sad − Humor |  6.88 | 0.67 | \[ 5.56,  8.20\] |  1.60 | \[ 1.24,  1.96\] | 10.32 | 125.57 | \<.001 |
|  Fear − Neutral |  2.48 | 0.74 | \[ 1.02,  3.94\] |  0.53 | \[ 0.21,  0.84\] |  3.36 | 147.13 |  .002 |
|  Fear − Humor |  3.59 | 0.67 | \[ 2.27,  4.90\] |  0.86 | \[ 0.52,  1.18\] |  5.39 | 118.61 | \<.001 |
|  Neutral − Humor |  1.11 | 0.55 | \[ 0.03,  2.19\] |  0.31 | \[ 0.01,  0.61\] |  2.03 | 150.35 |  .04  |

Table 6

Welch’s *t* Tests Comparing Mood After Each Pair of Films

*Note*. Values are differences between the means of Positive Affect and
Negative Affect in the groups of Film (the first group minus the
second). Each pair of groups is compared with Welch’s *t* test.
Confidence intervals are not adjusted for multiple comparisons. Cohen’s
*d* uses the average of the two groups’ variances. *p*-values are
adjusted for multiple comparisons with Hochberg’s method ([Hochberg,
1988](#ref-hochbergSharperBonferroniProcedure1988)) within each outcome.
*N* = 330. CI = confidence interval.

When missing values make the sample sizes of the outcomes differ, the
note gives each outcome’s sample size instead of one *N*.

## Comparing Conditions in the Same People

In the `OBrienKaiser` data set of the carData package, 16 people’s
scores were measured before treatment, after treatment, and at
follow-up, five times in each phase. Averaging the five measurements of
each phase gives one score per person and phase. The data are in long
form, with one row per person and phase.

``` r

d_obk <- carData::OBrienKaiser |>
  mutate(id = row_number()) |>
  pivot_longer(
    pre.1:fup.5,
    names_to = c("Phase", "Hour"),
    names_sep = "\\."
  ) |>
  summarise(Score = mean(value), .by = c(id, Phase)) |>
  mutate(Phase = factor(Phase, levels = c("pre", "post", "fup"), labels = c("Pretest", "Posttest", "Follow-up")))
```

The formula names the conditions and the people, separated by `|`. Only
the people observed in every condition are used, so every pair of
conditions is compared on the same people, as in the Friedman test.

### Paired *t* tests

With the default `test = "t"`, each pair of conditions is compared with
a paired *t* test of the people’s differences:

``` r

tbl_paired <- apa_pairwise(d_obk, Score ~ Phase | id)
```

```` markdown
```{r}
#| label: tbl-pairwise-paired
#| apa7-width: landscape
#| tbl-cap: "Paired *t* Tests Comparing Scores in Each Pair of Phases"
#| apa-note: !expr 'apa_note(tbl_paired)'
tbl_paired
```
````

| Phase | Difference | SE | 95% CI | dav | 95% CI for dav | t(15) | p |
|----|----|----|----|----|----|----|----|
| Pretest − Posttest | −1.38 | 0.44 | \[−2.31, −0.44\] | −0.76 | \[−1.23, −0.29\] | −3.15 |  .01  |
| Pretest − Follow-up | −2.00 | 0.41 | \[−2.87, −1.13\] | −1.12 | \[−1.57, −0.67\] | −4.90 | \<.001 |
| Posttest − Follow-up | −0.62 | 0.26 | \[−1.17, −0.08\] | −0.32 | \[−0.58, −0.06\] | −2.44 |  .03  |

Table 7

Paired *t* Tests Comparing Scores in Each Pair of Phases

*Note*. Values are mean differences in Score between the conditions of
Phase within Id (the first condition minus the second). Each difference
is tested with a paired *t* test, using the levels of Id observed in
every condition. Confidence intervals are not adjusted for multiple
comparisons. *d*_(av) divides the mean difference by the average of the
two conditions’ standard deviations ([Lakens,
2013](#ref-lakensCalculatingReportingEffect2013)). *p*-values are
adjusted for multiple comparisons with Hochberg’s method ([Hochberg,
1988](#ref-hochbergSharperBonferroniProcedure1988)). *N* = 16.
CI = confidence interval.

Every pair has the same 16 people, so the degrees of freedom are in the
column header (*t*(15)). The effect size is *d*_(av)([Lakens,
2013](#ref-lakensCalculatingReportingEffect2013)), which divides the
mean difference by the average of the two conditions’ standard
deviations, so that it is on the same scale as Cohen’s *d* for
independent groups. As in `apa_htest`, `effect_size` can be `"d_z"` (the
mean difference divided by the standard deviation of the differences),
`"d_rm"`, or their small-sample corrections `"g_av"`, `"g_z"`, and
`"g_rm"`. Scores rose after treatment and rose further at follow-up.

### After a Friedman test

After a Friedman test, Wilcoxon signed-rank tests compare each pair of
conditions. Each row shows the test statistic (*V*), its *p*-value, and
the rank-biserial correlation for paired data.

``` r

tbl_signed_rank <- apa_pairwise(d_obk, Score ~ Phase | id, test = "wilcoxon")
```

``` r

tbl_signed_rank
```

| Phase                | V     | p    | rrb  | 95% CI for rrb |
|----------------------|-------|------|------|----------------|
| Pretest − Posttest   | 18.00 | .02  | −.77 | \[−.92, −.44\] |
| Pretest − Follow-up  |  5.00 | .002 | −.94 | \[−.98, −.84\] |
| Posttest − Follow-up | 23.50 | .02  | −.62 | \[−.86, −.16\] |

Table 8

Wilcoxon Signed-Rank Tests Comparing Scores in Each Pair of Phases

*Note*. Each pair of conditions of Phase is compared on Score with a
Wilcoxon signed-rank test, using the levels of Id observed in every
condition. Confidence intervals for *r*_(rb) are not adjusted for
multiple comparisons. *p*-values are adjusted for multiple comparisons
with Hochberg’s method ([Hochberg,
1988](#ref-hochbergSharperBonferroniProcedure1988)). *N* = 16.
*r*_(rb) = rank-biserial correlation.

## Robust Comparisons of Trimmed Means

Robust tests from the WRS2 package ([Mair & Wilcox,
2020](#ref-mairRobustStatisticalMethods2020)) compare trimmed means,
which are less affected by outliers and skewed distributions than means.
A 20% trimmed mean (the default, `trim = 0.2`) is the mean of the middle
60% of the scores. After a robust one-way analysis of variance
(`apa_htest(test = "t1way")`), `test = "yuen"` compares each pair of
groups with Yuen’s ([1974](#ref-yuenTwosampleTrimmedUnequal1974)) *t*
test, which does not assume equal variances:

``` r

set.seed(1)
tbl_yuen <- apa_pairwise(d_films, `Negative Affect` ~ Film, test = "yuen")
```

```` markdown
```{r}
#| label: tbl-pairwise-yuen
#| apa7-width: landscape
#| tbl-cap: "Yuen's *t* Tests Comparing Trimmed Means of Negative Affect After Each Pair of Films"
#| apa-note: !expr 'apa_note(tbl_yuen)'
tbl_yuen
```
````

| Film | Difference | SE | 95% CI | dR | 95% CI for dR | t | df | p |
|----|----|----|----|----|----|----|----|----|
| Sad − Fear | 3.61 | 0.83 | \[ 1.39, 5.83\] | 0.71 | \[ 0.35, 1.01\] |  4.34 | 96.41 | \<.001 |
| Sad − Neutral | 6.47 | 0.72 | \[ 4.53, 8.41\] | 1.47 | \[ 1.00, 1.90\] |  8.97 | 81.75 | \<.001 |
| Sad − Humor | 7.29 | 0.68 | \[ 5.46, 9.13\] | 1.74 | \[ 1.26, 2.15\] | 10.71 | 70.24 | \<.001 |
| Fear − Neutral | 2.86 | 0.67 | \[ 1.07, 4.65\] | 0.72 | \[ 0.41, 1.10\] |  4.29 | 82.80 | \<.001 |
| Fear − Humor | 3.69 | 0.62 | \[ 2.00, 5.37\] | 0.99 | \[ 0.58, 1.46\] |  5.91 | 70.44 | \<.001 |
| Neutral − Humor | 0.83 | 0.47 | \[−0.42, 2.07\] | 0.29 | \[−0.01, 0.60\] |  1.77 | 94.19 |  .08  |

Table 9

Yuen’s *t* Tests Comparing Trimmed Means of Negative Affect After Each
Pair of Films

*Note*. Values are differences between the 20% trimmed means of Negative
Affect in the groups of Film (the first group minus the second). Each
pair of groups is compared with Yuen’s *t* test, without assuming equal
variances ([Mair & Wilcox, 2020](#ref-mairRobustStatisticalMethods2020);
[Yuen, 1974](#ref-yuenTwosampleTrimmedUnequal1974)). Confidence
intervals are simultaneous intervals from the studentized maximum
modulus distribution. *d*_(R) is the robust standardized difference of
Algina et al. ([2005](#ref-alginaAlternativeCohensStandardized2005)):
the difference in trimmed means divided by the pooled winsorized
standard deviation, rescaled to estimate Cohen’s *d* for normal data,
with a percentile bootstrap confidence interval that is not adjusted for
multiple comparisons. *p*-values are adjusted for multiple comparisons
with Hochberg’s method ([Hochberg,
1988](#ref-hochbergSharperBonferroniProcedure1988)). *N* = 330.
CI = confidence interval; *d*_(R) = robust standardized difference.

Unlike the intervals of the other tests, these confidence intervals are
adjusted for multiple comparisons: they are the simultaneous intervals
of [`WRS2::lincon`](https://rdrr.io/pkg/WRS2/man/t1way.html), which hold
for all six pairs at once. The effect size is the robust standardized
difference *d*_(R) of Algina et al.
([2005](#ref-alginaAlternativeCohensStandardized2005)), which divides
the difference in trimmed means by the pooled winsorized standard
deviation and rescales it so that, for normal data, it estimates Cohen’s
*d*. Its interval comes from a bootstrap, so set a seed for reproducible
values.

For conditions measured on the same people, after a robust
repeated-measures analysis of variance (`apa_htest(test = "rmanova")`),
each difference is the trimmed mean of the people’s differences, tested
as by [`WRS2::rmmcp`](https://rdrr.io/pkg/WRS2/man/rmanova.html), with
Bonferroni-adjusted confidence intervals:

``` r

set.seed(1)
tbl_yuen_paired <- apa_pairwise(d_obk, Score ~ Phase | id, test = "yuen")
```

``` r

tbl_yuen_paired
```

| Phase | Difference | SE | 95% CI | dR | 95% CI for dR | t(9) | p |
|----|----|----|----|----|----|----|----|
| Pretest − Posttest | −1.60 | 0.53 | \[−3.14, −0.06\] | −0.81 | \[−3.01, −0.21\] | −3.04 | .01  |
| Pretest − Follow-up | −2.10 | 0.54 | \[−3.68, −0.52\] | −1.04 | \[−2.18, −0.55\] | −3.90 | .007 |
| Posttest − Follow-up | −0.80 | 0.20 | \[−1.39, −0.21\] | −1.07 |  | −4.01 | .007 |

Table 10

Trimmed-Mean *t* Tests Comparing Scores in Each Pair of Phases

*Note*. Values are 20% trimmed means of the differences in Score between
the conditions of Phase within Id (the first condition minus the
second). Each difference is tested with a one-sample trimmed-mean *t*
test ([Mair & Wilcox, 2020](#ref-mairRobustStatisticalMethods2020)),
using the levels of Id observed in every condition. Confidence intervals
are Bonferroni-adjusted for the number of pairs. *d*_(R) is the robust
standardized difference of Algina et al.
([2005](#ref-alginaAlternativeCohensStandardized2005)): the trimmed mean
of the differences divided by their winsorized standard deviation,
rescaled to estimate Cohen’s *d* for normal data, with a percentile
bootstrap confidence interval that is not adjusted for multiple
comparisons. *p*-values are adjusted for multiple comparisons with
Hochberg’s method ([Hochberg,
1988](#ref-hochbergSharperBonferroniProcedure1988)). Some intervals of
*d*_(R) are not shown because bootstrap samples whose winsorized
differences did not vary gave infinite values (too few blocks for the
trimming). *N* = 16. CI = confidence interval; *d*_(R) = robust
standardized difference.

With 16 people and 20% trimming, some bootstrap samples of the posttest
and follow-up differences have no variation left after winsorizing,
which makes *d*_(R) infinite, so that interval is not shown, and the
note says why. With more people, or less trimming (e.g., `trim = 0.1`),
the intervals are finite.

## Adjusting *p*-values

Each comparison has some chance of a false positive, and the more pairs
there are, the more likely at least one false positive becomes. The
`p_adjust` argument chooses how the *p*-values are adjusted for this,
with any method of [`p.adjust`](https://rdrr.io/r/stats/p.adjust.html):

| `p_adjust` | Method |
|----|----|
| `"hochberg"` (default) | Hochberg’s step-up method, which WRS2 uses for its robust comparisons |
| `"holm"` | Holm’s step-down method, which, like Hochberg’s, controls the familywise error rate and is more powerful than Bonferroni’s |
| `"bonferroni"` | Bonferroni’s method: each *p*-value times the number of pairs |
| `"BH"` | Benjamini and Hochberg’s method, which controls the false discovery rate instead |
| `"none"` | No adjustment |

Holm’s method controls the familywise error rate whatever the dependence
among the tests. Hochberg’s method is slightly more powerful, but it is
proven to control the error rate only for tests that are independent or
positively dependent, and pairwise comparisons that share a group can be
negatively dependent (e.g., *A* − *B* and *B* − *C*). For a guarantee in
every case, use `"holm"`. The note names the method and cites it.

``` r

tbl_holm <- apa_pairwise(d_films, `Positive Affect` ~ Film, p_adjust = "holm")
```

``` r

tbl_holm
```

| Film | Difference | SE | 95% CI | Cohen’s d | 95% CI for Cohen’s d | t | df | p |
|----|----|----|----|----|----|----|----|----|
| Sad − Fear | −0.81 | 0.96 | \[−2.70,  1.08\] | −0.13 | \[−0.44,  0.18\] | −0.85 | 157.28 |  .80  |
| Sad − Neutral | −1.49 | 0.96 | \[−3.37,  0.40\] | −0.24 | \[−0.54,  0.06\] | −1.56 | 165.41 |  .36  |
| Sad − Humor | −4.49 | 0.95 | \[−6.36, −2.62\] | −0.73 | \[−1.05, −0.42\] | −4.74 | 164.57 | \<.001 |
| Fear − Neutral | −0.68 | 0.99 | \[−2.63,  1.28\] | −0.11 | \[−0.41,  0.20\] | −0.68 | 160.68 |  .80  |
| Fear − Humor | −3.68 | 0.98 | \[−5.62, −1.74\] | −0.59 | \[−0.90, −0.27\] | −3.74 | 159.54 |  .001 |
| Neutral − Humor | −3.00 | 0.98 | \[−4.94, −1.06\] | −0.47 | \[−0.78, −0.16\] | −3.06 | 166.99 |  .01  |

Table 11

Welch’s *t* Tests Comparing Positive Affect After Each Pair of Films,
With Holm’s Adjustment

*Note*. Values are differences between the means of Positive Affect in
the groups of Film (the first group minus the second). Each pair of
groups is compared with Welch’s *t* test. Confidence intervals are not
adjusted for multiple comparisons. Cohen’s *d* uses the average of the
two groups’ variances. *p*-values are adjusted for multiple comparisons
with Holm’s method ([Holm,
1979](#ref-holmSimpleSequentiallyRejective1979)). *N* = 330.
CI = confidence interval.

## Customizing Post Hoc Tables

The tables are tibbles, like those of `apa_htest`, so they can be
changed with dplyr before they are displayed, and `apa_flextable`
customizes their display. The arguments that `apa_pairwise` shares with
`apa_htest` work the same way:

- `ci` sets the confidence level of the intervals (default .95).
- `starred = TRUE` puts significance stars on the *p*-values, and
  `bolded = TRUE` makes significant *p*-values bold.
- `labels` gives display names for variables, and
  `format_variable_names = FALSE` keeps their names as they are.

## References

Algina, J., Keselman, H. J., & Penfield, R. D. (2005). An alternative to
Cohen’s standardized mean difference effect size: A robust parameter and
confidence interval in the two independent groups case. *Psychological
Methods*, *10*(3), 317–328. <https://doi.org/10.1037/1082-989X.10.3.317>

Dunn, O. J. (1964). Multiple comparisons using rank sums.
*Technometrics*, *6*(3), 241–252.
<https://doi.org/10.1080/00401706.1964.10490181>

Hochberg, Y. (1988). A sharper Bonferroni procedure for multiple tests
of significance. *Biometrika*, *75*(4), 800–802.
<https://doi.org/10.1093/biomet/75.4.800>

Holm, S. (1979). A simple sequentially rejective multiple test
procedure. *Scandinavian Journal of Statistics*, *6*(2), 65–70.
<https://www.jstor.org/stable/4615733>

Lakens, D. (2013). Calculating and reporting effect sizes to facilitate
cumulative science: A practical primer for t-tests and ANOVAs.
*Frontiers in Psychology*, *4*, Article 863.
<https://doi.org/10.3389/fpsyg.2013.00863>

Mair, P., & Wilcox, R. (2020). Robust statistical methods in R using the
WRS2 package. *Behavior Research Methods*, *52*(2), 464–488.
<https://doi.org/10.3758/s13428-019-01246-w>

Rafaeli, E., & Revelle, W. (2006). A premature consensus: Are happiness
and sadness truly opposite affects? *Motivation and Emotion*, *30*(1),
1–12. <https://doi.org/10.1007/s11031-006-9004-2>

Yuen, K. K. (1974). The two-sample trimmed *t* for unequal population
variances. *Biometrika*, *61*(1), 165–170.
<https://doi.org/10.1093/biomet/61.1.165>
