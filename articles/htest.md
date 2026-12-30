# Hypothesis Tests

``` r

library(dplyr)
library(apa7)
library(tidyr)
library(ggplot2)
library(ggbeeswarm)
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

The `apa_htest` function runs common hypothesis tests on the variables
in a data frame and makes an APA-style table with one row per test. Each
row has descriptive statistics, the test statistic and its degrees of
freedom, the *p*-value, and an effect size with its confidence interval.
The tests come from the stats package (e.g., `t.test`), and the effect
sizes are computed from the data by the
[effectsize](https://easystats.github.io/effectsize/) package.

| Test | `test` | Formula | Default effect size |
|----|----|----|----|
| Welch’s or Student’s *t* test | `"t"` | `y ~ group` | Cohen’s *d* |
| One-sample *t* test | `"t"` | `y ~ 1` | Cohen’s *d* |
| Paired *t* test | `"t"` | `Pair(pre, post) ~ 1` | *d*_(av) |
| Wilcoxon rank-sum test | `"wilcoxon"` | `y ~ group` | Rank-biserial *r* |
| Wilcoxon signed-rank test | `"wilcoxon"` | `y ~ 1` or `Pair(pre, post) ~ 1` | Rank-biserial *r* |
| Correlation test | `"cor"` | `y ~ x` | The correlation itself |
| Chi-square test of independence | `"chisq"` | `y ~ group` | Cramér’s *V* |
| Fisher’s exact test | `"fisher"` | `y ~ group` | Cramér’s *V* |
| McNemar’s test | `"mcnemar"` | `Pair(before, after) ~ 1` | Cohen’s *g* |
| One-way analysis of variance (Welch’s or classic) | `"oneway"` | `y ~ group` | *η*² |
| Kruskal–Wallis test | `"kruskal"` | `y ~ group` | Rank *ε*² |
| Friedman test | `"friedman"` | `y ~ condition | id` | Kendall’s *W* |

Several outcomes on the left side of the formula, joined with `+`, give
one row each. Test results that were already computed (e.g., by
`t.test`) can also be formatted (see [Test Results Already
Computed](#test-results-already-computed)). In the console, `apa_htest`
returns an ordinary tibble. In Quarto and R Markdown documents, the
tibble is displayed as an APA-style table automatically, and
`apa_flextable` customizes it further.

## Comparing Two Groups

### Welch’s *t* test

In the studies in the `affect` data set in the psychTools package
([Rafaeli & Revelle, 2006](#ref-rafaeliPrematureConsensusAre2006)),
participants were randomly assigned to watch one of four 9-minute film
clips, and their mood was measured afterward. Did people who watched a
sad film (a documentary about the liberation of the Bergen-Belsen
concentration camp) feel different from people who watched a comedy
(*Parenthood*)? The grouping variable must have exactly two values, so
keep these two films, make the film a factor with readable labels, and
give the mood scales names that read well in a table. Also, to make the
arbitrary scales of the variables comparable to each other, each was
standardized.

``` r

d_film <- psychTools::affect |>
  filter(Film %in% c(1, 4)) |>
  transmute(
    Film = factor(Film, levels = c(1, 4), labels = c("Sad", "Comedy")),
    `Positive Affect` = PA2,
    `Negative Affect` = NA2,
    `Energetic Arousal` = EA2,
    `Tense Arousal` = TA2,
    `State Anxiety` = state2
  ) |> 
  mutate(across(-Film, \(x) scale(x) |> as.numeric()))
```

Code

``` r

d_film |>
  pivot_longer(-Film, names_to = "Mood", values_to = "Mood Intensity") |>
  filter_out(is.na(`Mood Intensity`)) |>
  mutate(m = mean(`Mood Intensity`, na.rm = TRUE),
         .by = c(Mood, Film)) |>
  arrange(Film, -m) |>
  mutate(Mood = fct_inorder(Mood)) |>
  ggplot(aes(Film, `Mood Intensity`)) +
  ggbeeswarm::geom_quasirandom(aes(color = Film),pch = 16, size = .5) +
  stat_summary(aes(color = Film), fun.data = mean_ci) +
  stat_summary(
    fun.data = mean_ci,
    geom = "label",
    aes(
      # color = Film,
      hjust = ((Film == "Sad") - .5)  * 1.7 + .5,
      label = after_stat(signs::signs(
        y, accuracy = .01, trim_leading_zeros = TRUE
      ))
    ),
    size = 14 * .8 / ggplot2::.pt,
    border.color = NA,
    label.padding = margin()
  ) +
  geom_violin(aes(fill = Film),
              scale = "width",
              colour = NA,
              alpha = .4) +
  facet_grid(cols = vars(Mood),
             labeller = ggplot2::label_wrap_gen(12)) +
  theme_light(14, my_font) +
  theme(legend.position = "none",
        axis.text.x = element_text(hjust = c(.7, .3))) +
  scale_fill_viridis_d(begin = .3, end = .7) +
  scale_color_viridis_d(begin = .3, end = .7) + 
  scale_x_discrete(expand = expansion(add = 1.3))
```

![](htest_files/figure-html/fig-welch-1.png)

Figure 1

Comparing Mean Mood After a Sad Film and a Comedy

``` r

apa_htest(
  d_film,
  `Positive Affect` + `Negative Affect` + `Energetic Arousal` +
    `Tense Arousal` + `State Anxiety` ~ Film
) |> 
  mutate(`*df*` = as.integer(as.numeric(gsub("[^0-9.]", "", `*df*`)))) |> 
  apa_flextable()
```

| Variable | Sad |  |  | Comedy |  | t | df | p | Cohen’s d | 95% CI |
|----|----|----|----|----|----|----|----|----|----|----|
|  | M | SD |  | M | SD |  |  |  |  |  |
| Positive Affect | −0.35 | 0.91 |  |  0.34 | 0.97 | −4.74 | 164 | \<.001 | −0.73 | \[−1.05, −0.42\] |
| Negative Affect |  0.63 | 0.97 |  | −0.62 | 0.52 | 10.32 | 125 | \<.001 |  1.60 | \[ 1.24,  1.96\] |
| Energetic Arousal | −0.25 | 0.90 |  |  0.24 | 1.04 | −3.27 | 162 |  .001 | −0.51 | \[−0.81, −0.20\] |
| Tense Arousal |  0.43 | 1.07 |  | −0.42 | 0.71 |  6.00 | 142 | \<.001 |  0.93 | \[ 0.61,  1.25\] |
| State Anxiety |  0.59 | 0.96 |  | −0.53 | 0.70 |  6.12 | 72 | \<.001 |  1.33 | \[ 0.85,  1.80\] |

Table 1

Welch’s *t* Tests Comparing Mood After a Sad Film and a Comedy

By default, the table shows each group’s mean (*M*) and standard
deviation (*SD*) under a spanner with the group’s name. Then come
Welch’s *t* test, its *p*-value, and Cohen’s *d* with its 95% confidence
interval. Welch’s test does not assume equal variances, so its degrees
of freedom are not whole numbers and differ from row to row. They get
their own column (*df*). When all rows have the same degrees of freedom,
as in Student’s *t* test below, they appear in the column header instead
(e.g., *t*(165)).

Differences are the first group (in factor level order) minus the
second, so a positive *d* means that people who watched the sad film had
the larger mean. After the sad film, people felt much more negative
affect and tension, and after the comedy, much more positive affect and
energy. To flip the direction, reorder the factor levels (e.g., with
[`forcats::fct_rev`](https://forcats.tidyverse.org/reference/fct_rev.html)).

### Student’s *t* test and Hedges’ *g*

With `var_equal = TRUE`, the table shows Student’s *t* test, which
assumes equal variances, and Cohen’s *d* uses the pooled standard
deviation. Hedges’ *g* corrects *d* for its small-sample bias.

``` r

apa_htest(
  d_film,
  `Positive Affect` + `Energetic Arousal` ~ Film,
  var_equal = TRUE,
  effect_size = "hedges_g"
)
```

| Variable | Sad |  |  | Comedy |  | t(165) | p | Hedges’ g | 95% CI |
|----|----|----|----|----|----|----|----|----|----|
|  | M | SD |  | M | SD |  |  |  |  |
| Positive Affect | −0.35 | 0.91 |  | 0.34 | 0.97 | −4.73 | \<.001 | −0.73 | \[−1.04, −0.42\] |
| Energetic Arousal | −0.25 | 0.90 |  | 0.24 | 1.04 | −3.27 |  .001 | −0.50 | \[−0.81, −0.20\] |

Table 2

Student’s *t* Tests Comparing Positive Affect and Energetic Arousal
After a Sad Film and a Comedy With Hedges’ *g*

### One-sided tests and other test options

Other arguments are passed to the test function. For example,
`alternative = "greater"` makes a one-sided test, here of whether people
felt more negative affect after the sad film than after the comedy.
Effect size intervals stay two-sided, and the table note says that the
*p*-values are one-sided.

``` r

tbl_greater <- apa_htest(
  d_film,
  `Negative Affect` ~ Film,
  alternative = "greater"
)
```

```` markdown
```{r}
#| label: tbl-one-sided
#| apa7-width: landscape
#| tbl-cap: "One-Sided Welch's *t* Test of Negative Affect"
#| apa-note: !expr 'apa_note(tbl_greater)'

tbl_greater
```
````

| Variable | Sad |  |  | Comedy |  | t(125.57) | p | Cohen’s d | 95% CI |
|----|----|----|----|----|----|----|----|----|----|
|  | M | SD |  | M | SD |  |  |  |  |
| Negative Affect | 0.63 | 0.97 |  | −0.62 | 0.52 | 10.32 | \<.001 | 1.60 | \[1.24, 1.96\] |

Table 3

One-Sided Welch’s *t* Test of Negative Affect

*Note*. Welch’s *t* test compares the groups of Film without assuming
equal variances. *N* = 167. The *p*-value is one-sided (alternative:
greater). Cohen’s *d* uses the average of the two groups’ variances.
CI = confidence interval for Cohen’s *d*.

## One-Sample Tests

To compare a mean with a fixed value, put `1` on the right side of the
formula and give the value as `mu`. The `sat.act` data set in the psych
package ([Revelle, 2026](#ref-revellePsychProceduresPsychological2026))
has the self-reported SAT scores of 700 people. SAT section scores were
scaled to have a mean of 500. Is the mean SAT Verbal score in `sat.act`
different from 500?

``` r

d_sat <- psych::sat.act |>
  transmute(`SAT-V` = SATV)

apa_htest(d_sat, `SAT-V` ~ 1, mu = 500)
```

| Variable | M      | SD     | t(699) | p      | Cohen’s d | 95% CI         |
|----------|--------|--------|--------|--------|-----------|----------------|
| SAT-V    | 612.23 | 112.90 | 26.30  | \<.001 | 0.99      | \[0.90, 1.08\] |

Table 4

One-Sample *t* Test of SAT Verbal Scores Against 500

## Paired Tests

### One pair

In the `sleep` data set, 10 patients each took two sleep drugs. The
outcome variable represents the number of hours of extra sleep compared
to a control condition (not shown here). Paired data must be in wide
format, with one column per measurement.

``` r

d_sleep <- sleep |>
  tidyr::pivot_wider(names_from = group, values_from = extra, names_prefix = "Drug ")
d_sleep
```

```
# A tibble: 10 × 3
   ID    `Drug 1` `Drug 2`
   <fct>    <dbl>    <dbl>
 1 1          0.7      1.9
 2 2         -1.6      0.8
 3 3         -0.2      1.1
 4 4         -1.2      0.1
 5 5         -0.1     -0.1
 6 6          3.4      4.4
 7 7          3.7      5.5
 8 8          0.8      1.6
 9 9          0        4.6
10 10         2        3.4
```

Code

``` r

sleep |> 
  rename(Drug = group,
         Hours = extra) |> 
  ggplot(aes(Drug, Hours)) + 
  geom_line(aes(group = ID), color = "gray") + 
  geom_violin(aes(fill = Drug), color = NA, scale = "area", width = .9, alpha = .2) +
  geom_point(aes(color = Drug), pch = 16) + 
  stat_summary(fun.data = mean_ci, position = position_nudge(c(-.05, .05)), aes(color = Drug)) + 
  stat_summary(
    fun.data = mean_ci,
    geom = "text",
    aes(
      color = Drug,
      hjust = ((Drug == 1) - .5)  * 2.7 + .5,
      label = after_stat(signs::signs(
        y, accuracy = .01
      ))
    ),
    size = 14 * .8 / ggplot2::.pt
  )+ 
  theme_minimal(16, my_font) + 
  theme(legend.position = "none") + 
  scale_color_viridis_d(begin = .3, end = .7) + 
  scale_fill_viridis_d(begin = .3, end = .7)
```

![](htest_files/figure-html/fig-sleep-1.png)

Figure 2

Mean Additional Hours of Sleep by Drug Condition

To test whether the means of the paired variables are significantly
different, put the two variables of each pair in
[`Pair()`](https://rdrr.io/r/stats/Pair.html), with `1` on the right
side of the formula, just as would be done in the `t.test` function:

``` r

tbl_sleep <- apa_htest(d_sleep, Pair(`Drug 1`, `Drug 2`) ~ 1)
```

The table note extracted with `apa_note` says how *d* was standardized:

```` markdown
```{r}
#| label: tbl-paired
#| tbl-cap: "Paired-Samples *t* test"
#| apa-note: !expr 'apa7::apa_note(tbl_sleep)'
tbl_sleep
```
````

| Variable          | Drug 1 |      |     | Drug 2 |      | t(9)  | p    | dav   | 95% CI           |
|-------------------|--------|------|-----|--------|------|-------|------|-------|------------------|
|                   | M      | SD   |     | M      | SD   |       |      |       |                  |
| Drug 1 vs. Drug 2 | 0.75   | 1.79 |     | 2.33   | 2.00 | −4.06 | .003 | −0.83 | \[−1.23, −0.43\] |

Table 5

Paired-Samples *t* test

*Note*. Paired *t* test compares Drug 1 with Drug 2. *N* = 10. *d*_(av)
divides the mean difference by the average of the two variables’
standard deviations ([Lakens,
2013](#ref-lakensCalculatingReportingEffect2013)). CI = confidence
interval for *d*_(av).

With one pair, the variable names head their descriptive statistics, and
differences are the first variable minus the second.

### Effect sizes for paired data

Paired data have several versions of Cohen’s *d*, which differ in the
standard deviation that the mean difference is divided by ([Lakens,
2013](#ref-lakensCalculatingReportingEffect2013)):

| `effect_size` | Effect size | Mean difference divided by |
|----|----|----|
| `"d_av"` (default) | *d*_(av) | The average of the two variables’ *SD*s |
| `"d_z"` | *d*_(z) | The *SD* of the differences |
| `"d_rm"` | *d*_(rm) | The *SD* of the differences, corrected for the correlation between the variables |
| `"g_av"`, `"g_z"`, `"g_rm"` | *g*_(av), *g*_(z), *g*_(rm) | As above, with Hedges’ small-sample correction |

The default, *d*_(av), is on the same scale as *d* for two independent
groups, so it can be compared with between-subjects studies. *d*_(z) is
often much larger, because the *SD* of the differences is small when the
two variables are highly correlated. It describes how consistent the
change is rather than how large it is relative to individual
differences. `"cohens_d"` is the same as `"d_av"`, and `"hedges_g"` is
the same as `"g_av"`. All of them come from
[`effectsize::repeated_measures_d`](https://easystats.github.io/effectsize/reference/repeated_measures_d.html).

``` r

apa_htest(d_sleep, Pair(`Drug 1`, `Drug 2`) ~ 1, effect_size = "d_z")
```

| Variable          | Drug 1 |      |     | Drug 2 |      | t(9)  | p    | dz    | 95% CI           |
|-------------------|--------|------|-----|--------|------|-------|------|-------|------------------|
|                   | M      | SD   |     | M      | SD   |       |      |       |                  |
| Drug 1 vs. Drug 2 | 0.75   | 1.79 |     | 2.33   | 2.00 | −4.06 | .003 | −1.28 | \[−2.12, −0.45\] |

Table 6

Paired-Samples *t* Test With *d*_(z)

### Several pairs

In this made-up study, anxiety and depression were measured before and
after an intervention designed specifically to reduce anxiety:

``` r

set.seed(1)
d_prepost <- tibble(
  `Anxiety Pre` = rnorm(40, 50, 10),
  `Anxiety Post` = `Anxiety Pre` - rnorm(40, 6, 6),
  `Depression Pre` = rnorm(40, 50, 10),
  `Depression Post` = `Depression Pre` - rnorm(40, 1, 3)
)
```

Code

``` r

d_prepost |>
  mutate(ID = row_number()) |>
  pivot_longer(-ID, values_to = "Intensity") |>
  separate(name, c("Mood", "Time")) |>
  mutate(Time = factor(Time, levels = c("Pre", "Post"))) |>
  ggplot(aes(Time, Intensity)) +
  geom_line(aes(group = ID), color = "gray") +
  geom_violin(
    aes(fill = Time),
    color = NA,
    scale = "area",
    width = .9,
    alpha = .2
  ) +
  geom_point(aes(color = Time), pch = 16) +
  stat_summary(fun.data = mean_ci,
               position = position_nudge(c(-.1, .1)),
               aes(color = Time)) +
  stat_summary(
    fun.data = mean_ci,
    geom = "text",
    aes(
      color = Time,
      hjust = ((Time == "Pre") - .5)  * 2.5 + .5,
      label = after_stat(signs::signs(y, accuracy = .1))
    ),
    size = 0.8 * 16 / ggplot2::.pt
  ) +
  facet_grid(cols = vars(Mood)) +
  theme_light(16, my_font) +
  theme(legend.position = "none") +
  scale_color_viridis_d(begin = .3, end = .7) +
  scale_fill_viridis_d(begin = .3, end = .7)
```

![](htest_files/figure-html/fig-several-pairs-1.png)

Figure 3

Mean Anxiety and Depression Before and After Intervention

To test several pairs of variables, join paired variables with `+` to
get one row per pair. Their descriptive statistics are headed “First”
and “Second” unless you set `pair_labels`.

``` r

apa_htest(
  d_prepost,
  Pair(`Anxiety Pre`, `Anxiety Post`) + Pair(`Depression Pre`, `Depression Post`) ~ 1,
  pair_labels = c("Pretest", "Posttest")
) |> 
  mutate(Variable = apa7::hanging_indent(Variable, width = 20)) |> 
  apa_flextable(no_format_columns = Variable) |> 
  flextable::width(width = c(1.58,.5,.5, .02,.5,.5, rep(.6, 3), 1.1)) 
```

[TABLE]

Table 7

Paired-Samples *t* Tests of Anxiety and Depression Before and After
Treatment

Each pair uses the rows in which both of its variables are observed.

## Wilcoxon Tests

With `test = "wilcoxon"`, the table shows each group’s median (*Mdn*),
the Wilcoxon test statistic (*W* for the rank-sum test, *V* for the
signed-rank test), and the rank-biserial correlation (*r*_(rb)). Like
other correlations, *r*_(rb) ranges from −1 to 1 and has no leading
zero.

``` r

apa_htest(
  d_film,
  `Negative Affect` + `Tense Arousal` ~ Film,
  test = "wilcoxon",
  exact = FALSE
) |>
  rename(`*Mdn*_Sad` = `Sad_*Mdn*`,
         `*Mdn*_Comedy` = `Comedy_*Mdn*`)
```

| Variable        | Mdn  |        | W        | p      | rrb | 95% CI       |
|-----------------|------|--------|----------|--------|-----|--------------|
|                 | Sad  | Comedy |          |        |     |              |
| Negative Affect | 0.51 | −0.95  | 6,259.50 | \<.001 | .80 | \[.72, .85\] |
| Tense Arousal   | 0.54 | −0.36  | 5,175.00 | \<.001 | .48 | \[.34, .61\] |

Table 8

Wilcoxon Rank-Sum Tests Comparing Negative Affect and Tense Arousal
After a Sad Film and a Comedy

With ties in the data, `wilcox.test` cannot compute exact *p*-values and
warns about it. `exact = FALSE` asks for the normal approximation
without the warning.

Signed-rank tests use the same formulas as one-sample and paired *t*
tests:

``` r

apa_htest(
  d_sleep,
  Pair(`Drug 1`, `Drug 2`) ~ 1,
  test = "wilcoxon",
  exact = FALSE
) |> 
  rename(`*Mdn*_Drug 1` = `Drug 1_*Mdn*`,
         `*Mdn*_Drug 2` = `Drug 2_*Mdn*`)
```

| Variable          | Mdn    |        | V   | p    | rrb   | 95% CI           |
|-------------------|--------|--------|-----|------|-------|------------------|
|                   | Drug 1 | Drug 2 |     |      |       |                  |
| Drug 1 vs. Drug 2 | 0.35   | 1.75   | 0   | .009 | −1.00 | \[−1.00, −1.00\] |

Table 9

Wilcoxon Signed-Rank Test of Extra Sleep Under Two Drugs

Every patient slept more with Drug 2 (or the same with both), so
*r*_(rb) is −1.00.

## Comparing Several Groups

Two-group tests need exactly two groups. To compare more, use
`test = "oneway"` for a one-way analysis of variance of the means or
`test = "kruskal"` for a Kruskal–Wallis test of the ranks. To find out
which groups differ from which, follow these tests with `apa_pairwise`
(see [Post Hoc
Comparisons](https://wjschne.github.io/apa7/articles/posthoc.md)). Here,
all four films of the `affect` data set are compared: a sad documentary,
a horror film (*Halloween*), a neutral nature film, and a comedy.

``` r

d_films <- psychTools::affect |>
  transmute(
    Film = factor(Film, levels = 1:4, labels = c("Sad", "Fear", "Neutral", "Humor")),
    `Positive Affect` = PA2,
    `Negative Affect` = NA2
  )
```

### One-way analysis of variance

By default, `test = "oneway"` gives Welch’s *F* test
([`oneway.test`](https://rdrr.io/r/stats/oneway.test.html)), which does
not assume equal variances, with each group’s mean and standard
deviation. The *F* test has two degrees of freedom, *df*₁ and *df*₂.

``` r

tbl_oneway <- apa_htest(d_films, `Positive Affect` + `Negative Affect` ~ Film, test = "oneway")
```

```` markdown
```{r}
#| label: tbl-oneway
#| apa7-width: landscape
#| tbl-cap: "Welch's One-Way Analyses of Variance of Mood After Four Films"
#| apa-note: !expr 'apa_note(tbl_oneway)'
tbl_oneway
```
````

| Variable | Sad |  |  | Fear |  |  | Neutral |  |  | Humor |  | F | df1 | df2 | p | η2 | 95% CI |
|----|----|----|----|----|----|----|----|----|----|----|----|----|----|----|----|----|----|
|  | M | SD |  | M | SD |  | M | SD |  | M | SD |  |  |  |  |  |  |
| Positive Affect | 7.27 | 5.93 |  | 8.08 | 6.18 |  | 8.75 | 6.45 |  | 11.75 | 6.31 |  8.23 | 3 | 180.78 | \<.001 | .12 | \[.04, .20\] |
| Negative Affect | 8.67 | 5.35 |  | 5.37 | 5.18 |  | 2.89 | 4.13 |  |  1.79 | 2.88 | 39.37 | 3 | 173.70 | \<.001 | .40 | \[.29, .49\] |

Table 10

Welch’s One-Way Analyses of Variance of Mood After Four Films

*Note*. Welch’s one-way analyses of variance compare the groups of Film
without assuming equal variances. *N* = 330. *η*² is approximated from
Welch’s *F* and its degrees of freedom. *η*² = eta squared;
CI = confidence interval for *η*².

The effect size is *η*², computed from *F* and its degrees of freedom by
[`effectsize::F_to_eta2`](https://easystats.github.io/effectsize/reference/F_to_eta2.html).
For Welch’s *F*, this is an approximation, and the note says so.
`effect_size = "omega_squared"` or `"epsilon_squared"` gives the less
biased *ω*² or *ε*², and `var_equal = TRUE` gives the classic *F* test,
for which these effect sizes are exact. For a table with sums of squares
and mean squares, fit the model with `aov` and use `apa_anova`.

### Kruskal–Wallis test

`test = "kruskal"` compares the groups’ ranks, with each group’s median
and the rank *ε*² effect size (*ε*²_(R)). With the version of effectsize
on CRAN at this writing, its interval is bootstrapped, so set a seed for
reproducible values.

``` r

set.seed(1)
apa_htest(d_films, `Positive Affect` + `Negative Affect` ~ Film, test = "kruskal")
```

| Variable | Sad |  | Fear |  | Neutral |  | Humor | χ2 | df | p | ε2R | 95% CI |
|----|----|----|----|----|----|----|----|----|----|----|----|----|
|  | Mdn |  | Mdn |  | Mdn |  | Mdn |  |  |  |  |  |
| Positive Affect | 6 |  | 7 |  | 8 |  | 12 |  24.44 | 3 | \<.001 | .07 | \[.04, .15\] |
| Negative Affect | 8 |  | 4 |  | 1 |  |  0 | 106.62 | 3 | \<.001 | .32 | \[.24, .41\] |

Table 11

Kruskal–Wallis Tests of Mood After Four Films

`effect_size = "rank_eta_squared"` gives rank *η*² (*η*²_(H)) instead.

### Repeated measures: Friedman test

The Friedman test compares conditions measured on the same people. Its
data are in long form, with one row per person and condition, and the
formula names the conditions and the people, separated by `|`, as in
[`friedman.test`](https://rdrr.io/r/stats/friedman.test.html). In the
`OBrienKaiser` data set of the carData package, 16 people’s scores were
measured before treatment, after treatment, and at follow-up, five times
in each phase. Averaging the five measurements of each phase gives one
score per person and phase:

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

``` r

set.seed(1)
tbl_friedman <- apa_htest(d_obk, Score ~ Phase | id, test = "friedman")
```

```` markdown
```{r}
#| label: tbl-friedman
#| tbl-cap: "Friedman Test of Scores Before Treatment, After Treatment, and at Follow-Up"
#| apa-note: !expr 'apa_note(tbl_friedman)'
tbl_friedman
```
````

| Variable | Pretest |  | Posttest |  | Follow-up | χ2 | df | p | Kendall’s W | 95% CI |
|----|----|----|----|----|----|----|----|----|----|----|
|  | Mdn |  | Mdn |  | Mdn |  |  |  |  |  |
| Score | 4 |  | 5.50 |  | 6.50 | 14.77 | 2 | \<.001 | .46 | \[.23, .78\] |

Table 12

Friedman Test of Scores Before Treatment, After Treatment, and at
Follow-Up

*Note*. Friedman test compares the conditions of Phase within Id. The
test uses the levels of Id observed in every condition. *N* = 16.
CI = confidence interval for Kendall’s *W*.

The effect size is Kendall’s *W*, which ranges from 0 (no agreement
among people about the order of the conditions) to 1 (complete
agreement). People who were not observed in every condition are dropped.
When a person has the same score in two conditions (ties), effectsize
warns that Kendall’s *W* is not corrected for them; the warning is
hidden here.

## Correlation Tests

With `test = "cor"`, each variable on the left is correlated with the
variable on the right. The table shows the sample size, the correlation
with its confidence interval, and the *t* test of the correlation. The
`epi.bfi` data in the psychTools package ([Revelle,
2019](#ref-revellePsychToolsToolsAccompany2019)) has personality,
depression, and anxiety scores from 231 undergraduates. How strongly do
depression, anxiety, and extraversion correlate with neuroticism?

``` r

d_personality <- psychTools::epi.bfi |>
  as_tibble() |>
  select(
    Neuroticism = bfneur,
    Extraversion = bfext,
    Depression = bdi,
    Anxiety = traitanx
  )

apa_htest(
  d_personality,
  Depression + Anxiety + Extraversion ~ Neuroticism,
  test = "cor"
)
```

| Variable     | n   | r   | 95% CI        | t(229) | p      |
|--------------|-----|-----|---------------|--------|--------|
| Depression   | 231 | .47 | \[ .36, .56\] |  7.97  | \<.001 |
| Anxiety      | 231 | .59 | \[ .50, .67\] | 11.14  | \<.001 |
| Extraversion | 231 | .04 | \[−.09, .17\] |  0.56  |  .57   |

Table 13

Pearson Correlations of Depression, Anxiety, and Extraversion With
Neuroticism

`method = "spearman"` or `method = "kendall"` gives rank correlations,
which have no confidence interval:

``` r

apa_htest(
  d_personality,
  Depression + Anxiety ~ Neuroticism,
  test = "cor",
  method = "spearman",
  exact = FALSE
)
```

| Variable   | n   | ρ   | p      |
|------------|-----|-----|--------|
| Depression | 231 | .47 | \<.001 |
| Anxiety    | 231 | .62 | \<.001 |

Table 14

Spearman Correlations of Depression and Anxiety With Neuroticism

To display all the correlations among a set of variables, use `apa_cor`
(see the [correlations
article](https://wjschne.github.io/apa7/articles/correlations.md)).

## Chi-Square Tests of Independence

With `test = "chisq"`, each variable on the left is cross-tabulated with
the variable on the right and tested for independence. The default
effect size is Cramér’s *V*. For 2 × 2 tables, `effect_size = "phi"`
gives *φ*.

The `survey` data in the MASS package ([Venables & Ripley,
2002](#ref-ripleyModernApplied2002)) has the answers of 237 statistics
students to questions about themselves, including which hand they write
with, which hand is on top when they clap, and which arm is on top when
they fold their arms. Do left-handed and right-handed writers differ in
how they clap, how they fold their arms, or whether they smoke?

``` r

d_survey <- MASS::survey |>
  as_tibble() |>
  transmute(
    `Writing Hand` = W.Hnd,
    Clapping = factor(Clap,
                      levels = c("Left", "Right", "Neither"),
                      labels = c("Left hand on top", "Right hand on top", "Neither")),
    `Arm Folding` = factor(Fold,
                           levels = c("L on R", "R on L", "Neither"),
                           labels = c("Left arm on top", "Right arm on top", "Neither")),
    Smoker = factor(Smoke != "Never", labels = c("No", "Yes"))
  )
```

Descriptive statistics can be seen in [Table 15](#tbl-descriptives).

``` r

d_survey |> 
  apa_descriptives(by = `Writing Hand`, missing = "row")
```

| Variable           | Left (n = 18) | Right (n = 218) | Total (N = 236) |
|--------------------|---------------|-----------------|-----------------|
| Clapping, n (%)    |               |                 |                 |
| Left hand on top   | 9 (50.0)      | 29 (13.4)       | 38 (16.2)       |
| Right hand on top  | 4 (22.2)      | 143 (65.9)      | 147 (62.6)      |
| Neither            | 5 (27.8)      | 45 (20.7)       | 50 (21.3)       |
| Missing            | 0             | 1               | 1               |
| Arm Folding, n (%) |               |                 |                 |
| Left arm on top    | 10 (55.6)     | 88 (40.4)       | 98 (41.5)       |
| Right arm on top   | 7 (38.9)      | 113 (51.8)      | 120 (50.8)      |
| Neither            | 1 (5.6)       | 17 (7.8)        | 18 (7.6)        |
| Smoker, n (%)      |               |                 |                 |
| No                 | 13 (72.2)     | 175 (80.6)      | 188 (80.0)      |
| Yes                | 5 (27.8)      | 42 (19.4)       | 47 (20.0)       |
| Missing            | 0             | 1               | 1               |

Table 15

Variable Frequencies and Percentages by Writing Hand

The formal significance tests are seen in [Table 16](#tbl-chisq).

``` r

apa_htest(
  d_survey,
  Clapping + `Arm Folding` + Smoker ~ `Writing Hand`,
  test = "chisq"
) |> 
  apa_flextable(note = TRUE)
```

| Variable | N | χ2 | df | p | Cramér’s V | 95% CI |
|----|----|----|----|----|----|----|
| Clapping | 235 | 19.25 | 2 | \<.001 | .29 | \[.15, .41\] |
| Arm Folding | 236 |  1.58 | 2 |  .45  | .08 | \[.00, .19\] |
| Smoker | 235 |  0.30 | 1 |  .58  | .06 | \[.00, .18\] |
| Note. Chi-square tests of independence with Writing Hand. 2 × 2 tables use Yates’s continuity correction. n = 235–236 for each test. CI = confidence interval for Cramér’s V. |  |  |  |  |  |  |

Table 16

Chi-Square Tests of Clapping, Arm Folding, and Smoking by Writing Hand

Left-handed writers were much more likely than right-handed writers to
clap with the left hand on top, but the two groups did not differ in how
they folded their arms or in how many smoked. As in `chisq.test`, 2 × 2
tables (here, Smoker × Writing Hand) use Yates’s continuity correction,
and the note says so. Use `correct = FALSE` to turn it off. If some
expected counts are small, `chisq.test` warns that the chi-square
approximation may be incorrect. Here, only 18 students wrote with their
left hand, so it warns for every table (the warnings are hidden with the
`warning: false` chunk option). With so few cases in a group, Fisher’s
exact test is safer. To display the cell counts of one contingency
table, use `apa_chisq` (see the [contingency tables
article](https://wjschne.github.io/apa7/articles/chisquare.md)).

### Fisher’s exact test

`test = "fisher"` runs
[`fisher.test`](https://rdrr.io/r/stats/fisher.test.html) instead. It
computes the *p*-value exactly, so it has no test statistic and no
warnings about small expected counts.

``` r

apa_htest(
  d_survey,
  Clapping + `Arm Folding` + Smoker ~ `Writing Hand`,
  test = "fisher"
)
```

| Variable    | N   | p      | Cramér’s V | 95% CI       |
|-------------|-----|--------|------------|--------------|
| Clapping    | 235 | \<.001 | .29        | \[.15, .41\] |
| Arm Folding | 236 |  .48   | .08        | \[.00, .19\] |
| Smoker      | 235 |  .37   | .06        | \[.00, .18\] |

Table 17

Fisher’s Exact Tests of Clapping, Arm Folding, and Smoking by Writing
Hand

For 2 × 2 tables, `effect_size = "oddsratio"` gives the odds ratio
(*OR*) from
[`effectsize::oddsratio`](https://easystats.github.io/effectsize/reference/oddsratio.html):
the odds of the outcome’s first category in the first group divided by
its odds in the second group. Here, the odds of not smoking for
left-handed writers are divided by those for right-handed writers:

``` r

apa_htest(d_survey, Smoker ~ `Writing Hand`, test = "fisher", effect_size = "oddsratio")
```

| Variable | N   | p   | OR   | 95% CI         |
|----------|-----|-----|------|----------------|
| Smoker   | 235 | .37 | 0.62 | \[0.21, 1.85\] |

Table 18

Fisher’s Exact Test of Smoking by Writing Hand

## McNemar’s Test

McNemar’s test compares two paired categorical variables, such as the
same people’s answers to a yes-or-no question at two times. Like paired
*t* tests, it takes each pair of variables in
[`Pair()`](https://rdrr.io/r/stats/Pair.html). The example from the help
page of [`mcnemar.test`](https://rdrr.io/r/stats/mcnemar.test.html) has
1,600 people’s approval of a president’s performance in two surveys a
month apart:

``` r

# 794 approved both times, 150 approved and then disapproved, 86
# disapproved and then approved, and 570 disapproved both times
n_people <- c(794, 150, 86, 570)
d_approval <- tibble(
  `First Survey` = rep(c("Approve", "Approve", "Disapprove", "Disapprove"), times = n_people),
  `Second Survey` = rep(c("Approve", "Disapprove", "Approve", "Disapprove"), times = n_people)
)
```

``` r

apa_htest(d_approval, Pair(`First Survey`, `Second Survey`) ~ 1, test = "mcnemar")
```

| Variable                       | N     | χ2    | df  | p      | Cohen’s g | 95% CI       |
|--------------------------------|-------|-------|-----|--------|-----------|--------------|
| First Survey vs. Second Survey | 1,600 | 16.82 | 1   | \<.001 | .14       | \[.07, .19\] |

Table 19

McNemar’s Test of Presidential Approval in Two Surveys

Only the people whose answers changed bear on the test: 150 people went
from approval to disapproval and 86 the other way. The effect size is
Cohen’s *g* (from
[`effectsize::cohens_g`](https://easystats.github.io/effectsize/reference/cohens_g.html)),
the larger share of those changes minus .50 (here, 150/236 − .50 = .14).
As in `mcnemar.test`, 2 × 2 tables use a continuity correction, and
`correct = FALSE` turns it off.

## Different Tests in One Table

A results section often reports different kinds of tests together: here,
whether female and male students differ in height and pulse (*t* tests),
in writing hand and smoking (chi-square tests), and whether pulse is
related to age (a correlation). Give `apa_htest` a list of formulas,
each named by its test, and the tests share one table, with a row for
each test in the order given:

``` r

d_students <- MASS::survey |>
  as_tibble() |>
  transmute(
    Sex,
    `Height (cm)` = Height,
    `Pulse (beats per minute)` = Pulse,
    Age,
    `Writing hand` = W.Hnd,
    Smoker = factor(Smoke != "Never", labels = c("No", "Yes"))
  )

apa_htest(
  d_students,
  list(
    t = `Height (cm)` + `Pulse (beats per minute)` ~ Sex,
    chisq = `Writing hand` + Smoker ~ Sex,
    cor = `Pulse (beats per minute)` ~ Age
  )
) |>
  apa_flextable(note = TRUE)
```

| Variable | Test | Statistic | df | p | Effect size | Value | 95% CI |
|----|----|----|----|----|----|----|----|
| Height (cm) | Welch’s t | −12.92 | 192.70 | \<.001 | Cohen’s d | −1.79 | \[−2.11, −1.46\] |
| Pulse (beats per minute) | Welch’s t |   1.14 | 188.70 |  .26  | Cohen’s d |  0.16 | \[−0.12,  0.45\] |
| Writing hand | χ2 |   0.24 |   1    |  .63  | Cramér’s V |   .05 | \[  .00,   .18\] |
| Smoker | χ2 |   1.79 |   1    |  .18  | Cramér’s V |   .10 | \[  .00,   .23\] |
| Pulse (beats per minute) | Pearson’s r |  | 190    |  .10  | r |  −.12 | \[ −.26,   .02\] |
| Note. Welch’s t tests compare the groups of Sex without assuming equal variances. n = 191–208 for each test. Cohen’s d uses the average of the two groups’ variances. Chi-square tests of independence with Sex. 2 × 2 tables use Yates’s continuity correction. N = 235. Pearson correlation with Age. N = 192. CI = confidence interval for the effect size. |  |  |  |  |  |  |  |

Table 20

Sex Differences and the Correlation of Pulse With Age

Because the tests report different statistics, the table has the same
columns for every test. The Test column names each test and its
statistic, the effect size is named in each row, and correlations show
*r* with its degrees of freedom. The numbers are the same as in the
tables of one kind of test above. Descriptive statistics differ by kind
of test, so they are left out; [Table 15](#tbl-descriptives) shows how
to report them with `apa_descriptives`.

`effect_size` applies to the tests it concerns (e.g.,
`effect_size = "hedges_g"` changes the *t* tests and leaves the
chi-square tests with Cramér’s *V*). A list of test results of different
kinds, such as `list(t.test(...), chisq.test(...))`, gives the same
layout.

## Several Studies in One Table

The `affect` data come from two studies, called Maps and Flat. To run
the same tests in each study, give `apa_htest` a named list with a data
frame for each. Here, `split` makes the list from one data frame:

``` r

d_studies <- psychTools::affect |>
  filter(Film %in% c(1, 4)) |>
  transmute(
    Study = factor(Study, levels = c("maps", "flat"), labels = c("Maps", "Flat")),
    Film = factor(Film, levels = c(1, 4), labels = c("Sad", "Comedy")),
    `Positive Affect` = PA2,
    `Negative Affect` = NA2
  )

split(d_studies, d_studies$Study) |>
  apa_htest(`Positive Affect` + `Negative Affect` ~ Film) |>
  apa_flextable(note = TRUE)
```

| Variable | Sad |  |  | Comedy |  | t | df | p | Cohen’s d | 95% CI |
|----|----|----|----|----|----|----|----|----|----|----|
|  | M | SD |  | M | SD |  |  |  |  |  |
| Maps |  |  |  |  |  |  |  |  |  |  |
| Positive Affect | 8.83 | 6.16 |  | 14.16 | 5.94 | −3.93 | 77.68 | \<.001 | −0.88 | \[−1.34, −0.42\] |
| Negative Affect | 8.93 | 5.10 |  |  2.00 | 2.91 |  7.55 | 66.34 | \<.001 |  1.67 | \[ 1.15,  2.18\] |
| Flat |  |  |  |  |  |  |  |  |  |  |
| Positive Affect | 5.66 | 5.28 |  |  9.77 | 5.97 | −3.41 | 85.00 |  .001 | −0.73 | \[−1.16, −0.29\] |
| Negative Affect | 8.40 | 5.65 |  |  1.61 | 2.88 |  6.93 | 57.90 | \<.001 |  1.51 | \[ 1.00,  2.02\] |
| Note. Welch’s t tests compare the groups of Film without assuming equal variances. N = 80 (Maps) and 87 (Flat). Cohen’s d uses the average of the two groups’ variances. CI = confidence interval for Cohen’s d. |  |  |  |  |  |  |  |  |  |  |

Table 21

Welch’s *t* Tests of Mood After a Sad Film and a Comedy in Two Studies

Data frames that are separate go in a list with the name of each study,
such as `list("Study 1" = d1, "Study 2" = d2)`. The numbers are the same
as in a table of each study alone, and the note gives the sample size of
each. If a study did not measure one of the outcomes, a message says so,
and that study has no row for it.

With one outcome, each study has a row:

``` r

split(d_studies, d_studies$Study) |>
  apa_htest(`Negative Affect` ~ Film) |>
  apa_flextable(note = TRUE)
```

| Study | Sad |  |  | Comedy |  | t | df | p | Cohen’s d | 95% CI |
|----|----|----|----|----|----|----|----|----|----|----|
|  | M | SD |  | M | SD |  |  |  |  |  |
| Maps | 8.93 | 5.10 |  | 2.00 | 2.91 | 7.55 | 66.34 | \<.001 | 1.67 | \[1.15, 2.18\] |
| Flat | 8.40 | 5.65 |  | 1.61 | 2.88 | 6.93 | 57.90 | \<.001 | 1.51 | \[1.00, 2.02\] |
| Note. Welch’s t tests compare the groups of Film without assuming equal variances. The outcome is Negative Affect. N = 80 (Maps) and 87 (Flat). Cohen’s d uses the average of the two groups’ variances. CI = confidence interval for Cohen’s d. |  |  |  |  |  |  |  |  |  |  |

Table 22

Welch’s *t* Tests of Negative Affect After a Sad Film and a Comedy in
Two Studies

## Equivalence Tests

A nonsignificant *t* test does not show that two means are about the
same. It might only mean that the sample was too small. An equivalence
test asks the question directly: Is the difference smaller than one that
would matter? You choose the bounds, and two one-sided tests check
whether the difference is above the lower bound and below the upper
bound ([Lakens, 2017](#ref-lakensEquivalenceTestsPractical2017);
[Schuirmann, 1987](#ref-schuirmannComparisonTwoOnesided1987)).

Do men and women in `sat.act` have about the same SAT Verbal scores?
Suppose that, before seeing the data, we had decided that a difference
of less than 20 points is too small to matter:

``` r

d_sat_gender <- psych::sat.act |>
  transmute(
    Gender = factor(gender, levels = 1:2, labels = c("Men", "Women")),
    `SAT-V` = SATV,
    `SAT-Q` = SATQ
  )

tbl_equivalence <- apa_htest(
  d_sat_gender,
  `SAT-V` + `SAT-Q` ~ Gender,
  equivalence = 20
)
```

```` markdown
```{r}
#| label: tbl-equivalence
#| apa7-width: landscape
#| tbl-cap: "Equivalence Tests of SAT Scores"
#| apa-note: !expr 'apa_note(tbl_equivalence)'

tbl_equivalence
```
````

| Variable | Men |  |  | Women |  | t | df | p | Mdiff | 90% CI | pequiv |
|----|----|----|----|----|----|----|----|----|----|----|----|
|  | M | SD |  | M | SD |  |  |  |  |  |  |
| SAT-V | 615.11 | 114.16 |  | 610.66 | 112.31 | 0.50 | 498.58 |  .62  |  4.45 | \[−10.35, 19.24\] | .04 |
| SAT-Q | 635.87 | 116.02 |  | 596.00 | 113.07 | 4.35 | 492.94 | \<.001 | 39.88 | \[ 24.79, 54.97\] | .98 |

Table 23

Equivalence Tests of SAT Scores

*Note*. Welch’s *t* tests compare the groups of Gender without assuming
equal variances. *n* = 687–700 for each test. *p*_(equiv) is the larger
*p*-value of two one-sided tests of whether each difference is between
−20 and 20 ([Lakens, 2017](#ref-lakensEquivalenceTestsPractical2017);
[Schuirmann, 1987](#ref-schuirmannComparisonTwoOnesided1987)), so a
small value supports equivalence. *M*_(diff) = mean difference;
CI = confidence interval for *M*_(diff).

The usual *t* test comes first. The last column, *p*_(equiv), is the
larger *p*-value of the two one-sided tests, so a small value supports
equivalence. The mean difference and its 90% confidence interval take
the place of Cohen’s *d* and its interval, because the 90% interval is
inside the bounds exactly when *p*_(equiv) is less than .05. To add
Cohen’s *d*, use `effect_size = "cohens_d"`.

For SAT Verbal, the difference is not statistically significant, and
*p*_(equiv) is less than .05, so the scores are equivalent within 20
points. For SAT Quantitative, the difference is statistically
significant, and there is no evidence that it is smaller than 20 points.
In a sentence, `apa_text(tbl_equivalence, "SAT-V")` gives:
*t*(498.58) = 0.50, *p* = .62, *M*_(diff) = 4.45, 90% CI \[−10.35,
19.24\], *p*_(equiv) = .04.

Bounds do not have to be symmetric, and they can differ by outcome:

``` r

apa_htest(
  d_sat_gender,
  `SAT-V` + `SAT-Q` ~ Gender,
  equivalence = list(`SAT-V` = 20, `SAT-Q` = c(-10, 30))
)
```

When the units of the outcome have no clear meaning, the bounds can be
in standard deviations (i.e., bounds of Cohen’s *d*):

``` r

tbl_equivalence_sd <- apa_htest(
  d_sat_gender,
  `SAT-V` + `SAT-Q` ~ Gender,
  equivalence = .2,
  equivalence_units = "sd"
)
```

```` markdown
```{r}
#| label: tbl-equivalence-sd
#| apa7-width: landscape
#| tbl-cap: "Equivalence Tests With Bounds in Standard Deviations"
#| apa-note: !expr 'apa_note(tbl_equivalence_sd)'

tbl_equivalence_sd
```
````

| Variable | Men |  |  | Women |  | t | df | p | Cohen’s d | 90% CI | pequiv |
|----|----|----|----|----|----|----|----|----|----|----|----|
|  | M | SD |  | M | SD |  |  |  |  |  |  |
| SAT-V | 615.11 | 114.16 |  | 610.66 | 112.31 | 0.50 | 498.58 |  .62  | 0.04 | \[−0.09, 0.17\] | .02 |
| SAT-Q | 635.87 | 116.02 |  | 596.00 | 113.07 | 4.35 | 492.94 | \<.001 | 0.35 | \[ 0.22, 0.48\] | .97 |

Table 24

Equivalence Tests With Bounds in Standard Deviations

*Note*. Welch’s *t* tests compare the groups of Gender without assuming
equal variances. *n* = 687–700 for each test. *p*_(equiv) is the larger
*p*-value of two one-sided tests of whether each difference is between
−0.2 and 0.2 standard deviations ([Lakens,
2017](#ref-lakensEquivalenceTestsPractical2017); [Schuirmann,
1987](#ref-schuirmannComparisonTwoOnesided1987)), so a small value
supports equivalence. These tests are approximate, because the standard
deviations are estimated from the data. Cohen’s *d* uses the average of
the two groups’ variances. CI = confidence interval for Cohen’s *d*.

Equivalence tests also work with paired tests, one-sample tests (the
difference between the mean and `mu`), Pearson correlations (e.g.,
`test = "cor", equivalence = .1`), and the output of
[`t.test()`](https://rdrr.io/r/stats/t.test.html) and
[`cor.test()`](https://rdrr.io/r/stats/cor.test.html).

## Customizing Hypothesis Test Tables

### Notes

`apa_htest` records how the tests were done, and `apa_note` turns that
record into note text. The note names the test, explains the effect size
and the abbreviations, and, when used, explains stars and bold values.
The text is in markdown, and it does not start with “*Note*.” because
apaquarto adds that.

``` r

tbl_film <- apa_htest(
  d_film,
  `Positive Affect` + `Negative Affect` ~ Film,
  starred = "t"
)
apa_note(tbl_film)
```

```
[1] "Welch's *t* tests compare the groups of Film without assuming equal variances. *N* = 167. Cohen's *d* uses the average of the two groups' variances. CI = confidence interval for Cohen's *d*. ^\\* ^*p* ≤ .05. ^\\*\\* ^*p* ≤ .01. ^\\*\\*\\* ^*p* ≤ .001."
```

With [apaquarto](https://wjschne.github.io/apaquarto/), use `apa_note`
in the `apa-note` chunk option with `!expr`. Chunk options are evaluated
before the chunk runs, so make the table in an earlier chunk (as
`tbl_film` was made above) and display it in the chunk with the note:

```` markdown
```{r}
#| label: tbl-film-note
#| apa7-width: landscape
#| column: page-right
#| tbl-cap: Welch's *t* Tests Comparing Affect After a Sad Film and a Comedy
#| apa-note: !expr apa7::apa_note(tbl_film)
tbl_film
```
````

| Variable | Sad |  |  | Comedy |  | t | df | p | Cohen’s d | 95% CI |
|----|----|----|----|----|----|----|----|----|----|----|
|  | M | SD |  | M | SD |  |  |  |  |  |
| Positive Affect | −0.35 | 0.91 |  |  0.34 | 0.97 | −4.74\*\*\* | 164.57 | \<.001 | −0.73 | \[−1.05, −0.42\] |
| Negative Affect |  0.63 | 0.97 |  | −0.62 | 0.52 | 10.32\*\*\* | 125.57 | \<.001 |  1.60 | \[ 1.24,  1.96\] |

Table 25

Welch’s *t* Tests Comparing Affect After a Sad Film and a Comedy

*Note*. Welch’s *t* tests compare the groups of Film without assuming
equal variances. *N* = 167. Cohen’s *d* uses the average of the two
groups’ variances. CI = confidence interval for Cohen’s *d*.
^(\* )*p* ≤ .05. ^(\*\* )*p* ≤ .01. ^(\*\*\* )*p* ≤ .001.

Without apaquarto, `apa_flextable(tbl, note = TRUE)` puts the same note
below the table. Do not combine it with the `apa-note` chunk option, or
the note will appear twice.

``` r

apa_flextable(tbl_film, note = TRUE)
```

| Variable | Sad |  |  | Comedy |  | t | df | p | Cohen’s d | 95% CI |
|----|----|----|----|----|----|----|----|----|----|----|
|  | M | SD |  | M | SD |  |  |  |  |  |
| Positive Affect | −0.35 | 0.91 |  |  0.34 | 0.97 | −4.74\*\*\* | 164.57 | \<.001 | −0.73 | \[−1.05, −0.42\] |
| Negative Affect |  0.63 | 0.97 |  | −0.62 | 0.52 | 10.32\*\*\* | 125.57 | \<.001 |  1.60 | \[ 1.24,  1.96\] |
| Note. Welch’s t tests compare the groups of Film without assuming equal variances. N = 167. Cohen’s d uses the average of the two groups’ variances. CI = confidence interval for Cohen’s d. \* p ≤ .05. \*\* p ≤ .01. \*\*\* p ≤ .001. |  |  |  |  |  |  |  |  |  |  |

Table 26

Welch’s *t* Tests Comparing Affect After a Sad Film and a Comedy With a
Generated Note

The generated note is a starting point. With `collapse = NULL`,
`apa_note` returns one sentence per element, so you can drop, reword, or
add sentences.

### Stars and bold values

`starred` puts significance stars on the columns you name, and `bolded`
bolds significant values:

``` r

apa_htest(
  d_film,
  `Energetic Arousal` + `Tense Arousal` ~ Film,
  bolded = "p"
)
```

| Variable | Sad |  |  | Comedy |  | t | df | p | Cohen’s d | 95% CI |
|----|----|----|----|----|----|----|----|----|----|----|
|  | M | SD |  | M | SD |  |  |  |  |  |
| Energetic Arousal | −0.25 | 0.90 |  |  0.24 | 1.04 | −3.27 | 162.32 |  .001 | −0.51 | \[−0.81, −0.20\] |
| Tense Arousal |  0.43 | 1.07 |  | −0.42 | 0.71 |  6.00 | 142.09 | \<.001 |  0.93 | \[ 0.61,  1.25\] |

Table 27

Welch’s *t* Tests With Significant *p*-Values in Bold

### Fewer columns

`descriptives = FALSE` drops the descriptive statistics, and
`effect_size = "none"` drops the effect size:

``` r

apa_htest(
  d_film,
  `Energetic Arousal` + `Tense Arousal` ~ Film,
  descriptives = FALSE,
  effect_size = "none"
)
```

| Variable          | t     | df     | p      |
|-------------------|-------|--------|--------|
| Energetic Arousal | −3.27 | 162.32 |  .001  |
| Tense Arousal     |  6.00 | 142.09 | \<.001 |

Table 28

Welch’s *t* Tests Without Descriptive Statistics or Effect Sizes

### Labels

Code-like variable names are split into words in sentence case (e.g.,
`bdi` becomes Bdi, and `life_satisfaction` becomes Life satisfaction),
and names that are already written for display are kept. For better
labels, rename the variables before calling `apa_htest`, as was done
throughout this article. Because the output is a tibble, you can also
change the labels afterward.

### Missing data

Each test uses the rows in which the outcome and the grouping (or
predictor) variable are observed, so rows can have different sample
sizes. In `affect`, for example, state anxiety after the film was
measured in only one of the two studies, so the test of State Anxiety in
the first table uses fewer people than the tests of the other mood
scales. Paired tests use the rows in which both variables of the pair
are observed.

## Test Results Already Computed

Functions like `t.test` return `htest` objects, which have the test
statistic and *p*-value but not the data. `apa_htest` also accepts these
objects, or a list of objects of the same kind, with one row per test.
The names of the list label the rows:

``` r

neuroticism_tests <- list(
  Depression = cor.test(d_personality$Neuroticism, d_personality$Depression),
  Anxiety = cor.test(d_personality$Neuroticism, d_personality$Anxiety),
  Extraversion = cor.test(d_personality$Neuroticism, d_personality$Extraversion)
)
apa_htest(neuroticism_tests) |>
  apa_flextable(note = TRUE)
```

| Variable | n | r | 95% CI | t(229) | p |
|----|----|----|----|----|----|
| Depression | 231 | .47 | \[ .36, .56\] |  7.97 | \<.001 |
| Anxiety | 231 | .59 | \[ .50, .67\] | 11.14 | \<.001 |
| Extraversion | 231 | .04 | \[−.09, .17\] |  0.56 |  .57  |
| Note. Results are from Pearson correlation tests. CI = confidence interval for r. |  |  |  |  |  |

Table 29

Correlations of Neuroticism With Depression, Anxiety, and Extraversion

Effect sizes, however, are computed from what the objects keep, and that
is not always enough:

| Test | Effect size from the object |
|----|----|
| One-sample *t* test | Cohen’s *d* = *t*/√*n*, exactly |
| Paired *t* test | *d*_(z) = *t*/√*n*, exactly (not *d*_(av), which needs the data) |
| Welch’s or Student’s *t* test | Cohen’s *d* ≈ 2*t*/√*df*, which assumes groups of equal size |
| Correlation test | The correlation itself |
| Chi-square test of independence | Cramér’s *V* (or *φ*, or Cohen’s *w*), exactly, from the observed table |
| Wilcoxon tests | None, because the group sizes are not kept |

For two groups, the approximation can be noticeably off when the groups
differ in size or variance. Negative affect varied much more after the
sad film (*SD* = 5.35) than after the comedy (*SD* = 2.88), so the
approximate *d* here is 1.84, rather than the 1.60 computed from the
data in the first table. The note says that it is an approximation:

``` r

t.test(`Negative Affect` ~ Film, data = d_film) |>
  apa_htest() |>
  apa_flextable(note = TRUE)
```

| Variable | t(125.57) | p | Cohen’s d | 95% CI |
|----|----|----|----|----|
| Negative Affect by Film | 10.32 | \<.001 | 1.84 | \[1.42, 2.26\] |
| Note. The result is from Welch’s t test. Cohen’s d is approximated from t and its degrees of freedom (2t/√df), which assumes groups of equal size. CI = confidence interval for Cohen’s d. |  |  |  |  |

Table 30

Welch’s *t* Test of Negative Affect by Film

When the data are at hand, giving them to `apa_htest` is better: the
effect sizes are then computed from the data rather than approximated
from the test statistic, and the table has descriptive statistics.

## Bayes Factors

`apa_htest` also makes tables of Bayes factor tests from the BayesFactor
package: `ttestBF`, `correlationBF`, `proportionBF`, and
`contingencyTableBF`, or a list of results of one kind. Each row shows
the posterior median of the effect (here, the correlation *ρ*), its
equal-tailed credible interval, and the Bayes factor of the alternative
over the null hypothesis (BF₁₀).

``` r

list(
  Depression = BayesFactor::correlationBF(d_personality$Neuroticism, d_personality$Depression),
  Anxiety = BayesFactor::correlationBF(d_personality$Neuroticism, d_personality$Anxiety),
  Extraversion = BayesFactor::correlationBF(d_personality$Neuroticism, d_personality$Extraversion)
) |>
  apa_htest() |>
  apa_flextable(note = TRUE)
```

| Variable | ρ | 95% CrI | BF10 |
|----|----|----|----|
| Depression | .46 | \[ .35, .55\] | 1.15×1011 |
| Anxiety | .58 | \[ .49, .66\] | 1.53×1020 |
| Extraversion | .04 | \[−.09, .16\] | 0.18       |
| Note. Bayes factors (BF10) compare the alternative hypothesis with the null hypothesis (ρ = 0), computed with the BayesFactor package ([Morey](#ref-moreyBayesFactorComputationBayes2026)[ ](#ref-moreyBayesFactorComputationBayes2026)[&](#ref-moreyBayesFactorComputationBayes2026)[ ](#ref-moreyBayesFactorComputationBayes2026)[Rouder,](#ref-moreyBayesFactorComputationBayes2026)[ ](#ref-moreyBayesFactorComputationBayes2026)[2026](#ref-moreyBayesFactorComputationBayes2026)), with a stretched beta prior on ρ with scale 0.33 ([Ly](#ref-lyHaroldJeffreyssDefault2016)[ ](#ref-lyHaroldJeffreyssDefault2016)[et](#ref-lyHaroldJeffreyssDefault2016)[ ](#ref-lyHaroldJeffreyssDefault2016)[al.,](#ref-lyHaroldJeffreyssDefault2016)[ ](#ref-lyHaroldJeffreyssDefault2016)[2016](#ref-lyHaroldJeffreyssDefault2016)). Estimates are posterior medians with equal-tailed credible intervals. ρ = correlation (posterior median); CrI = credible interval; BF = Bayes factor. |  |  |  |

Table 31

Bayesian Correlations of Neuroticism With Depression, Anxiety, and
Extraversion

The note names the prior and its scale. For *t* tests, the effect is the
standardized effect size *δ*, with a Cauchy prior ([Rouder et al.,
2009](#ref-rouderBayesianTestsAccepting2009)); for correlations, a
stretched beta prior ([Ly et al.,
2016](#ref-lyHaroldJeffreyssDefault2016)).

## References

Lakens, D. (2013). Calculating and reporting effect sizes to facilitate
cumulative science: A practical primer for t-tests and ANOVAs.
*Frontiers in Psychology*, *4*, Article 863.
<https://doi.org/10.3389/fpsyg.2013.00863>

Lakens, D. (2017). Equivalence tests: A practical primer for *t* tests,
correlations, and meta-analyses. *Social Psychological and Personality
Science*, *8*(4), 355–362. <https://doi.org/10.1177/1948550617697177>

Ly, A., Verhagen, J., & Wagenmakers, E.-J. (2016). Harold Jeffreys’s
default Bayes factor hypothesis tests: Explanation, extension, and
application in psychology. *Journal of Mathematical Psychology*, *72*,
19–32. <https://doi.org/10.1016/j.jmp.2015.06.004>

Morey, R. D., & Rouder, J. N. (2026). *BayesFactor: Computation of Bayes
factors for common designs* (Versions 0.9.12-4.8) \[Computer software\].
<https://richarddmorey.github.io/BayesFactor/>

Rafaeli, E., & Revelle, W. (2006). A premature consensus: Are happiness
and sadness truly opposite affects? *Motivation and Emotion*, *30*(1),
1–12. <https://doi.org/10.1007/s11031-006-9004-2>

Revelle, W. (2019). *psychTools: Tools to accompany the psych package
for psychological research* (Version 2.6.4) \[Computer software\].
Comprehensive R Archive Network.
<https://doi.org/10.32614/CRAN.package.psychTools>

Revelle, W. (2026). *psych: Procedures for psychological, psychometric,
and personality research* (Version 2.6.9) \[Computer software\].
Northwestern University. <https://CRAN.R-project.org/package=psych>

Rouder, J. N., Speckman, P. L., Sun, D., Morey, R. D., & Iverson, G.
(2009). Bayesian *t* tests for accepting and rejecting the null
hypothesis. *Psychonomic Bulletin & Review*, *16*(2), 225–237.
<https://doi.org/10.3758/PBR.16.2.225>

Schuirmann, D. J. (1987). A comparison of the two one-sided tests
procedure and the power approach for assessing the equivalence of
average bioavailability. *Journal of Pharmacokinetics and
Biopharmaceutics*, *15*(6), 657–680.
<https://doi.org/10.1007/BF01068419>

Venables, W. N., & Ripley, B. D. (2002). *Modern applied statistics with
S* (4th ed.). Springer. <https://www.stats.ox.ac.uk/pub/MASS4/>
