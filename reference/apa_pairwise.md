# APA-style table of pairwise comparisons

Compares every pair of groups (or of conditions measured in the same
blocks) on one or more outcomes and makes a table with one row per pair:
the difference and its confidence interval, the test, the *p*-value
adjusted for multiple comparisons, and an effect size. These are the
post hoc tests that follow an omnibus test of three or more groups in
[`apa_htest()`](https://wjschne.github.io/apa7/reference/apa_htest.md):
*t* tests after a one-way analysis of variance (`test = "oneway"`),
Wilcoxon tests after a Kruskal–Wallis or Friedman test
(`test = "kruskal"` or `"friedman"`), Dunn's tests after a
Kruskal–Wallis test, and Yuen's tests of trimmed means after a robust
analysis of variance (`test = "t1way"` or `"rmanova"`).

## Usage

``` r
apa_pairwise(
  data,
  formula,
  test = c("t", "wilcoxon", "yuen", "dunn"),
  effect_size = NULL,
  ci = getOption("apa7.ci", 0.95),
  var_equal = FALSE,
  trim = 0.2,
  p_adjust = "hochberg",
  format_variable_names = TRUE,
  labels = NULL,
  starred = NA,
  bolded = NA,
  column_formats = NULL
)
```

## Arguments

- data:

  data frame with the variables in `formula`

- formula:

  two-sided formula with numeric outcomes on the left: `outcome ~ group`
  compares independent groups, and `outcome ~ condition | id` compares
  conditions measured in the same blocks (e.g., participants), with one
  row per block and condition. Several outcomes (`y1 + y2 ~ group`) each
  get a heading row with their pairs below, and their *p*-values are
  adjusted within each outcome. Variables can be computed in the formula
  (e.g., `log(y) ~ group`).

- test:

  kind of comparisons:

  - `"t"` (default): *t* tests of means, Welch's tests unless
    `var_equal = TRUE`, or paired *t* tests of conditions in the same
    blocks

  - `"wilcoxon"`: Wilcoxon rank-sum tests, or Wilcoxon signed-rank tests
    of conditions in the same blocks

  - `"yuen"`: Yuen's *t* tests of trimmed means, as in
    [`WRS2::lincon()`](https://rdrr.io/pkg/WRS2/man/t1way.html) for
    independent groups and
    [`WRS2::rmmcp()`](https://rdrr.io/pkg/WRS2/man/rmanova.html) for
    conditions in the same blocks (requires WRS2)

  - `"dunn"`: Dunn's tests of the mean ranks of independent groups,
    ranking all the groups together, as the Kruskal–Wallis test does
    (Dunn, 1964)

- effect_size:

  effect size of each pair, or `"none"`. `NULL` (default) gives the
  first choice for the test:

  - `"t"`: `"cohens_d"` or `"hedges_g"` for independent groups; for
    conditions in the same blocks, `"d_av"` (default), `"d_z"`,
    `"d_rm"`, or their small-sample corrections `"g_av"`, `"g_z"`,
    `"g_rm"`, as in
    [`apa_htest()`](https://wjschne.github.io/apa7/reference/apa_htest.md)

  - `"wilcoxon"` and `"dunn"`: `"rank_biserial"`, the rank-biserial
    correlation

  - `"yuen"`: `"akp"`, the robust standardized difference *d*~R~ of
    Algina et al. (2005), with a percentile bootstrap confidence
    interval

- ci:

  confidence level of the intervals, default .95

- var_equal:

  if `TRUE`, independent groups are compared with Student's *t* tests,
  and Cohen's *d* uses the pooled standard deviation. If `FALSE`
  (default), Welch's *t* tests are used, and Cohen's *d* uses the
  average of the two groups' variances. Used only by `test = "t"`.

- trim:

  proportion of each end of the data trimmed, default .2 (20% trimmed
  means). It must be from 0 to less than .5. Used only by
  `test = "yuen"`.

- p_adjust:

  method that adjusts the *p*-values for multiple comparisons, one of
  [stats::p.adjust.methods](https://rdrr.io/r/stats/p.adjust.html). The
  default, `"hochberg"`, is the method WRS2 uses. Use `"none"` for
  unadjusted *p*-values.

- format_variable_names:

  if `TRUE` (default), code-like variable names are formatted with the
  `Parameter` column format (e.g., `life_satisfaction` becomes "Life
  satisfaction"). Set to `FALSE` to show names without labels exactly as
  they are.

- labels:

  named character vector of variable labels, named by the variables
  (e.g., `c(bdi = "Depression")`), used as written in the rows,
  headings, and note. They are added to the default labels set with
  [`apa7_defaults()`](https://wjschne.github.io/apa7/reference/apa7_defaults.md)
  (`labels`, or the `labels` of `column_formats`), and replace them for
  the variables they name. Not used for `htest` objects.

- starred:

  columns to star with significant *p*-values (e.g., `"t"`). Default
  `NA` (none).

- bolded:

  columns to bold, if significant. Default `NA` (none).

- column_formats:

  column_formats object to format columns. If NULL, the default
  column_formats is used.

## Value

An `apa7_tbl` (a tibble) with one row per pair. Use
[`apa_note()`](https://wjschne.github.io/apa7/reference/apa_note.md) for
its note and
[`apa_flextable()`](https://wjschne.github.io/apa7/reference/apa_flextable.md)
to display it.

## Details

Each row compares two groups, and differences are the first group minus
the second. With `outcome ~ condition | id`, only the blocks observed
once in every condition are used, as in `apa_htest(test = "friedman")`,
so every pair is compared on the same blocks.

For *t* tests, the confidence intervals of the differences and the
effect sizes are not adjusted for multiple comparisons; only the
*p*-values are. Wilcoxon tests have no difference column: each row shows
the test statistic (*W* for independent groups, *V* for conditions in
the same blocks), its *p*-value, and the rank-biserial correlation.

Dunn's tests rank all the observations together, once, and compare the
mean ranks of each pair of groups with a *z* test whose standard error
is corrected for ties (Dunn, 1964). Unlike Wilcoxon rank-sum tests,
which rank each pair's observations separately, they use the ranks on
which the Kruskal–Wallis test is based. Each row shows *z* (positive
when the first group has the higher mean rank), its *p*-value, and the
rank-biserial correlation of the two groups. Dunn's tests compare
independent groups only; for conditions in the same blocks, use
`test = "wilcoxon"`.

For Yuen's tests of independent groups, each difference is the first
group's trimmed mean minus the second's, tested with Yuen's *t* test,
which does not assume equal variances (Yuen, 1974). The confidence
intervals are those of
[`WRS2::lincon()`](https://rdrr.io/pkg/WRS2/man/t1way.html):
simultaneous intervals from the studentized maximum modulus
distribution, which hold for all the pairs at once. WRS2 computes them
by simulation when `ci` is not .95 or .99.

For conditions measured in the same blocks, each difference is the
trimmed mean of the blocks' differences between the two conditions (the
first minus the second), tested with a one-sample trimmed-mean *t* test
of the differences, as
[`WRS2::rmmcp()`](https://rdrr.io/pkg/WRS2/man/rmanova.html) does. The
confidence intervals are those of
[`WRS2::rmmcp()`](https://rdrr.io/pkg/WRS2/man/rmanova.html),
Bonferroni-adjusted for the number of pairs. Only the blocks observed
once in every condition are used, as in `apa_htest(test = "rmanova")`.

The effect size *d*~R~ (Algina et al., 2005) rescales a difference in
trimmed means so that, for normal data, it estimates Cohen's *d*. For
independent groups, it is the difference in trimmed means divided by the
pooled winsorized standard deviation
([`WRS2::akp.effect()`](https://rdrr.io/pkg/WRS2/man/yuen.html), 200
bootstrap samples). For conditions in the same blocks, it is the trimmed
mean of the differences divided by their winsorized standard deviation,
as in [`WRS2::dep.effect()`](https://rdrr.io/pkg/WRS2/man/yuend.html)
(1,000 bootstrap samples). Its intervals are percentile bootstrap
intervals, not adjusted for multiple comparisons, so set a seed (e.g.,
`set.seed(1)`) for reproducible values.

The *t* statistics and degrees of freedom, which WRS2 does not return,
are computed with the formulas WRS2 uses. *p*-values are adjusted with
[`stats::p.adjust()`](https://rdrr.io/r/stats/p.adjust.html) (WRS2
reports Hochberg's critical values for conditions in the same blocks
rather than adjusted *p*-values; the decisions are nearly the same).
When the degrees of freedom differ across pairs, they are shown in a
*df* column.

## References

Algina, J., Keselman, H. J., & Penfield, R. D. (2005). An alternative to
Cohen's standardized mean difference effect size: A robust parameter and
confidence interval in the two independent groups case. *Psychological
Methods, 10*(3), 317–328.
[doi:10.1037/1082-989X.10.3.317](https://doi.org/10.1037/1082-989X.10.3.317)

Dunn, O. J. (1964). Multiple comparisons using rank sums.
*Technometrics, 6*(3), 241–252.
[doi:10.1080/00401706.1964.10490181](https://doi.org/10.1080/00401706.1964.10490181)

Hochberg, Y. (1988). A sharper Bonferroni procedure for multiple tests
of significance. *Biometrika, 75*(4), 800–802.
[doi:10.1093/biomet/75.4.800](https://doi.org/10.1093/biomet/75.4.800)

Mair, P., & Wilcox, R. (2020). Robust statistical methods in R using the
WRS2 package. *Behavior Research Methods, 52*(2), 464–488.
[doi:10.3758/s13428-019-01246-w](https://doi.org/10.3758/s13428-019-01246-w)

Yuen, K. K. (1974). The two-sample trimmed *t* for unequal population
variances. *Biometrika, 61*(1), 165–170.
[doi:10.1093/biomet/61.1.165](https://doi.org/10.1093/biomet/61.1.165)

## Examples

``` r
# \donttest{
if (requireNamespace("WRS2", quietly = TRUE) && requireNamespace("effectsize", quietly = TRUE)) {
  d_tooth <- ToothGrowth
  d_tooth$dose <- factor(d_tooth$dose, labels = c("Low", "Medium", "High"))
  # Welch's one-way analysis of variance, then Welch's t tests
  apa_htest(d_tooth, len ~ dose, test = "oneway")
  apa_pairwise(d_tooth, len ~ dose)

  # Kruskal-Wallis test, then Wilcoxon rank-sum tests
  apa_pairwise(d_tooth, len ~ dose, test = "wilcoxon", p_adjust = "holm")

  # Kruskal-Wallis test, then Dunn's tests
  apa_htest(d_tooth, len ~ dose, test = "kruskal")
  apa_pairwise(d_tooth, len ~ dose, test = "dunn")

  # Robust one-way analysis of variance, then Yuen's tests
  set.seed(1)
  apa_htest(d_tooth, len ~ dose, test = "t1way")
  apa_pairwise(d_tooth, len ~ dose, test = "yuen")

  # Conditions measured in the same participants
  d_rm <- data.frame(
    id = rep(1:8, times = 3),
    condition = factor(
      rep(c("Quiet", "Music", "Noise"), each = 8),
      levels = c("Quiet", "Music", "Noise")
    ),
    recall = c(
      12, 15, 11, 14, 13, 16, 12, 14,
      11, 16, 10, 12, 14, 13, 11, 13,
      9, 13, 8, 10, 10, 15, 9, 11
    )
  )
  apa_pairwise(d_rm, recall ~ condition | id) |>
    apa_note()
  apa_pairwise(d_rm, recall ~ condition | id, test = "wilcoxon")
}
#> # A tibble: 3 × 5
#>   Condition     `*V*` `*p*` `*r*~rb~` `95% CI for *r*~rb~`
#>   <chr>         <chr> <chr> <chr>     <chr>               
#> 1 Quiet − Music 29.00 .18    .61      [−.07,  .90]        
#> 2 Quiet − Noise 36.00 .02   1.00      [1.00, 1.00]        
#> 3 Music − Noise 32.50 .11    .81      [ .32,  .96]        
# }
```
