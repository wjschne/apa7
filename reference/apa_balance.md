# APA-style table of covariate balance

Shows how similar groups are on their covariates before and after
weighting (WeightIt) or matching (MatchIt), with means and standardized
mean differences from
[`cobalt::bal.tab()`](https://ngreifer.github.io/cobalt/reference/bal.tab.html).

## Usage

``` r
apa_balance(
  fit,
  statistics = "smd",
  binary = c("std", "raw"),
  means = TRUE,
  unadjusted = TRUE,
  group_names = NULL,
  format_variable_names = TRUE,
  column_formats = NULL,
  labels = NULL
)
```

## Arguments

- fit:

  output of
  [`WeightIt::weightit()`](https://ngreifer.github.io/WeightIt/reference/weightit.html)
  or
  [`MatchIt::matchit()`](https://kosukeimai.github.io/MatchIt/reference/matchit.html)

- statistics:

  statistics to show: `"smd"` (standardized mean differences, the
  default), `"vr"` (ratios of the groups' variances, for covariates that
  are not binary), and `"ks"` (Kolmogorov–Smirnov statistics, the
  largest difference between the cumulative distributions). For several
  groups, the largest between any two groups. Continuous treatments have
  only correlations.

- binary:

  differences of binary covariates: `"std"` (default) for standardized
  differences or `"raw"` for differences in proportions

- means:

  if `TRUE` (default), the means of each group are shown

- unadjusted:

  if `TRUE` (default), balance before weighting or matching is shown,
  too

- group_names:

  names of the groups to show, in the order of the treatment's values or
  levels: the control group and then the treated group for a treatment
  coded 0 and 1 (e.g., `c("Waitlist", "Training")`). If `NULL`
  (default), the levels of the treatment, or "Control" and "Treated" for
  a treatment coded 0 and 1.

- format_variable_names:

  if `TRUE` (default), names of covariates are formatted for display

- column_formats:

  a
  [`column_formats()`](https://wjschne.github.io/apa7/reference/column_formats.md)
  object. If `NULL`, the current default formatter set with
  [`apa7_defaults()`](https://wjschne.github.io/apa7/reference/apa7_defaults.md)
  will be used.

- labels:

  named character vector of labels for the covariates, such as
  `c(educ = "Years of education")`, added to the default labels set with
  [`apa7_defaults()`](https://wjschne.github.io/apa7/reference/apa7_defaults.md)

## Value

`apa7_tbl` (tibble)

## Details

With two groups, the table has each group's mean and the standardized
mean difference (*SMD*) of each covariate, before and after weighting or
matching. The groups are in the order in which they are subtracted, and
[`apa_note()`](https://wjschne.github.io/apa7/reference/apa_note.md)
says by which standard deviation differences are divided: that of the
treated group for the average treatment effect in the treated, and the
pooled one for the average treatment effect. It is the one before
weighting or matching, so that a difference can only shrink because the
means are closer. The means of a group whose cases all have the same
weight (e.g., the treated group for the average treatment effect in the
treated) are shown once.

With several groups, *SMD* is the largest absolute difference between
any two of them. With a continuous treatment, the table has correlations
of the covariates with the treatment instead.

Factors with more than two levels have a row for each level under a
heading. The means of binary covariates are proportions. Their
differences are standardized, too, so that all the differences in the
table are on one scale. cobalt shows raw differences in proportions by
default (`binary = "raw"`).

The table does not say which differences are small enough. Absolute
differences below 0.10 are often taken as balanced (Austin, 2009), but
stricter and more lenient values are also used. Balance is not tested
for significance, because *p*-values depend on the sample size, which
weighting and matching change.

[`apa_note()`](https://wjschne.github.io/apa7/reference/apa_note.md)
names the method and the estimand, and gives the size of each group and
its effective sample size (or the number of matched cases). The
effective sample size is the number of unweighted cases that would give
about the same precision.

Longitudinal weights
([`WeightIt::weightitMSM()`](https://ngreifer.github.io/WeightIt/reference/weightitMSM.html))
and weights or matches in multiply imputed data are not supported.

## References

Austin, P. C. (2009). Balance diagnostics for comparing the distribution
of baseline covariates between treatment groups in propensity-score
matched samples. *Statistics in Medicine, 28*(25), 3083–3107.
[doi:10.1002/sim.3697](https://doi.org/10.1002/sim.3697)

Greifer, N. (2026). *cobalt: Covariate balance tables and plots* (R
package).
[doi:10.32614/CRAN.package.cobalt](https://doi.org/10.32614/CRAN.package.cobalt)

Greifer, N. (2026). *WeightIt: Weighting for covariate balance in
observational studies* (R package).
[doi:10.32614/CRAN.package.WeightIt](https://doi.org/10.32614/CRAN.package.WeightIt)

Hainmueller, J. (2012). Entropy balancing for causal effects: A
multivariate reweighting method to produce balanced samples in
observational studies. *Political Analysis, 20*(1), 25–46.
[doi:10.1093/pan/mpr025](https://doi.org/10.1093/pan/mpr025)

Ho, D. E., Imai, K., King, G., & Stuart, E. A. (2011). MatchIt:
Nonparametric preprocessing for parametric causal inference. *Journal of
Statistical Software, 42*(8), 1–28.
[doi:10.18637/jss.v042.i08](https://doi.org/10.18637/jss.v042.i08)

Imai, K., & Ratkovic, M. (2014). Covariate balancing propensity score.
*Journal of the Royal Statistical Society Series B: Statistical
Methodology, 76*(1), 243–263.
[doi:10.1111/rssb.12027](https://doi.org/10.1111/rssb.12027)

Rosenbaum, P. R., & Rubin, D. B. (1983). The central role of the
propensity score in observational studies for causal effects.
*Biometrika, 70*(1), 41–55.
[doi:10.1093/biomet/70.1.41](https://doi.org/10.1093/biomet/70.1.41)

## Examples

``` r
# \donttest{
if (requireNamespace("cobalt", quietly = TRUE)) {
  data("lalonde", package = "cobalt")

  if (requireNamespace("WeightIt", quietly = TRUE)) {
    w <- WeightIt::weightit(
      treat ~ age + educ + race + re74,
      data = lalonde,
      estimand = "ATT"
    )
    apa_balance(w)
  }

  if (requireNamespace("MatchIt", quietly = TRUE)) {
    m <- MatchIt::matchit(treat ~ age + educ + race + re74, data = lalonde)
    # Only the differences, with variance ratios
    apa_balance(m, statistics = c("smd", "vr"), means = FALSE) |>
      apa_note()
  }
}
#> [1] "Cases were matched by 1:1 nearest neighbor matching without replacement on propensity scores (Rosenbaum & Rubin, 1983) from a generalized linear model in MatchIt (Ho et al., 2011) to estimate the average treatment effect in the treated (ATT). Mean differences (Treated minus Control) are divided by the standard deviation of the Treated group before matching. Variance ratios are the variance of Treated divided by that of Control. *N* = 614 (Treated: *n* = 185; Control: *n* = 429). After matching, 370 cases remain (Treated: *n* = 185; Control: *n* = 185). *SMD* = standardized mean difference; *VR* = ratio of variances."
# }
```
