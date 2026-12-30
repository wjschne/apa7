# Table of agreement between raters

Makes an APA-style table of how well raters (or coders, observers, or
judges) agreed, with one row per rated variable: \\\kappa\\ for
categories and the intraclass correlation (ICC) for numeric ratings,
each with its confidence interval. The note says which kind of each
statistic was used.

## Usage

``` r
apa_agreement(
  data,
  ratings = NULL,
  statistic = c("auto", "kappa", "icc"),
  weights = c("auto", "none", "linear", "quadratic"),
  icc = c("agreement", "consistency", "oneway"),
  unit = c("single", "average"),
  percent = TRUE,
  ci = getOption("apa7.ci", 0.95),
  format_variable_names = TRUE,
  digits = 2,
  labels = NULL
)
```

## Arguments

- data:

  data frame with one row per case and one column per rater of each
  variable

- ratings:

  named list of the columns with each variable's ratings, given as
  unquoted or quoted names or tidyselect helpers (e.g.,
  `list(Engagement = c(engage_1, engage_2), Behavior = starts_with("behavior"))`).
  A named list of character vectors stored in a variable works too. If
  `NULL` (default), all columns of `data` are ratings of one variable.

- statistic:

  `"auto"` (default, see Details), `"kappa"`, or `"icc"`

- weights:

  weights of Cohen's \\\kappa\\: `"auto"` (default: quadratic for
  ordered factors, and none for others), `"none"`, `"linear"`, or
  `"quadratic"`

- icc:

  kind of ICC: `"agreement"` (default), `"consistency"`, or `"oneway"`
  (see Details)

- unit:

  `"single"` (default) for the ICC of one rater's ratings, or
  `"average"` for that of the mean of all raters' ratings

- percent:

  if `TRUE` (default), the percentage of agreement is shown for
  categories. With three or more raters, it is the percentage of pairs
  of raters who agreed, averaged across cases.

- ci:

  confidence level of the intervals

- format_variable_names:

  if `TRUE` (default), code-like names of variables are formatted with
  the `Variable` column format (e.g., `off_task` becomes "Off task").
  Set to `FALSE` to keep names exactly as they are.

- digits:

  number of decimal places of \\\kappa\\ and the ICC (unaffected by
  `apa7_defaults(accuracy = )`)

- labels:

  named character vector of labels for the variables, named by the names
  of `ratings` (e.g., `c(engage = "Engagement")`), used as written. They
  are added to the default labels set with
  [`apa7_defaults()`](https://wjschne.github.io/apa7/reference/apa7_defaults.md)
  (`labels`), and replace them for the names they name.

## Value

`apa7_tbl` (tibble)

## Details

The data have one row per rated case and one column per rater of each
variable. If your data have one row per rating, reshape them first
(e.g.,
`tidyr::pivot_wider(d, names_from = rater, values_from = rating)`).

With `statistic = "auto"`, the statistic of each variable depends on its
columns:

- Numbers: the ICC.

- Factors, text, and `TRUE` or `FALSE`: Cohen's \\\kappa\\ for two
  raters and Fleiss' \\\kappa\\ for three or more.

**Categories that are coded as numbers** (e.g., 1 = on task, 2 = off
task) are taken for numeric ratings unless `statistic = "kappa"` or they
are converted to factors.

Weighted \\\kappa\\ counts disagreements between distant categories as
worse than disagreements between neighbors, so it needs categories with
an order: ordered factors, or whole numbers with `statistic = "kappa"`.
Fleiss' \\\kappa\\ has no weights and ignores the order.

The three kinds of ICC (`icc`) are, in the notation of Shrout and Fleiss
(1979), which ends in 1 for `unit = "single"` and in *k* for
`unit = "average"`:

- `"agreement"`: ICC(2,1) or ICC(2,*k*), a two-way random-effects model.
  Differences between raters' means lower it. Use it when the ratings
  themselves matter and the raters stand for others like them.

- `"consistency"`: ICC(3,1) or ICC(3,*k*), a two-way mixed-effects
  model. Differences between raters' means do not count, so use it when
  only the order of the cases matters.

- `"oneway"`: ICC(1,1) or ICC(1,*k*), a one-way random-effects model,
  for cases that were each rated by different raters.

Use `unit = "average"` only if the study's analyses use the mean of the
raters' ratings.

ICCs come from [`psych::ICC()`](https://rdrr.io/pkg/psych/man/ICC.html),
computed from mean squares, and Cohen's \\\kappa\\ from
[`psych::cohen.kappa()`](https://rdrr.io/pkg/psych/man/kappa.html). The
confidence interval of Cohen's \\\kappa\\ uses the standard error of
Fleiss et al. (1969), and that of Fleiss' \\\kappa\\ the standard error
of Gwet (2008) for a sample of cases and the *t* distribution. No
interval is shown when the standard error is 0 (e.g., with perfect
agreement) or when that of an ICC cannot be computed. Agreement that is
not perfect is never rounded to 100%.

Each variable uses the cases that all of its raters rated. The note
gives their number.

## References

Cohen, J. (1960). A coefficient of agreement for nominal scales.
*Educational and Psychological Measurement, 20*(1), 37–46.
[doi:10.1177/001316446002000104](https://doi.org/10.1177/001316446002000104)

Cohen, J. (1968). Weighted kappa: Nominal scale agreement provision for
scaled disagreement or partial credit. *Psychological Bulletin, 70*(4),
213–220. [doi:10.1037/h0026256](https://doi.org/10.1037/h0026256)

Fleiss, J. L. (1971). Measuring nominal scale agreement among many
raters. *Psychological Bulletin, 76*(5), 378–382.
[doi:10.1037/h0031619](https://doi.org/10.1037/h0031619)

Fleiss, J. L., Cohen, J., & Everitt, B. S. (1969). Large sample standard
errors of kappa and weighted kappa. *Psychological Bulletin, 72*(5),
323–327. [doi:10.1037/h0028106](https://doi.org/10.1037/h0028106)

Gwet, K. L. (2008). Variance estimation of nominal-scale inter-rater
reliability with random selection of raters. *Psychometrika, 73*(3),
407–430.
[doi:10.1007/s11336-007-9054-8](https://doi.org/10.1007/s11336-007-9054-8)

McGraw, K. O., & Wong, S. P. (1996). Forming inferences about some
intraclass correlation coefficients. *Psychological Methods, 1*(1),
30–46.
[doi:10.1037/1082-989X.1.1.30](https://doi.org/10.1037/1082-989X.1.1.30)

Shrout, P. E., & Fleiss, J. L. (1979). Intraclass correlations: Uses in
assessing rater reliability. *Psychological Bulletin, 86*(2), 420–428.
[doi:10.1037/0033-2909.86.2.420](https://doi.org/10.1037/0033-2909.86.2.420)

## Examples

``` r
# Two observers rated the same 8 lessons
lessons <- data.frame(
  engagement_1 = c(4, 6, 7, 3, 5, 8, 6, 2),
  engagement_2 = c(5, 6, 8, 3, 4, 8, 7, 3),
  format_1 = c("Group", "Group", "Lecture", "Seatwork", "Lecture", "Group",
    "Seatwork", "Lecture"),
  format_2 = c("Group", "Group", "Lecture", "Seatwork", "Group", "Group",
    "Seatwork", "Lecture")
)
tbl <- apa_agreement(
  lessons,
  ratings = list(
    Engagement = c(engagement_1, engagement_2),
    Format = starts_with("format")
  )
)
tbl
#> # A tibble: 2 × 5
#>   Variable   Agreement `&kappa;` ICC   `95% CI`   
#>   <chr>      <chr>     <chr>     <chr> <chr>      
#> 1 Engagement ""        ""        ".93" [.70,  .98]
#> 2 Format     "88%"     ".81"     ""    [.46, 1.00]

# In a sentence
apa_text(tbl, "Engagement")
#> [1] "ICC = .93, 95% CI [.70, .98]"

# The reliability of the mean of the observers' ratings
apa_agreement(
  lessons,
  ratings = list(Engagement = starts_with("engagement")),
  unit = "average"
)
#> # A tibble: 1 × 3
#>   Variable   ICC   `95% CI`  
#>   <chr>      <chr> <chr>     
#> 1 Engagement .96   [.82, .99]
```
