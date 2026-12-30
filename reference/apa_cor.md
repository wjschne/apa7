# APA-formatted correlation table

APA-formatted correlation table

## Usage

``` r
apa_cor(
  data,
  alpha = c(0.05, 0.01, 0.001),
  digits = 2,
  bold_significant = FALSE,
  star_significant = TRUE,
  significance_note = TRUE,
  keep_empty_star_columns = TRUE,
  summary_functions = list(M = mean, SD = stats::sd),
  column_formats = NULL,
  method = "pearson",
  p_adjust = "none",
  partial = FALSE,
  format_variable_names = TRUE,
  labels = NULL,
  reliability = NULL,
  reliability_coefficient = NULL,
  by = NULL,
  columns = NULL,
  show_ci = FALSE,
  ci = getOption("apa7.ci", 0.95),
  ...,
  output,
  note,
  font_family,
  font_size,
  text_color,
  border_color,
  border_width,
  line_spacing,
  table_width,
  p_value
)
```

## Arguments

- data:

  data.frame or tibble with variables to be correlated, or the output of
  [`correlation::correlation()`](https://easystats.github.io/correlation/reference/correlation.html)
  (see Details). For two samples in one table, a named list of two of
  either (e.g., `list(Men = d_men, Women = d_women)`), with the same
  variables: the correlations of the first are below the diagonal, and
  those of the second above it. With three or more (e.g., several
  studies), each has a matrix of its own under its name.

- alpha:

  *p*-value thresholds for significance stars, from largest to smallest
  (default: `c(.05, .01, .001)`, for one, two, and three stars). With
  `bold_significant = TRUE`, only the first is used.

- digits:

  number of decimal places of the correlations (unaffected by
  `apa7_defaults(accuracy = )`)

- bold_significant:

  if `TRUE`, correlations with *p* below the first `alpha` are bolded
  instead of starred. If `FALSE` (default), they are not.

- star_significant:

  if `TRUE` (default), significant correlations get stars (one for each
  `alpha` they are below). Ignored when `bold_significant = TRUE`. Model
  tables such as
  [`apa_parameters()`](https://wjschne.github.io/apa7/reference/apa_parameters.md)
  do the same with their `starred` and `bolded` arguments.

- significance_note:

  if `TRUE` (default), the note explains the stars (or the bolding) when
  any correlation is significant

- keep_empty_star_columns:

  if `TRUE` (default), every correlation column keeps its star column,
  even when no correlation in it is significant, so that the columns
  have the same width. If `FALSE`, empty star columns are removed (but
  not those that hold the closing parenthesis of a `reliability`).

- summary_functions:

  Any named list of functions that summarize data columns (e.g.,
  `list(Mean = mean, SD = sd)`). Can also be a character vector of
  function names (e.g., `c("n", "M", "SD")`). Functions available in a
  character vector: IQR, Interquartile Range, Kurtosis, MAD, Median
  Absolute Deviation, M, Mean, Med, Median, n, N, Range, SD, Skewness,
  Var, Variance. A function that returns two numbers (e.g., `range`)
  gives an interval, such as "10.40–33.90". Skewness and kurtosis are
  those of [`psych::skew()`](https://rdrr.io/pkg/psych/man/skew.html)
  and [`psych::kurtosi()`](https://rdrr.io/pkg/psych/man/skew.html)
  (their type 3), and the kurtosis of a normal distribution is 0. SPSS
  and SAS use other formulas (type 2), which give slightly different
  values in small samples. For those, use your own function (e.g.,
  `list(Kurtosis = \\(x) psych::kurtosi(x, type = 2))`).

- column_formats:

  [`column_formats()`](https://wjschne.github.io/apa7/reference/column_formats.md)
  object that formats the summary columns (e.g., *M* and *SD*). If
  `NULL` (default), the column formats set with
  [`apa7_defaults()`](https://wjschne.github.io/apa7/reference/apa7_defaults.md).

- method:

  kind of correlation (e.g., `"pearson"`, `"spearman"`, `"kendall"`,
  `"biweight"`, or `"percentage"`), passed to
  [`correlation::correlation()`](https://easystats.github.io/correlation/reference/correlation.html).
  Not used for
  [`correlation::correlation()`](https://easystats.github.io/correlation/reference/correlation.html)
  output.

- p_adjust:

  method of adjusting the *p*-values (and so the stars) for multiple
  comparisons (e.g., `"holm"`, `"bonferroni"`, or `"fdr"`). Unlike
  [`correlation::correlation()`](https://easystats.github.io/correlation/reference/correlation.html),
  the default is `"none"`. Not used for
  [`correlation::correlation()`](https://easystats.github.io/correlation/reference/correlation.html)
  output.

- partial:

  if `TRUE`, partial correlations, each controlling for all other
  variables in the table. Not used for
  [`correlation::correlation()`](https://easystats.github.io/correlation/reference/correlation.html)
  output.

- format_variable_names:

  if `TRUE` (default), code-like variable names (e.g., `reading_comp`)
  are formatted with the `Variable` column format ("Reading comp"), and
  names that are already written for display (e.g., "Reading
  comprehension") are kept. If `FALSE`, every name is shown as it is.

- labels:

  named character vector of variable labels, named by the column names
  (e.g., `c(reading_comp = "Reading comprehension")`), used as written.
  They are added to the default labels set with
  [`apa7_defaults()`](https://wjschne.github.io/apa7/reference/apa7_defaults.md)
  (`labels`, or the `labels` of `column_formats`), and replace them for
  the variables they name.

- reliability:

  (not for several samples or two sets of variables) reliabilities to
  show in parentheses on the diagonal: a numeric vector named by the
  variables (e.g., `c(anxiety = .87)`), or a table made by
  [`apa_reliability()`](https://wjschne.github.io/apa7/reference/apa_reliability.md)
  whose scales have the names of the variables. Variables without a
  reliability (or with `NA`) have a dash, as all do by default (`NULL`).

- reliability_coefficient:

  what the values of `reliability` are, for the note: `"alpha"`
  (Cronbach's \\\alpha\\), `"omega"` (McDonald's \\\omega\\), or your
  own words (e.g., `"test-retest correlations"`). For an
  [`apa_reliability()`](https://wjschne.github.io/apa7/reference/apa_reliability.md)
  table, it chooses which of the two is shown. By default (`NULL`),
  `"alpha"` for such a table, and "reliability coefficients" for a
  vector.

- by:

  name of a grouping variable in `data` (e.g., `"school"`, or the person
  in a diary study), for correlations within groups below the diagonal
  and between groups above it (see Details)

- columns:

  names of the variables to put in columns, for correlations between two
  sets of variables. The other variables in `data` are in the rows (see
  Details). If `NULL` (default), the correlations are among all of the
  variables.

- show_ci:

  if `TRUE`, each correlation between two sets of variables (`columns`)
  has its confidence interval beside it. The default is `FALSE`.
  Intervals are wide: with three or more `columns`, use
  `summary_functions = NULL` or a landscape page.

- ci:

  confidence level of the intervals that `show_ci` and
  [`apa_text()`](https://wjschne.github.io/apa7/reference/apa_text.md)
  show (default: .95). Not used for
  [`correlation::correlation()`](https://easystats.github.io/correlation/reference/correlation.html)
  output.

- ...:

  other arguments passed to
  [`correlation::correlation()`](https://easystats.github.io/correlation/reference/correlation.html)
  (e.g., `robust = TRUE`, `winsorize = .2`, or `multilevel = TRUE`). Not
  used for
  [`correlation::correlation()`](https://easystats.github.io/correlation/reference/correlation.html)
  output.

- output, note, font_family, font_size, text_color, border_color,
  border_width, line_spacing, table_width:

  deprecated. If any is given, a flextable is returned as in apa7 0.2.0,
  with a warning (except `output = "tibble"`, which returns the table).
  Pass the table to
  [`apa_flextable()`](https://wjschne.github.io/apa7/reference/apa_flextable.md)
  instead, which takes the same styling arguments, with `note = TRUE`
  for the note or a character string for a note of your own.

- p_value:

  deprecated; use `alpha`

## Value

`apa7_tbl` (tibble)

## Details

`apa_cor()` computes the correlations with
[`correlation::correlation()`](https://easystats.github.io/correlation/reference/correlation.html).
By default, they are Pearson correlations of all pairwise complete
observations, and the stars are for unadjusted *p*-values. Use `method`,
`p_adjust`, `partial`, and the other arguments of
[`correlation::correlation()`](https://easystats.github.io/correlation/reference/correlation.html)
for other kinds of correlations. The column names of `data` are the
variable names in the table (see `format_variable_names`), and they can
contain spaces and symbols (e.g., `"Reading comprehension"`) for every
kind of correlation: `apa_cor()` gives the variables internal names
while the correlations are computed. Logical columns are correlated as 0
and 1.

Partial correlations are tested with *N* - 2 - *k* degrees of freedom,
where *k* is the number of control variables, so that a partial Pearson
correlation has the same *p*-value as the coefficient of the predictor
in a regression with the same control variables. Through version 0.8.8,
[`correlation::correlation()`](https://easystats.github.io/correlation/reference/correlation.html)
itself uses *N* - 2, so `apa_cor()` computes the tests again, also when
its output is given as `data`. This applies to correlations tested with
*t* (Pearson, winsorized, biweight, and percentage bend correlations).
Partial rank correlations (e.g., Spearman and Kendall) and multilevel
correlations keep the tests of the correlation package, which do not
take the number of control variables into account.

The output of
[`correlation::correlation()`](https://easystats.github.io/correlation/reference/correlation.html)
can also be passed as `data`. The table shows its correlations and
*p*-values, and the summary columns are computed from the data that
[`correlation::correlation()`](https://easystats.github.io/correlation/reference/correlation.html)
keeps with its results. Note that
[`correlation::correlation()`](https://easystats.github.io/correlation/reference/correlation.html)
uses Holm's method by default, so the stars are for adjusted *p*-values
unless `p_adjust = "none"`, and that its partial and multilevel
correlations do not accept variable names with spaces. For those, use
`apa_cor(data, partial = TRUE)` instead.

A list of two samples has the summary columns of each under its name,
and the note says which triangle is which, with the sample size of each
(or its range, when pairs of variables have different numbers of cases).
The two can also be other kinds of results for the same variables, such
as ordinary and partial correlations from
[`correlation::correlation()`](https://easystats.github.io/correlation/reference/correlation.html).
The variables have the order of the first. In
[`apa_text()`](https://wjschne.github.io/apa7/reference/apa_text.md),
name the sample before the variables (e.g., `c("Men", "ACT", "SATV")`).

With three or more samples, each has its own summary columns and
correlations, below the diagonal, under a heading with its name and
sample size. `p_adjust` counts the correlations of one sample at a time.
`split(d, d$study)` makes the list from one data frame (leave out the
grouping variable itself).

With `by`, the correlations within groups are those of the deviations
from the group means, tested with *N* - *J* - 1 degrees of freedom,
where *J* is the number of groups. The correlations between groups are
those of the group means, each group counted once. Sampling error in the
means biases them, more so when the groups are small and the intraclass
correlations are low: they can then resemble the correlations within
groups. The summary columns have the *SD* within groups (pooled), the
*SD* of the group means, and the intraclass correlation (*ICC*) from a
linear mixed model with random intercepts, which needs the lme4 package.
An `SD` in `summary_functions` gives both, other functions summarize all
cases, and `NULL` leaves out every summary, with the *ICC*. A variable
that does not vary within groups (e.g., the size of a school), or
between them, has blank cells at that level. Only Pearson correlations
are available, without `partial`. In
[`apa_text()`](https://wjschne.github.io/apa7/reference/apa_text.md),
name the level first (e.g., `c("Within", "ses", "math")`).

With `columns`, or with the output of `correlation::correlation(x, y)`,
the correlations are between two sets of variables, one in rows and the
other in columns. The summaries of the variables in columns are in rows
at the bottom. `p_adjust` counts only the correlations in the table, and
with `partial`, each correlation controls for all of the other variables
in both sets. The note gives the sample size. `by`, `reliability`, and
lists of samples are not available.

`apa_cor()` returns an `apa7_tbl`, which is displayed as an APA-style
table in documents (see
[apa7_tbl](https://wjschne.github.io/apa7/reference/apa7_tbl.md)).
[`apa_note()`](https://wjschne.github.io/apa7/reference/apa_note.md)
writes its note: what kind of correlations are shown (unless they are
ordinary Pearson correlations), what the reliabilities on the diagonal
are, how the *p*-values were adjusted for multiple comparisons, and what
the stars or bold values mean. With apaquarto, use the `apa-note` chunk
option (e.g., `#| apa-note: !expr apa7::apa_note(tbl)`). Otherwise, use
`apa_flextable(tbl, note = TRUE)`. Output of
[`correlation::correlation()`](https://easystats.github.io/correlation/reference/correlation.html)
for grouped data and Bayesian correlations are not yet supported.

In apa7 0.2.0 and earlier, `apa_cor()` computed the correlations with
[`psych::corTest()`](https://rdrr.io/pkg/psych/man/corr.test.html). Its
`adjust` argument is still accepted as `p_adjust`, with a warning, and
`use = "complete"` removes incomplete rows, with a warning. Until apa7
0.3.0, `apa_cor()` returned a flextable with the note below it, and it
took the arguments that style a flextable. These arguments still work,
with a warning.

## References

Benjamini, Y., & Hochberg, Y. (1995). Controlling the false discovery
rate: A practical and powerful approach to multiple testing. *Journal of
the Royal Statistical Society: Series B (Methodological), 57*(1),
289–300.
[doi:10.1111/j.2517-6161.1995.tb02031.x](https://doi.org/10.1111/j.2517-6161.1995.tb02031.x)

Holm, S. (1979). A simple sequentially rejective multiple test
procedure. *Scandinavian Journal of Statistics, 6*(2), 65–70.

McDonald, R. P. (1999). *Test theory: A unified treatment*. Lawrence
Erlbaum.
[doi:10.4324/9781410601087](https://doi.org/10.4324/9781410601087)

## Examples

``` r
tbl <- apa_cor(mtcars[, c("mpg", "am", "gear", "carb")])
tbl
#> # A tibble: 4 × 12
#>   apa7listcolumn Variable `*M*` `*SD*` `1`   mpgapa7starcolumn `2`  
#>   <chr>          <chr>    <chr> <chr>  <chr> <chr>             <chr>
#> 1 1.             Mpg      20.09 6.03   —     ""                NA   
#> 2 2.             Am        0.41 0.50   .60   "^\\*\\*\\*^"     —    
#> 3 3.             Gear      3.69 0.74   .48   "^\\*\\*^"        .79  
#> 4 4.             Carb      2.81 1.62   −.55  "^\\*\\*^"        .06  
#> # ℹ 5 more variables: amapa7starcolumn <chr>, `3` <chr>,
#> #   gearapa7starcolumn <chr>, `4` <chr>, carbapa7starcolumn <chr>
apa_note(tbl)
#> [1] "*N* = 32. ^\\*\\* ^*p*&nbsp;≤&nbsp;.01. ^\\*\\*\\* ^*p*&nbsp;≤&nbsp;.001."

# A flextable with the note below it, for documents without apaquarto
apa_flextable(tbl, note = TRUE)


.cl-d8bad469{}.cl-fd7caf76{font-family:'Times New Roman';font-size:12pt;font-weight:normal;font-style:normal;text-decoration:none;color:rgba(0, 0, 0, 1.00);background-color:transparent;}.cl-f148d26d{font-family:'Times New Roman';font-size:12pt;font-weight:normal;font-style:italic;text-decoration:none;color:rgba(0, 0, 0, 1.00);background-color:transparent;}.cl-733a321e{font-family:'Times New Roman';font-size:7.8pt;font-weight:normal;font-style:normal;text-decoration:none;color:rgba(0, 0, 0, 1.00);background-color:transparent;vertical-align:4.08pt;}.cl-8dc1bfd0{margin:0;text-align:center;border-bottom: 0 solid rgba(0, 0, 0, 1.00);border-top: 0 solid rgba(0, 0, 0, 1.00);border-left: 0 solid rgba(0, 0, 0, 1.00);border-right: 0 solid rgba(0, 0, 0, 1.00);padding-bottom:8pt;padding-top:8pt;padding-left:3pt;padding-right:0;line-height: 1.15;background-color:transparent;}.cl-f7e46cbd{margin:0;text-align:left;border-bottom: 0 solid rgba(0, 0, 0, 1.00);border-top: 0 solid rgba(0, 0, 0, 1.00);border-left: 0 solid rgba(0, 0, 0, 1.00);border-right: 0 solid rgba(0, 0, 0, 1.00);padding-bottom:8pt;padding-top:8pt;padding-left:0;padding-right:3pt;line-height: 1.15;background-color:transparent;}.cl-0c8a4094{margin:0;text-align:center;border-bottom: 0 solid rgba(0, 0, 0, 1.00);border-top: 0 solid rgba(0, 0, 0, 1.00);border-left: 0 solid rgba(0, 0, 0, 1.00);border-right: 0 solid rgba(0, 0, 0, 1.00);padding-bottom:8pt;padding-top:8pt;padding-left:3pt;padding-right:3pt;line-height: 1.15;background-color:transparent;}.cl-2a95c9e0{margin:0;text-align:right;border-bottom: 0 solid rgba(0, 0, 0, 1.00);border-top: 0 solid rgba(0, 0, 0, 1.00);border-left: 0 solid rgba(0, 0, 0, 1.00);border-right: 0 solid rgba(0, 0, 0, 1.00);padding-bottom:8pt;padding-top:8pt;padding-left:3pt;padding-right:0;line-height: 1.15;background-color:transparent;}.cl-963cec63{margin:0;text-align:right;border-bottom: 0 solid rgba(0, 0, 0, 1.00);border-top: 0 solid rgba(0, 0, 0, 1.00);border-left: 0 solid rgba(0, 0, 0, 1.00);border-right: 0 solid rgba(0, 0, 0, 1.00);padding-bottom:8pt;padding-top:8pt;padding-left:0;padding-right:0;line-height: 1.15;background-color:transparent;}.cl-a68d07e4{margin:0;text-align:left;border-bottom: 0 solid rgba(0, 0, 0, 1.00);border-top: 0 solid rgba(0, 0, 0, 1.00);border-left: 0 solid rgba(0, 0, 0, 1.00);border-right: 0 solid rgba(0, 0, 0, 1.00);padding-bottom:0;padding-top:2pt;padding-left:3pt;padding-right:3pt;line-height: 1.15;background-color:transparent;}.cl-71516dcf{width:0.278in;background-color:transparent;vertical-align: top;border-bottom: 0.5pt solid rgba(0, 0, 0, 1.00);border-top: 0.5pt solid rgba(0, 0, 0, 1.00);border-left: 0 solid rgba(0, 0, 0, 1.00);border-right: 0 solid rgba(0, 0, 0, 1.00);margin-bottom:0;margin-top:0;margin-left:0;margin-right:0;}.cl-386a132d{width:0.921in;background-color:transparent;vertical-align: top;border-bottom: 0.5pt solid rgba(0, 0, 0, 1.00);border-top: 0.5pt solid rgba(0, 0, 0, 1.00);border-left: 0 solid rgba(0, 0, 0, 1.00);border-right: 0 solid rgba(0, 0, 0, 1.00);margin-bottom:0;margin-top:0;margin-left:0;margin-right:0;}.cl-21d95fb8{width:0.847in;background-color:transparent;vertical-align: top;border-bottom: 0.5pt solid rgba(0, 0, 0, 1.00);border-top: 0.5pt solid rgba(0, 0, 0, 1.00);border-left: 0 solid rgba(0, 0, 0, 1.00);border-right: 0 solid rgba(0, 0, 0, 1.00);margin-bottom:0;margin-top:0;margin-left:0;margin-right:0;}.cl-a414fa8b{width:0.702in;background-color:transparent;vertical-align: top;border-bottom: 0.5pt solid rgba(0, 0, 0, 1.00);border-top: 0.5pt solid rgba(0, 0, 0, 1.00);border-left: 0 solid rgba(0, 0, 0, 1.00);border-right: 0 solid rgba(0, 0, 0, 1.00);margin-bottom:0;margin-top:0;margin-left:0;margin-right:0;}.cl-fd481593{width:0.624in;background-color:transparent;vertical-align: top;border-bottom: 0.5pt solid rgba(0, 0, 0, 1.00);border-top: 0.5pt solid rgba(0, 0, 0, 1.00);border-left: 0 solid rgba(0, 0, 0, 1.00);border-right: 0 solid rgba(0, 0, 0, 1.00);margin-bottom:0;margin-top:0;margin-left:0;margin-right:0;}.cl-61649889{width:0.315in;background-color:transparent;vertical-align: top;border-bottom: 0.5pt solid rgba(0, 0, 0, 1.00);border-top: 0.5pt solid rgba(0, 0, 0, 1.00);border-left: 0 solid rgba(0, 0, 0, 1.00);border-right: 0 solid rgba(0, 0, 0, 1.00);margin-bottom:0;margin-top:0;margin-left:0;margin-right:0;}.cl-72dcc9d5{width:0.278in;background-color:transparent;vertical-align: top;border-bottom: 0 solid rgba(0, 0, 0, 1.00);border-top: 0 solid rgba(0, 0, 0, 1.00);border-left: 0 solid rgba(0, 0, 0, 1.00);border-right: 0 solid rgba(0, 0, 0, 1.00);margin-bottom:0;margin-top:0;margin-left:0;margin-right:0;}.cl-542d2beb{width:0.921in;background-color:transparent;vertical-align: top;border-bottom: 0 solid rgba(0, 0, 0, 1.00);border-top: 0 solid rgba(0, 0, 0, 1.00);border-left: 0 solid rgba(0, 0, 0, 1.00);border-right: 0 solid rgba(0, 0, 0, 1.00);margin-bottom:0;margin-top:0;margin-left:0;margin-right:0;}.cl-3dfb1d1b{width:0.847in;background-color:transparent;vertical-align: top;border-bottom: 0 solid rgba(0, 0, 0, 1.00);border-top: 0 solid rgba(0, 0, 0, 1.00);border-left: 0 solid rgba(0, 0, 0, 1.00);border-right: 0 solid rgba(0, 0, 0, 1.00);margin-bottom:0;margin-top:0;margin-left:0;margin-right:0;}.cl-b5cb57a8{width:0.702in;background-color:transparent;vertical-align: top;border-bottom: 0 solid rgba(0, 0, 0, 1.00);border-top: 0 solid rgba(0, 0, 0, 1.00);border-left: 0 solid rgba(0, 0, 0, 1.00);border-right: 0 solid rgba(0, 0, 0, 1.00);margin-bottom:0;margin-top:0;margin-left:0;margin-right:0;}.cl-e025c493{width:0.624in;background-color:transparent;vertical-align: top;border-bottom: 0 solid rgba(0, 0, 0, 1.00);border-top: 0 solid rgba(0, 0, 0, 1.00);border-left: 0 solid rgba(0, 0, 0, 1.00);border-right: 0 solid rgba(0, 0, 0, 1.00);margin-bottom:0;margin-top:0;margin-left:0;margin-right:0;}.cl-c6f0cf8d{width:0.315in;background-color:transparent;vertical-align: top;border-bottom: 0 solid rgba(0, 0, 0, 1.00);border-top: 0 solid rgba(0, 0, 0, 1.00);border-left: 0 solid rgba(0, 0, 0, 1.00);border-right: 0 solid rgba(0, 0, 0, 1.00);margin-bottom:0;margin-top:0;margin-left:0;margin-right:0;}.cl-a9a234ba{width:0.278in;background-color:transparent;vertical-align: top;border-bottom: 0.5pt solid rgba(0, 0, 0, 1.00);border-top: 0 solid rgba(0, 0, 0, 1.00);border-left: 0 solid rgba(0, 0, 0, 1.00);border-right: 0 solid rgba(0, 0, 0, 1.00);margin-bottom:0;margin-top:0;margin-left:0;margin-right:0;}.cl-9eeab1ca{width:0.921in;background-color:transparent;vertical-align: top;border-bottom: 0.5pt solid rgba(0, 0, 0, 1.00);border-top: 0 solid rgba(0, 0, 0, 1.00);border-left: 0 solid rgba(0, 0, 0, 1.00);border-right: 0 solid rgba(0, 0, 0, 1.00);margin-bottom:0;margin-top:0;margin-left:0;margin-right:0;}.cl-a2920acd{width:0.847in;background-color:transparent;vertical-align: top;border-bottom: 0.5pt solid rgba(0, 0, 0, 1.00);border-top: 0 solid rgba(0, 0, 0, 1.00);border-left: 0 solid rgba(0, 0, 0, 1.00);border-right: 0 solid rgba(0, 0, 0, 1.00);margin-bottom:0;margin-top:0;margin-left:0;margin-right:0;}.cl-184453bc{width:0.702in;background-color:transparent;vertical-align: top;border-bottom: 0.5pt solid rgba(0, 0, 0, 1.00);border-top: 0 solid rgba(0, 0, 0, 1.00);border-left: 0 solid rgba(0, 0, 0, 1.00);border-right: 0 solid rgba(0, 0, 0, 1.00);margin-bottom:0;margin-top:0;margin-left:0;margin-right:0;}.cl-20de5dce{width:0.624in;background-color:transparent;vertical-align: top;border-bottom: 0.5pt solid rgba(0, 0, 0, 1.00);border-top: 0 solid rgba(0, 0, 0, 1.00);border-left: 0 solid rgba(0, 0, 0, 1.00);border-right: 0 solid rgba(0, 0, 0, 1.00);margin-bottom:0;margin-top:0;margin-left:0;margin-right:0;}.cl-9f12c15d{width:0.315in;background-color:transparent;vertical-align: top;border-bottom: 0.5pt solid rgba(0, 0, 0, 1.00);border-top: 0 solid rgba(0, 0, 0, 1.00);border-left: 0 solid rgba(0, 0, 0, 1.00);border-right: 0 solid rgba(0, 0, 0, 1.00);margin-bottom:0;margin-top:0;margin-left:0;margin-right:0;}.cl-1db935f8{width:0.278in;background-color:transparent;vertical-align: top;border-bottom: 0 solid rgba(255, 255, 255, 0.00);border-top: 0 solid rgba(255, 255, 255, 0.00);border-left: 0 solid rgba(255, 255, 255, 0.00);border-right: 0 solid rgba(255, 255, 255, 0.00);margin-bottom:0;margin-top:0;margin-left:0;margin-right:0;}.cl-02f43cd2{width:0.921in;background-color:transparent;vertical-align: top;border-bottom: 0 solid rgba(255, 255, 255, 0.00);border-top: 0 solid rgba(255, 255, 255, 0.00);border-left: 0 solid rgba(255, 255, 255, 0.00);border-right: 0 solid rgba(255, 255, 255, 0.00);margin-bottom:0;margin-top:0;margin-left:0;margin-right:0;}.cl-554628fa{width:0.847in;background-color:transparent;vertical-align: top;border-bottom: 0 solid rgba(255, 255, 255, 0.00);border-top: 0 solid rgba(255, 255, 255, 0.00);border-left: 0 solid rgba(255, 255, 255, 0.00);border-right: 0 solid rgba(255, 255, 255, 0.00);margin-bottom:0;margin-top:0;margin-left:0;margin-right:0;}.cl-f6d9740f{width:0.702in;background-color:transparent;vertical-align: top;border-bottom: 0 solid rgba(255, 255, 255, 0.00);border-top: 0 solid rgba(255, 255, 255, 0.00);border-left: 0 solid rgba(255, 255, 255, 0.00);border-right: 0 solid rgba(255, 255, 255, 0.00);margin-bottom:0;margin-top:0;margin-left:0;margin-right:0;}.cl-8b100004{width:0.624in;background-color:transparent;vertical-align: top;border-bottom: 0 solid rgba(255, 255, 255, 0.00);border-top: 0 solid rgba(255, 255, 255, 0.00);border-left: 0 solid rgba(255, 255, 255, 0.00);border-right: 0 solid rgba(255, 255, 255, 0.00);margin-bottom:0;margin-top:0;margin-left:0;margin-right:0;}.cl-449b6157{width:0.315in;background-color:transparent;vertical-align: top;border-bottom: 0 solid rgba(255, 255, 255, 0.00);border-top: 0 solid rgba(255, 255, 255, 0.00);border-left: 0 solid rgba(255, 255, 255, 0.00);border-right: 0 solid rgba(255, 255, 255, 0.00);margin-bottom:0;margin-top:0;margin-left:0;margin-right:0;}.apa7-nowrap-4-6-8-9-10-12 tbody td:nth-last-child(4):not([colspan]),.apa7-nowrap-4-6-8-9-10-12 tbody td:nth-last-child(6):not([colspan]),.apa7-nowrap-4-6-8-9-10-12 tbody td:nth-last-child(8):not([colspan]),.apa7-nowrap-4-6-8-9-10-12 tbody td:nth-last-child(9):not([colspan]),.apa7-nowrap-4-6-8-9-10-12 tbody td:nth-last-child(10):not([colspan]),.apa7-nowrap-4-6-8-9-10-12 tbody td:nth-last-child(12):not([colspan]){white-space:nowrap;}


Variable
```
