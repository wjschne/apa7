# Tables ready for `apa_flextable`

The tibbles returned by
[`apa_anova()`](https://wjschne.github.io/apa7/reference/apa_anova.md),
[`apa_chisq()`](https://wjschne.github.io/apa7/reference/apa_chisq.md),
[`apa_cor()`](https://wjschne.github.io/apa7/reference/apa_cor.md),
[`apa_descriptives()`](https://wjschne.github.io/apa7/reference/apa_descriptives.md),
[`apa_factor_cor()`](https://wjschne.github.io/apa7/reference/apa_factor_cor.md),
[`apa_htest()`](https://wjschne.github.io/apa7/reference/apa_htest.md),
[`apa_pairwise()`](https://wjschne.github.io/apa7/reference/apa_pairwise.md),
[`apa_loadings()`](https://wjschne.github.io/apa7/reference/apa_loadings.md),
[`apa_means()`](https://wjschne.github.io/apa7/reference/apa_means.md),
[`apa_contrasts()`](https://wjschne.github.io/apa7/reference/apa_means.md),
[`apa_slopes()`](https://wjschne.github.io/apa7/reference/apa_means.md),
[`apa_parameters()`](https://wjschne.github.io/apa7/reference/apa_parameters.md),
[`apa_performance()`](https://wjschne.github.io/apa7/reference/apa_performance.md),
[`apa_performance_comparison()`](https://wjschne.github.io/apa7/reference/apa_performance_comparison.md),
[`apa_reliability()`](https://wjschne.github.io/apa7/reference/apa_reliability.md),
[`apa_agreement()`](https://wjschne.github.io/apa7/reference/apa_agreement.md),
[`apa_collinearity()`](https://wjschne.github.io/apa7/reference/apa_collinearity.md),
[`apa_balance()`](https://wjschne.github.io/apa7/reference/apa_balance.md),
[`apa_n_factors()`](https://wjschne.github.io/apa7/reference/apa_n_factors.md),
[`apa_clusters()`](https://wjschne.github.io/apa7/reference/apa_clusters.md),
[`apa_publication_bias()`](https://wjschne.github.io/apa7/reference/apa_publication_bias.md),
and
[`apa_subgroups()`](https://wjschne.github.io/apa7/reference/apa_subgroups.md)
have class `apa7_tbl`. They are ordinary tibbles for post-processing
with dplyr, but in knitr and Quarto documents they are rendered as an
[`apa_flextable()`](https://wjschne.github.io/apa7/reference/apa_flextable.md)
automatically. In the console they print as tibbles.

## Usage

``` r
# S3 method for class 'apa7_tbl'
print(x, ...)

# S3 method for class 'apa7_tbl'
knit_print(x, ...)
```

## Arguments

- x:

  an `apa7_tbl`

- ...:

  arguments passed to the next method

## Value

`x`, invisibly, for `print`. A knit_asis or flextable output for
`knit_print`.

## Details

The `apa7.print` option (also set with `apa7_defaults(print = )`)
controls this behavior:

- `"auto"` (default): flextable in knitr/Quarto, tibble in the console.

- `"flextable"`: flextable everywhere.

- `"tibble"`: tibble everywhere.

To render with non-default settings, pass the table to
[`apa_flextable()`](https://wjschne.github.io/apa7/reference/apa_flextable.md)
explicitly, which always returns a flextable.

## Examples

``` r
fit <- lm(mpg ~ cyl + wt, data = mtcars)
# Prints as a tibble in the console
apa_parameters(fit)
#> # A tibble: 3 × 6
#>   Variable `*B*` `*SE*` `&beta;` `*t*(29)` `*p*`
#>   <chr>    <chr> <chr>  <chr>    <chr>     <chr>
#> 1 Constant 39.69 1.71   ""       23.14     <.001
#> 2 Cyl      −1.51 0.41   "−.45"   −3.64      .001
#> 3 Wt       −3.19 0.76   "−.52"   −4.22     <.001

# It is still a tibble, so it can be post-processed
apa_parameters(fit) |>
  dplyr::filter(Variable != "Constant") |>
  apa_flextable()


.cl-d8bad469{}.cl-fd7caf76{font-family:'Times New Roman';font-size:12pt;font-weight:normal;font-style:normal;text-decoration:none;color:rgba(0, 0, 0, 1.00);background-color:transparent;}.cl-f148d26d{font-family:'Times New Roman';font-size:12pt;font-weight:normal;font-style:italic;text-decoration:none;color:rgba(0, 0, 0, 1.00);background-color:transparent;}.cl-0c8a4094{margin:0;text-align:center;border-bottom: 0 solid rgba(0, 0, 0, 1.00);border-top: 0 solid rgba(0, 0, 0, 1.00);border-left: 0 solid rgba(0, 0, 0, 1.00);border-right: 0 solid rgba(0, 0, 0, 1.00);padding-bottom:8pt;padding-top:8pt;padding-left:3pt;padding-right:3pt;line-height: 1.15;background-color:transparent;}.cl-ad1774ca{margin:0;text-align:left;border-bottom: 0 solid rgba(0, 0, 0, 1.00);border-top: 0 solid rgba(0, 0, 0, 1.00);border-left: 0 solid rgba(0, 0, 0, 1.00);border-right: 0 solid rgba(0, 0, 0, 1.00);padding-bottom:8pt;padding-top:8pt;padding-left:3pt;padding-right:3pt;line-height: 1.15;background-color:transparent;}.cl-714efc26{margin:0;text-align:left;border-bottom: 0 solid rgba(0, 0, 0, 1.00);border-top: 0 solid rgba(0, 0, 0, 1.00);border-left: 0 solid rgba(0, 0, 0, 1.00);border-right: 0 solid rgba(0, 0, 0, 1.00);padding-bottom:8pt;padding-top:8pt;padding-left:25pt;padding-right:22pt;line-height: 1.15;background-color:transparent;}.cl-8dbfbcff{margin:0;text-align:left;border-bottom: 0 solid rgba(0, 0, 0, 1.00);border-top: 0 solid rgba(0, 0, 0, 1.00);border-left: 0 solid rgba(0, 0, 0, 1.00);border-right: 0 solid rgba(0, 0, 0, 1.00);padding-bottom:8pt;padding-top:8pt;padding-left:3pt;padding-right:3pt;line-height: 1.15;background-color:transparent;}.cl-7a9068f9{margin:0;text-align:center;border-bottom: 0 solid rgba(0, 0, 0, 1.00);border-top: 0 solid rgba(0, 0, 0, 1.00);border-left: 0 solid rgba(0, 0, 0, 1.00);border-right: 0 solid rgba(0, 0, 0, 1.00);padding-bottom:8pt;padding-top:8pt;padding-left:3pt;padding-right:3pt;line-height: 1.15;background-color:transparent;}.cl-07fd08a3{margin:0;text-align:left;border-bottom: 0 solid rgba(0, 0, 0, 1.00);border-top: 0 solid rgba(0, 0, 0, 1.00);border-left: 0 solid rgba(0, 0, 0, 1.00);border-right: 0 solid rgba(0, 0, 0, 1.00);padding-bottom:8pt;padding-top:8pt;padding-left:25pt;padding-right:22pt;line-height: 1.15;background-color:transparent;}.cl-cf44fc55{width:1.488in;background-color:transparent;vertical-align: top;border-bottom: 0.5pt solid rgba(0, 0, 0, 1.00);border-top: 0.5pt solid rgba(0, 0, 0, 1.00);border-left: 0 solid rgba(0, 0, 0, 1.00);border-right: 0 solid rgba(0, 0, 0, 1.00);margin-bottom:0;margin-top:0;margin-left:0;margin-right:0;}.cl-08427ac5{width:1.079in;background-color:transparent;vertical-align: top;border-bottom: 0.5pt solid rgba(0, 0, 0, 1.00);border-top: 0.5pt solid rgba(0, 0, 0, 1.00);border-left: 0 solid rgba(0, 0, 0, 1.00);border-right: 0 solid rgba(0, 0, 0, 1.00);margin-bottom:0;margin-top:0;margin-left:0;margin-right:0;}.cl-a4b75724{width:0.875in;background-color:transparent;vertical-align: top;border-bottom: 0.5pt solid rgba(0, 0, 0, 1.00);border-top: 0.5pt solid rgba(0, 0, 0, 1.00);border-left: 0 solid rgba(0, 0, 0, 1.00);border-right: 0 solid rgba(0, 0, 0, 1.00);margin-bottom:0;margin-top:0;margin-left:0;margin-right:0;}.cl-fc105c76{width:0.898in;background-color:transparent;vertical-align: top;border-bottom: 0.5pt solid rgba(0, 0, 0, 1.00);border-top: 0.5pt solid rgba(0, 0, 0, 1.00);border-left: 0 solid rgba(0, 0, 0, 1.00);border-right: 0 solid rgba(0, 0, 0, 1.00);margin-bottom:0;margin-top:0;margin-left:0;margin-right:0;}.cl-cb78b7ea{width:1.488in;background-color:transparent;vertical-align: top;border-bottom: 0 solid rgba(0, 0, 0, 1.00);border-top: 0 solid rgba(0, 0, 0, 1.00);border-left: 0 solid rgba(0, 0, 0, 1.00);border-right: 0 solid rgba(0, 0, 0, 1.00);margin-bottom:0;margin-top:0;margin-left:0;margin-right:0;}.cl-e6f9aefa{width:1.079in;background-color:transparent;vertical-align: top;border-bottom: 0 solid rgba(0, 0, 0, 1.00);border-top: 0 solid rgba(0, 0, 0, 1.00);border-left: 0 solid rgba(0, 0, 0, 1.00);border-right: 0 solid rgba(0, 0, 0, 1.00);margin-bottom:0;margin-top:0;margin-left:0;margin-right:0;}.cl-6aae7044{width:0.875in;background-color:transparent;vertical-align: top;border-bottom: 0 solid rgba(0, 0, 0, 1.00);border-top: 0 solid rgba(0, 0, 0, 1.00);border-left: 0 solid rgba(0, 0, 0, 1.00);border-right: 0 solid rgba(0, 0, 0, 1.00);margin-bottom:0;margin-top:0;margin-left:0;margin-right:0;}.cl-9f6ec563{width:0.898in;background-color:transparent;vertical-align: top;border-bottom: 0 solid rgba(0, 0, 0, 1.00);border-top: 0 solid rgba(0, 0, 0, 1.00);border-left: 0 solid rgba(0, 0, 0, 1.00);border-right: 0 solid rgba(0, 0, 0, 1.00);margin-bottom:0;margin-top:0;margin-left:0;margin-right:0;}.cl-ed8667c3{width:1.079in;background-color:transparent;vertical-align: top;border-bottom: 0 solid rgba(0, 0, 0, 1.00);border-top: 0 solid rgba(0, 0, 0, 1.00);border-left: 0 solid rgba(0, 0, 0, 1.00);border-right: 0 solid rgba(0, 0, 0, 1.00);margin-bottom:0;margin-top:0;margin-left:0;margin-right:0;}.cl-da75074f{width:1.488in;background-color:transparent;vertical-align: top;border-bottom: 0.5pt solid rgba(0, 0, 0, 1.00);border-top: 0 solid rgba(0, 0, 0, 1.00);border-left: 0 solid rgba(0, 0, 0, 1.00);border-right: 0 solid rgba(0, 0, 0, 1.00);margin-bottom:0;margin-top:0;margin-left:0;margin-right:0;}.cl-4dd93376{width:1.079in;background-color:transparent;vertical-align: top;border-bottom: 0.5pt solid rgba(0, 0, 0, 1.00);border-top: 0 solid rgba(0, 0, 0, 1.00);border-left: 0 solid rgba(0, 0, 0, 1.00);border-right: 0 solid rgba(0, 0, 0, 1.00);margin-bottom:0;margin-top:0;margin-left:0;margin-right:0;}.cl-37c87c47{width:0.875in;background-color:transparent;vertical-align: top;border-bottom: 0.5pt solid rgba(0, 0, 0, 1.00);border-top: 0 solid rgba(0, 0, 0, 1.00);border-left: 0 solid rgba(0, 0, 0, 1.00);border-right: 0 solid rgba(0, 0, 0, 1.00);margin-bottom:0;margin-top:0;margin-left:0;margin-right:0;}.cl-605807b5{width:0.898in;background-color:transparent;vertical-align: top;border-bottom: 0.5pt solid rgba(0, 0, 0, 1.00);border-top: 0 solid rgba(0, 0, 0, 1.00);border-left: 0 solid rgba(0, 0, 0, 1.00);border-right: 0 solid rgba(0, 0, 0, 1.00);margin-bottom:0;margin-top:0;margin-left:0;margin-right:0;}.cl-384d90bf{width:1.079in;background-color:transparent;vertical-align: top;border-bottom: 0.5pt solid rgba(0, 0, 0, 1.00);border-top: 0 solid rgba(0, 0, 0, 1.00);border-left: 0 solid rgba(0, 0, 0, 1.00);border-right: 0 solid rgba(0, 0, 0, 1.00);margin-bottom:0;margin-top:0;margin-left:0;margin-right:0;}.apa7-nowrap-1-2-3-4-5 tbody td:nth-last-child(1):not([colspan]),.apa7-nowrap-1-2-3-4-5 tbody td:nth-last-child(2):not([colspan]),.apa7-nowrap-1-2-3-4-5 tbody td:nth-last-child(3):not([colspan]),.apa7-nowrap-1-2-3-4-5 tbody td:nth-last-child(4):not([colspan]),.apa7-nowrap-1-2-3-4-5 tbody td:nth-last-child(5):not([colspan]){white-space:nowrap;}


Variable
```
