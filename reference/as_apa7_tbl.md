# Make an apa7 table from a data frame

Marks a data frame as a finished table, so that it is rendered as an
[`apa_flextable()`](https://wjschne.github.io/apa7/reference/apa_flextable.md)
in knitr and Quarto documents, and records a note for
[`apa_note()`](https://wjschne.github.io/apa7/reference/apa_note.md). It
is for tables that apa7 does not make, such as those of packages that
have
[`apa_parameters()`](https://wjschne.github.io/apa7/reference/apa_parameters.md)
methods for their own models.

## Usage

``` r
as_apa7_tbl(x, note = NULL, no_format_columns = NULL)
```

## Arguments

- x:

  a data frame

- note:

  character vector of the sentences of the table's note (markdown is
  allowed). The names say what kind of sentence each is, so that
  `apa_note(exclude = )` can leave it out: `"n"`, `"abbreviations"`,
  `"probability"`, or `"methods"`. Sentences without a name are
  `"methods"`, except that those that start with a sample size (e.g.,
  "*N* = 32") are `"n"`. `NULL` (default) keeps the note that `x` has,
  if any.

- no_format_columns:

  names of columns whose values
  [`apa_flextable()`](https://wjschne.github.io/apa7/reference/apa_flextable.md)
  must not format, because they are finished. `NULL` (default) keeps
  those that `x` has, if any.

## Value

`apa7_tbl` (tibble)

## Details

The values are shown as they are, so format the numbers first (e.g.,
with
[`apa_format_columns()`](https://wjschne.github.io/apa7/reference/apa_format_columns.md)
or
[`align_chr()`](https://wjschne.github.io/apa7/reference/align_chr.md)).
Text can have markdown.

In a package that suggests apa7, a method such as
`apa_parameters.my_model()` is registered with the roxygen2 tag
`@exportS3Method apa7::apa_parameters`. The method's first argument is
`fit`, and it can have arguments that apa7 does not have.

## Examples

``` r
tbl <- data.frame(
  Variable = c("Constant", "Age"),
  Population = c("10.00", "0.50")
) |>
  as_apa7_tbl(
    note = c(
      "Values are those of the population model.",
      abbreviations = "*SD* = standard deviation."
    ),
    no_format_columns = "Population"
  )
tbl
#> # A tibble: 2 × 2
#>   Variable Population
#>   <chr>    <chr>     
#> 1 Constant 10.00     
#> 2 Age      0.50      
apa_note(tbl)
#> [1] "Values are those of the population model. *SD* = standard deviation."
apa_note(tbl, exclude = "abbreviations")
#> [1] "Values are those of the population model."
```
