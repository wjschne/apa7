# Column format class

This class is used to define the format of columns in tables, including
the name, header, latex representation, a formatter function, and what
the header abbreviates.

## Usage

``` r
column_format(
  name = character(0),
  header = name,
  latex = name,
  formatter = default_column_formatter,
  abbreviation = character(0),
  accuracy = NULL
)
```

## Arguments

- name:

  name of column

- header:

  markdown representation of header name. By default, the name.

- latex:

  latex representation of header name. By default, the name.

- formatter:

  function that formats the column values. It should take a vector of
  values and return a character vector of formatted values. By default,
  numbers are formatted as other numbers in tables are, and text is left
  as it is.

- abbreviation:

  what the header stands for, used by
  [`apa_note()`](https://wjschne.github.io/apa7/reference/apa_note.md)
  to define the abbreviations in a table's note (e.g.,
  `"standardized coefficient"` defines the `&beta;` header as
  `"&beta; = standardized coefficient"`). The term defined is the
  header, unless the string is named (e.g.,
  `c(CI = "confidence interval")` defines "CI" for a header such as "95%
  CI"). Leave empty (the default) for symbols that need no definition,
  such as *M*, *SD*, *t*, and *p*.

- accuracy:

  rounding accuracy of this column (e.g., `.0001` for four decimals),
  whatever the `accuracy` of the other columns. It is given to
  `formatter`, which must have an `accuracy` argument. If `NULL`
  (default), the column follows the `accuracy` set with
  [`apa7_defaults()`](https://wjschne.github.io/apa7/reference/apa7_defaults.md)
  or
  [`column_formats()`](https://wjschne.github.io/apa7/reference/column_formats.md).

## Value

column_format object

## Details

A `column_format` is an S7 object. Its properties are read and changed
with `@` (e.g., `R2@header`, or `R2@formatter <- my_function`). Formats
are collected in a
[`column_formats()`](https://wjschne.github.io/apa7/reference/column_formats.md)
object, in which each format is read, added, or replaced with `$` (e.g.,
`column_formats()$p`). The table functions use a format for every column
with the same name as the format.

## Examples

``` r
R2 <- column_format(
         "R2",
         header = "*R*^2^",
         latex = "$R^2$",
         formatter = \(x, accuracy = .01, ...) {
                       align_chr(x,
                                 accuracy = accuracy,
                                 trim_leading_zeros = TRUE,
                                 ...)
                       })
R2
#> 
#> ── column_format ──
#> 
#> # A tibble: 1 × 5
#>   name  header latex formatter abbreviation
#>   <chr> <chr>  <chr> <list>    <chr>       
#> 1 R2    *R*^2^ $R^2$ <fn>      NA          
R2@header
#> [1] "*R*^2^"
R2@formatter(c(.123, .45))
#> [1] ".12" ".45"

# Define an abbreviation in table notes
SS <- column_formats()$Sum_Squares
SS@abbreviation <- "sum of squares"

# A column with its own number of decimals
my_formats <- column_formats()
my_formats$SE@accuracy <- .0001
lm(mpg ~ wt, data = mtcars) |>
  apa_parameters(column_formats = my_formats)
#> # A tibble: 2 × 6
#>   Variable `*B*` `*SE*` `&beta;` `*t*(30)` `*p*`
#>   <chr>    <chr> <chr>  <chr>    <chr>     <chr>
#> 1 Constant 37.29 1.8776 ""       19.86     <.001
#> 2 Wt       −5.34 0.5591 "−.87"   −9.56     <.001
```
