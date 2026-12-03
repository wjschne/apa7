# Display latex matrices

Display latex matrices

## Usage

``` r
matrix_display(x, bracket = c("[", "(", "|", ""), include_names = TRUE)
```

## Arguments

- x:

  a matrix

- bracket:

  bracket around the matrix: `"["` (default) for square brackets, `"("`
  for parentheses, `"|"` for vertical bars (as for a determinant), or
  `""` for none

- include_names:

  if `TRUE` (default), the matrix's row and column names are displayed
  above and to the left of the matrix

## Value

character string of LaTeX, with class `apa7_latex`, which is displayed
as a math block in Quarto and R Markdown documents and printed as LaTeX
in the console

## Examples

``` r
matrix_display(diag(2))
#> \begin{array}{c c}
#> & \begin{array} {@{} c c @{}}
#>     
#>   \end{array}\\
#> \begin{array}{c}
#>   
#> \end{array}\hspace{-1em} &
#> \left[
#>  \begin{array} {@{} c c @{}}
#>     1 & 0\\
#>     0 & 1
#>   \end{array}\right]
#> \end{array}
```
