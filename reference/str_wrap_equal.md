# Like `stringr::str_wrap`, but creates lines of roughly equal width

Wraps text into as few lines as `max_width` allows, and chooses the line
breaks that make the widths of those lines as equal as possible, so that
the last line is not left with a word or two.

## Usage

``` r
str_wrap_equal(x, max_width = 30L, sep = "\n")
```

## Arguments

- x:

  character

- max_width:

  maximum number of characters per line

- sep:

  text inserted at each line break

## Value

character

## Details

Lines break at spaces, and after slashes between words (e.g.,
`"reading/writing"`), but not at the slashes in web addresses, DOIs,
numbers (e.g., `"1/2"`), and abbreviations (e.g., `"n/a"`). Existing
line breaks and repeated spaces are replaced by single spaces, and
non-breaking spaces are kept. A word that is longer than `max_width` has
a line of its own. Widths are counted in characters, including any
markdown markup.

## Examples

``` r
str_wrap_equal("This function splits the string into lines with roughly equal width.")
#> [1] "This function splits the\nstring into lines with\nroughly equal width."
```
