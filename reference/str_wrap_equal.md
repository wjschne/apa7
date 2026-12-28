# Like `stringr::str_wrap`, but creates lines of roughly equal width

Wraps text into as few lines as `max_width` allows, and chooses the line
breaks that make the widths of those lines as equal as possible, so that
the last line is not left with a word or two.

## Usage

``` r
str_wrap_equal(x, max_width = 30L, sep = "\n", break_after = c("/", "–", "—"))
```

## Arguments

- x:

  character

- max_width:

  maximum number of characters per line

- sep:

  text inserted at each line break

- break_after:

  characters that lines can break after, besides spaces: by default,
  slashes, en dashes, and em dashes. The character stays at the end of
  the line. Add `"-"` to break after hyphens, or use `NULL` to break
  only at spaces.

## Value

character

## Details

Lines break at spaces, and after the characters in `break_after` when
they are between words: by default, slashes (e.g., `"reading/writing"`)
and dashes, but not hyphens. A word here has at least two letters, so
lines do not break in numbers (e.g., `"1/2"`), in abbreviations (e.g.,
`"n/a"`), or after the hyphen of `"p-value"`, nor do they in web
addresses and DOIs. Existing line breaks and repeated spaces are
replaced by single spaces, and non-breaking spaces are kept. A word that
is longer than `max_width` has a line of its own. Widths are counted in
characters, including any markdown markup.

## Examples

``` r
str_wrap_equal("This function splits the string into lines with roughly equal width.")
#> [1] "This function splits the\nstring into lines with\nroughly equal width."

# Names of variables
str_wrap_equal("parental_income_percentile_rank", max_width = 20, break_after = "_")
#> [1] "parental_income_\npercentile_rank"
```
