# List the settings of apa7 and their values

Shows what each setting of
[`apa7_defaults()`](https://wjschne.github.io/apa7/reference/apa7_defaults.md)
is now, and which differ from apa7's defaults. It helps when a table
looks different on another computer or in another session.

## Usage

``` r
apa7_settings()
```

## Value

a tibble with a row for each setting: its name (an argument of
[`apa7_defaults()`](https://wjschne.github.io/apa7/reference/apa7_defaults.md)),
its `value` and `default` (as code), and whether it is `changed`. A
value that cannot be written as short code (e.g., a function) is
`"(custom)"`, and the default of such a setting is `"(apa7's own)"`.
`font_size`, `page_width`, and `table_width` are `changed` whenever they
are set, even to their defaults, because they then override the document
being rendered.

## See also

[`apa7_defaults()`](https://wjschne.github.io/apa7/reference/apa7_defaults.md)
for what each setting does, and
[`choose_options()`](https://wjschne.github.io/apa7/reference/choose_options.md)
to be asked about them

## Examples

``` r
old <- apa7_defaults(font_size = 11)
apa7_settings()
#> # A tibble: 19 × 4
#>    setting             value                 default               changed
#>    <chr>               <chr>                 <chr>                 <lgl>  
#>  1 accuracy            "0.01"                "0.01"                FALSE  
#>  2 font_family         "\"Times New Roman\"" "\"Times New Roman\"" FALSE  
#>  3 font_size           "11"                  "12"                  TRUE   
#>  4 line_spacing        "2"                   "2"                   FALSE  
#>  5 intercept_text      "\"Constant\""        "\"Constant\""        FALSE  
#>  6 column_formats      "(apa7's own)"        "(apa7's own)"        FALSE  
#>  7 number_formatter    "(apa7's own)"        "(apa7's own)"        FALSE  
#>  8 trim_leading_zero   "(apa7's own)"        "(apa7's own)"        FALSE  
#>  9 width_aware_padding "TRUE"                "TRUE"                FALSE  
#> 10 page_width          "6.5"                 "6.5"                 FALSE  
#> 11 landscape_width     "NA"                  "NA"                  FALSE  
#> 12 column_width        "NA"                  "NA"                  FALSE  
#> 13 table_width         "1"                   "1"                   FALSE  
#> 14 print               "\"auto\""            "\"auto\""            FALSE  
#> 15 citations           "\"auto\""            "\"auto\""            FALSE  
#> 16 labels              "character(0)"        "character(0)"        FALSE  
#> 17 label_attributes    "TRUE"                "TRUE"                FALSE  
#> 18 note_exclude        "NA"                  "NA"                  FALSE  
#> 19 ci                  "0.95"                "0.95"                FALSE  
do.call(apa7_defaults, old)
```
