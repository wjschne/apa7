# Choose apa7's settings one at a time

Asks about the main settings of
[`apa7_defaults()`](https://wjschne.github.io/apa7/reference/apa7_defaults.md)
in the console: what each sets, its value now, and the choices. A sample
table shows the effect of each change. At the end, it gives the code
that sets what you chose, to put at the top of a script or document.

## Usage

``` r
choose_options(preview = TRUE)
```

## Arguments

- preview:

  if `TRUE` (default), a sample table is shown (in the Viewer of RStudio
  or Positron, or in a browser) at the start and after each change

## Value

the code, as a string, invisibly (`""` if every setting has its default)

## Details

For each setting, type the number of a choice, or a value where one is
asked for. Press Enter to keep the setting as it is, or type `d` for
apa7's default, or `q` to skip the rest. The settings are the font, font
size, line spacing, number of decimals, name of the intercept, page
width, table width, citations in notes, and parts left out of notes. The
others (e.g., variable labels and column formats) are set with
[`apa7_defaults()`](https://wjschne.github.io/apa7/reference/apa7_defaults.md).

No file is changed. The choices last for the rest of the session only if
you say so at the end.

## See also

[`apa7_defaults()`](https://wjschne.github.io/apa7/reference/apa7_defaults.md)
for all of the settings, and
[`apa7_settings()`](https://wjschne.github.io/apa7/reference/apa7_settings.md)
to list their values

## Examples

``` r
if (FALSE) { # interactive()
choose_options()
}
```
