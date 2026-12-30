# Package index

## Create flextables

Convert objects to flextables

- [`apa_flextable()`](https://wjschne.github.io/apa7/reference/apa_flextable.md)
  : Convert data to flextable consistent with APA style
- [`apa_anova()`](https://wjschne.github.io/apa7/reference/apa_anova.md)
  : Format ANOVA tables in APA style
- [`apa_chisq()`](https://wjschne.github.io/apa7/reference/apa_chisq.md)
  : Contingency table with a test of independence
- [`apa_means()`](https://wjschne.github.io/apa7/reference/apa_means.md)
  [`apa_contrasts()`](https://wjschne.github.io/apa7/reference/apa_means.md)
  [`apa_slopes()`](https://wjschne.github.io/apa7/reference/apa_means.md)
  : Estimated marginal means, contrasts, and slopes tables
- [`apa_cor()`](https://wjschne.github.io/apa7/reference/apa_cor.md) :
  APA-formatted correlation table
- [`apa_descriptives()`](https://wjschne.github.io/apa7/reference/apa_descriptives.md)
  : Descriptive statistics table ("Table 1")
- [`apa_factor_cor()`](https://wjschne.github.io/apa7/reference/apa_factor_cor.md)
  : Factor correlation table
- [`apa_htest()`](https://wjschne.github.io/apa7/reference/apa_htest.md)
  : Format hypothesis tests in APA style
- [`apa_pairwise()`](https://wjschne.github.io/apa7/reference/apa_pairwise.md)
  : APA-style table of pairwise comparisons
- [`apa_loadings()`](https://wjschne.github.io/apa7/reference/apa_loadings.md)
  : Factor loadings table
- [`apa_n_factors()`](https://wjschne.github.io/apa7/reference/apa_n_factors.md)
  : Factor retention table
- [`apa_clusters()`](https://wjschne.github.io/apa7/reference/apa_clusters.md)
  : Cluster profile table
- [`apa_parameters()`](https://wjschne.github.io/apa7/reference/apa_parameters.md)
  : format model parameters in APA style
- [`apa_performance()`](https://wjschne.github.io/apa7/reference/apa_performance.md)
  : format model performance metrics in APA style
- [`apa_performance_comparison()`](https://wjschne.github.io/apa7/reference/apa_performance_comparison.md)
  : format model comparison metrics in APA style
- [`apa_publication_bias()`](https://wjschne.github.io/apa7/reference/apa_publication_bias.md)
  : Publication bias table for a meta-analysis
- [`apa_subgroups()`](https://wjschne.github.io/apa7/reference/apa_subgroups.md)
  : Subgroup analysis table for a meta-analysis
- [`apa_reliability()`](https://wjschne.github.io/apa7/reference/apa_reliability.md)
  : Reliability and item analysis table
- [`apa_agreement()`](https://wjschne.github.io/apa7/reference/apa_agreement.md)
  : Table of agreement between raters
- [`apa_collinearity()`](https://wjschne.github.io/apa7/reference/apa_collinearity.md)
  : Collinearity diagnostics table
- [`apa_balance()`](https://wjschne.github.io/apa7/reference/apa_balance.md)
  : APA-style table of covariate balance

## Report results in text

Write the statistics of a table in a sentence

- [`apa_text()`](https://wjschne.github.io/apa7/reference/apa_text.md) :
  Statistics for running text

## Style flextables

Alter the look of a flextable previously created

- [`apa_style()`](https://wjschne.github.io/apa7/reference/apa_style.md)
  :

  Style
  [`flextable::flextable`](https://davidgohel.github.io/flextable/reference/flextable.html)
  object according to APA style

- [`pretty_widths()`](https://wjschne.github.io/apa7/reference/pretty_widths.md)
  : Fit column widths to the contents and the table width

## Variable Formatters

Alter vector variables

- [`align_chr()`](https://wjschne.github.io/apa7/reference/align_chr.md)
  : Align text on center text (default is decimal)
- [`apa_p()`](https://wjschne.github.io/apa7/reference/apa_p.md) :
  p-value in APA format
- [`sci_md()`](https://wjschne.github.io/apa7/reference/sci_md.md) :
  Scientific notation for markdown
- [`hanging_indent()`](https://wjschne.github.io/apa7/reference/hanging_indent.md)
  : Return markdown text with hanging indent
- [`num_pad()`](https://wjschne.github.io/apa7/reference/num_pad.md) :
  Pads text on the left or right so that the width is the same for each
  element of the vector
- [`p2stars()`](https://wjschne.github.io/apa7/reference/p2stars.md) :
  Convert p-values to stars
- [`star_balance()`](https://wjschne.github.io/apa7/reference/star_balance.md)
  : Prefix text with figure spaces to balance star text
- [`tagger()`](https://wjschne.github.io/apa7/reference/tagger.md)
  [`bold_md()`](https://wjschne.github.io/apa7/reference/tagger.md)
  [`italic_md()`](https://wjschne.github.io/apa7/reference/tagger.md)
  [`superscript_md()`](https://wjschne.github.io/apa7/reference/tagger.md)
  [`subscript_md()`](https://wjschne.github.io/apa7/reference/tagger.md)
  [`header_md()`](https://wjschne.github.io/apa7/reference/tagger.md) :
  Surrounds text with tags unless empty

## Automatic formatting

Customize how column_headers and data are formatted by
apa_style`and`apa_flextable\`

- [`apa7_defaults()`](https://wjschne.github.io/apa7/reference/apa7_defaults.md)
  : Set defaults for apa7 package
- [`apa7_settings()`](https://wjschne.github.io/apa7/reference/apa7_settings.md)
  : List the settings of apa7 and their values
- [`choose_options()`](https://wjschne.github.io/apa7/reference/choose_options.md)
  : Choose apa7's settings one at a time
- [`column_format()`](https://wjschne.github.io/apa7/reference/column_format.md)
  : Column format class
- [`column_formats()`](https://wjschne.github.io/apa7/reference/column_formats.md)
  : Create a set of column formats

## Alter data.frame

Change data.frames

- [`apa_format_columns()`](https://wjschne.github.io/apa7/reference/apa_format_columns.md)
  : Format data columns

- [`column_spanner_label()`](https://wjschne.github.io/apa7/reference/column_spanner_label.md)
  : Prepend column spanner labels to data column labels

- [`pivot_wider_name_first()`](https://wjschne.github.io/apa7/reference/pivot_wider_name_first.md)
  :

  A wrapper for tidyr::pivot_wider that creates column names as
  `name_variable` instead of `variable_name`

### Create Special Columns

Adding specialized columns that are formatted differently by `apa_style`
and `apa_flextable`

- [`add_break_columns()`](https://wjschne.github.io/apa7/reference/add_break_columns.md)
  : Add break columns
- [`add_list_column()`](https://wjschne.github.io/apa7/reference/add_list_column.md)
  : Make a column into a list column
- [`add_star_column()`](https://wjschne.github.io/apa7/reference/add_star_column.md)
  : Adds stars next to a column based on p-values
- [`separate_star_column()`](https://wjschne.github.io/apa7/reference/separate_star_column.md)
  : Add columns that separate significance stars from numbers

## Quarto

Functions for creating apaquarto documents

- [`install_apaquarto()`](https://wjschne.github.io/apa7/reference/install_apaquarto.md)
  : Install the apaquarto extension
- [`check_apaquarto()`](https://wjschne.github.io/apa7/reference/check_apaquarto.md)
  : Check whether a project's apaquarto extension is current
- [`make_apaquarto()`](https://wjschne.github.io/apa7/reference/make_apaquarto.md)
  : Run shiny app to make a document in APA style via Quarto
- [`apa7_write_bib()`](https://wjschne.github.io/apa7/reference/apa7_write_bib.md)
  [`apa7_bib()`](https://wjschne.github.io/apa7/reference/apa7_write_bib.md)
  : Citations in table notes

## Misc

Other Functions

- [`apa_note()`](https://wjschne.github.io/apa7/reference/apa_note.md) :
  Write a table note

- [`apa_p_star_note()`](https://wjschne.github.io/apa7/reference/apa_p_star_note.md)
  : Make star notes for p-values

- [`apa_supported_models()`](https://wjschne.github.io/apa7/reference/apa_supported_models.md)
  : Model classes and other objects that apa7 makes tables for

- [`is_numeric_like()`](https://wjschne.github.io/apa7/reference/is_numeric_like.md)
  : Tests if a character vector contains numeric-like values

- [`str_wrap_equal()`](https://wjschne.github.io/apa7/reference/str_wrap_equal.md)
  :

  Like
  [`stringr::str_wrap`](https://stringr.tidyverse.org/reference/str_wrap.html),
  but creates lines of roughly equal width

- [`matrix_display()`](https://wjschne.github.io/apa7/reference/matrix_display.md)
  : Display latex matrices

- [`print(`*`<apa7_tbl>`*`)`](https://wjschne.github.io/apa7/reference/apa7_tbl.md)
  [`knit_print(`*`<apa7_tbl>`*`)`](https://wjschne.github.io/apa7/reference/apa7_tbl.md)
  :

  Tables ready for `apa_flextable`

- [`as_apa7_tbl()`](https://wjschne.github.io/apa7/reference/as_apa7_tbl.md)
  : Make an apa7 table from a data frame
