# apa7 Conventions

The rules apa7 follows, so that new functions look and behave like the
existing ones. Each rule has an ID (e.g., ARG-4) that commits, NEWS
entries, and reviews can refer to.

This file says what to do. [`ARCHITECTURE.md`](ARCHITECTURE.md) says how
apa7 works: how a model becomes a table, the note record, citations,
labels, column formats and settings, output, and the places a new model
class touches. A rule here that depends on one of those facts links to it
rather than repeating it, so that each fact has one home.

**Keeping this document current**

* A change that sets or changes a convention updates this file in the same
  commit. A change to how apa7 works (a new shared helper, a new kind of
  note record, a new test key for lists of models, a moved file) updates
  `ARCHITECTURE.md` instead.
* Rules marked *Checked* are enforced by `tests/testthat/test-conventions.R`.
  Others rely on review. Prefer adding a check over adding prose.
* Before each CRAN release, review this file against the code (see
  `dev/priorities.md`).
* Known departures from a rule are listed under [Open
  inconsistencies](#open-inconsistencies) until they are fixed or accepted
  as exceptions.

## New-function checklist

For a new table function (or a new method of an existing one):

- [ ] Arguments follow [ARG](#arguments): first argument, shared names, defaults
- [ ] Returns an `apa7_tbl` with a note record ([RET](#return-values))
- [ ] Column names have entries in `column_formats()` where the column is new ([TAB-5](#tables))
- [ ] Note sentences cite methods through `inst/apa7.bib` ([NOTE](#table-notes-and-citations)), and the help page lists them under `@references` ([DOC-5](#documentation))
- [ ] Help page: description, Details for anything with several steps, examples that run ([DOC](#documentation))
- [ ] Listed in the `apa7_tbl` help page, in `note_functions()` (R/notes.R) if its tables have notes, and in `_pkgdown.yml`
- [ ] Lists of models: an entry in `model_kinds` (`R/model_kinds.R`), model 1's test, and the table in the Details of `apa_parameters()` ([TAB-7](#tables)); the other places a model class touches are in ARCHITECTURE.md's [table](ARCHITECTURE.md#adding-a-model-class)
- [ ] A new file is in ARCHITECTURE.md's [layer table](ARCHITECTURE.md#layers-of-the-package)
- [ ] Placed under a descriptive heading in its file ([CODE-4](#code))
- [ ] Tests, including note text and missing-package skips ([TEST](#tests)); for a model class, a `model_example()` for the shared checks (TEST-8)
- [ ] NEWS entry under the right heading ([NEWS](#news-and-versions))

---

## Arguments

**ARG-1: The first argument names what the function takes.**
`fit` for a fitted model, a list of models, or the output of an analysis
(e.g., `parameters::n_factors()`); `data` for a data frame of raw data;
`x` for a vector, a flextable, an `apa7_tbl`, or a matrix. Table functions
take `fit` or `data`, never `x`, even when they also accept other input
(e.g., `apa_n_factors()` runs `parameters::n_factors()` on a data frame).
*Why:* the name tells users what to pipe in. *Checked.*

**ARG-2: The same idea has the same name, and the same default, everywhere.**

| Idea | Name | Default |
|---|---|---|
| Columns that get significance stars | `starred` | `NA` (none) |
| Columns that are bolded when *p* ≤ .05 | `bolded` | `NA` (none) |
| *p*-value thresholds for stars, largest first | `alpha` | `c(.05, .01, .001)` |
| Confidence level | `ci` | `getOption("apa7.ci", .95)`, which `apa7_defaults(ci = )` sets (`.90` with `equivalence`) |
| Bounds of equivalence tests | `equivalence` | `NULL` (no test; never a default bound) |
| Units of those bounds | `equivalence_units` | `"raw"` (or `"sd"`) |
| Decimals shown by a table function | `digits` | `2` |
| Rounding of a formatter (e.g., `.01`) | `accuracy` | `NULL` (the setting in `apa7_defaults()`) |
| Column formats | `column_formats` | `NULL` (the setting in `apa7_defaults()`) |
| Table width | `table_width` | `NULL` (chunk option, then `apa7_defaults()`) |
| Grouping variable, or two where the table allows it, with the outer one (spanners or headings) first | `by` | `NULL` |
| Totals of groups: `TRUE` (the whole sample), `FALSE`, or `"all"` (also each group of both variables) | `total` | `TRUE` |
| Reformat code-like variable names for display (FMT-8) | `format_variable_names` | `TRUE` |
| Flag values past a cutoff | `flag` | `NULL` (no flag) |
| Labels of variables, named by the variables (FMT-9); after `...` in S3 generics and their methods, so that methods with extra arguments keep the generic's argument order (last in `apa_performance()`, whose generic has no `...`) | `labels` | `NULL` |
| Statistics of one result to report, by column format name | `statistics` | `NULL` (the usual ones for the kind of table) |
| Statistics of covariate balance to show (`apa_balance()`) | `statistics` | `"smd"` |
| Model fit statistics to show | `metrics` | per model class |
| Headings for groups of predictors, as a named list of the predictors | `predictor_headings` | `NULL` (no headings) |
| Columns of each variable's ratings, as a named list (like `scales` in `apa_reliability()`) | `ratings` | `NULL` (all columns) |
| Statistics that describe each variable, in columns of their own: names of functions, or a named list of functions | `summary_functions` | *M* and *SD* in `apa_cor()`, `NULL` (one cell) in `apa_descriptives()` |
| Reliabilities of the variables, named by the variables, and what they are (`"alpha"`, `"omega"`, or words for the note) | `reliability`, `reliability_coefficient` | `NULL` (none) |
| Variables of `data` that go in columns, with the others in rows | `columns` | `NULL` (`apa_cor()`; in `apa_collinearity()`, the statistics shown) |
| Show confidence intervals in a table that leaves them out by default | `show_ci` | `FALSE` |
| The model that each is compared with (`"previous"`, `"first"`, or names of models, named by the models to compare with them) | `compare_with` | `"previous"` |
| Kind of intraclass correlation, and whether it is of one rater or the mean | `icc`, `unit` | `"agreement"`, `"single"` |
| Coefficients of covariates, in models of a treatment's effect | `covariates` | `TRUE` |
| Superscript letters for means that differ | `letters` | `FALSE` |
| Significance level of those letters (not `alpha`, whose default is the three thresholds of stars) | `letters_alpha` | `.05` |
| Names of groups, clusters, or factors to show in the headings, in the order of the table or of the groups' levels | `group_names`, `cluster_names`, `factor_names` | `NULL` (the names in `fit`) |
| Order of a table's columns that have no order of their own (`apa_clusters()`) | `order_by` | `NULL` (the order in `fit`) |
| Adjustment of *p*-values for multiple comparisons | `p_adjust` | `"none"`, except `"hochberg"` in `apa_pairwise()` (see below) |

*Why:* 0.3.0 renamed `p_value`, `x`, `d`, and `variable_labels` because the
same idea had different names. *Checked* (banned names).

`p_adjust` defaults to `"none"` in `apa_cor()`, `apa_contrasts()`, and
`apa_means()` (whose letters show the tests of `apa_contrasts()`), where
the tests are not necessarily a family, but to `"hochberg"` in
`apa_pairwise()`, whose post hoc comparisons are a family by design, and
where Hochberg's method is WRS2's default for its robust comparisons
(decided 2026-12-21; kept for all of `apa_pairwise()`'s tests).

Different ideas keep different names, even when they sound alike:
`star_significant` and `bold_significant` in `apa_cor()` switch stars or bold
on for every correlation, while `starred` and `bolded` select the columns
that get them; `factor_names` in `apa_loadings()` names factors, not
variables.

Switches for heading rows are named `<thing>_headings`, for what the
headings introduce, and default to `TRUE`: `component_headings` (betareg,
`pscl`), `category_headings` (multinom), and `effect_headings` (mixed
models, `clmm`). With `FALSE`, rows that a heading introduced are labeled
instead (e.g., "Precision: ").
`predictor_headings` is the exception: it is a list, not a switch, because the
model does not say how to group its predictors (decided 2026-12-27). The
constant and predictors that are not in the list go first, and each part of a
model (e.g., fixed effects) has its own headings.

`component` has the name and values that it has in parameters (e.g.,
`"defined"` for lavaan models). It chooses rows, while switches such as
`variances` add them. One kind of row alone needs no heading (decided
2026-12-30).

When one model holds several fits, the argument for where they go is
named for what is laid out (`quantiles` for `rq`, `groups` for lavaan,
`outcomes` for `mlm`, lavaan path models, and lists of models in `apa_means()` and `apa_slopes()`, `contrasts` in `apa_contrasts()`). Its values are `c("columns", "rows")` or
`c("rows", "columns")`: `"columns"` puts each fit under a column spanner,
and `"rows"` puts each under a heading row. The default is `"columns"` when
the fits estimate the same parameters of the same outcome (quantiles,
groups), so readers compare them across a row, and `"rows"` when the fits
are of different outcomes, whose coefficients are on different scales
(`mlm`, lavaan). Side by side, means show only *M* and *SE*, and slopes the
slope, *SE*, and *p* (decided 2026-12-31). Lists of models follow the same pattern with `models`, whose default
is `"rows"`. Side by side, the coefficients have one row for all the models
(those of a model without random effects are under the "Fixed effects" of a
mixed model beside it, decided 2026-12-31),
and by default standardized coefficients and test statistics are left out for
room (decided 2026-12-25). (`performance_layout` is about where the fit
statistics of models in rows go. With `models = "columns"`, they are always in
rows.)

A list of lists of models (e.g., several models of each outcome) has a heading
or an outer spanner for each list, in `apa_parameters()` as in
`apa_performance_comparison()`. Models are compared only within their list
(decided 2026-12-27).

`stage = c("second", "first")` chooses which regressions of an
instrumental-variable model a table shows (`ivreg`, `fixest`). The
first-stage regressions are of different outcomes (the instrumented
predictors), so each goes under a heading row, as with `outcomes = "rows"`.

Bounds in `equivalence` are one number (*x* for &minus;*x* and *x*) or two.
They are named by outcome or predictor where rows can be in different units
(`apa_htest()`, `apa_parameters()`), and are the same for every row where they
cannot (`apa_contrasts()`). When the table shows ratios (e.g., *OR*), the
bounds are ratios (*x* for 1/*x* and *x*). *p*~equiv~ is never adjusted for
multiple comparisons, and the note says so when the other *p*-values are.

`effect_size` values in `apa_htest()` are the names of the effectsize
functions that compute them (`"cohens_d"`, `"cramers_v"`,
`"eta_squared"`), because most of its effect sizes have no shorter name in
apa7. `apa_anova()` uses `"eta"`, `"omega"`, and
`"epsilon"`, and `apa_htest()` accepts these short names for one-way
analyses of variance too.

`ci` is a formal argument wherever apa7 computes the intervals itself
(`rq`, `geeglm`, `gee`, `lm_robust`, `plm`, `svyolr`, `mira` and
`mipo`, lavaan, and the table functions). `se` chooses the kind of
standard errors where a model offers several (`rq`: `"nid"`, `"iid"`,
`"ker"`, `"boot"`; `gee`: `"robust"`, `"naive"`), and the tests of lists
of models use the same kind (as does `apa_performance_comparison(se = )`). So are `vcov` and `vcov_args` for
`plm`, whose standard errors apa7 computes from plm's covariance
functions; in lists of models, they reach the tests of the change through
`...`. Lists of models are tested with the `vcov` of their coefficients where
that is possible (`tests_use_vcov()`); otherwise, the note says that the test
does not use it (`tests_ignore_vcov()`). A formula (`vcov = ~cluster`) means
clusters in every method: `cluster_vcov()` turns it into `sandwich::vcovCL()`,
or gives an error for models that cannot use it. Also,
`apa_performance_comparison()` has `vcov` and `vcov_args` for the same tests. Methods whose
intervals come from the parameters package call apa7's own
`model_parameters()`, which adds the default level, and pass `ci` through
`...`, and the `ci` documentation says which models are which.

Exceptions to the defaults: `apa_parameters.mipo()` has
`exponentiate = FALSE`, not `NULL`, because a pooled object does not store
the link function of its analyses (with `mira` objects, `NULL` works as
elsewhere). `apa_anova()` of survey-weighted models has
`effect_size = NULL` and its own `anova_parameters`, because sums of squares
and effect sizes are not defined for design-based Wald tests, and
`type = NULL` means Type II. `apa_anova()` of mixed models also has
`effect_size = NULL`. `apa_anova()` of `afex::mixed()` models has its own
`anova_parameters`, which include both `"F"` and `"Chi2"`, because the
method set when fitting decides whether the tests are *F* or likelihood
ratio tests (in likelihood ratio tables, `"F"` stands for `"Chi2"`).

**ARG-3: `digits` versus `accuracy`.**
Table functions that round their own output take `digits` (a count of
decimals). Formatters and functions that pass a value to `signs::signs()`
take `accuracy` (a rounding unit). A function does not take both. A column's
own `accuracy` (in its `column_format()`) wins over that of the function.

**ARG-4: `NULL` means "use the setting", and `NA` means "none".**
An argument whose default comes from `apa7_defaults()` (fonts, sizes,
widths, column formats, accuracy) defaults to `NULL`. An argument that
selects columns defaults to `NA` when none is the default.
Exception: a logical on/off switch whose default depends on the model
defaults to `NULL`, meaning "decide from the model" (e.g., `exponentiate`
for logit and log links, `correlation_rows` for `geeglm`). Its
documentation says what `NULL` decides. Choices with more than two values
use `"auto"` instead (ARG-5).

**ARG-5: Choices are character vectors resolved with `match.arg()`.**
The first element is the default (e.g., `effect_size = c("eta", "omega",
"epsilon")`). When the choice may be made from the data, the choice is
`"auto"` (e.g., `test = "auto"` in `apa_descriptives()`). Logical arguments
are reserved for on/off switches; an argument that became a choice may keep
accepting `TRUE` and `FALSE` as shorthand for two of its values.

**ARG-6: Arguments after `...`.**
Arguments come after `...` only when `...` holds a tidyselect selection
(e.g., `add_star_column()`), a set of models (`apa_performance_comparison()`),
or arguments passed to another package (e.g., `apa_means()`), or when the
argument is deprecated (ARG-7). `labels` follows `...` in generics (ARG-2).

Where `...` goes to functions that ignore what they do not know, the table
function calls `check_unknown_arguments()`, which warns about names that
neither apa7 nor those functions have (decided 2026-12-28). Methods that other
packages have for their own models are not checked, because apa7 cannot know
what they use (`has_outside_method()`, decided 2026-12-30). A function that
passes `...` to another package adds that package's functions to
`passed_arguments()` (`R/unknown_arguments.R`). Arguments that name columns or
fit statistics are checked with `check_unknown_columns()`. Both warn once, for
the user's call, and are silent when apa7 calls its own functions. *Why a
warning:* the table is still right except for what was asked for, and scripts
that ran before still run.

**ARG-7: Renaming an argument.**
The old name moves after `...` (or to the end, if the function has no
`...`), keeps working for at least one release, and
warns with `warn_renamed_arg(old, new, fn)` (shown regularly, not every
call). The rename is listed in NEWS under "Changes that can affect existing
tables", and tested. *Checked.*

**ARG-8: Argument names are snake_case.**
Exceptions: `.before` and `.data` (tidyverse conventions),
`launch.browser` (passed to shiny), and `NA_value` (as R spells `NA`). *Checked.*

**ARG-9: Column arguments take tidyselect selections.**
Unquoted names, quoted names, and helpers all work, and named character
vectors are accepted with their names ignored.

## Return values

**RET-1: Table functions return an `apa7_tbl`.**
An `apa7_tbl` is a tibble that prints as a tibble in the console and is
rendered by `apa_flextable()` in knitr and Quarto. Functions that are not
table functions and return information (e.g., `apa_supported_models()`)
return a plain tibble. A table that needs a
layout of its own records it in an attribute that `apa_flextable()` applies
(e.g., `apa7_cor_layout` for `apa_cor()`), so that the table still renders
when it is displayed automatically. *Checked.*

**RET-2: The note record travels with the table.**
Each table function stores what its note needs in the `"apa_note"`
attribute (a list with a `table` element naming the kind of table).
`apa_note()` turns the record into sentences, and `apa_flextable(note =
TRUE)` places them. Table functions do not write note text themselves.
The exception is a table of another package, which gives its sentences and
their kinds (NOTE-8) to `as_apa7_tbl()` (a `"custom"` record, decided
2026-12-30).

**RET-3: Text in sentences comes from the table's stored values.**
`apa_text()` reads the `"apa7_text"` attribute, which holds each result's
values as formatted by the table's column formats (`text_record()` in
`R/text.R`). A table function supports `apa_text()` by passing `text`, with
the `kind` of table, to `format_apa_parameters()`; if it adds rows or an
effect size afterward, it updates the record (`n_rows`,
`text_effect_size()`). Tables made in other ways build the record
themselves (`fit_text()`, `comparison_text()`, `correlation_text()`).
Tables with rows that are not results (GEE working correlations) make the
record from the results alone (`fixed_effects_text()`). Random effects have a
record of their own (`random`, from `random_effects_text()`), named by cluster
and term, so that a term alone is always the fixed effect; and
tables in parts (outcomes, quantiles) name each part (`parts_text()`,
`fit_rows_text()`). Tables whose cells are formatted one by one use
`fit_values_text()`, which also sets the default statistics. Tables without
tests (Bayesian models) name their usual statistics in `default` and call
their intervals `interval = "CrI"`. Classes
whose fit and tests were checked are listed in `has_fit_text()`, and tests are
reported only for lists of models of one kind (`are_comparable()`). The tests
of a list are those of its test rows (`list_tests_text()`), which may use other
standard errors than `apa_performance_comparison()`. Tables that combine others (lists of models, several kinds of tests) keep
each part's record (`text_parts()`), and `row` names the part first.
Without a record, `apa_text()` gives an error, so a
table is not supported until its text has been checked with a test. Values
are never computed a second time. A statistic that text needs but the table
does not show (e.g., the overall *F* test of `apa_performance()`) is computed
when the table is made, by the function that other tables use for it.
When a coefficient table shows ratios (`Exp_Coefficient`), the default text
gives the ratio and its interval, except for the constant.
*Why:* the text and the table must agree.

## Tables

**TAB-1: Underscores make header levels.**
`Model 1_b` becomes the column spanner "Model 1" over the deckered head
"b". Column names should not contain underscores for any other reason
once a table reaches `apa_flextable()`.

**TAB-2: Helper columns are marked by name.**
Names starting with `apa7breakcolumn` are break columns; names ending in
`apa7starcolumn` and `apa7listcolumn` are star and list columns.
`apa_style()` and `pretty_widths()` find them by these patterns.

**TAB-11: A crowded table keeps its numbers on one line.**
When the contents do not fit the table width, `pretty_widths()` takes width
from words first, then from confidence intervals (which break after the
comma), and from numbers only when nothing else is left (`shrink_widths()`).
Columns also have room for the longest word of the spanner over them
(`needed_widths()`). If even the longest words do not fit, the padding
between columns shrinks to 1 point, and then a warning says that the table
is too wide (`tighten_padding()`). Words are then split before numbers.
A table is never wider than `table_width`, padding included. *Why:* Word
breaks a number in the middle when its column is too narrow. In HTML, a
style keeps columns of numbers on one line (`nowrap_numbers()`), and wide
tables scroll. *Checked in
part* (`test-crowded-tables.R`).

**TAB-12: A table that fits on a page is not split, its note stays with its
last rows, and a heading is not the last row on a page.**
In Word, `apa_style()` marks its rows to stay with the next
(`keep_rows_together()`), and the last row stays with the note, which is not divided between pages.
A taller table keeps the header with
the first rows, each heading with the row below it, and the last two rows
together. PDF and Typst tables do the same when they are printed
(`keep_latex_headings()`, `keep_latex_table_whole()`, `keep_typst_headings()`,
`keep_typst_table_whole()`), except that apaquarto decides where a PDF table
starts. *Checked in part*
(`test-document-output.R`).

**TAB-3: The first column holds row labels.**
It is left-aligned, and the columns of numbers are centered. (A table of one
row that starts with a number, such as the fit of one model, has no labels, so
its first column is centered.) `Variable` and
`Predictor` are the preferred names. Levels of labels are indented with em
spaces in the tibble, which `apa_flextable()` turns into padding, and a row
with nothing but a label is a heading that goes across the table
(`arrange_row_labels()`). In tables that users make, columns of long text
(more than 25 characters in some cell) are left-aligned.

**TAB-4: Structure is passed in attributes.**
`"no_format_columns"` (columns that `apa_format_columns()` leaves alone)
and `"rule_above"` (rows that get a rule above them).

**TAB-5: Every standard statistic has a column format.**
A new statistic column gets an entry in `column_formats()` with a markdown
header, a LaTeX header, a formatter, and, if the header is an
abbreviation, an `abbreviation` that `apa_note()` defines. Symbols (*OR*,
*&eta;*^2^~H~) are abbreviations; statistics named for a person (Cohen's *g*,
Cramér's *V*, Kendall's *W*) are not, so they have no `abbreviation`.

**TAB-6: Model-specific design** (decided when the methods were built):

* *lavaan*: path labels use arrows ("Visual → x1", "Speed ←
  Visual", "Visual ↔ Textual"), not lavaan operators. Parameter
  tables show standardized estimates by default (*&beta;*, *SE*, *p*), with
  unstandardized *B* on request. Fit is reported with `apa_performance()`,
  parameters with `apa_parameters()` and component headings, CFA loadings
  with `apa_loadings()`, and nested comparisons with
  `apa_performance_comparison()`. With several groups, `apa_loadings()` puts
  the groups side by side (&lambda; and *SE*) and the indicators under a
  heading for each factor, in the order of the model syntax, so that groups
  are compared across a row (decided 2026-12-28).
* *Correlations*: the lower triangle, with *M* and *SD* before it. A list of
  two samples (or kinds of correlations) puts the first below the diagonal
  and the second above it, and the note says which is which. With `by`,
  correlations within groups go below, and those between groups above. With
  `columns`, one set of variables is in rows and the other in columns, whose
  summaries are in rows at the bottom, and the note gives *N*.
* *Mixed models*: "Fixed effects" and "Random effects" heading rows, random
  effects as *SD*s and correlations by default, one subheading per cluster.

**TAB-7: Lists of models in rows show fit, the test of the change, and an
information criterion.** For `apa_parameters()` lists in the rows layout
(the default), each kind of model has default statistics in
its entry in `model_kinds` (`R/model_kinds.R`), listed in the Details of
`apa_parameters()`:

* *Fit*: the model's fit, and its change where it is a proportion of
  variance (*R*^2^ and &Delta;*R*^2^ for linear models, Gaussian GLMs, robust
  regressions, and GAMs; a pseudo-*R*^2^ alone otherwise, because changes in
  pseudo-*R*^2^ are not what the test examines; the residual *SD* for
  instrumental-variable models, which have no valid *R*^2^, *R*^2^ with
  the within *R*^2^ for linear `fixest` models, and pooled *R*^2^ with its
  change for `mira` models of `lm` analyses (the averages of the marginal
  and conditional *R*^2^ for those of mixed models), and the proportion of
  *&tau;*^2^ explained, alone, for `rma` models). Survey-weighted GLMs follow
  the same rule: *R*^2^ and &Delta;*R*^2^ for Gaussian models, Nagelkerke's
  pseudo-*R*^2^ alone otherwise. Bayesian models show the Bayesian *R*^2^.
  Lists of mixed and other models show the *R*^2^ of the others, and the
  marginal and conditional *R*^2^ of the mixed models (`only_some_mixed()`).
* *Test*: the test of the change from the previous model, one row per model,
  with its degrees of freedom in the label ("*F*(1, 29)", "*&chi;*^2^(2)").
  With `vcov`, Wald tests from the covariance matrix of the coefficients for
  `lm` and `glm` (`model_wald()`), `ivreg`, `fixest`, `plm`, and ordinal,
  `survreg`, `gls`, zero-inflated, and hurdle models (`named_wald()`). Otherwise,
  *F* for models with an estimated dispersion, likelihood ratio *&chi;*^2^ for
  likelihood-based models, robust Wald *&chi;*^2^ for `lmrob`, Wald *&chi;*^2^
  for WeightIt's models (`anova()`, with no test when the weights differ, as
  the note says), penalized likelihood ratio *&chi;*^2^ for `logistf`
  (`logistf_lr_tests()`, with the penalty of the larger model, and with no
  test when the cases, weights, or penalties differ, as the note says), robust
  Wald *F* of the added fixed effects for `rlmer` (`rlmer_wald_tests()`, with
  Satterthwaite *df*, or *&chi;*^2^ for every model if any has none, and with
  no test when the cases, random effects, or robustness settings differ, as
  the note says), Wald
  *F* of the added coefficients for instrumental-variable, `fixest`, and
  `lm_robust` models (with the number of clusters minus 1 as the
  denominator *df* when standard errors are clustered) and
  (from `quantreg::anova.rq()`, with the table's `se`) for `rq` models, the
  approximate *F* of Pillai's trace (from `anova.mlm()`) for `mlm` models,
  Wald *&chi;*^2^ of the added terms for `geeglm` and `gee` (from the
  larger model's robust covariance matrix for `gee`, and against its
  null model, the Wald test of all the slopes), design-based Wald *F* of
  the added terms for survey-weighted models (`svyglm`, `svyolr`,
  `svycoxph`), Wald *F* of the added coefficients for `plm` (from the
  covariance matrix of `vcov`, with the number of clusters minus 1 as the
  denominator *df* when standard errors are clustered), the pooled Wald *F* (`mice::D1()`; for one
  coefficient, the square of its pooled *t* test, with its *df*) for `mira` models
  (for mixed models, `mixed_pooled_wald()`, with no test when the random
  effects differ, as the note says),
  likelihood ratio *&chi;*^2^ from models refit by ML for `gls` and for mixed
  models fit by REML (as each package's `anova()` does) and for
  meta-analyses (`rma`, `rma.mv`) with different moderators, the *F* of
  `anova(test = "F")` for GLMs with an estimated dispersion, likelihood
  ratio *&chi;*^2^ of the integrated partial likelihoods for `coxme` (whose
  `logLik()` is the penalized likelihood), and none
  where nested tests are not valid (GAMs, `rlm`) or not used (Bayesian
  models, compared by ELPD and LOOIC instead). The stars go on this row,
  not on &Delta;*R*^2^, and there is no *p* row.
* *Side by side* (`models = "columns"`): the same statistics in rows below
  the coefficients. If the degrees of freedom of the tests differ, they have a
  *df* row of their own, because the models share the label.
* *First model*: tested against a model with only a constant (and the random
  effects of mixed models), from what the model stores where it can (the
  overall *F* of `lm`, the deviances of `glm`, the tests stored by `coxph`
  and `survreg`, the design-based Wald test of all the terms of `svyglm`,
  `svyolr`, and `svycoxph`, the pooled test of all the terms of `mira`,
  the Wald test stored by `ivreg`, the robust *F* stored by `lm_robust`,
  the Wald test of all the coefficients except constants for WeightIt's
  models, the penalized likelihoods stored by `logistf`, the robust Wald test
  of all the slopes of `rlmer`, the Wald test of all
  the slopes of `plm` (whose null model, for within
  models, has only the fixed effects),
  and fixest's Wald test of all the
  coefficients, whose null model has only the fixed effects, as the note
  says; `lm_robust` models with absorbed fixed effects are tested against a
  refit with only the fixed effects, which the note also says);
  otherwise by refitting that model to the same cases. A first
  model that already has only a constant has no test row. Cox models
  (including `clogit` and `coxph.penal`) have no constant, so the note says
  their first model is tested against a model with no predictors.
* *Also*: *AIC* where there is no change statistic, or no test. *AIC* and
  *BIC* are those of base R (`AIC()`, `BIC()`) for the models that the test
  compares: the ML refits when models are refit, as the note says
  (`refit_sentence()`), and with the number of events as
  the sample size for Cox models.
* *Models of different kinds* have no changes in fit and no tests, in either
  layout and in `apa_performance_comparison()`, and the note says so.
  The `family` of an entry in `model_kinds` says which models of that kind
  can be compared (all of them, without one). Models with different links or distributions are of
  different kinds, except where one is a limit of the other (Poisson and
  negative binomial; exponential and Weibull).
* *Models of different outcomes, samples, or cases* also have no changes in
  fit and no tests, and the note says which of these it is (`different_data()`,
  through `why_not_comparable()`; for lavaan models of different samples or
  observed variables, `lavaan_different_data()`). Models are of different samples if they
  have the same predictors and other cases, or if none has all the cases of
  another. Otherwise (e.g., a predictor of the larger model has missing
  values) they have different cases, and a warning says how to compare them
  (`warn_different_cases()`). Meta-analyses have their own warning
  (`meta_comparison_fits()`). Functions in `comparison_tables.R` do not compute tests when
  `opts$compare` is `FALSE`.
* *Missing tests* are never silent (decided 2026-12-25). A test that gives an
  error is left out with a warning that shows the error (`run_test()`). A model
  that does not simply add predictors to the one before it (e.g., models that
  are not nested) has no test, and the note says why (`not_nested_sentence()`).
  It is never an error, and it does not remove the tests of the other models.
  All classes use `compare_nesting()` (`R/nesting.R`) to decide what is nested:
  the predictors of one model can produce those of the other. A class can add
  conditions (e.g., the same weights), but not its own rule for nesting.
* Each kind of test has an entry in `change_test_kinds` (`R/list_rows.R`):
  its statistic, its wording in the note, and the function that computes it.
* The note defines the test (`test_row_definition()`) and explains the stars.
  `apa_performance_comparison()` tables define their test the same way, in
  their own note record, without the test of the first model (which they do
  not test).
* The columns layout keeps the defaults of apa7 0.2.0 (*R*^2^ and
  &Delta;*R*^2^), except for mixed models (which add the conditional
  *R*^2^ and its change) and models without a valid *R*^2^ or nested tests,
  which get their own fit statistics: GAMs, `rq`, `rlm`, `geeglm`, `gee`, `ivreg`,
  `fixest`, `plm`, `mlm` (Pillai's *V*), `svycoxph` (concordance), `gls`,
  `zeroinfl`, and `hurdle` (*AIC*), and Bayesian models (*R*^2^, ELPD, and
  LOOIC).

A new model class gets an entry in `model_kinds`, before any class it
inherits from (a list is of the first kind that fits every model), with
its `null_test` if the model stores one, its `vcov_tests` if its standard
errors use `vcov`, a check that `refit_null_model()`
can refit it (or its own `null_model`), a row in the table in the Details of `apa_parameters()`, and a
test of its default rows. It also gets an example for the shared checks
(TEST-8). *Checked* (a test covers the default rows of each
kind of model).

**TAB-8: Tables of different kinds of results share columns, one row per
result.** When results that report different statistics go in one table
(e.g., `apa_htest()` with a list of formulas or of `htest` objects of
different kinds), each result gets a row, in the order given, and every
row has the same columns: what was tested, the kind of result (naming its
statistic), the statistic, its *df*, *p*, the effect size named in its own
column, its value, and its interval. Values are formatted row by row (e.g.,
no leading zero for bounded effect sizes, FMT-3) and then lined up on the
decimal point. Columns whose meaning would change from row to row (e.g.,
descriptive statistics) are left out. The numbers come from the code that
makes the table of one kind (`htest_raw()`), never from a second
computation, and the note combines each kind's sentences, without repeats.

**TAB-9: A table method is registered with the classes it was checked for.**
`checked_model_classes` (`R/unsupported.R`) lists, for each generic
(`apa_parameters()`, `apa_performance()`, `apa_anova()`) and each method
that holds code, the first classes of the models the method is known to
make the right table for (aliases share their method's entry). Each method
calls `check_model_class(fit, generic, method)` first (after
`local_call_labels()`), which warns once per session when a model of
another class inherits the method. Methods that share another method's
body call the shared helper (e.g., `performance_table()`), not the other
method, so that only the method R dispatched to checks the class. Objects
that no method handles reach the default method, which stops with a clear
error and, when the easystats packages support the model, a basic
fallback. Classes known to get a wrong table stop with their own error
(`unsupported_reasons`). A new method, or a new class for a method, is
added to the registry with a test; a test checks that every registered S3
method has an entry. `apa_supported_models()` is built from the registry,
with `model_class_limits` (registered classes that stop with an error
pointing to another function, or that are supported only in part) and
`other_supported_inputs` (objects that are not models, such as `htest`), both
in `R/supported_models.R`. A table function that takes a new kind of object
adds it to `other_supported_inputs`.
*Why:* a model that silently gets another model's table can be reported
with wrong labels or tests.

**TAB-10: Several studies are a named list of data frames.** Functions that
make a table from data take the list in `data`, so no new argument is needed,
and `split(d, d$study)` makes it from one data frame. A study without a name is
named by its position. Each study is a heading over its results, or a row
headed "Study" if it has only one result. The results are computed study by
study by the code that makes the table of one study, and formatted together.
The note gives each study's sample size. What a study does not have is left out
of it with a message, not with blank cells. In `apa_cor()`, two samples share
one matrix, one in each triangle; more than two each have a matrix under a
heading with the sample size, and all must have the same variables. *Checked in
part* (`test-htest-studies.R`, `test-cor-samples.R`).

## Formatting values

**FMT-1: Numbers are decimal-aligned.**
Formatters use `align_chr()`, which pads with figure spaces (or, by
default, to equal rendered width in the table's font).

**FMT-2: Negative numbers use a true minus sign** (U+2212), from
`signs::signs()`.

**FMT-3: No leading zero for statistics that cannot exceed 1** (*p*,
correlations, standardized coefficients, proportions of variance), following
APA 7 section 6.36. Their formats use `the$trim_leading_zero`.

**FMT-4: *p*-values** are formatted by `apa_p()`: three decimals at most,
no leading zero, and "<.001" below .001.
They are rounded once from the unrounded value, with halves up, so that
every platform shows the same digits.

**FMT-5: A result is significant when *p* ≤ α.** Stars mark *p* ≤ each
value of `alpha`, as superscripts, and bold marks *p* ≤ .05. Every note
that states a threshold says ≤ (e.g., the star note from
`apa_p_star_note()` and the Johnson–Neyman sentence).
*Why:* *p* = .05 is significant at α = .05, and a note must describe
exactly what the table marks.

**FMT-6: Whole numbers get no decimals** (e.g., degrees of freedom and
sample sizes), unless the column's format says otherwise.

**FMT-6a: Ratios use scientific notation only when they must** (decided
2026-12-30). `ratio_md()` writes exponentiated coefficients and their
intervals in scientific notation only if they are 1,000 or more or would
round to 0.00. Bayes factors, which are often extreme, use it from 100 up
and 0.0095 down (`sci_md()`). *Why:* readers expect "[0.34, 292.40]".

**FMT-7: Headers are markdown.** Statistical symbols are italic (`*p*`,
`*SE*`), Greek letters use HTML entities (`*&beta;*`), and superscripts and
subscripts use `^` and `~`.

**FMT-8: Code-like variable names are put in sentence case; display names
are kept.** The `Variable` formatter turns snake_case, dot.case, camelCase,
and PascalCase names into words, with only the first word capitalized and
words in capitals kept (e.g., `reading_comp` becomes "Reading comp", and
`SAT_V` becomes "SAT V"). Names that are already written for display (e.g.,
"Reading comprehension" or "Weight (1000 lbs)") keep their case, apart
from a capital first letter. Letters and digits stay together (`x1` becomes
"X1"). Every table function that shows variable names has
`format_variable_names = TRUE` (ARG-2) and formats them this way.
Exception: tables of models (`apa_parameters()`, `apa_anova()`,
`apa_performance()`, `apa_performance_comparison()`, `apa_subgroups()`, and
`apa_factor_cor()`) always format names and do not have the argument, because
`labels` can set any name (FMT-9; decided 2026-12-28).
*Why:* stub entries in APA tables are in sentence case, and title-casing
names the user wrote for display changed them ("1000 Lbs").

**FMT-9: A variable's label replaces its name, as written.** Labels come
from the `labels` argument of a table function, merged over the default
labels set with `apa7_defaults(labels = )` (the `labels` property of
`column_formats()`): the call's labels win for the variables they name.
Variables that neither names are labeled by their `"label"` attribute
(e.g., from haven), unless `apa7_defaults(label_attributes = FALSE)`; data
tables pass their data to `resolve_labels(data = )`, and model tables pass
the model to `local_call_labels(fit = )`.
A label is never reformatted. Variables without a label are formatted by
FMT-8 (or shown as they are with `format_variable_names = FALSE`). In model
terms, each variable name is replaced by its label, and factor levels are
not (e.g., `ses [High]` with `c(ses = "Socioeconomic status")` gives
"Socioeconomic status–High"). Transformed predictors (`log()`, `log1p()`,
`log2()`, `log10()`, `sqrt()`, and `exp()`) are the variable with the
transform in parentheses: `log(hp)` with `c(hp = "Horsepower")` gives
"Horsepower (log)", and a label named for the whole term
(`c("log(hp)" = "Log horsepower")`) replaces it. Notes name variables by the same display
names. Data tables use `resolve_labels()` and `display_names()`. Model
tables call `local_call_labels(labels, column_formats)` first, which puts
the call's labels in effect until the function returns;
`variable_name_formatter()` reads the labels in effect
(`active_labels()`), so every helper and note that formats names uses
them. A label is for a whole name or a variable in a computed term, never for
a word in another name (`Age` in `Age at entry`). In tables of tests, terms
that only change a variable's type or levels (`factor(g)`, `relevel(g, "b")`)
keep its name and label, and calls other than these transforms are shown as
written, with labels for their variables (`cut(age, 3)`; decided 2026-12-31).
Never look up labels by hand. Format names for notes when the table
is made and store the formatted names in the note record (RET-2), which
`apa_note()` turns into sentences: by the time `apa_note()` runs, the
call's labels are no longer in effect. A table that combines other tables
(e.g., the stacked `apa_htest()` table) stores their records.
*Why:* a label set once should appear in every table and note.

**FMT-10: A statistic that is fixed by construction is left blank.** For
example, the constant's standardized coefficient (*&beta;*) is 0 by
definition (its column of the model matrix has an *SD* of 0), so its cell is
empty (`NA`) in every table that shows *&beta;*, rather than ".00".
*Why:* a value in a cell reads as an estimate.

## Table notes and citations

**NOTE-1: Notes are written from the record, in full sentences.** Each
kind of table has a `*_note_sentences()` function in `R/notes.R`.

A note describes what the table shows, not what was asked for: where a
model may ignore `vcov`, the sentence comes from `used_vcov_sentence()`, and
it replaces the one about the model's own standard errors, if there is one.

**NOTE-1a: Users' own sentences go at the end of the general notes**
(decided 2026-12-30), before the abbreviations and the probability notes,
which APA style puts last. They come from `add` in `apa_note()` and
`add_note` in `apa_flextable()`, are never left out by `exclude`, and are
placed by `insert_sentences()`. Text in `note` replaces the whole note.

**NOTE-2: Methods are cited with `cite(key)`**, where `key` is an entry in
`inst/apa7.bib`. Citations become Pandoc citations or text depending on the
document (see `apa7_bib()`).

**NOTE-2a: `inst/apa7.bib` is exported from the apa7 Zotero collection, and
`vignettes/articles/apa_more.bib` is an exact copy of it** for renders in
which `../../inst/apa7.bib` cannot be found. After each export, copy it over
`apa_more.bib`. References cited only in the articles go in
`vignettes/articles/refs.bib`. *Checked* (the copy matches; every key cited
in the code is in `apa7.bib`).

**NOTE-3: Abbreviations are defined from the column formats** (TAB-5), not
written into each note.

**NOTE-4: Notes are single-spaced**, even in double-spaced tables.

**NOTE-5: Link names are written out with `link_name()`** (e.g.,
"complementary log-log" for `cloglog`, "square root" for `sqrt`) in every
note that names a link or scale, rather than printed as R gives them or
listed again in each method. *Why:* betareg, GEE, ordinal, zero-inflated,
and marginal-means notes each had their own list, or none.

**NOTE-6: A model note gives *N* in a sentence of its own, written with
`n_sentence()`**, after the sentences that name the method: "*N* = 66.",
"*N* = 432, with 114 events.", "*N* = 2,148 observations in 537 clusters
(4 per cluster).", or "*N* = 301 (Pasteur: *n* = 156; Grant-White: *n* =
145)." Correlations whose *N* differs give the range: "*n* = 687–700 for
each correlation." Factor analyses of a correlation matrix have no *N*
unless the fit object keeps it. Mixed models give their clusters: "*N* = 180 observations
(Subject: 18 clusters)." Methods without model sentences get it from
`model_n_sentence()`. A sentence of its own is shared by lists of models with the same
*N*, rather than repeating the method sentence. When *N* differs, one
sentence names each model's, through `merge_n_sentences()`: "*N* = 2,963
(Gender: Male) and 2,803 (Gender: Female)." or "*N* = 32 (Models 1 and 2)
and 27 (Model 3)." *Why:* notes gave *N* in parentheses, joined to other
sentences, or not at all; lists whose *N* differed gave no *N* or one
sentence per model. Repeated-measures ANOVAs give their observations and
subjects as mixed models do ("*N* = 48 observations (Id: 16
clusters)."). Exception: ANOVA tables passed to `apa_anova()` directly
(from `anova()` or `car::Anova()`) have no data, so their notes give no
*N*, and neither do those of emmeans output, which does not include the
model. Notes that say how many observations marginaleffects estimates were
averaged over do not repeat it as *N*, except for mixed models, whose *N*
sentence gives the clusters.

**NOTE-7: Comparison signs in notes have non-breaking spaces on both
sides.** `apa_note()` passes its sentences through `nbsp_comparisons()`
last, which turns " = ", " < ", " > ", " ≤ ", " ≥ ", " ≠ ", and " ≈ " into
the sign between U+00A0 characters, for statistics ("*N* = 32") and
definitions ("*SD* = standard deviation") alike. Use the character
(`"\u00A0"` in code), not `&nbsp;`, which shows literally where the note is
not read as Markdown. Sentence writers keep ordinary spaces, and so do
headers and row labels in tibbles (e.g., "Total (*N* = 32)"). When the
flextable is made, `glue_cells()` does the same to the text of its cells,
and joins a last word of one or two characters in body cells ("Model 1").
Tests of note text expect ` `. *Why:* a statistic split across lines
("*N* =" at the end of one, "32" at the start of the next) is hard to
read, and star notes already kept "*p* ≤ .05" together.

**NOTE-8: Every note sentence is of one kind, which `apa_note(exclude = )`
can leave out:** `"n"`, `"abbreviations"`, `"probability"`, or `"methods"`.
Notes are complete by default. `note_kinds()` takes a sentence that starts
with "*N* = " or "*k* = " and a number (NOTE-6) as `"n"`, and an unmarked
one as `"methods"`. Definitions and the meaning of stars and significance
bold come from `abbreviation_sentence()` and `probability_note_sentences()`,
which mark them; mark one written by hand with `mark_note_kind()`. Bold
that does not mean significance (e.g., the largest loadings) is
`"methods"`. So do not put *N*, a definition, or a star note in a sentence
that also says something else. `"citations"` leaves out citations within
sentences: put a parenthetical `cite()` after a space, and give the words
that lead to a narrative one as `before` (e.g., `cite(key, narrative =
TRUE, before = " of ")`), so that the sentence is still right without it.

**NOTE-9: Note records have checked fields** (decided 2026-12-25). Make a
record with `note_record()`, and add a new field to `note_fields`
(`R/note_records.R`) together with the sentence that reads it. *Why:* a
field with another name would leave its sentence out without a word.
*Checked.*

**NOTE-10: Notes of lists say which model a sentence is about when it is
not true of all** (decided 2026-12-28 for Bayesian and pooled models): the
models' names and a colon come first (e.g., "Model 2: Each imputed data
set was analyzed with ..."). A sentence that is true of every model has no
names. `label_method_sentences()` adds them to the sentences whose
beginnings it lists, so add new method sentences of these models there.
Priors and *N* (NOTE-6) name the models within the sentence.

## Documentation

**DOC-1: Every argument is documented** with its accepted values, units
(points for sizes, inches for page widths), and default. *Checked.*

**DOC-2: The description says what the function does in a sentence or
two.** Behavior with several steps goes in a Details section as a numbered
list of steps in the order the code runs them (see `apa_flextable()` and
`apa_style()`).

**DOC-3: Examples run without `library()` calls**, use `pkg::fun()` for
other packages, and are guarded with `requireNamespace()` for Suggests.
They use realistic labels, not placeholders. *Checked* (every exported
function has examples).

**DOC-4: Non-ASCII characters are written as `\u` escapes in R code**
(R CMD check warns otherwise). Roxygen comments may contain UTF-8, except
Greek letters and math symbols, also as entities (`&chi;`): LaTeX cannot
print them, so the PDF manual fails on CRAN. Write `\eqn{\chi^2}{chi-squared}`.
*Checked.*

**DOC-5: A function whose notes cite a method lists that reference under
`@references`**, in APA style with a DOI where one exists. *Checked.*

**DOC-6: Articles and help pages agree.** When an article describes a
function's behavior step by step (e.g., *Building Tables by Hand*), the
help page's Details follow the same steps.

The guide for AI assistants (`vignettes/articles/ai-guide.qmd`) lists the main
functions, their defaults, and mistakes that give no error, so update it when
one of these changes (decided 2026-12-28).

**DOC-7: Every article is listed in the `articles:` section of
`_pkgdown.yml`**, which sets the groups and order on the website: from
describing data to more specialized models, with the most widely used
articles first in each group. *Checked* (by pkgdown, which stops if an
article is missing).

## Tests

**TEST-1: Each argument and each note sentence has a test.**

**TEST-2: Suggested packages are skipped when missing**
(`skip_if_not_installed()`).

**TEST-3: Font-dependent assertions are skipped when the font is missing**
(`skip_if_not(apa7:::font_available("Times New Roman"))`, or an `if` around
the single assertion). Linux CI runners do not have Times New Roman.

**TEST-4: Check cadence.** Targeted tests after each change (the test files
it affects, `devtools::document()` and `run_examples()` for help pages,
`quarto render` for articles), then the full `devtools::test()` before a
commit that finishes a feature. After a push, GitHub Actions runs
`R CMD check` with the CRAN versions of the dependencies on Linux, Windows,
and macOS (`R-CMD-check.yaml`); a failure there is fixed next, except
on R-devel, whose job may fail without failing the run when a dependency
won't install there (check whether apa7 itself was reached). A suggested
package that won't build on R-devel is skipped there with `skip-packages`
in the matrix (rstanarm, since 2026-12-21), so the job still checks apa7. The full
local `R CMD check --as-cran`, win-builder, and R-hub run before a CRAN
submission. `easystats-dev.yaml` checks the development versions of the
easystats packages weekly; its failures warn of changes to come, not of
broken code now. A change meant to leave tables alone (a refactor) is also
checked with `dev/snapshots.R`: record a run before the change and one after,
and compare them (see ARCHITECTURE.md, Testing); every difference is fixed or
explained in the commit message, and both runs use the same installed
packages.

**TEST-6: Tests that take more than about a second are skipped on CRAN**
(`skip_on_cran()` as the first line of the test). CRAN wants the whole
check under 10 minutes, and its Windows machine runs tests more slowly than
a local machine (0.4.0's tests took 405 s there and were sent back). Local
`devtools::test()` and GitHub Actions still run every test. A new test that
fits a model or renders a flextable usually needs the skip; time it with
`as.data.frame(testthat::test_file(...))$real` after `Sys.unsetenv("NOT_CRAN")`.

**TEST-5: The spelling word list is kept by `spelling::update_wordlist()`**,
not edited by hand. It adds the words that `tests/spelling.R` would flag,
removes words the documentation no longer uses, and writes the list in
radix order (the same on every platform). Review the words it prints before
committing `inst/WORDLIST`.

**TEST-7: A workaround for a bug in another package has a test that
checks the bug still exists**, in `test-easystats-workarounds.R` for the
easystats packages. The test says which versions were checked and names
the workaround, and it is skipped on CRAN (`skip_on_cran()`), so that a fix
released upstream cannot make apa7 fail there. When it fails, the bug has
been fixed: remove the workaround and the test. If the bug is fixed only in
a development version, keep the workaround and skip the test for development
versions (`skip_if_dev_version()`), so that it fails when the fix reaches
CRAN. The workarounds are listed in `dev/priorities.md`. *Why:* workarounds
outlive the bugs they were written for when nothing says the bug is gone.

**TEST-8: Every class of model goes through the same checks**
(`test-model-classes.R`). A class that `apa_parameters()` takes has a
`model_example()` in `helper-models.R`, or is listed in `without_example`
with the reason. `model_problems()` checks each table of the example against
the rules that hold for all of them (RET-1 to RET-3, TAB-1, TAB-7, FMT-2,
FMT-9, NOTE-1, NOTE-3, and NOTE-6 to NOTE-8). A new rule about model tables
is added there, not to the tests of one class. An expected exception goes in
`known_problems`, as narrowly as possible; the test fails when it is no
longer needed. *Why:* a check written for one class leaves the same mistake
in the others. *Checked.*

## Code

**CODE-1:** tidyverse style, roxygen2 with markdown.

**CODE-2: Errors, warnings, and messages use cli** (`cli::cli_abort()`,
`cli::cli_warn()`, and `cli::cli_inform()`), never `stop()`, `warning()`,
`message()`, or their rlang equivalents. Name arguments with `{.arg}`,
functions with `{.fn}`, classes with `{.cls}`, and values with `{.val}`, and
put hints in `i =` bullets. A helper that raises an error or a warning
takes `call = rlang::caller_env()` and passes it on, so the condition names
the function the user called. Where `caller_env()` would be a closure
(a helper called by `lapply()`, `vapply()`, or a lambda), pass the call
explicitly, and use `lapply()` rather than `purrr::map()` where errors can
happen, since purrr wraps them in an "In index" error. Missing packages are reported by
`rlang::check_installed()`. *Checked.*

**CODE-3:** Packages used unconditionally are in Imports; model packages
are in Suggests and checked with `rlang::check_installed()` or
`requireNamespace()`.

**CODE-4: Each file in `R/` is organized under descriptive headings**,
written as RStudio sections (`# Heading ----`) so that they appear in the
document outline. A heading names what its functions do (e.g.,
`# Note sentences ----`, `# Wald tests of lists of models ----`), not the
kind of function (not `# Helpers ----`). Exported functions and methods
come first, followed by the internal functions they use. A new function
goes under the heading it belongs to, or under a new one. Each heading
appears once in a file, so an exported function's helpers go under a
heading of their own below the exported functions (e.g.,
`# Residual structures of nlme models ----` below
`# Parameter tables of nlme models ----`). Exceptions, because R runs
top-level code in file order when the package is built: code that runs at
build time stays below what it uses, in its original order. This applies to
aliases (e.g., `apa_parameters.hurdle <- apa_parameters.zeroinfl`), S7
methods (kept next to their class, so `as_tibble()` and the `str()` and
`print()` methods are among the exported functions of `R/settings.R`), and
the package settings in `the`, which come after the functions and classes
they call.

## NEWS and versions

**NEWS-1:** Entries go under these headings, in this order: "Changes that
can affect existing tables", "New table functions", "New options for tables"
(new arguments, layouts, and tests of existing functions), "Statistics in
running text", "New models", "Table notes and citations", "Settings", "Other
improvements and bug fixes". Before a release with many entries, a
"Highlights" section goes first, which starts with the results that users
should check. Changes to results that may have been reported come first under
"Changes that can affect existing tables". A heading with many entries can
have subheadings by topic.

**NEWS-2:** An entry says what changed, what happened before, and how to
get the old behavior if it changed, in a few sentences. Methods, options,
and examples belong in the help pages and articles. Problems that were
never in a release have no entry.

**NEWS-3: The version lives in `DESCRIPTION`, and NEWS.md follows it.**
Between releases the version ends in `.9000` (e.g., 0.3.0.9000), set with
`usethis::use_dev_version()` right after a release, and NEWS.md's top
heading is "apa7 (development version)". At release, set the version with
`usethis::use_version()`, change the heading to the version and the date
of the CRAN release (`# apa7 0.4.0 _2026-12-20_`), and tag the release
commit with the version (e.g., `0.4.0`).

**NEWS-4: The version says what an existing script will notice.** Compare
the release with the one before it, and take the largest that applies:

- **Major** (1.0.0 to 2.0.0): code that worked may now fail, or make a
  different table without being asked to. Examples: a function, argument,
  column format, or setting removed or renamed; an argument's meaning
  changed; a default changed so that existing tables show different
  columns, rows, labels, or values (e.g., which metrics a list of models
  shows, how variable names are formatted); a model class that had a table
  now giving an error; the structure of a returned `apa7_tbl` changed in a
  way that code reading it would notice (e.g., its column names); the
  oldest supported R, or a minimum version of a package in `Imports`,
  raised.
- **Minor** (0.3.0 to 0.4.0): code that worked still works and makes the
  same tables, but new tables can be made. Examples: a new table function;
  a new method or model class (including one that gave an error before); a
  new argument, column format, or setting in `apa7_defaults()`; a new value
  an argument accepts; a new article.
- **Patch** (0.3.0 to 0.3.1): the same code makes the same table, or the
  one its documentation already described. Bug fixes, error messages,
  documentation, and speed. No new argument and no default changed.

A fix that changes the numbers in existing tables (e.g., a corrected
*&chi;*^2^ or degrees of freedom) is still a patch, because the table
becomes what the documentation said it was; its NEWS entry goes under
"Changes that can affect existing tables" (NEWS-1) so that users know to
check tables they have already reported. A changed default is a breaking
change even when the new default is better, because a script that did not
set the argument makes a different table. A note that is reworded or gains
a sentence (e.g., a citation or the sample size), with the table's values,
columns, and rows unchanged, is a minor change, not a breaking one: notes
are regenerated with each render, and no code reads their text.

While the version is below 1.0.0, the first number stays 0, and a breaking
change raises the minor version instead (0.2.0 to 0.3.0), as R packages
commonly do; its NEWS entries still go under "Changes that can affect
existing tables" and say how to get the old table (NEWS-2). The move to
1.0.0 is the maintainer's call: it says that the names of functions,
arguments, column formats, and settings are settled, so that later
breaking changes are rare and raise the major version.

---

## Open inconsistencies

Each needs a decision: fix it, or record it as an exception to the rule.
The eleven found while drafting this document were resolved on 2026-11-26
(see NEWS.md and the exceptions noted under the rules). The ones below were
found in the release review of 2026-11-29, after the clear departures
(Pillai's *V* format, the `ci`, `exponentiate`, and `fit` documentation,
`rlang::arg_match()` for ARG-5, and a missing `clmm` list test) were fixed.
Resolved since, on 2026-11-30: 12 (where several fits go, recorded under
ARG-2), 14 (`NULL` for model-dependent switches, recorded under ARG-4),
17 (`ci` made a formal argument of the `geeglm` method, recorded under
ARG-2), 16 (one helper for link names, recorded as NOTE-5), 13
(`component_headings` added to `pscl` models; the `<thing>_headings`
pattern recorded under ARG-2), 15 (*N* in a sentence of its own,
recorded as NOTE-6; added to `rq`), and 18 (*N* added to the notes of
`lm`, `glm`, ordinal, `multinom`, mixed, `gam`, and `pscl` models), and 20
(`apa_cor()` kept names as given, an exception under ARG-2 that FMT-8 ended on 2026-12-02).
Resolved on 2026-12-02: 19 (CODE-4 order; 11 files in `R/` reordered in
one commit that changes nothing else, 9cb473a, listed in
`.git-blame-ignore-revs`; the exceptions for code that runs at build time
are recorded under CODE-4).

Resolved on 2026-12-03: 21 (`apa_reliability()`, `apa_loadings()`, and the
`lavaan` tables format names with the `Variable` formatter, FMT-8) and 22
(every table function that shows variable names takes `labels`, FMT-9).

Resolved on 2026-12-03: 23 (`apa_htest()` gains `format_variable_names`).

Resolved on 2026-12-05: 24 (the stacked `apa_htest()` table stores the
records of its kinds of tests, and the `medsens` table a record of its
own; `apa_note()` writes their sentences).

Resolved on 2026-12-07: 25 (`apa_performance()` and its methods take
`labels`, last because the generic has no `...`; they name the outcomes of
`mlm` models and the instrumented predictors of IV models, FMT-9).

Resolved on 2026-12-14, when the versioning rules NEWS-3 and NEWS-4 were
written: 27 (NEWS.md's heading for 0.3.0 had no date; it now has its CRAN
date, 2026-12-01) and 28 (the headings of 0.2.0, 0.1.3, and 0.1.0 had
dates other than their CRAN dates and now have those, and 0.1.1, which was
never on CRAN, says so).

Found in the release review of 2026-12-14 and resolved on 2026-12-21: 26
(`apa_performance_comparison()` stored no note record outside lavaan, so
its tests were not defined in a note; it now stores a fit record with the
*N*, the definitions of the abbreviated headers, the definition of the test
from `test_row_definition(first = FALSE)`, and the stars, RET-2 and TAB-7).

Found in the release review of 2026-12-20 (the work since 2026-12-14:
afex `mixed` ANOVA tables, Tobit and estimatr models,
`apa_supported_models()`, and the new tests of `apa_htest()`), after the
clear departures were fixed (errors of `apa_htest()` helpers and of mixed
`apa_anova()` effect sizes name the user's call, CODE-2; `ci` a formal
argument of the `lm_robust` method, ARG-2; the fixed-effects null model of
`lm_robust` lists named in the note, TAB-7; `censReg` and `vglm` limits in
`apa_supported_models()`, TAB-9; defaults stated in the help of
`apa_anova()` and `apa_htest()`, DOC-1; missing tests of note sentences,
TEST-1), and resolved the same day: 29 (`apa_htest()` also accepts `"eta"`,
`"omega"`, and `"epsilon"`; its effectsize names recorded under ARG-2), 30
(named statistics such as Kendall's *W* are not abbreviations, TAB-5), 31
(*N* added to the notes of `apa_anova()`; ANOVA tables passed directly
recorded as an exception under NOTE-6), 32 (CODE-2 covers warnings; every
helper's errors and warnings pass `call`, which also fixed the errors of 20
helpers the review had missed, and a test checks this), and 33 (the afex
`mixed()` tests added).

Found in the release review of 2026-12-22 (the work since 0.4.0: rms, plm,
gee, glmrob, coxme, clogit, and penalized Cox models, WRS2 tests,
`apa_pairwise()`, `apa_text()`, and emmeans and marginaleffects output), and
resolved the same day: 34 (82 more tests skipped on CRAN, TEST-6), 35 (the
tests that marginaleffects still has the behavior apa7 guards against are
skipped on CRAN and listed in `dev/priorities.md`, TEST-7), 36 (numbers of
cases in marginaleffects notes have commas), 37 (*N* added to the notes of
`apa_means()`, `apa_contrasts()`, and `apa_slopes()`; its exceptions
recorded under NOTE-6), 38 (`glmrob` notes use `link_name()`, NOTE-5), 39
(the errors for tables without notes share `note_functions()`), 40 (the
NEWS entry on robust tests moved under a listed heading, NEWS-1), 41
(heading in `R/coxme.R` renamed, CODE-4), 42 (`inst/WORDLIST` updated,
TEST-5), and 43 (missing tests of note sentences added, TEST-1).

Found in the release review of 2026-12-23 (the work since the review of
2026-12-22: `vcov` in lists, note options, pooled mixed models, WeightIt and
Firth models, `apa_balance()`, and `apa_agreement()`), and resolved the same
day: 44 (a formula in `vcov` clusters the standard errors or gives an error,
ARG-2), 45 (errors of the models in a list are not wrapped by purrr, CODE-2),
46 (proportions in `apa_balance()` columns with negative means have no leading
zero, FMT-3), 47 (notes define only what lists show, and name the null model
of models without a constant, TAB-7), and 48 (references added to the help of
`apa_balance()`, `apa_parameters()`, and `apa_performance_comparison()`,
DOC-5).

Found in the release review of 2026-12-28 (the work since the review of
2026-12-23: equivalence tests, robust mixed models, `model_kinds`, nesting,
models side by side and by outcome, predictor headings, and the new kinds of
`apa_cor()` table), and resolved the same day: 49
(`apa_performance_comparison()` takes `labels`, for the clusters that its note
names, FMT-9), 50 (arguments of `apa_flextable()`, `apa_style()`,
`apa_anova()`, and others that no test covered are tested in
`test-table-options.R`, TEST-1), 51 (NEWS.md had a heading that NEWS-1
does not list), and 52 (123 more tests skipped on CRAN, TEST-6: the tests that
run there take 227 s of processor time instead of 494). Also 53 (model tables
have no `format_variable_names`, recorded as an exception under FMT-8).

Found in the release review of 2026-12-31 (the work since the review of
2026-12-28: several outcomes, studies, and grouping variables, terms computed
in formulas, and output in Word, PDF, and Typst), and resolved the same day:
54 (`clmm()` tables write thresholds as "1 | 2", like those of all other
ordinal models), 55 (labels are never formatted again by `apa_flextable()` or
lists of models, FMT-9), and 56 (lavaan models of different samples or
variables have no changes in fit, TAB-7).
