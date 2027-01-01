# apa7 architecture

How apa7 turns `lm(...) |> apa_parameters()` into an APA table, written so
that a maintainer or an AI assistant can find the right file without reading
all 95 of them. `dev/CONVENTIONS.md` says what to do; this file says how the
package works. A rule there that depends on a fact here links to it, and this
file links to rules by ID (e.g., TAB-7) rather than repeating them. When this
file and the code disagree, the code is right and this file is stale.

Written 2026-12-24 from the code after the 0.4.0 release (on CRAN
2026-12-21), and reviewed against it 2026-12-31. Sections marked *(skimmed)* describe files read for structure
only, not line by line.

## The shape of it

apa7 sits between the easystats packages (parameters, performance,
effectsize, modelbased, insight) and flextable. A table function gets the
numbers (usually from easystats, sometimes from the model's own package),
formats them as markdown text, and returns a tibble that carries a *record*
of what its note should say. Printing turns the tibble into a flextable.

```
fit ──► apa_parameters(fit)                    S3 generic, method per model class
           │  local_call_labels()              labels for this call (FMT-9)
           │  check_model_class()              warn for unchecked subclasses (TAB-9)
           │  parameters::model_parameters()   or the model package's own numbers
           ▼
        format_apa_parameters(d, note = list(...))
           │  column formats: formatter, header, abbreviation (TAB-5)
           │  stars, bold, *t*(df) headers
           ▼
        apa7_tbl  ◄── attr "apa_note"  : the note record (RET-2)
           │      ◄── attr "apa7_text" : values for apa_text() (RET-3)
           │
           ├─ apa_note(tbl)       record ──► sentences ──► citations resolved
           ├─ apa_text(tbl, ...)  record ──► a sentence for running text
           ▼
        print / knit_print ──► apa_flextable() ──► apa_style()
                                 widths, spanners,   fonts, rules, markdown
                                 note footer         (ftExtra), padding
```

Three ideas run through everything:

- **A table is text, already formatted.** Cells are markdown strings
  (`"−0.34"`, `"*t*(29)"`, `"6.10×10^−3^"`) aligned with figure spaces, not
  numbers. Anything that needs the numbers later (notes, `apa_text()`) reads
  them from a record stored when the table was made, not from the cells.
- **The note is data until it is asked for.** Table functions store a record
  (RET-1, RET-2); `apa_note()` writes the sentences. This lets lists of
  models merge notes, lets `exclude` drop kinds of sentences (NOTE-8), and
  lets citations become Pandoc keys or plain text depending on where the
  table is rendered.
- **Each model class is a set of decisions.** Which statistic, which fit
  measures, which test for nested models, what the note says. They are made
  per class (TAB-6) and live in several places; see [Adding a model
  class](#adding-a-model-class).

## Layers of the package

There is no `Collate` field, so files load alphabetically (see [Load
order](#load-order)). This table is by role.

| Layer | Files | What it is |
|---|---|---|
| Foundations | `settings.R`, `choose_options.R`, `format_columns.R`, `align.R`, `p_values.R`, `markdown.R`, `labels.R`, `apa7_tbl.R`, `apa7-package.R`, `zzz.R`, `select.R`, `unknown_arguments.R` | `the` settings, `apa7_defaults()`, the S7 classes `column_format` and `column_formats` and the default formats, number and name formatting, `apa_format_columns()`, the `apa7_tbl` class and its print methods, tidyselect helpers, warnings about unknown arguments and columns (ARG-6) |
| Notes and text | `notes.R`, `note_records.R`, `citations.R`, `text.R` | `apa_note()` and the `*_note_sentences()` writers, `cite()` and citation resolution, `apa_text()` |
| Output and layout | `flextable.R` (`apa_flextable()`, `apa_style()`), `convert_markdown.R`, `add_columns.R` (break, list, and star columns), `table_width.R`, `page_width.R`, `document_layout.R`, `latex.R`, `apaquarto.R` | flextable styling, table widths from the document being rendered, LaTeX workarounds, apaquarto helpers |
| Model tables (shared) | `parameters.R` (generic, `lm`, `glm`), `model_parameters.R` (`parameters::model_parameters()` with the default confidence level), `ordinal.R`, `mixed_models.R`, `parameters_list.R`, `performance.R`, `performance_comparison.R`, `list_rows.R`, `parameters_sequences.R`, `nesting.R`, `model_kinds.R`, `predictor_headings.R`, `comparison_tables.R`, `comparison_sequences.R`, `unsupported.R`, `supported_models.R`, `vcov.R`, `equivalence.R` | The generics, `lm`/`glm`/ordinal/mixed methods, `format_apa_parameters()`, lists of models, their tests, and the defaults and comparison table of each kind of model, class registry and "no table" errors, clustered and robust *SE*s, equivalence tests |
| Model tables (per class) | `bayesian.R`, `betareg.R`, `clmm.R`, `coxme.R`, `estimatr.R`, `fixest.R`, `gam.R`, `gee.R`, `gls.R`, `ivreg.R`, `lavaan.R`, `logistf.R`, `mediation.R`, `meta.R`, `mice.R`, `mice_mixed.R`, `mlm.R`, `multinom.R`, `plm.R`, `pscl.R`, `quantreg.R`, `rlmer.R`, `rms.R`, `robust.R`, `survey.R`, `survival.R`, `tobit.R`, `weightit.R` | `apa_parameters()`/`apa_performance()` methods for one package's models, with their note sentences and test helpers |
| ANOVA and estimated effects | `anova.R`, `manova.R`, `modelbased.R`, `modelbased_outcomes.R` (lists of models), `mean_letters.R`, `emmeans.R`, `marginaleffects.R`, `johnson_neyman.R` | `apa_anova()`, `apa_means()`, `apa_contrasts()`, `apa_slopes()` |
| Tests of data | `formula_columns.R` (terms such as `log(y)`), `htest.R`, `htest_object.R`, `htest_stack.R`, `htest_studies.R`, `bayes_factor.R`, `chisq.R`, `pairwise.R` | `apa_htest()`, `apa_chisq()`, `apa_pairwise()` |
| Other tables | `descriptives.R`, `cor.R` (`apa_cor()`), `cor_table.R` (the steps that the three kinds of `apa_cor()` table share: `correlation_source()` reads the correlations of a sample, and `correlation_table()` lays out a matrix of them, stars, and the note), `cor_samples.R` (two samples, one in each triangle, or more, each with a matrix under a heading, TAB-10), `cor_levels.R` (within and between groups), `cor_sets.R` (two sets of variables, one in rows and one in columns), `summary_columns.R` (statistics in columns, for both), `cor_correlation.R` (output of the correlation package), `loadings.R`, `n_factors.R`, `reliability.R`, `clusters.R`, `meta_subgroups.R`, `publication_bias.R`, `collinearity.R`, `balance.R`, `agreement.R` | One table function each (see [Other table functions](#other-table-functions)) |

The largest files are `modelbased.R`, `htest.R`, `settings.R` (more than half
of it the list of column formats), `list_rows.R`, `bayesian.R`, `notes.R`,
`anova.R`, `lavaan.R`, `text.R`, `flextable.R`, and `marginaleffects.R`, each
with 1,300–2,500 lines. See [Structural debt](#structural-debt).

## Two class systems

- **S3 for tables and models.** `apa7_tbl` (`apa7_tbl.R`) is a tibble with
  `"apa7_tbl"` put first in its class by `as_apa7_tbl()`, which is exported
  so that other packages can make tables with notes. It has no
  constructor, validator, or `[`/`dplyr_reconstruct` methods, so its
  attributes survive only as far as tibble and dplyr keep them (`mutate()`
  and `filter()` do; `bind_rows()` and joins do not; `apa_note()`'s help
  says so). All the table generics (`apa_parameters`, `apa_performance`,
  `apa_anova`) are S3, dispatching on the model's class.
- **S7 for column formats.** `column_format` (`settings.R`) has `name`,
  `header` (markdown), `latex`, `formatter` (a function),
  `abbreviation` (at most one, used by notes), and `accuracy` (`NULL`, unless
  the column has its own). `column_formats` is a
  `class_list` of them with an `accuracy` property, `labels`, and read-only
  getters (`@get_tibble`, `@get_headers`, `@get_abbreviations`, ...). `$`
  and `[[` are list access. `zzz.R` registers the S7 methods on load.

## From a model to a table

### `apa_parameters()`

The generic (`parameters.R`) does three things before `UseMethod()`: it turns a
clustered `vcov` formula into a matrix with `cluster_vcov()` (`vcov.R`;
parameters ignores the formula, see [Dependencies](#dependencies-on-other-packages)),
it checks `equivalence` bounds against the model
(`check_equivalence_model()`, `equivalence.R`), and it takes out
`predictor_headings` (below).

A method then follows the same steps; `apa_parameters.svyglm()`
(`survey.R`) is a short, typical one:

1. `local_call_labels(labels, column_formats, fit)` sets the labels for the
   call (see [Labels](#labels-and-variable-names)).
2. `check_model_class(fit, "apa_parameters", "<method>")` (TAB-9).
3. `rlang::check_installed()` for the model's package (CODE-3).
4. Get a tibble in the columns of `parameters::model_parameters()` (call
   apa7's `model_parameters()`, which adds the default `ci`: `Parameter`,
   `Coefficient`, `SE`, `CI_low`, `t`, `df_error`, `p`, ...), and format the
   term names with `format_model_terms()` or
   `parameters::format_parameters()`. Some methods build the tibble
   themselves when parameters is wrong or silent: `mice.R`
   (`mice_pooled_estimates()`, from `summary(mice::pool())`), `rq` and GEE
   intervals, and others listed in `dev/priorities.md`.
5. With a log or logit link, `add_exp_columns()` and
   `label_exp_columns(column_formats, exp_coefficient_label(fit))` add
   *OR*, *RR*, *IRR*, or Exp(*B*).
6. `format_apa_parameters(d, ..., note = list(...), text = list(...))`.
   `note` holds what only this method knows: `model_sentences`, `n`
   (`model_n_sentence()`), `vcov` (`describe_vcov()`), `df_method`,
   `equivalence`, and so on.

`format_apa_parameters()` (`parameters.R`) is where every coefficient table is
finished:

1. Use `the$column_formats` if none were given; make `Parameter` the first
   column.
2. If every row has the same `df_error` and `t_with_df = TRUE`, write it into
   the header (`*t*(29)`) and drop the *df* column.
3. Merge `CI_low`/`CI_high` (and `Exp_CI_*`) into `[LL, UL]` columns whose
   header carries the level ("95% CI").
4. Apply each shown column's `@formatter`.
5. Keep the unstarred values for `apa_text()`, then add stars
   (`p2stars()`) to `starred` columns and bold to `bolded` ones.
6. Rename the columns to their markdown headers.
7. Attach `parameters_note_record(note, headers, abbreviations, ...)`
   (`notes.R`) as `"apa_note"` and `text_record()` (`text.R`) as
   `"apa7_text"`, and return `as_apa7_tbl()`.

`predictor_headings` is not an argument of the methods. The generic makes the
table without it and then adds the headings to the finished table
(`with_predictor_headings()`, `predictor_headings.R`), so new classes need no
code for it. `predictor_keys()` matches row labels to coefficients and terms,
from the `"apa7_text"` record and `format_model_terms()`. A class with neither
gives an error. Lists do the same for each model's table, or for the
whole table when the models are side by side.

Methods for the common classes (`lm`, `glm`, `polr`, `clm`, `merMod`,
`glmmTMB`, `lme`) and for lists are in `parameters.R`, `ordinal.R`,
`mixed_models.R`, and `parameters_list.R`; every other class has a
file of its own (see the layer table). 21 methods are aliases
(`apa_parameters.bam <- apa_parameters.gam`).

### `apa_performance()`

Most methods call `performance_table()` (`performance.R`):
`performance::model_performance(metrics = "all")`, then `correct_criteria()`
(an insight workaround), then `format_performance()`, which picks the
metrics, uses a pseudo-*R*^2^ under its own name (`use_pseudo_r2()`; not the marginal
*R*^2^ in lists of mixed and other models, `only_some_mixed()`), and
renames to headers. Classes that performance does not cover build the
one-row tibble themselves (`svy_performance()`, `mice_performance()`,
`gee_performance()`, ...) and then call `format_performance()`.

### Lists of models

`apa_parameters(list(m1, m2))` (`apa_parameters.list()`,
`parameters_list.R`):

1. Stop for lists that cannot be compared (`stop_multivariate_list()`,
   `stop_rqs_list()`, ...); set `the$in_model_list` (read by `meta.R`).
2. Choose `performance_parameters` from the list's entry in `model_kinds`
   (`model_kinds.R`), the first whose classes fit every model
   (`model_kind()`). For the columns layout, `list_column_defaults()` gives
   its metrics, if it does not have the usual *R*^2^ and its change (mixed
   models add the conditional *R*^2^, even in lists of different kinds of
   them); for the rows layout (the default), `list_row_defaults()` gives
   `list(fit, test, extra)`, where `test` is a name of `change_test_kinds`
   (`"F"`, `"chisq"`, `"svy"`, `"gee"`, `"mice"`, `"coef_wald"`, ...) (TAB-7).
   If the models are of different kinds, outcomes, samples, or cases
   (`why_not_comparable()`, `list_rows.R`; `lavaan_different_data()` for
   lavaan models), the changes in fit and the test
   are dropped, and the note record's `changes_left_out` has the reason.
3. Make each model's table with `t_with_df = FALSE`, bind them, and realign.
4. `apa_performance_comparison()` gives the fit statistics of each model.
   The `model_kinds` entry has its default metrics, its test, and the
   function that computes its table (`comparison_tables.R`; otherwise
   `usual_comparison_table()`, from performance).
5. Rows layout: `change_tests(models, test)` tests the first model against a
   model with only a constant (`null_test()`: a stored test from
   `stored_null_test()` if the model has one, otherwise `null_model()` and
   `pairwise_tests()`; both use the model's `model_kinds` entry) and each later model against the one before
   (`pairwise_tests()`, with the function in `change_test_kinds`). `test_rows()`
   labels them (`*F*(1, 4)`), and `performance_rows()` (`list_rows.R`) puts the
   statistics and the test under each model's coefficients. Columns layout:
   the comparison is joined on as columns. Models side by side
   (`models = "columns"`): `models_in_columns()` (`list_rows.R`) spreads the
   stacked rows under column spanners. It matches rows by label and the
   headings above them (`row_paths()`), and merges the models' orders
   (`merge_orders()`). Before that, `share_fixed_heading()` gives models
   without random effects the "Fixed effects" heading of a mixed model.
6. Merge the models' note records (`merge_parameters_note_records()`,
   `notes.R`), add `test_row_definition()` for the test row.

A list of lists (e.g., several models of each outcome) goes to
`parameters_sequences()` (`parameters_sequences.R`), which makes the table of
each list with `the$in_model_sequences` set, so that each table carries what
the whole one needs (`"sequence_layout"`: the number of rows of parameters, and
the names of the predictors), and puts the tables side by side or under
headings. The `"apa7_text"` record is then nested: a part for each list, with a
part for each model.

Errors inside the tests go through `run_test()` (`list_rows.R`), which leaves
the test out with a warning of class `apa7_test_failed`. Use it, not
`tryCatch()`, in the test of a new kind of model, around each pair of models,
so that one failure does not remove the other tests. It is silent about models
that are not nested, because the note says why they have no test
(`not_nested_sentence()`). `compare_nesting()` (`nesting.R`) decides which
models are nested, by the names of the coefficients and then by whether the
predictors of one model can produce those of the other. `pairwise_tests()` and
`apa_performance_comparison()` pass every table's tests through
`drop_invalid_tests()`, so a new class needs no check of its own.
`mean_square_change()` and `likelihood_tests()` compute the usual tests; the
*F* tests divide by the mean square of the largest model of each stretch of
nested models (`nested_stretches()`). Tests of named coefficients (e.g.,
`coef_wald_tests()`) also need the smaller model's coefficients in the larger
one (`added_coefficients()`).
`null_test()` warns only if neither the stored test
nor the null model gives the test. A missing package must be checked before
the tests (e.g., in `list_row_defaults()`), not inside.

`apa_performance_comparison()` (`performance_comparison.R`) compares models on their own.
The list's entry in `model_kinds` gives its default metrics and test
(`comparison_defaults()`) and names the function that computes its table, in
`comparison_tables.R`, each with its own `*_performance()` and
`*_wald_tests()` helpers. Other lists go through `usual_comparison_table()`
(`performance::compare_performance()` for the fit statistics, and the tests
of `nesting.R`). `comparison_note_record()` names the
test for the note.

`comparison_sequences.R` has the two ways to change what is compared.
`resolve_compare_with()` gives the position of each model's comparison model
(`NULL` for the previous model). `compare_with_references()` then compares
each such pair as a list of two models and puts the results in the table
before it is formatted (lavaan's table takes the positions itself). For a list
of lists, `sequences_comparison()` calls `apa_performance_comparison()` for
each sequence, stacks the finished tables under headings, and merges their
note records (`merge_sequence_records()`) and their text for `apa_text()`.

### Adding a model class

A new class with lists of models touches, besides its own file:

| Where | What |
|---|---|
| `unsupported.R`: `checked_model_classes` | The classes each generic was checked for (TAB-9); also feeds `apa_supported_models()` |
| `model_kinds.R`: `model_kinds` | Fit, test key, and extras for rows; metrics for columns if the class has no valid *R*^2^ or no nested tests; and metrics for `apa_performance_comparison()` if they are not the usual ones (order matters: GEE and `svycoxph` models also inherit `glm` and `coxph`). Also, where the defaults do not fit: which models can be compared (`family`), whether tests use `vcov` (`vcov_tests`), whether the null model has a constant (`null_constant`), and refits by maximum likelihood (`by_reml`, `refit_ml`, `loglik`) |
| `list_rows.R`: `change_test_kinds` | Only for a new kind of test: its statistic (*F* or *&chi;*^2^), its wording in the note, and the function that computes it |
| `list_rows.R` or the class's own file | The test of the first model, if the model stores one or its coefficients give it (`null_test` in its `model_kinds` entry), or how to fit its null model (`null_model`), if `refit_null_model()` cannot |
| `comparison_tables.R` | A function for the class's table in `apa_performance_comparison()`, named in its `model_kinds` entry, if performance does not compute its statistics or tests |
| `parameters.R`, `performance_comparison.R`: roxygen | `@param fit` list, the TAB-7 table in `apa_parameters()`'s Details, the comparison Details |
| `text.R` | `has_fit_text` and comparison text, if `apa_text()` should describe the fit |
| `note_records.R`: `note_fields`; `notes.R`: `parameters_note_record()`, `merge_parameters_note_records()` | Only for a new note field (add it to `model` and `parameters`) |
| `settings.R`: the column-format list | New statistics (TAB-5) |
| `tests/testthat/helper-models.R` | A `model_example()`: a smaller and a larger model. The shared checks (TEST-8) and `dev/snapshots.R` then cover the class |

`R/mice.R` and `R/survey.R` are recent complete examples; each class name
appears 30–40 times outside its own file. Add the example early:
`model_problems(model_examples$<name>)` (after `devtools::load_all()`) lists
what is still missing. The New-function checklist in
CONVENTIONS lists the same places as a checklist.

A class that inherits a method that does not fit it, and that apa7 will not
support, goes in `unsupported_reasons` (`unsupported.R`) with the reason;
`stop_unsupported()` then gives that reason instead of a wrong table. The
list is empty now (its last entry, `clogit`, got
methods), and `test-unsupported.R` tests it with a mocked entry.

### `apa_anova()` and estimated effects *(skimmed)*

- **`apa_anova()`** (`anova.R`, `manova.R`, and methods in `survey.R` and
  `rlmer.R`) builds a source table (`stats::anova()`, `car::Anova()`,
  `lmerTest` with Kenward–Roger or Satterthwaite *df* (the default with more
  than 2,000 rows, `default_mixed_df_method()`), or an `afex_aov`
  object's own) and hands it to `apa_anova_table()` (effect sizes through
  `parameters`/effectsize) or `apa_anova_mixed()` (`effectsize::F_to_*`).
  Its note record comes from `anova_note_record()`.
- **`apa_means()`, `apa_contrasts()`, `apa_slopes()`** (`modelbased.R`) are
  plain functions. `modelbased_call()` sends emmeans output to
  `emmeans_estimates()` (`emmeans.R`), marginaleffects output to
  `marginaleffects_estimates()`, a modelbased data frame to
  `modelbased_estimates()`, and a model to modelbased itself, then
  `modelbased_table(kind = ...)` builds the table. For ordinal and
  multinomial models, `modelbased_categories()` makes the outcome's category
  another variable in the headings, keeps the contrasts within a category, and
  adjusts their *p*-values again. Johnson–Neyman intervals
  (`johnson_neyman.R`) and equivalence tests branch off here. Letters
  (`apa_means(letters = TRUE)`, `mean_letters.R`) come from a second call to
  `modelbased_call()`, for the contrasts of the last variable in `by`. For a
  list of models, `outcome_tables()` (`modelbased_outcomes.R`) runs the
  function on each. `estimate_outcomes()` (means and slopes) or
  `contrast_outcomes()` then formats their rows together, and the note merges
  the sentences of their notes (`merge_outcome_sentences()`).

## Other table functions

Each takes data or a fitted object and returns an `apa7_tbl` with a note
record of its own `table` kind. *(skimmed)*

| Function | File | Takes | Leans on |
|---|---|---|---|
| `apa_descriptives()` | `descriptives.R` | data, variables | stats |
| `apa_cor()` | `cor.R` (correlation output read in `cor_correlation.R`) | data or `easycorrelation` | psych, correlation |
| `apa_htest()` | `htest.R`, `htest_object.R`, `htest_stack.R` (mixed kinds, TAB-8), `htest_studies.R` (several studies, TAB-10), `bayes_factor.R` | data (or a list of data frames) + formulas, `htest` objects or lists, BayesFactor results | stats, effectsize |
| `apa_chisq()`, `apa_pairwise()` | `chisq.R`, `pairwise.R` | data | stats, effectsize |
| `apa_loadings()`, `apa_factor_cor()` | `loadings.R` (`fa_parts()` reads the model; `group_loadings()` makes the table of several groups), `lavaan.R` (`lavaan_fa_parts()`, `lavaan_group_parts()`) | psych, parameters, or lavaan factor models | psych, parameters |
| `apa_n_factors()`, `apa_reliability()`, `apa_clusters()` | `n_factors.R`, `reliability.R`, `clusters.R` | data or easystats output | parameters, psych |
| `apa_subgroups()`, `apa_publication_bias()` | `meta_subgroups.R`, `publication_bias.R` | `metafor::rma` | metafor |
| `apa_collinearity()` | `collinearity.R` | a model | performance |
| `apa_balance()` | `balance.R` | WeightIt or MatchIt objects | cobalt |
| `apa_agreement()` | `agreement.R` | ratings | psych (Fleiss' kappa is apa7's) |

## Notes

### The record

A note record is a list of class `apa7_note_record`, made by
`note_record(table, ...)` (`note_records.R`). `table` names its kind
(`"parameters"`, `"anova"`, `"htest"`, `"loadings"`, ...), and `note_fields`
lists the fields of each kind. Giving, changing, or reading any other field is
an error. What a model's method passes as `note` is checked the same way (the
`model` and `model_anova` kinds) before `parameters_note_record()` copies it.
Abbreviations are taken from the column formats of the columns shown when
the table is made (NOTE-3), and names in sentences are formatted then too,
because labels are gone by the time the note is written (FMT-9).

### `apa_note()`

`apa_note()` (`notes.R`):

1. Resolves `citations` and `exclude` (options `apa7.citations`,
   `apa7.note_exclude`).
2. Stops with "has no table note information" if the attribute is missing
   (usually after `bind_rows()` or a join).
3. Dispatches on `record$table` with a `switch()` to about 24
   `*_note_sentences()` functions. Probability sentences (stars, bold) come
   from `probability_note_sentences()` in `htest.R`.
4. Drops excluded kinds. A sentence's kind comes from a `<<kind:x>>` marker
   (`mark_note_kind()`), or `*N* =` (sample size), or else "methods"
   (NOTE-8). Then the sentences in `add` go before the first abbreviation
   or probability sentence (`insert_sentences()`, NOTE-1a).
5. Resolves citation markers (below), then puts non-breaking spaces around
   comparison signs (`nbsp_comparisons()`, NOTE-7).

Lists merge records with `merge_parameters_note_records()`:
`combine_abbreviations()` keeps the first definition of each term, and
`merge_n_sentences()` writes one *N* sentence, per model when they differ
(NOTE-6). Before that, `label_prior_sentences()` adds the models' names to
sentences on Bayesian and pooled models that are not true of all (NOTE-10).
Stacked `apa_htest()` tables keep one record per kind and
de-duplicate their sentences (`htest_stack_note_sentences()`).

`apa_flextable(note = TRUE)` calls `apa_note()` through `note_text()` and
adds it as a single-spaced footer (`add_note_footer()`, NOTE-4);
`add_note` is passed on as `add`. In
apaquarto documents the note goes in the `apa-note` chunk option instead
(`#| apa-note: !expr apa7::apa_note(tbl)`); `R/apaquarto.R` itself only
installs the extension and runs its setup app.

### Citations

`cite(key)` (`citations.R`, internal) writes a marker, `<<cite:key1;key2|before>>`.
`resolve_citations()` turns markers into:

- Pandoc keys (`[@key]`) when knitting and the document's bibliography has
  every key (`document_bib_keys()` reads `rmarkdown::metadata` or the
  Quarto project's `_quarto.yml`/`_metadata.yml`), or when
  `citations = "keys"`;
- "(Author & Author, Year)" otherwise, from `inst/apa7.bib`
  (`apa7_bib_entries()`, parsed once and cached in `the$bib_entries` by a
  small regex parser);
- nothing with `citations = "none"`.

So that a cited work reaches the reference list, `add_note_citations()`
gives the flextable class `apa7_cited`, and its `knit_print` method appends
a Pandoc `nocite` block (keys collected per document in
`the$note_citations`). `apa7_write_bib()` copies `apa7.bib` next to a
document. The file's provenance and its copy in the articles are NOTE-2a.

## Labels and variable names

- **Where labels come from.** `local_call_labels()` (`labels.R`) merges,
  in increasing priority, the `"label"` attributes of the model's data
  (`with_attribute_labels()`; option `apa7.label_attributes`), the labels
  already in effect (`active_labels()`: `the$column_formats@labels`, set by
  `apa7_defaults(labels =)`), the `column_formats` argument's labels, and
  the call's `labels`. It stores them in `the$call_labels` and restores
  the old value with an `on.exit()` it injects into the caller's frame. So
  labels are global state for the duration of a call, not an argument
  passed down. `active_labels()` reads them.
- **How names are written.** `variable_name_formatter()` (`labels.R`,
  stored as `the$variable_name_formatter` and used as the `Variable`
  column's formatter) applies labels, then protects patterns with
  placeholder tokens (`(Intercept)` → `the$intercept_text`, `x [level]` →
  "X–level", polynomial terms → `^2^`), puts code-like words in sentence
  case (FMT-8), restores the tokens, and capitalizes the first letter of
  each term. Callers turn `:` into " × " before formatting.
  `display_names()` does the same for data tables, which take
  `format_variable_names = TRUE`. It uses a label for a whole name, or for a
  variable in a term computed from variables: `formula_columns()` gives the
  expressions of those terms (`terms`). In model tables,
  `keep_whole_names()` gives names with spaces a label of their own, so that
  words in them are not labeled.

## Formatting values

- **`the`** (`settings.R`, `new.env(parent = emptyenv())`) holds the
  settings, the formatter functions, `the$columns` (the default column
  formats, about 140, built when the package is built) and
  `the$column_formats`, and per-call or per-document state (see [Shared
  state](#shared-state)). Default formats call `number_formatter_setting()`
  or `trim_leading_zero_setting()`, which look up `the$number_formatter`
  and `the$trim_leading_zero` at each call, so `apa7_defaults()` can
  replace them; a format must not hold a copy of a setting.
- **Options.** Fourteen settings are R options (`apa7.accuracy`,
  `apa7.font_family`, `apa7.page_width`, `apa7.print`, ...), listed in
  `apa7_option_settings`. `.onLoad` calls `bind_option_settings()`, which
  replaces the matching entries of `the` with active bindings that read and
  write the options, so `options()` and `apa7_defaults()` set the same
  thing. Changing accuracy updates `the$column_formats@accuracy`, whose
  setter rewrites the `accuracy` default in each formatter's formals, except
  for columns with an `accuracy` of their own. Code that formats a column
  itself gets its accuracy from `column_accuracy()`.
  `apa7_defaults()` returns the old values for restoring (those in
  `document_settings` that were not set have a `"not_set"` attribute, so that
  restoring them unsets them), and `reset = TRUE`
  clears the options. `apa7_settings()` lists the settings, and
  `choose_options()` asks about those in `guided_settings`
  (`choose_options.R`), sets each with `apa7_defaults()`, which checks it, and
  restores the options at the end unless the user keeps them. A new setting
  that users choose among goes in both lists.
- **`apa_format_columns()`** (`format_columns()`) matches columns to formats
  by name (with `format_separated_headers`, by the part after the last
  `_`), merges intervals, writes `*t*(df)` headers, applies formatters, and
  renames. `format_apa_parameters()` does the same for coefficient tables.
- **Numbers.** `align_chr()` rounds with `signs::signs` (true minus sign,
  FMT-2), drops leading zeros where asked (FMT-3), and pads each value
  around the decimal point. Padding is figure spaces, or, with
  `width_aware_padding` and the font installed, a mix of figure,
  punctuation, thin, and hair spaces chosen from the font's measured
  advance widths (`num_pad()`, `space_fill()`, systemfonts), so columns
  line up in proportional fonts. `apa_p()` and `p2stars()` handle
  *p*-values and stars (FMT-4, FMT-5), `sci_md()` writes `×10^k^`
  (`ratio_md()` for ratios, FMT-6a), and
  `ci_md()`/`realign_ci()` write and align `[LL, UL]`.
- **Markdown.** Cells and headers use Pandoc markdown (`*t*`, `^2^`,
  `~sub~`, HTML entities); it is converted only at output, by
  `convert_markdown.R`. Pandoc can be slow to start, so
  `convert_table_markdown()` has `ftExtra::as_paragraph_md()` convert the
  header, body, and note of a table at once, and `the$markdown_cache` keeps
  the result for `format_markdown_cells()` and `note_paragraph()`, and for
  later tables. Each cell is a document of its own, so `escape_blocks()`
  first escapes text that would start a list, quotation, or heading. A header
  or body with text that affects other cells (e.g.,
  citations, footnotes, links, code; see `needs_context()`) is left to
  `ftExtra::colformat_md()`. Underscores in headers make spanners (TAB-1).

## Output

- **Printing.** `print.apa7_tbl()` and `knit_print.apa7_tbl()`
  (`apa7_tbl.R`) render through `apa_flextable()` or as a plain tibble,
  by `options(apa7.print = "auto"/"flextable"/"tibble")`. Automatic
  rendering adds no note.
- **`apa_flextable()`** (`flextable.R`; its help lists 11 steps): break columns
  between spanners, `apa_format_columns()` (unless `"no_format_columns"`),
  row titles (`as_grouped_data`), header splitting, alignment,
  `apa_style()`, indented labels and headings (`arrange_row_labels()`),
  widths (`pretty_widths()`), decimal alignment, rules above
  rows named in `"rule_above"`, and the note last so it does not widen the
  columns.
- **`apa_style()`** (`flextable.R`; 9 steps in its help): fonts from `the`,
  the three APA rules, padding from line spacing (more for Typst), helper
  columns (names ending in `apa7breakcolumn`, `apa7starcolumn`,
  `apa7listcolumn`, TAB-2), markdown conversion, class `apaflextable`.
- **Width.** `resolve_table_width()` (`table_width.R`) is the one resolver:
  a proportion, a container (`page`, `landscape`, `column`), or units. It
  reads the chunk options `apa7-width`/`apa7.width` and apaquarto's
  `apa-twocolumn`. `document_layout()` (`document_layout.R`) reads the
  rendered document's paper size and apaquarto `documentmode` from
  `QUARTO_EXECUTE_INFO` (cached by file time) or `rmarkdown::metadata`, and
  `quarto_text_width()` the margins of Quarto's own `pdf` and `typst` formats;
  `page_width.R` has the Typst paper sizes. `pretty_widths()` divides the
  width among the columns: in proportion when there is room, and otherwise
  from the least width that each column can have (`needed_widths()`,
  `shrink_widths()`, TAB-11). `tighten_padding()` makes room before that. `cor_layout()` (`cor.R`) does the same for
  correlation tables, whose columns are equally wide. It also turns off the
  space that flextable puts around columns in LaTeX (`tabcolsep`), and
  adds the HTML style of columns of numbers (`nowrap_numbers()`).
- **Font size.** `the$font_size` is 12, or 10 in apaquarto's journal mode
  (`document_font_size()`), unless it is set.
- **Changed widths.** `align_padded_columns()` centers numbers with padding
  that depends on the column's width. `knit_print.apaflextable()` computes it
  again if the width was changed (`recenter_padded_columns()`). `needed_widths()` does not count that padding.
- **Word.** `keep_rows_together()` marks the rows that stay on the page of
  the next (TAB-12). `knit_print.apaflextable()` puts a tiny paragraph
  after each table in documents made with Quarto (`end_word_table()`),
  because Word rejects files in which a table ends a cell, and writes
  links as fields (`link_word_fields()`).
- **LaTeX.** `apa_style()` sets the height of rows (`arraystretch`) from the
  font size and line spacing. `knit_print.apaflextable()` (`latex.R`) patches
  flextable's `\fontspec[` output, moves the note from the table's foot to its
  last row, keeps headings with the next row and the last two rows with the
  note (`keep_latex_headings()`), and starts a table on the next page if it
  fits only there (`keep_latex_table_whole()`, from an estimate of its height
  by `table_lines()`; not in apaquarto, which has set the title by then); `knit_print.apa7_latex()` writes display math.
  `apa_note()` writes *R̂* as math (`latex_hats()`).
- **Typst.** `knit_print.apaflextable()` also undoes flextable's extra
  shrinking of superscripts and subscripts (`fix_typst_scripts()`; it does
  nothing if flextable stops shrinking them) and keeps padding with its
  number (`join_typst_padding()`). Headings are second-level headers
  (`keep_typst_headings()`), which need Typst 0.14, and so are the last two
  rows if a note follows. A table that fits on a page is in a block that is not
  divided (`keep_typst_table_whole()`). Quarto puts captioned tables in
  figures, which its `typst` format does not divide even if they are taller
  than a page, so `warn_typst_figure()` gives the setting that does. Words are
  hyphenated in tables that are too wide (`apa7_split_words`).
  There is no apa7 Word writer; `flextable::save_as_docx()` does it.

## Text in sentences

`apa_text(tbl, ...)` (`text.R`) writes a result for running text from the
`"apa7_text"` record that `format_apa_parameters()` and other table
functions store (RET-3): the unrounded values and their formats, not the
cells. It refuses a table with more rows than when it was made.

## Shared state

Everything mutable lives in `the`:

| Entry | Set by | Lifetime |
|---|---|---|
| Settings and formatters (`accuracy`, `font_family`, `number_formatter`, ...) | `apa7_defaults()`, options | Session |
| `column_formats`, `columns` | Build time; `apa7_defaults(column_formats =)` | Session |
| `call_labels` | `local_call_labels()` | One call (restored on exit) |
| `in_model_list` | `apa_parameters.list()` | One call; read by `meta.R` |
| `in_model_sequences` | `parameters_sequences()` | One call; read by `parameters_list.R` and `predictor_headings.R` |
| `htest_keep_raw` | `htest_stack.R` | One call |
| `modelbased_keep_raw` | `modelbased_outcomes.R` | One call; `modelbased_table()` keeps its unformatted estimates, so that those of several outcomes are formatted together |
| `htest_keep_parts` | `htest_studies.R` | One call; `apa_htest()` returns its unformatted tests, which `one_kind_table()` formats together |
| `font_available`, `document_metadata`, `bib_entries` | Their readers | Caches |
| `markdown_cache`, `markdown_context` | `convert_markdown()` | Cache, emptied when the document's metadata or pandoc changes |
| `note_citations` | `add_note_citations()` | One document |

## Load order

Without `Collate`, R sources `R/*.R` alphabetically at build time. This
works because the build-time code (the S7 classes, `the`, and the
`the$columns` list, all in `settings.R`) uses only its own file, S7, psych,
and `variable_name_formatter()` in `labels.R`, which loads before it, and no other file runs top-level code that touches `the`.
`change_test_kinds` (`list_rows.R`) calls `cite()` when it is built. It and
`model_kinds` (`model_kinds.R`) wrap the functions of other files in
functions of their own. A new
file whose top-level code needs something from a file later in the
alphabet would break the build; aliases such as
`apa_performance.polr <- apa_performance.glm` must come after the function
they copy in the same file (CODE-4).

## Dependencies on other packages

These break silently when a package changes. Look here first after an
upgrade.

- **easystats bugs** are listed with their versions, workaround functions,
  and canary tests in `dev/priorities.md` ("Workarounds for easystats
  bugs"); each canary in `tests/testthat/test-easystats-workarounds.R`
  checks that the bug still exists (TEST-7), and
  `.github/workflows/easystats-dev.yaml` runs them against the development
  versions. Read that table rather than a copy here.
- **Others**, each with a comment at the workaround:
  - flextable: `\fontspec[` in LaTeX output, and `\textbackslash` without
    an end (`latex.R`; canaries in `test-latex.R`).
  - Quarto: a captioned table ends a cell in Word (`end_word_table()` in
    `latex.R`; canary in `test-document-output.R`).
  - flextable: the note written before the rows in LaTeX
    (`keep_latex_headings()` in `latex.R`; canary in
    `test-document-output.R`).
  - flextable: links in Word (`link_word_fields()` in `latex.R`; canary in
    `test-document-output.R`), and superscripts measured at half the size of
    the text (`resize_scripts()` in `flextable.R`).
  - flextable 0.10.6 (checked with the development version 0.10.6.068 on
    2026-12-31) changes what is printed, and apa7 works with both:
    lines in Typst are as high as in Word (`typst_line_height()`), rows
    kept together end with `\\*` in LaTeX (`keep_latex_headings()`), and
    settings that a format cannot show give a warning
    (`drop_word_settings()`). It also corrects backslashes in LaTeX.
  - marginaleffects: wrong *SE*s with non-syntactic names, so `modelbased.R`
    stops.
  - logistf: `anova()` is wrong (`logistf_lr_test()`), and loading it
    breaks `stats::oneway.test()` for the session (apa7 has its own
    `oneway_test()`).
  - cobalt: the *SD* denominator (`balance_denominator()`).
  - psych: categories sorted alphabetically (`agreement.R` reorders them).
  - mice: parameters drops pooled terms with backticked names
    (`mice_pooled_estimates()`).
  - insight: warnings about non-syntactic names are muffled
    (`muffle_backtick_warning()`).
  - ftExtra: its S3-override message is hidden by loading it in `.onLoad`.
- **No version minimums** are declared for parameters, performance,
  effectsize, insight, flextable, or ftExtra, though several workarounds are
  tied to versions.

## Structural debt

Recorded so a change does not make it worse; roughly in order of payoff.
Items about rules go in CONVENTIONS' open-inconsistencies table instead.

1. **A few per-class decisions are outside `model_kinds`.** What a list of
   models needs to know about a class is in its `model_kinds` entry, and the
   kinds of tests are in `change_test_kinds`. Left, on purpose: the roxygen
   table of `apa_parameters()` must agree with `model_kinds` by hand;
   `lacks_constant()` looks for the constant where each class keeps it;
   `has_fixed_dispersion()` and `apa_text()` (`text.R`) also serve single
   models; and `correct_criteria()` corrects what performance gets wrong for
   some classes.
2. **Global state for labels and list membership** (`the$call_labels`,
   `the$in_model_list`, `the$in_model_sequences`), set and restored with
   `on.exit()`.
3. **Accuracy is pushed into formatters by rewriting their formals**
   (`set_formatter_accuracy()`, called by the setters of `column_formats`
   and `column_format`). Passing it at each call would touch every direct
   call of a formatter, for no change that users would see (considered
   2026-12-28; a column can have its own accuracy since then).
4. **Kinds of mixed models.** `list_rows.R` ("Kinds of mixed models")
   has three helpers for three questions: `is_mixed_model()` (lme4,
   glmmTMB, and nlme models), `has_random_effects()` (any mixed model,
   including ordinal, Cox, robust, and pooled ones), and
   `has_conditional_r2()`. One other list is written out on purpose:
   classes whose fixed-effect standard errors follow `vcov`
   (`standard_errors_use_vcov()`, `notes.R`). The `mixed` entry of
   `model_kinds` does not use `has_conditional_r2()`, because robust mixed
   models (`rlmerMod`, which do not inherit from `merMod`) are a kind of
   their own.

## Testing

`tests/testthat/` has about 95 `test-*.R` files, one or more per table
function or model family (TEST-1), plus `tests.R`, an older file of
formatting tests that testthat also runs. `test-conventions.R` checks the
rules marked *Checked* in CONVENTIONS by introspecting the namespace and
the help pages; `test-easystats-workarounds.R` holds the canaries (TEST-7).
`test-model-classes.R` runs the same checks on every class of model
(TEST-8): the examples are in `helper-models.R`, and `model_problems()`
(`helper-model-checks.R`) makes each table of an example (coefficients, fit,
lists in rows and columns, comparisons) and returns what is wrong with its
cells, headers, note, tests, labels, `apa_text()`, and rendering. It checks
that tables are complete and consistent, not that their numbers are right,
which the class's own test file does.
There are no snapshot tests in the suite: values and note phrases are
compared directly, so a refactor can change a header, a column order, or a
sentence without failing a test. For that, `dev/snapshots.R` (outside the
suite, because it needs many model packages) records the cells, note, and
attribute names, and the values that `apa_text()` reads, of about 510 tables to `dev/snapshots/<label>/` (gitignored),
and compares two runs with `git diff --no-index`. The tables are of each
model class alone, in lists in rows and columns, and in
`apa_performance_comparison()` (also with `metrics = "all"`, `vcov`, and
`se`); of lists of models of different classes; and of a few other table
functions. Each pair of models runs in its own R process, several at a time
(about 2 minutes for all). The pairs of models are those of
`tests/testthat/helper-models.R`, so a new model class gets a
`model_example()` there. A case
whose package is missing is recorded as skipped. Usage is at the top of the
script; the rule is in TEST-4.
Suggested packages are skipped when missing (TEST-2), slow tests are
skipped on CRAN (TEST-6), and cadence is TEST-4. CI runs
`R-CMD-check.yaml`, `easystats-dev.yaml`, `pkgdown.yaml`, and `rhub.yaml`.
