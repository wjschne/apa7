# Fields of note records ----

# A note record holds the facts that apa_note() turns into sentences. Each kind
# of table has its fields here, and note_record() checks them, because a field
# with another name would leave its sentence out of the note without a word
# (NOTE-9).

#' Fields that the records of each kind of table can have
#'
#' `model` and `model_anova` are not tables, but what the method of a model
#' gives to `format_apa_parameters()` and to the ANOVA tables.
#' @keywords internal
#' @noRd
note_fields <- list(
  agreement = c(
    "variables", "method", "weights", "ordered", "icc", "unit", "percent",
    "n", "raters", "incomplete", "undefined", "no_ci"
  ),
  anova = c(
    "model_sentences", "n", "ss_type", "contrasts_sentence", "correction",
    "corrected_factors", "mixed", "df_method", "effect_size_header",
    "abbreviations", "starred", "bolded"
  ),
  balance = c(
    "process", "method", "type", "groups", "denominator", "focal", "stats",
    "raw", "proportions", "missing", "same_means", "n", "effective",
    "matched", "target", "abbreviations"
  ),
  chisq = c(
    "variable", "by", "percent", "result", "n_dropped"
  ),
  clusters = c(
    "method", "linkage", "k", "n", "r2", "standardized"
  ),
  collinearity = c(
    "columns", "ci", "flag", "generalized", "generalized_flag", "interaction"
  ),
  cor = c(
    "sentences", "show_significance", "bolded", "cutoff", "star_note"
  ),
  # Written by another package, with as_apa7_tbl()
  custom = "sentences",
  descriptives = c(
    "methods", "any_categorical", "missing", "missing_rows", "range",
    "fisher", "categorical_test", "n_dropped", "by", "empty_groups", "no_sd",
    "test", "n_groups", "statistics", "n", "reliability"
  ),
  factor_cor = c(
    "method", "nfactors", "rotation", "n", "estimator", "missing",
    "structural", "group_n"
  ),
  fit = c(
    "n", "estimator", "scaled", "robust_indices", "robust_kind", "missing",
    "abbreviations", "change", "change_from", "difference_test", "n_text", "starred",
    "refit", "changes_left_out", "untested"
  ),
  htest = c(
    "from_object", "kind", "null_values", "test", "n_tests", "one_sample",
    "paired", "var_equal", "mu", "trim", "method", "method_names",
    "alternative", "effect_size", "effect_size_header", "predictor", "block",
    "pair", "abbreviations", "starred", "bolded", "equivalence", "studies",
    "n"
  ),
  htest_stack = c(
    "records", "abbreviations", "starred", "bolded"
  ),
  iv_tests = c(
    "tests"
  ),
  loadings = c(
    "method", "rotation", "oblique", "nfactors", "min_loading",
    "bold_max", "abbreviations",
    "variance", "n", "estimator", "missing", "fixed_zero", "group_n",
    "group_equal", "group_partial", "standardize", "se",
    "bootstrap"
  ),
  medsens = c(
    "rho_by", "any_missing", "abbreviations"
  ),
  meta = c(
    "studies", "weights", "k", "moderators", "measure_name",
    "header", "transform", "transformed", "bounded", "method", "multilevel",
    "t_test", "int_only", "pooled", "heterogeneity", "ci", "models",
    "model_labels"
  ),
  meta_fit = c(
    "metrics", "method", "int_only", "multilevel", "f_test", "ci", "records",
    "labels"
  ),
  meta_subgroups = c(
    "subgroup", "tau2", "method", "t_test", "measure_name", "transform",
    "transformed", "int_only", "q", "tau2_common", "n_missing", "ci"
  ),
  # A list of models, one for each outcome
  modelbased_outcomes = c(
    "records", "outcomes", "contrast", "abbreviations", "starred", "bolded"
  ),
  n_factors = c(
    "layout", "unit", "consensus", "consensus_methods", "n_methods", "bolded",
    "variance"
  ),
  parameters = c(
    "headers", "abbreviations", "vcov", "df_method", "thresholds",
    "components", "residual", "multinomial", "count_zero", "meta", "gam", "n",
    "model_sentences", "weighting", "robust_low", "robust_low_clusters",
    "equivalence", "starred", "bolded", "performance_starred",
    "changes_left_out", "refit", "untested"
  ),
  publication_bias = c(
    "methods", "header", "measure_name", "transformed", "t_test", "pooled",
    "bounded", "k", "details", "has_estimate", "ci"
  ),
  reliability = c(
    "level", "n", "scales", "one_scale", "reversed", "binary", "omega", "ci",
    "score", "flag", "min_item_total"
  ),
  sem = c(
    "percentile_ci", "standardize", "n", "estimator", "se", "bootstrap",
    "missing", "fixed", "abbreviations", "starred", "bolded", "group_n",
    "group_equal", "group_partial", "cross_group_defined", "first_group",
    "absent_paths"
  ),
  model = c(
    "n", "vcov", "df_method", "thresholds", "components", "residual",
    "multinomial", "count_zero", "meta", "gam", "model_sentences",
    "weighting", "robust_low", "robust_low_clusters", "equivalence",
    "random_abbreviations"
  ),
  model_anova = c(
    "n", "ss_type", "contrasts", "model_sentences"
  )
)
# (These tables start as tables of parameters)
note_fields$modelbased <- unique(c(
  note_fields$parameters,
  c(
    "marginaleffects", "probability_outcome", "kind", "response", "transformation", "coef_name",
    "estimate", "held", "held_values", "probability", "averaged", "link",
    "predict", "p_adjust", "ci_adjust", "trend", "trend_values", "moderators",
    "contrast_vars", "contrast_values", "johnson_neyman", "emmeans",
    "effect_size", "equivalence", "letters", "within_outcome",
    "level_values", "means_transformation", "category", "named_contrasts",
    "slopes_of"
  )
))

#' Make a note record
#' @param table kind of table, a name of `note_fields`
#' @param ... the fields. Those that are `NULL` are the same as missing ones.
#' @param call the user's call, for errors
#' @returns list of class `apa7_note_record`. Reading or changing a field that
#'   its kind of table does not have is an error. (`$` on a plain list would
#'   give a field with a longer name instead, such as `n_dropped` for `n`.)
#' @keywords internal
#' @noRd
note_record <- function(table, ..., call = rlang::caller_env()) {
  fields <- rlang::list2(...)
  if (!rlang::is_string(table) || !(table %in% names(note_fields))) {
    cli::cli_abort("{.arg table} must be a kind of table in {.code note_fields}.", .internal = TRUE, call = call)
  }
  check_note_fields(names(fields) %||% rep("", length(fields)), table, call = call)
  structure(c(list(table = table), fields), class = "apa7_note_record")
}

check_note_fields <- function(fields, table, call = rlang::caller_env()) {
  unknown <- setdiff(fields, c("table", note_fields[[table]]))
  if (length(unknown) > 0) {
    cli::cli_abort(
      c(
        "Note records of {.val {table}} have no field {.val {unknown}}.",
        i = "Add it to {.code note_fields} (R/note_records.R), and write its sentence."
      ),
      .internal = TRUE,
      call = call
    )
  }
  if (anyDuplicated(fields)) {
    cli::cli_abort("The field {.val {fields[duplicated(fields)]}} is given more than once.", .internal = TRUE, call = call)
  }
}

#' @export
#' @noRd
`$.apa7_note_record` <- function(x, name) {
  check_note_fields(name, .subset2(x, "table"), call = rlang::caller_env())
  .subset2(x, name)
}

#' @export
#' @noRd
`[[.apa7_note_record` <- function(x, i, ...) {
  if (is.character(i)) {
    check_note_fields(i, .subset2(x, "table"), call = rlang::caller_env())
  }
  .subset2(x, i)
}

#' @export
#' @noRd
`$<-.apa7_note_record` <- function(x, name, value) {
  x[[name]] <- value
  x
}

#' @export
#' @noRd
`[[<-.apa7_note_record` <- function(x, i, value) {
  fields <- unclass(x)
  if (identical(i, "table")) {
    check_note_fields(names(fields), value, call = rlang::caller_env())
  } else {
    check_note_fields(i, fields$table, call = rlang::caller_env())
  }
  fields[[i]] <- value
  structure(fields, class = "apa7_note_record")
}
