# Parameter tables of lists of models ----

#' @export
#' @rdname apa_parameters
apa_parameters.list <- function(
  fit,
  predictor_parameters = NULL,
  starred = "deltaR2",
  bolded = NA,
  column_formats = NULL,
  t_with_df = TRUE,
  performance_parameters = c("R2", "deltaR2"),
  performance_layout = c("rows", "columns"),
  models = c("rows", "columns"),
  ...,
  predictor_headings = NULL,
  labels = NULL
) {
  local_call_labels(labels, column_formats, fit)
  # Several lists of models (e.g., one for each outcome)
  if (are_sequences(fit)) {
    args <- list(
      predictor_parameters = predictor_parameters,
      bolded = bolded,
      column_formats = column_formats,
      t_with_df = t_with_df,
      performance_layout = match.arg(performance_layout),
      models = match.arg(models),
      ...,
      labels = labels
    )
    # (Their defaults depend on the models)
    if (!missing(starred)) args["starred"] <- list(starred)
    if (!missing(performance_parameters)) args["performance_parameters"] <- list(performance_parameters)
    return(parameters_sequences(fit, args$models == "columns", predictor_headings, args))
  }
  if (!is.null(predictor_headings)) {
    predictor_headings <- check_predictor_headings(predictor_headings)
  }
  # rms models are refit as the models whose tables apa7 makes
  fit <- rms_refits(fit)
  # The tests of robust mixed models use the degrees of freedom of the
  # coefficients
  call <- rlang::current_env()
  fit <- lapply(fit, \(m) {
    if (inherits(m, "rlmerMod")) set_rlmer_ci_method(m, list(...)[["ci_method"]], call = call) else m
  })
  stop_rqs_list(fit)
  stop_tobit_list(fit)
  # The tables of the models know that they are in a list (e.g., so that
  # their notes leave out values that differ between models)
  old_in_list <- the$in_model_list
  the$in_model_list <- TRUE
  on.exit(the$in_model_list <- old_in_list, add = TRUE)
  # Prevent warnings
  Model <- NULL
  stop_multivariate_list(fit)
  performance_layout <- match.arg(performance_layout)
  side_by_side <- match.arg(models) == "columns"
  if (side_by_side && performance_layout == "columns") {
    cli::cli_abort(c(
      "{.code performance_layout = \"columns\"} does not work with {.code models = \"columns\"}.",
      i = "The fit statistics of models that are side by side go in rows below the coefficients."
    ))
  }
  performance_missing <- missing(performance_parameters)
  starred_missing <- missing(starred)

  # Mixed models also show the conditional R2 and its change by default
  if (
    missing(performance_parameters) &&
      all(purrr::map_lgl(fit, \(m) has_conditional_r2(m) || is_mice_mixed(m)))
  ) {
    performance_parameters <- c(
      "R2",
      "deltaR2",
      "R2_conditional",
      "deltaR2_conditional"
    )
  }

  # Models without a valid R2, or without nested tests, have statistics of
  # their own and no stars (R/model_kinds.R)
  column_defaults <- list_column_defaults(fit)
  if (!is.null(column_defaults)) {
    if (performance_missing) {
      performance_parameters <- column_defaults
    }
    if (starred_missing) {
      starred <- NA
    }
  }

  # In rows, each kind of model has its own default statistics, with the test
  # of the change starred (CONVENTIONS.md, TAB-7)
  row_defaults <- if (performance_layout == "rows" && performance_missing) {
    list_row_defaults(fit)
  }
  if (!is.null(row_defaults)) {
    performance_parameters <- c(row_defaults$fit, row_defaults$extra)
    if (starred_missing) {
      starred <- NA
    }
  }
  # Models of different kinds, outcomes, or samples have no changes in fit
  # (TAB-7)
  unlike <- why_not_comparable(fit)
  test_left_out <- FALSE
  if (!is.null(unlike)) {
    test_left_out <- !is.null(row_defaults$test) ||
      any(setdiff(change_metrics, "df") %in% performance_parameters)
    row_defaults$test <- NULL
    performance_parameters <- setdiff(performance_parameters, change_metrics)
    if (test_left_out) {
      warn_different_cases(unlike)
    }
    if (starred_missing) {
      starred <- NA
    }
  }

  # List names label the models ("Model 1", ... if unnamed)
  names(fit) <- model_names(fit)
  # The tests of pooled mixed models use the degrees of freedom of the
  # coefficients
  call <- rlang::current_env()
  ci_method <- list(...)[["ci_method"]]
  fit <- lapply(fit, \(m) {
    if (is_mice_mixed(m)) set_mice_ci_method(m, ci_method, call = call) else m
  })
  # (Not purrr::map(), whose errors do not name the user's call, CODE-2)
  model_tables <- lapply(
    rlang::set_names(seq_along(fit), names(fit)),
    \(i) {
      args <- list(
        fit[[i]],
        column_formats = column_formats,
        t_with_df = FALSE,
        starred = starred,
        bolded = bolded,
        ...
      )
      # Models side by side have fewer columns by default
      if (side_by_side && is.null(predictor_parameters)) {
        predictor_parameters <- narrow_parameters(fit[[i]])
      }
      # If NULL, use the default predictor_parameters of each model's method
      if (!is.null(predictor_parameters)) {
        args$predictor_parameters <- predictor_parameters
      }
      rlang::try_fetch(
        do.call("apa_parameters", args),
        error = \(cnd) {
          cli::cli_abort("The table of {.val {names(fit)[i]}} could not be made.", parent = cnd, call = call)
        }
      )
    }
  )
  if (side_by_side) {
    model_tables <- share_fixed_heading(model_tables)
  }
  if (!is.null(predictor_headings) || isTRUE(the$in_model_sequences)) {
    keys <- lapply(seq_along(fit), \(i) predictor_keys(model_tables[[i]], fit[[i]]))
  }
  if (!is.null(predictor_headings)) {
    heading_rows <- find_predictors(predictor_headings, keys, call = call)
    if (!side_by_side) {
      for (i in seq_along(fit)) {
        model_tables[[i]] <- add_predictor_headings(model_tables[[i]], heading_rows[[i]], keys[[i]]$label)
      }
    }
  }
  d_fit <- dplyr::bind_rows(model_tables, .id = "Model")

  # Each model was aligned separately; re-align values across all models.
  # Skip Model and the variable-name column that follows it.
  value_columns <- setdiff(colnames(d_fit), colnames(d_fit)[1:2])
  d_fit <- d_fit |>
    dplyr::mutate(
      dplyr::across(
        dplyr::all_of(value_columns) & dplyr::where(is.character),
        realign_values
      )
    )

  # The tests use the standard errors of the coefficients
  dots <- list(...)
  use_vcov <- tests_use_vcov(fit, dots[["vcov"]], dots[["vcov_args"]])

  show_performance <- !(is.null(performance_parameters) ||
    length(performance_parameters) == 0 ||
    all(is.na(performance_parameters)))
  # Rows of models without fit statistics may still have tests (e.g., pooled
  # glm analyses after multiple imputation)
  if (!show_performance && !is.null(row_defaults$test)) {
    show_performance <- TRUE
  }
  note_formats <- column_formats
  changes <- NULL
  test_failed <- FALSE
  # The tests in rows give their own warning below
  compare_models <- function(...) {
    withCallingHandlers(
      apa_performance_comparison(...),
      apa7_few_imputations = function(w) {
        if (performance_layout == "rows") rlang::cnd_muffle(w)
      },
      apa7_test_failed = function(w) {
        if (performance_layout == "rows") rlang::cnd_muffle(w)
      }
    )
  }
  if (show_performance) {
    comparison <- compare_models(
      fit,
      metrics = performance_parameters,
      starred = starred,
      vcov = if (use_vcov) dots[["vcov"]],
      vcov_args = dots[["vcov_args"]],
      se = if (tests_have_se(fit)) dots[["se"]],
      labels = labels
    )
    note_formats <- attr(comparison, "column_formats", exact = TRUE) %||% column_formats
    # The first model has no change to report (apa_performance_comparison()
    # gives its R2 as its change, which is blank here only when starred)
    # (The difference in ELPD is from the best model, not the previous one)
    change_columns <- setdiff(
      grep("^&Delta;", colnames(comparison), value = TRUE),
      if (!is.null(note_formats[["ELPD_diff"]])) note_formats[["ELPD_diff"]]@header
    )
    if (length(change_columns) > 0 && nrow(comparison) > 0) {
      comparison[1, change_columns] <- NA
    }
    if (performance_layout == "rows") {
      # The labels of the parameters are formatted here, so that the labels
      # of the statistics (e.g., "*R*^2^") are not formatted as variable names
      # Those of some models are finished (e.g., of mixed models, whose indents
      # the formatter would remove).
      unfinished <- rep(
        purrr::map_lgl(model_tables, \(x) is.null(attr(x, "no_format_columns", exact = TRUE))),
        purrr::map_int(model_tables, nrow)
      )
      if (any(unfinished)) {
        label_format <- (column_formats %||% the$column_formats)[[colnames(d_fit)[2]]]
        if (!is.null(label_format)) {
          labels <- d_fit[[2]]
          filled <- unfinished & !is.na(labels) & labels != ""
          indent <- sub("^(\u2003*).*$", "\\1", labels[filled])
          labels[filled] <- paste0(indent, label_format@formatter(labels[filled]))
          d_fit[[2]] <- labels
        }
      }
      tests <- NULL
      if (!is.null(row_defaults$test)) {
        changes <- withCallingHandlers(
          change_tests(
            unname(fit),
            row_defaults$test,
            se = list(...)$se %||% "nid",
            vcov = if (use_vcov) dots[["vcov"]],
            vcov_args = dots[["vcov_args"]]
          ),
          apa7_test_failed = function(w) test_failed <<- TRUE
        )
        if (row_defaults$test == "mice") {
          withCallingHandlers(
            warn_few_imputations(changes$df2, fit),
            apa7_few_imputations = function(w) test_failed <<- TRUE
          )
        }
        tests <- test_rows(changes, names(fit), row_defaults$test)
        if (side_by_side) {
          tests <- shared_test_rows(tests, separate = isTRUE(the$in_model_sequences))
        }
      }
      extra_headers <- vapply(
        row_defaults$extra,
        \(m) {
          f <- note_formats[[m]] %||% the$columns[[m]]
          if (is.null(f)) m else f@header
        },
        character(1)
      )
      d_fit <- performance_rows(d_fit, comparison, tests = tests, after_tests = extra_headers)
      if (!side_by_side) {
        d_fit <- d_fit |>
          flextable::as_grouped_data(groups = "Model") |>
          dplyr::mutate(dplyr::across(.cols = dplyr::where(is.character), \(x) dplyr::replace_values(x, from = NA, to = "")))
      }
    } else {
      d_fit <- d_fit |>
        flextable::as_grouped_data(groups = "Model") |>
        dplyr::left_join(
          comparison,
          by = dplyr::join_by(Model)
        ) |>
        dplyr::mutate(dplyr::across(.cols = dplyr::where(is.character), \(x) dplyr::replace_values(x, from = NA, to = "")))
    }
  }

  # Labels of each model's table were formatted when it was made
  labels_done <- (show_performance && performance_layout == "rows") ||
    any(purrr::map_lgl(model_tables, \(x) !is.null(attr(x, "no_format_columns", exact = TRUE))))
  if (side_by_side) {
    d_fit <- models_in_columns(d_fit, names(fit), purrr::map_int(model_tables, nrow))
    n_parameters <- attr(d_fit, "n_parameters", exact = TRUE)
    attr(d_fit, "n_parameters") <- NULL
    # The row of a model without coefficients has nothing in any column
    is_empty <- tolower(d_fit[[1]]) == tolower(no_predictors_label) &
      rowSums(d_fit[-1] != "") == 0
    d_fit <- d_fit[!is_empty, ]
    if (!is.null(predictor_headings)) {
      d_fit <- add_predictor_headings(d_fit, heading_groups(predictor_headings, heading_rows), unlist(lapply(keys, \(k) k$label)))
      labels_done <- TRUE
    }
  }
  # What the table of several lists of models needs to know of each
  if (isTRUE(the$in_model_sequences)) {
    attr(d_fit, "sequence_layout") <- list(
      keys = keys,
      n_parameters = if (side_by_side) n_parameters - sum(is_empty)
    )
  }
  if (labels_done) {
    attr(d_fit, "no_format_columns") <- colnames(d_fit)[if (side_by_side) 1 else 2]
  }

  shown <- if (show_performance) shown_statistics(performance_parameters, comparison, note_formats)
  record <- merge_parameters_note_records(
    label_prior_sentences(
      purrr::map(model_tables, \(x) attr(x, "apa_note", exact = TRUE)),
      names(fit)
    ),
    performance = shown,
    # (Models without the starred statistic, e.g., glmrob, have no stars)
    performance_starred = any(starred %in% shown),
    column_formats = note_formats
  )
  record <- add_rms_note_sentences(record, fit)
  record$model_sentences <- drop_shorter_random_sentence(record$model_sentences)
  # The test rows are defined, and their stars explained
  # (There are none if the models cannot be tested)
  if (show_performance && performance_layout == "rows" && !is.null(row_defaults$test) && NROW(tests) > 0) {
    mixed <- all(purrr::map_lgl(fit, has_random_effects))
    record$abbreviations <- combine_abbreviations(
      record$abbreviations,
      test_row_definition(
        row_defaults$test,
        mixed,
        fixed_effects = all(purrr::map_lgl(fit, has_absorbed_fixed_effects)),
        first = is.null(changes) || !is.na(changes$statistic[1]),
        no_constant = null_has_no_predictors(fit[[1]], row_defaults$test, if (use_vcov) dots[["vcov"]], dots[["vcov_args"]]),
        vcov = use_vcov,
        ignores_vcov = tests_ignore_vcov(fit, dots[["vcov"]], dots[["vcov_args"]])
      )
    )
    record$performance_starred <- TRUE
  }
  # (Also in lists without fit statistics, e.g., of multivariate models)
  record$changes_left_out <- if (test_left_out) unlike
  if (show_performance) {
    # (Wald tests with vcov use the models as they were fit)
    record$refit <- list_refit(fit, comparison, if (!use_vcov) changes)
    if (!test_left_out && !is.null(row_defaults$test %||% changes)) {
      record$untested <- c(
        random_effects_differ_sentence(fit), weights_differ_sentence(fit), logistf_untested_sentence(fit),
        rlmer_untested_sentence(fit)
      )
      if (is.null(record$untested) && !test_failed && !is.null(changes)) {
        record$untested <- not_nested_sentence(changes, names(fit))
      }
    }
  }
  attr(d_fit, "apa_note") <- record
  # bind_rows() keeps the first model's values, which are not the list's (RET-3)
  attr(d_fit, "apa7_text") <- text_parts(
    names(fit),
    purrr::map(model_tables, \(x) attr(x, "apa7_text", exact = TRUE)),
    n_rows = nrow(d_fit),
    fit = if (show_performance) list_fit_text(fit, comparison, column_formats, changes, row_defaults$test)
  )
  as_apa7_tbl(d_fit)
}

#' Which of the requested fit statistics does a list of models show?
#' @param comparison the list's `apa_performance_comparison()` table
#' @returns the names of the statistics that at least one model has, so that
#'   the note does not define others
#' @keywords internal
#' @noRd
shown_statistics <- function(statistics, comparison, column_formats = NULL) {
  statistics <- statistics[!is.na(statistics)]
  formats <- column_formats %||% the$column_formats
  has_values <- purrr::map_lgl(statistics, \(m) {
    header <- if (is.null(formats[[m]])) m else formats[[m]]@header
    values <- comparison[[header]]
    !is.null(values) && any(!is.na(values) & trimws(values) != "")
  })
  statistics[has_values]
}
