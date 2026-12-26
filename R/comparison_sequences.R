# The model that each model is compared with ----

#' Which model each model is compared with
#' @param compare_with the argument of apa_performance_comparison()
#' @param models list of models
#' @returns `NULL` for the previous model, or a list with the position of the
#'   model that each is compared with (`rows`, `NA` for the first model), how
#'   the note calls it (`from`), and whether the table names it (`named`)
#' @keywords internal
#' @noRd
resolve_compare_with <- function(compare_with, models, call = rlang::caller_env()) {
  if (identical(compare_with, "previous") || length(models) < 2) {
    return(NULL)
  }
  if (all(purrr::map_lgl(models, \(m) inherits(m, c("stanreg", "brmsfit"))))) {
    cli::cli_abort(
      "{.arg compare_with} does not work with Bayesian models, which are compared with the best model.",
      call = call
    )
  }
  k <- length(models)
  if (identical(compare_with, "first")) {
    return(list(rows = c(NA, rep(1L, k - 1)), from = "the first model", named = FALSE))
  }
  check_compare_with(compare_with, call = call)
  labels <- model_names(models, call = call)
  unknown <- setdiff(c(names(compare_with), compare_with), labels)
  if (length(unknown) > 0) {
    cli::cli_abort(
      c(
        "{.arg compare_with} names {cli::qty(unknown)}{?a model/models} not in the list: {.val {unknown}}.",
        i = "The models are {.val {labels}}."
      ),
      call = call
    )
  }
  rows <- c(NA, seq_len(k - 1))
  model <- match(names(compare_with), labels)
  reference <- match(compare_with, labels)
  late <- reference >= model
  if (any(late)) {
    cli::cli_abort(
      c(
        "A model can only be compared with one that is listed before it, but {.val {names(compare_with)[late][1]}} is to be compared with {.val {unname(compare_with)[late][1]}}.",
        i = "Change the order of the models, or {.arg compare_with}."
      ),
      call = call
    )
  }
  rows[model] <- reference
  list(rows = rows, from = "the comparison model", named = TRUE)
}

#' Stop unless `compare_with` is a value it can have
#' @keywords internal
#' @noRd
check_compare_with <- function(compare_with, call = rlang::caller_env()) {
  if (identical(compare_with, "previous") || identical(compare_with, "first")) {
    return(invisible(NULL))
  }
  ok <- is.character(compare_with) && !anyNA(compare_with) &&
    (length(compare_with) == 0 || rlang::is_named(compare_with)) &&
    !anyDuplicated(names(compare_with))
  if (!ok) {
    cli::cli_abort(
      "{.arg compare_with} must be {.val previous}, {.val first}, or names of models, named by the models to compare with them (e.g., {.code c(Strict = \"Metric\")}).",
      call = call
    )
  }
}

#' Replace the comparisons with the previous model by those with others
#'
#' Each pair is compared as a list of two models, before the columns are
#' formatted.
#' @param comparison the table of every model, from the same functions
#' @param references from `resolve_compare_with()`
#' @param make_table,opts how the table was made (see
#'   apa_performance_comparison())
#' @keywords internal
#' @noRd
compare_with_references <- function(comparison, models, references, make_table, opts) {
  rows <- references$rows
  for (i in which(!is.na(rows) & rows != seq_along(rows) - 1)) {
    pair <- models[c(rows[i], i)]
    table <- if (is.null(make_table)) {
      usual_comparison_table(pair, .models = pair, .opts = opts)
    } else {
      make_table(pair, opts)
    }
    data <- drop_invalid_tests(table$data, pair)
    columns <- union(change_metrics, c("statistic", "Pillai", "df1", "df2", "df_diff"))
    for (column in intersect(columns, colnames(comparison$data))) {
      comparison$data[[column]][i] <- if (column %in% colnames(data)) data[[column]][2] else NA
    }
    comparison$refit <- isTRUE(comparison$refit) || isTRUE(table$refit)
  }
  comparison
}

#' Column that names the model that each is compared with
#' @keywords internal
#' @noRd
add_compared_with <- function(d, references, labels) {
  if (!isTRUE(references$named)) {
    return(d)
  }
  compared <- labels[references$rows]
  compared[is.na(compared)] <- ""
  tibble::add_column(d, `Compared with` = compared, .after = "Model")
}

# Sequences of models ----

#' Is this a list of lists of models?
#' @keywords internal
#' @noRd
are_sequences <- function(models, call = rlang::caller_env()) {
  # (Fitted models have a class)
  is_list <- vapply(models, \(m) is.list(m) && !is.object(m), logical(1))
  if (length(models) == 0 || !any(is_list)) {
    return(FALSE)
  }
  if (!all(is_list)) {
    cli::cli_abort(
      "Give either models or lists of models, not both.",
      call = call
    )
  }
  empty <- lengths(models) == 0
  if (any(empty)) {
    cli::cli_abort("Each sequence needs models, but number {which(empty)[1]} has none.", call = call)
  }
  TRUE
}

#' Compare the models of each sequence, under headings
#' @param model_lists named list of lists of models (not `sequences`, which `se`
#'   would match partially)
#' @param compare_with,... arguments of apa_performance_comparison()
#' @keywords internal
#' @noRd
sequences_comparison <- function(model_lists, compare_with, ..., call = rlang::caller_env()) {
  labels <- names(model_lists) %||% rep("", length(model_lists))
  unnamed <- is.na(labels) | labels == ""
  labels[unnamed] <- paste("Sequence", which(unnamed))
  if (anyDuplicated(labels)) {
    cli::cli_abort("Each sequence of models needs its own name, but there are two named {.val {labels[duplicated(labels)][1]}}.", call = call)
  }
  first_models <- lapply(model_lists, \(s) s[[1]])
  is_lavaan <- vapply(first_models, inherits, logical(1), what = "lavaan")
  if (any(is_lavaan) != all(is_lavaan) || (!any(is_lavaan) && test_kinds(first_models) > 1)) {
    cli::cli_abort(
      c(
        "The sequences must have the same kind of model.",
        i = "Make a table for each kind."
      ),
      call = call
    )
  }

  # Names of models apply to every sequence that has them
  check_compare_with(compare_with, call = call)
  by_name <- !identical(compare_with, "previous") && !identical(compare_with, "first")
  names_of <- lapply(model_lists, model_names, call = call)
  if (by_name) {
    known <- unlist(names_of)
    unknown <- setdiff(names(compare_with), known)
    if (length(unknown) > 0) {
      cli::cli_abort(
        c(
          "{.arg compare_with} names {cli::qty(unknown)}{?a model/models} not in any sequence: {.val {unknown}}.",
          i = "The models are {.val {unique(known)}}."
        ),
        call = call
      )
    }
  }

  # (Not purrr::map(), which wraps errors, CODE-2)
  tables <- lapply(seq_along(model_lists), \(i) {
    with <- if (by_name) compare_with[names(compare_with) %in% names_of[[i]]] else compare_with
    apa_performance_comparison(model_lists[[i]], ..., compare_with = with)
  })

  blocks <- purrr::map2(tables, labels, \(d, label) {
    d <- tibble::as_tibble(d)
    d[] <- lapply(d, as.character)
    d$Model <- paste0("\u2003", d$Model)
    dplyr::bind_rows(tibble::tibble(Model = label), d)
  })
  # (A sequence that cannot be compared has fewer columns, so the order is
  # that of the one with the most)
  columns <- unique(unlist(lapply(blocks[order(-lengths(blocks))], colnames)))
  d <- dplyr::bind_rows(blocks)[columns]
  d[] <- lapply(d, \(x) realign_numbers(ifelse(is.na(x), "", x)))

  attr(d, "no_format_columns") <- colnames(d)
  attr(d, "column_formats") <- attr(tables[[1]], "column_formats", exact = TRUE)
  attr(d, "apa_note") <- merge_sequence_records(
    lapply(tables, attr, which = "apa_note", exact = TRUE),
    labels
  )
  text <- text_parts(labels, lapply(tables, attr, which = "apa7_text", exact = TRUE), nrow(d))
  if (!is.null(text)) {
    text$part_kind <- "sequence"
    attr(d, "apa7_text") <- text
  }
  as_apa7_tbl(d)
}

#' Pad the numbers of a column again, after tables are put together
#'
#' Each table's columns were padded to line up on the decimal point by
#' themselves. Columns with other text (e.g., intervals) are left as they are.
#' @param x character vector
#' @keywords internal
#' @noRd
realign_numbers <- function(x) {
  # Figure and other spaces that pad numbers
  bare <- gsub("[\u2002-\u200a]|&numsp;", "", x)
  stars <- regmatches(bare, regexpr("(\\^[^^]*\\^)?$", bare))
  numbers <- substring(bare, 1, nchar(bare) - nchar(stars))
  shown <- nzchar(numbers)
  if (!any(shown) || !all(grepl("^[<>]?[-\u2212]?[0-9,]*[.]?[0-9]*$", numbers[shown]))) {
    return(x)
  }
  x[shown] <- paste0(align_chr(numbers[shown], format_numeric_character = FALSE), stars[shown])
  x
}

#' Note record of a table of sequences
#' @param records note records of the sequences (kind `"fit"`)
#' @param labels names of the sequences
#' @keywords internal
#' @noRd
merge_sequence_records <- function(records, labels) {
  pick <- function(field) unique(unlist(purrr::map(records, \(r) r[[field]])))
  out <- merge_fit_note_records(records)
  out$abbreviations <- combine_abbreviations(unlist(unname(purrr::map(records, \(r) r$abbreviations))))
  out$change <- any(purrr::map_lgl(records, \(r) isTRUE(r$change)))
  out$change_from <- pick("change_from")
  out$difference_test <- pick("difference_test")
  out$starred <- any(purrr::map_lgl(records, \(r) isTRUE(r$starred)))
  out$refit <- pick("refit")

  # The sample size of each sequence, once if they share it (NOTE-6)
  is_n <- function(x) grepl("^[*][Nk][*] = ", x)
  texts <- purrr::map(records, \(r) {
    n <- r$n[!is.na(r$n)]
    r$n_text %||% if (length(n) == 1) n_sentence(n)
  })
  by_sequence <- purrr::map_chr(texts, \(s) c(s[is_n(s)], NA_character_)[1])
  n <- if (all(is.na(by_sequence))) {
    NULL
  } else if (length(unique(by_sequence)) == 1) {
    by_sequence[1]
  } else if (!any(grepl("(", by_sequence, fixed = TRUE))) {
    combined_n_sentence(by_sequence, labels)
  } else {
    has_n <- !is.na(by_sequence)
    mark_note_kind("n", paste0(labels[has_n], ": ", by_sequence[has_n]))
  }
  out$n_text <- c(unique(unlist(purrr::map(texts, \(s) s[!is_n(s)]))), n)

  # Why changes or tests are missing: once if it is true of every sequence
  reasons <- purrr::map(records, changes_left_out_sentence)
  if (length(unique(reasons)) == 1) {
    out$changes_left_out <- records[[1]]$changes_left_out
    out$untested <- records[[1]]$untested
  } else {
    out$untested <- unlist(purrr::map2(reasons, labels, \(s, label) {
      if (length(s) > 0) paste0(label, ": ", s)
    }))
  }
  out
}
