# Parameter tables of several lists of models ----

#' Tables of several lists of models (e.g., one for each outcome) in one
#'
#' Each list is a table of its own, with its own tests of the change in fit, so
#' that models are never compared across lists.
#' @param model_lists named list of lists of models
#' @param args arguments of `apa_parameters.list()` that the user gave
#' @keywords internal
#' @noRd
parameters_sequences <- function(model_lists, side_by_side, predictor_headings, args, call = rlang::caller_env()) {
  labels <- sequence_labels(model_lists, call = call)
  old <- the$in_model_sequences
  the$in_model_sequences <- TRUE
  on.exit(the$in_model_sequences <- old, add = TRUE)
  if (!is.null(predictor_headings)) {
    predictor_headings <- check_predictor_headings(predictor_headings, call = call)
    # (Side by side, headings go in the table of every list)
    if (!side_by_side) args$predictor_headings <- predictor_headings
  }
  tables <- lapply(seq_along(model_lists), \(i) {
    models <- model_lists[[i]]
    rlang::try_fetch(
      rlang::inject(apa_parameters(models, !!!args)),
      error = \(cnd) {
        cli::cli_abort("The table of {.val {labels[i]}} could not be made.", parent = cnd, call = call)
      }
    )
  })
  layouts <- lapply(tables, attr, which = "sequence_layout", exact = TRUE)
  keys <- unlist(lapply(layouts, \(x) x$keys), recursive = FALSE)
  # A predictor must be in at least one model of one list
  the$in_model_sequences <- old
  heading_rows <- if (!is.null(predictor_headings)) find_predictors(predictor_headings, keys, call = call)

  if (side_by_side) {
    n <- vapply(layouts, \(x) as.integer(x$n_parameters), 1L)
    tables <- share_fixed_heading(tables, n)
    n <- vapply(seq_along(tables), \(i) attr(tables[[i]], "coefficient_rows", exact = TRUE) %||% n[i], 1L)
    d <- sequences_in_columns(tables, labels, n)
    if (!is.null(predictor_headings)) {
      d <- add_predictor_headings(d, heading_groups(predictor_headings, heading_rows), unlist(lapply(keys, \(k) k$label)))
    }
    attr(d, "no_format_columns") <- colnames(d)[1]
  } else {
    d <- sequences_in_rows(tables, labels)
    attr(d, "no_format_columns") <- colnames(d)[1:2]
  }
  attr(d, "apa_note") <- merge_parameters_sequence_records(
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

#' Names of the lists of models
#' @keywords internal
#' @noRd
sequence_labels <- function(model_lists, call = rlang::caller_env()) {
  labels <- names(model_lists) %||% rep("", length(model_lists))
  unnamed <- is.na(labels) | labels == ""
  labels[unnamed] <- paste("Sequence", which(unnamed))
  if (anyDuplicated(labels)) {
    cli::cli_abort("Each sequence of models needs its own name, but there are two named {.val {labels[duplicated(labels)][1]}}.", call = call)
  }
  labels
}

#' Tables of models side by side, under a spanner for each list (TAB-1)
#' @param n_parameters number of rows of each table above its fit statistics
#' @keywords internal
#' @noRd
sequences_in_columns <- function(tables, labels, n_parameters) {
  paths <- purrr::map2(tables, n_parameters, \(d, n) block_paths(d[[1]], n))
  rows <- merge_block_paths(paths)
  row_labels <- unlist(lapply(tables, \(d) d[[1]]))[match(rows, unlist(paths))]
  out <- tibble::tibble(row_labels, .name_repair = \(x) colnames(tables[[1]])[1])
  for (i in seq_along(tables)) {
    d <- tables[[i]]
    # (Underscores in names would make more spanners)
    spanner <- gsub("_", " ", labels[i], fixed = TRUE)
    at <- match(rows, paths[[i]])
    for (column in colnames(d)[-1]) {
      out[[paste0(spanner, "_", column)]] <- dplyr::coalesce(d[[column]][at], "")
    }
  }
  out
}

#' Tables of models in rows, under a heading for each list
#' @keywords internal
#' @noRd
sequences_in_rows <- function(tables, labels) {
  blocks <- purrr::map2(tables, labels, \(d, label) {
    d <- tibble::as_tibble(d)
    d[] <- lapply(d, as.character)
    filled <- !is.na(d$Model) & d$Model != ""
    d$Model[filled] <- paste0("\u2003", d$Model[filled])
    dplyr::bind_rows(tibble::tibble(Model = label), d)
  })
  # (Lists of different kinds of models can have different columns)
  columns <- unique(unlist(lapply(blocks[order(-lengths(blocks))], colnames)))
  d <- dplyr::bind_rows(blocks)[columns]
  # Each table was aligned separately
  d[-(1:2)] <- lapply(d[-(1:2)], \(x) {
    filled <- !is.na(x) & x != ""
    if (any(filled)) x[filled] <- realign_values(x[filled])
    x
  })
  d[] <- lapply(d, \(x) dplyr::coalesce(x, ""))
  d
}

#' Note record of the tables of several lists of models
#' @param records note records of the lists
#' @keywords internal
#' @noRd
merge_parameters_sequence_records <- function(records, labels) {
  names(records) <- labels
  # Sample sizes that already name models name the list first (NOTE-6)
  is_n <- function(x) grepl("^[*][Nk][*] = ", x)
  n <- lapply(records, \(r) c(r$n, r$model_sentences[is_n(r$model_sentences)]))
  names_models <- vapply(n, \(s) any(grepl("[(]Models? |[)] and |[)]; ", s)), NA)
  own_n <- NULL
  if (any(names_models) && length(unique(n)) > 1) {
    own_n <- mark_note_kind("n", unlist(purrr::map2(labels, n, \(label, s) if (length(s)) paste0(label, ": ", s))))
    records <- lapply(records, \(r) {
      r$n <- NULL
      r$model_sentences <- r$model_sentences[!is_n(r$model_sentences)]
      r
    })
  }
  out <- merge_parameters_note_records(label_prior_sentences(records, labels))
  if (!is.null(own_n)) out$n <- own_n
  out$performance_starred <- any(vapply(records, \(r) isTRUE(r$performance_starred), NA))
  out$refit <- unique(unlist(lapply(records, \(r) r$refit)))
  # Why changes or tests are missing: once if it is true of every list
  reasons <- lapply(unname(records), changes_left_out_sentence)
  if (length(unique(reasons)) == 1) {
    out$changes_left_out <- records[[1]]$changes_left_out
    out$untested <- records[[1]]$untested
  } else {
    out$untested <- unlist(purrr::map2(reasons, labels, \(s, label) if (length(s) > 0) paste0(label, ": ", s)))
  }
  out
}
