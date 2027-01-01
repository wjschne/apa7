# Several outcomes, with a model for each, in apa_means(), apa_contrasts(), and
# apa_slopes() ----

#' Is `fit` a list of models (and not a model, or the output of a package)?
#' @keywords internal
#' @noRd
is_outcome_list <- function(fit) {
  is.list(fit) && !is.object(fit) && length(fit) > 0
}

#' Stop if outcomes should be side by side, but there is only one
#' @param example code that works
#' @keywords internal
#' @noRd
stop_single_outcome <- function(outcomes, example, call = rlang::caller_env()) {
  if (outcomes == "columns") {
    cli::cli_abort(c(
      "{.code outcomes = \"columns\"} needs a list of models, one for each outcome.",
      i = "For example, {.code {example}}."
    ), call = call)
  }
}

#' The table of each model in a list, and what is needed to combine them
#' @param models list of models, or of outputs that the function takes
#' @param one function that makes the table of one of them
#' @param what `"means"`, `"contrasts"`, or `"slopes"`, for error messages
#' @returns list with the unformatted tables (`raw`), the note records
#'   (`records`), and the names (`outcomes`) of the models
#' @keywords internal
#' @noRd
outcome_tables <- function(models, one, what, call = rlang::caller_env()) {
  given <- names(models) %||% rep("", length(models))
  given[is.na(given)] <- ""

  # Each outcome is computed as in a table of its own
  old <- the$modelbased_keep_raw
  the$modelbased_keep_raw <- TRUE
  on.exit(the$modelbased_keep_raw <- old, add = TRUE)
  # (Not purrr::map(), which wraps errors, CODE-2)
  tables <- lapply(seq_along(models), \(i) {
    rlang::try_fetch(
      one(models[[i]]),
      error = \(e) {
        name <- if (given[i] == "") paste("model", i) else given[i]
        cli::cli_abort("The {what} of {.val {name}} could not be shown.", parent = e, call = call)
      }
    )
  })
  raw <- lapply(tables, attr, "apa7_modelbased_raw", exact = TRUE)
  records <- lapply(tables, attr, "apa_note", exact = TRUE)
  outcomes <- outcome_labels(given, records, call = call)
  stop_different_outcomes(raw, records, outcomes, what = what, call = call)
  list(raw = raw, records = records, outcomes = outcomes)
}

#' Contrast table of several outcomes
#' @param models list of models, or of outputs that apa_contrasts() takes
#' @param one function that makes the table of one of them
#' @param contrasts `"rows"` or `"columns"`
#' @keywords internal
#' @noRd
contrast_outcomes <- function(models, one, contrasts, starred, bolded, call = rlang::caller_env()) {
  computed <- outcome_tables(models, one, what = "contrasts", call = call)
  raw <- computed$raw
  records <- computed$records
  outcomes <- computed$outcomes

  rows <- vapply(raw, \(x) nrow(x$d_b), integer(1))
  outcome <- rep(seq_along(raw), rows)
  d_b <- dplyr::bind_rows(lapply(raw, \(x) x$d_b))
  es <- if (any(vapply(raw, \(x) !is.null(x$es), logical(1)))) {
    dplyr::bind_rows(lapply(raw, \(x) {
      es <- x$es %||% tibble::tibble(d = NA_real_, CI_low = NA_real_, CI_high = NA_real_)[rep(1, nrow(x$d_b)), ]
      tibble::as_tibble(as.list(es)[c("d", "CI_low", "CI_high")])
    }))
  }
  headings <- unlist(lapply(seq_along(raw), \(i) {
    own <- raw[[i]]$heading
    if (is.null(own)) rep(outcomes[i], rows[i]) else paste0(outcomes[i], ", ", own)
  }))
  has_headings <- any(vapply(raw, \(x) !is.null(x$heading), logical(1)))
  labels <- unique(d_b$Parameter)
  first_header <- unique(vapply(raw, \(x) x$first_header, character(1)))
  if (length(first_header) > 1) {
    first_header <- "Contrast"
  }

  # The rows of every outcome are formatted together, so that they line up
  format_rows <- function(i, columns = raw[[1]]$predictor_parameters) {
    tbl <- format_outcome_rows(d_b[i, ], raw, columns, starred, bolded)
    out <- list(
      tbl = tbl,
      text = attr(tbl, "apa7_text", exact = TRUE),
      record = attr(tbl, "apa_note", exact = TRUE)
    )
    if (is.null(es)) out else add_contrast_effect_sizes(tbl, out$text, out$record, es[i, ], raw[[1]]$ci)
  }

  all_rows <- format_rows(seq_len(nrow(d_b)))
  text <- all_rows$text
  one_contrast <- all(rows == 1) && !has_headings && length(labels) == 1
  if (contrasts == "columns") {
    if (has_headings) {
      cli::cli_abort(c(
        "{.code contrasts = \"columns\"} does not work with {.arg by} or with models of outcome categories.",
        i = "Use {.code contrasts = \"rows\"}, or a table for each level."
      ), call = call)
    }
    same <- vapply(raw, \(x) setequal(x$d_b$Parameter, raw[[1]]$d_b$Parameter), logical(1))
    if (!all(same)) {
      cli::cli_abort(c(
        "With {.code contrasts = \"columns\"}, every model must have the same contrasts.",
        x = "Those of {.val {outcomes[!same][1]}} differ from those of {.val {outcomes[1]}}.",
        i = "Use {.code contrasts = \"rows\"}."
      ), call = call)
    }
    shown <- intersect(c("Parameter", "Estimate", "p", "p_equivalence"), raw[[1]]$predictor_parameters)
    parts <- lapply(labels, \(label) format_rows(which(d_b$Parameter == label), shown))
    columns <- purrr::map2(parts, labels, \(part, label) {
      keep <- setdiff(colnames(part$tbl), c(colnames(part$tbl)[1], grep("CI for", colnames(part$tbl), value = TRUE)))
      # d comes after the difference
      keep <- c(keep[1], intersect("*d*", keep), setdiff(keep[-1], "*d*"))
      # (Underscores in the name would make more spanners, TAB-1)
      stats::setNames(
        as.list(part$tbl)[keep],
        paste0(gsub("_", " ", label, fixed = TRUE), "_", keep)
      )
    })
    tbl <- tibble::as_tibble(c(list(Outcome = outcomes), unlist(columns, recursive = FALSE)))
    record <- parts[[1]]$record
    marked <- \(name) any(vapply(parts, \(x) isTRUE(x$record[[name]]), logical(1)))
    record$starred <- marked("starred")
    record$bolded <- marked("bolded")
    # The intervals are not shown
    records <- lapply(records, \(r) {
      r$ci_adjust <- NULL
      if (!is.null(r$effect_size)) r$effect_size$test_ci <- TRUE
      r
    })
    text$heading <- outcomes[outcome]
  } else {
    tbl <- all_rows$tbl
    record <- all_rows$record
    if (one_contrast) {
      tbl[[1]] <- outcomes
      colnames(tbl)[1] <- "Outcome"
      text$labels <- outcomes
      text$parameters <- outcomes
    } else {
      tbl <- add_heading_rows(tbl, headings)
      colnames(tbl)[1] <- first_header
      text$heading <- text_clean(headings)
    }
  }
  names <- vapply(raw, \(x) x$response %||% NA_character_, character(1))
  if (is.null(text$heading)) {
    text$names <- names
  } else if (!has_headings) {
    text$heading_names <- names[outcome]
  }
  text$n_rows <- nrow(tbl)

  attr(tbl, "apa_note") <- note_record(
    "modelbased_outcomes",
    records = records,
    outcomes = outcomes,
    contrast = if (one_contrast && contrasts == "rows") c(first_header, labels),
    abbreviations = combine_abbreviations(
      record$abbreviations,
      unlist(lapply(unname(raw), \(x) x$shortcut_abbreviations))
    ),
    starred = record$starred,
    bolded = record$bolded
  )
  attr(tbl, "no_format_columns") <- if (contrasts == "columns") colnames(tbl) else colnames(tbl)[1]
  attr(tbl, "apa7_text") <- text
  as_apa7_tbl(tbl)
}

#' Format rows of several outcomes together, so that they line up
#' @param d_b unformatted rows
#' @param raw list of unformatted tables, for the column formats
#' @param columns columns to show
#' @keywords internal
#' @noRd
format_outcome_rows <- function(d_b, raw, columns, starred, bolded) {
  # (Stars and bold only in columns that are shown)
  shown <- \(x) if (length(x) == 0 || anyNA(x)) NA else intersect(c(x, if ("Coefficient" %in% x) "Estimate"), columns)
  format_apa_parameters(
    d_b,
    predictor_parameters = columns,
    starred = shown(starred),
    bolded = shown(bolded),
    column_formats = raw[[1]]$column_formats,
    t_with_df = TRUE,
    text = list(kind = "estimates")
  )
}

#' Table of the means or slopes of several outcomes
#' @inheritParams outcome_tables
#' @param layout `"rows"` (a heading for each outcome) or `"columns"` (side by
#'   side)
#' @keywords internal
#' @noRd
estimate_outcomes <- function(models, one, what, layout, starred, bolded, call = rlang::caller_env()) {
  computed <- outcome_tables(models, one, what = what, call = call)
  raw <- computed$raw
  records <- computed$records
  outcomes <- computed$outcomes
  columns <- raw[[1]]$predictor_parameters
  estimate_header <- raw[[1]]$column_formats$Estimate@header

  rows <- vapply(raw, \(x) nrow(x$d_b), integer(1))
  outcome <- rep(seq_along(raw), rows)
  d_b <- dplyr::bind_rows(lapply(raw, \(x) x$d_b))
  marks <- unlist(lapply(raw, \(x) x$letters))
  own_headings <- unlist(lapply(raw, \(x) x$heading %||% rep(NA_character_, nrow(x$d_b))))
  headings <- ifelse(is.na(own_headings), outcomes[outcome], paste0(outcomes[outcome], ", ", own_headings))
  first_header <- unique(vapply(raw, \(x) x$first_header, character(1)))
  if (length(first_header) > 1) {
    first_header <- if (what == "means") "Group" else "Predictor"
  }

  format_rows <- function(i, columns) {
    tbl <- format_outcome_rows(d_b[i, ], raw, columns, starred, bolded)
    if (!is.null(marks)) {
      tbl[[estimate_header]] <- add_mean_letters(tbl[[estimate_header]], marks[i])
    }
    tbl
  }
  all_rows <- format_rows(seq_len(nrow(d_b)), columns)
  text <- attr(all_rows, "apa7_text", exact = TRUE)
  formatted <- list(all_rows)
  # An average slope needs no heading: the note names the predictor
  one_slope <- all(rows == 1) && all(vapply(records, \(r) {
    r$kind == "slopes" && is.null(r$marginaleffects) && length(r$moderators) == 0
  }, logical(1)))

  if (layout == "columns") {
    aligned <- align_outcome_rows(raw, outcomes, what = what, call = call)
    for (i in seq_along(records)) {
      records[[i]]$level_values <- aligned$level_values[[i]]
    }
    shown <- intersect(c("Parameter", "Estimate", "SE", "p"), columns)
    formatted <- lapply(seq_along(raw), \(i) format_rows(which(outcome == i)[aligned$order[[i]]], shown))
    # (Underscores in a name would make more spanners, TAB-1)
    shown_names <- gsub("_", " ", outcomes, fixed = TRUE)
    sides <- purrr::map2(formatted, shown_names, \(part, name) {
      stats::setNames(as.list(part)[-1], paste0(name, "_", colnames(part)[-1]))
    })
    tbl <- tibble::as_tibble(c(list(Parameter = aligned$labels), unlist(sides, recursive = FALSE)))
    if (!is.null(aligned$headings)) {
      tbl <- add_heading_rows(tbl, aligned$headings)
    }
    colnames(tbl)[1] <- first_header
    if (aligned$named) {
      # apa_text() finds the rows by the names that they have in the table
      text$labels <- text_clean(unlist(lapply(raw, \(x) x$short_label)))
      own_headings <- unlist(lapply(raw, \(x) x$short_heading %||% rep(NA_character_, nrow(x$d_b))))
    }
    outcomes <- shown_names
    text$heading <- text_clean(ifelse(is.na(own_headings), outcomes[outcome], paste0(outcomes[outcome], ", ", own_headings)))
  } else if (one_slope) {
    tbl <- all_rows
    tbl[[1]] <- outcomes
    colnames(tbl)[1] <- "Outcome"
    text$labels <- outcomes
    text$parameters <- outcomes
  } else {
    tbl <- add_heading_rows(all_rows, headings)
    colnames(tbl)[1] <- first_header
    text$heading <- text_clean(headings)
  }
  names <- vapply(raw, \(x) x$response %||% NA_character_, character(1))
  if (is.null(text$heading)) {
    text$names <- names
  } else if (all(is.na(own_headings))) {
    text$heading_names <- names[outcome]
  }
  text$n_rows <- nrow(tbl)

  formatted <- lapply(formatted, attr, "apa_note", exact = TRUE)
  marked <- \(name) any(vapply(formatted, \(r) isTRUE(r[[name]]), logical(1)))
  attr(tbl, "apa_note") <- note_record(
    "modelbased_outcomes",
    records = records,
    outcomes = outcomes,
    abbreviations = combine_abbreviations(
      formatted[[1]]$abbreviations,
      unlist(lapply(unname(raw), \(x) x$shortcut_abbreviations))
    ),
    starred = marked("starred"),
    bolded = marked("bolded")
  )
  attr(tbl, "no_format_columns") <- if (layout == "columns") colnames(tbl) else colnames(tbl)[1]
  attr(tbl, "apa7_text") <- text
  as_apa7_tbl(tbl)
}

#' Match the rows of several outcomes that go side by side
#'
#' Values set with a shortcut (e.g., the mean and 1 *SD* above it) differ when
#' the outcomes have different cases. The rows then have only the names of the
#' values, and the note gives the values of each outcome.
#' @param raw list of unformatted tables
#' @returns list with whether the rows have only names (`named`), the `labels`
#'   and `headings` of the rows, the `order` of each outcome's rows, and the `level_values` for each outcome's note
#' @keywords internal
#' @noRd
align_outcome_rows <- function(raw, outcomes, what, call = rlang::caller_env()) {
  keys <- \(labels, headings) lapply(seq_along(raw), \(i) {
    x <- raw[[i]]
    paste(x$first_header, x[[headings]] %||% "", x[[labels]], sep = "\r")
  })
  same <- \(k) vapply(k, \(x) setequal(x, k[[1]]) && !anyDuplicated(x), logical(1))
  full <- keys("label", "heading")
  short <- keys("short_label", "short_heading")
  named <- !all(same(full)) && all(same(short))
  if (!named && !all(same(full))) {
    other <- which(!same(full))
    cli::cli_abort(c(
      "With {.code outcomes = \"columns\"}, every model must have the same rows.",
      x = if (other[1] == 1) {
        "Those of {.val {outcomes[1]}} are not all different."
      } else {
        "Those of {.val {outcomes[other[1]]}} differ from those of {.val {outcomes[1]}}."
      },
      i = "Use {.code outcomes = \"rows\"}."
    ), call = call)
  }
  key <- if (named) short else full
  list(
    named = named,
    labels = raw[[1]][[if (named) "short_label" else "label"]],
    headings = raw[[1]][[if (named) "short_heading" else "heading"]],
    order = lapply(key, \(k) match(key[[1]], k)),
    level_values = lapply(raw, \(x) if (named) x$level_values)
  )
}

#' Names of the outcomes: those of the list, or else the models' outcomes
#' @keywords internal
#' @noRd
outcome_labels <- function(given, records, call = rlang::caller_env()) {
  own <- vapply(records, \(x) x$response %||% "", character(1))
  labels <- ifelse(given == "", own, given)
  labels[labels == ""] <- paste("Model", seq_along(labels))[labels == ""]
  repeated <- unique(labels[duplicated(labels)])
  if (length(repeated) > 0) {
    cli::cli_abort(c(
      "Each model in the list needs its own name.",
      x = "{.val {repeated}} {?names/name} more than one model.",
      i = "Models without a name have the name of their outcome."
    ), call = call)
  }
  labels
}

#' Stop unless the estimates of every model can share columns
#' @keywords internal
#' @noRd
stop_different_outcomes <- function(raw, records, outcomes, what, call = rlang::caller_env()) {
  kind <- vapply(seq_along(raw), \(i) {
    paste(c(records[[i]]$coef_name, raw[[i]]$probability, raw[[i]]$ci, raw[[i]]$predictor_parameters), collapse = " ")
  }, character(1))
  other <- which(kind != kind[1])
  if (length(other) > 0) {
    cli::cli_abort(c(
      "The {what} of every model must have the same statistics.",
      x = "Those of {.val {outcomes[other[1]]}} have other statistics than those of {.val {outcomes[1]}} (e.g., probabilities instead of means, or {.emph z} instead of {.emph t}).",
      i = "Make a table for each kind of model."
    ), call = call)
  }
}

#' Note sentences of a table of several outcomes
#' @keywords internal
#' @noRd
modelbased_outcomes_note_sentences <- function(record) {
  sentences <- lapply(record$records, \(r) {
    # The table names the outcomes, and has its own abbreviations and stars
    for (field in c("response", "abbreviations", "starred", "bolded")) {
      r[[field]] <- NULL
    }
    r$within_outcome <- TRUE
    if (!is.null(r$equivalence)) {
      r$equivalence$several <- TRUE
    }
    modelbased_note_sentences(r)
  })
  merged <- merge_outcome_sentences(sentences, record$outcomes)
  contrast <- if (!is.null(record$contrast)) {
    of <- if (record$contrast[1] != "Contrast") paste(" of", record$contrast[1])
    paste0("The contrast", of, " is ", record$contrast[2], ".")
  }
  c(
    merged[seq_len(min(1, length(merged)))],
    contrast,
    merged[-1],
    abbreviation_sentence(record$abbreviations),
    probability_note_sentences(starred = isTRUE(record$starred), bolded = record$bolded)
  )
}

#' Sentences about several outcomes, each once
#'
#' Sentences that differ only in numbers become one, which gives the numbers of
#' each outcome (e.g., "*N* = 32 for Speed and 30 for Accuracy."). Others that
#' are not true of every outcome start with the names of theirs.
#' @param sentences list with the sentences of each outcome
#' @param outcomes names of the outcomes
#' @keywords internal
#' @noRd
merge_outcome_sentences <- function(sentences, outcomes) {
  # Only statistics, not digits in names (e.g., "Site 1")
  statistic <- "(^[*]N[*] = | is held at (its mean [(])?|residual standard deviation of the model [(])$"
  number <- "[-\u2212]?[0-9]+(,[0-9]{3})*(\\.[0-9]+)?|(?<![0-9])\\.[0-9]+"
  forms <- lapply(sentences, \(s) make.unique(gsub(number, "#", s, perl = TRUE)))
  # In the order of the notes: a sentence that only some have comes after the
  # sentence that it follows there, and after those of earlier outcomes
  ordered <- Reduce(\(all, own) {
    for (i in which(!(own %in% all))) {
      after <- if (i == 1) 0 else match(own[i - 1], all)
      while (after < length(all) && !(all[after + 1] %in% own)) {
        after <- after + 1
      }
      all <- append(all, own[i], after = after)
    }
    all
  }, forms)
  out <- lapply(ordered, \(form) {
    has <- vapply(forms, \(x) form %in% x, logical(1))
    same_form <- vapply(which(has), \(i) sentences[[i]][match(form, forms[[i]])], character(1))
    if (all(has) && length(unique(same_form)) == 1) {
      return(same_form[1])
    }
    if (all(has)) {
      values <- do.call(rbind, regmatches(same_form, gregexpr(number, same_form, perl = TRUE)))
      between <- regmatches(same_form[1], gregexpr(number, same_form[1], perl = TRUE), invert = TRUE)[[1]]
      differs <- apply(values, 2, \(v) length(unique(v)) > 1)
      # The names can follow a number only where nothing else belongs to it
      before <- between[-length(between)][differs]
      if (all(grepl("^[).;]", between[-1][differs]) & grepl(statistic, before))) {
        shown <- apply(values, 2, \(v) if (length(unique(v)) == 1) v[1] else and_list(paste(v, "for", outcomes)))
        return(paste0(c(rbind(between, c(shown, ""))), collapse = ""))
      }
    }
    each <- unique(same_form)
    who <- vapply(each, \(s) and_list(outcomes[has][same_form == s]), character(1))
    # (They stay the kind of sentence that they are, NOTE-8)
    paste0("<<kind:", note_kinds(each), ">>", who, ": ", strip_note_kinds(each))
  })
  unlist(out)
}
