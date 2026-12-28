# Predictors under headings in parameter tables ----

#' Check the `predictor_headings` argument
#' @returns named list of character vectors
#' @keywords internal
#' @noRd
check_predictor_headings <- function(predictor_headings, call = rlang::caller_env()) {
  headings <- names(predictor_headings)
  if (!(is.list(predictor_headings) || is.character(predictor_headings)) ||
    length(predictor_headings) == 0 || is.null(headings) || anyNA(headings) || !all(nzchar(headings))) {
    cli::cli_abort(c(
      "{.arg predictor_headings} must be a list of predictors, named by the headings.",
      i = "For example, {.code predictor_headings = list(Controls = c(\"age\", \"sex\"))}."
    ), call = call)
  }
  predictor_headings <- as.list(predictor_headings)
  is_name <- vapply(predictor_headings, \(x) is.character(x) && length(x) > 0 && !anyNA(x) && all(nzchar(x)), NA)
  if (!all(is_name)) {
    cli::cli_abort(
      "In {.arg predictor_headings}, {.val {headings[!is_name]}} must have the names of predictors.",
      call = call
    )
  }
  if (anyDuplicated(headings)) {
    cli::cli_abort(
      "{.arg predictor_headings} has more than one heading named {.val {unique(headings[duplicated(headings)])}}.",
      call = call
    )
  }
  lapply(predictor_headings, unique)
}

#' The table of one model, with its predictors under headings
#' @param tbl table of `apa_parameters()`
#' @keywords internal
#' @noRd
with_predictor_headings <- function(tbl, fit, predictor_headings, labels = NULL, column_formats = NULL, call = rlang::caller_env()) {
  predictor_headings <- check_predictor_headings(predictor_headings, call = call)
  local_call_labels(labels, column_formats, fit)
  keys <- predictor_keys(tbl, fit)
  rows <- find_predictors(predictor_headings, list(keys), call = call)
  add_predictor_headings(tbl, rows[[1]], keys$label)
}

#' Names of the coefficients in a table
#'
#' @returns data frame with a row for each coefficient: its `label` in the
#'   table (without the spaces that align or indent it), its name in the model
#'   (`coefficient`), and its `term` in the model's formula
#' @keywords internal
#' @noRd
predictor_keys <- function(tbl, fit) {
  text <- attr(tbl, "apa7_text", exact = TRUE)
  records <- text$parts %||% list(text)
  shown <- lapply(records, \(r) {
    label <- as.character(r$labels)
    data.frame(
      label = label,
      coefficient = as.character(r$names %||% rep(NA, length(label))),
      # (e.g., the terms of an analysis of variance)
      parameter = as.character(r$parameters %||% rep(NA, length(label)))
    )
  })
  shown <- do.call(rbind, shown)
  pretty <- tryCatch(suppressWarnings(format_model_terms(fit)), error = \(e) NULL)
  if (!is.null(names(pretty))) {
    named <- data.frame(
      label = text_clean(the$column_formats$Parameter@formatter(unname(pretty))),
      coefficient = names(pretty),
      parameter = NA_character_
    )
    shown <- rbind(shown, named)
  }
  shown <- shown[!is.na(shown$label), ]
  # (The parts of zero-inflated models)
  shown$coefficient <- sub("^(count|zero)_", "", shown$coefficient)
  # The name of a coefficient whose record has only its label
  unnamed <- is.na(shown$coefficient)
  shown$coefficient[unnamed] <- shown$coefficient[!unnamed][match(shown$label[unnamed], shown$label[!unnamed])]
  shown$coefficient <- dplyr::coalesce(shown$coefficient, shown$parameter)
  shown <- unique(shown[c("label", "coefficient")])
  terms <- tryCatch(coefficient_terms(fit, shown$coefficient), error = \(e) NULL)
  shown$term <- if (length(terms) == nrow(shown)) as.character(terms) else NA_character_
  # Other models: e.g., "group [B] * age" is a coefficient of group:age, and
  # s(age) is a term
  readable <- unname(pretty %||% NA_character_)[match(shown$coefficient, sub("^(count|zero)_", "", names(pretty)))]
  has_level <- grepl(" \\[[^]]*\\]", readable)
  is_call <- grepl("(", shown$coefficient, fixed = TRUE) & !has_level
  readable <- gsub(" * ", ":", gsub(" \\[[^]]*\\]", "", readable), fixed = TRUE)
  other <- ifelse(is_call | is.na(readable), shown$coefficient, readable)
  shown$term <- dplyr::coalesce(shown$term, other)
  shown$term[shown$coefficient %in% c("(Intercept)", "Intercept")] <- NA
  # The scale of a survival model and the error of an analysis of variance
  # are not predictors, and stay last
  shown <- shown[!tolower(shown$coefficient) %in% c("log(scale)", "residuals") & shown$label != "Error", ]
  shown[shown$label %in% text_clean(tbl[[1]]), ]
}

#' Which coefficients does each heading have?
#'
#' @param keys list of `predictor_keys()`, one for each model
#' @returns for each model, a named list of the labels under each heading. A
#'   predictor must be in at least one of the models.
#' @keywords internal
#' @noRd
find_predictors <- function(predictor_headings, keys, call = rlang::caller_env()) {
  # In several lists of models, a predictor may be in only one of the lists,
  # which parameters_sequences() checks
  strict <- !isTRUE(the$in_model_sequences)
  if (strict && all(vapply(keys, nrow, 1L) == 0)) {
    cli::cli_abort("{.arg predictor_headings} does not work with this kind of model.", call = call)
  }
  found <- lapply(keys, \(k) lapply(predictor_headings, \(x) lapply(rlang::set_names(x), match_predictor, keys = k)))
  given <- unlist(predictor_headings, use.names = FALSE)
  in_models <- vapply(given, \(x) any(vapply(found, \(f) any(lengths(lapply(f, \(h) h[[x]])) > 0), NA)), NA)
  if (strict && !all(in_models)) {
    known <- unique(unlist(lapply(keys, \(k) k$term[!is.na(k$term)])))
    cli::cli_abort(c(
      "{.arg predictor_headings} names {.val {unique(given[!in_models])}}, which {?is/are} not in the model{if (length(keys) > 1) 's'}.",
      i = "The predictors are {.val {known}}."
    ), call = call)
  }
  lapply(found, \(f) {
    labels <- lapply(f, \(h) unique(unlist(h, use.names = FALSE)))
    all_labels <- unlist(labels, use.names = FALSE)
    if (anyDuplicated(all_labels)) {
      twice <- unique(all_labels[duplicated(all_labels)])
      cli::cli_abort("{.arg predictor_headings} has {.val {twice}} under more than one heading.", call = call)
    }
    labels[lengths(labels) > 0]
  })
}

#' Labels of the coefficients of one predictor
#'
#' A name is a term of the formula (which covers all levels of a factor), a
#' coefficient, a variable that is in only one term (e.g., of `log(income)`),
#' or a label in the table.
#' @keywords internal
#' @noRd
match_predictor <- function(name, keys) {
  terms <- unique(keys$term[!is.na(keys$term)])
  variables <- vapply(terms, \(t) {
    v <- tryCatch(setdiff(all.vars(str2lang(t)), "pi"), error = \(e) t)
    if (length(v) == 1) v else NA_character_
  }, "")
  # (parameters writes the periods and underscores of some names as spaces)
  for (ignored in c("[` ]", "[`._ ]")) {
    plain <- \(x) gsub(ignored, "", x)
    # Interactions in either order
    key <- \(x) vapply(strsplit(plain(x), ":", fixed = TRUE), \(p) paste(sort(p), collapse = ":"), "")
    same_term <- !is.na(keys$term) & key(dplyr::coalesce(keys$term, "")) == key(name)
    if (any(same_term)) {
      return(keys$label[same_term])
    }
    same_coefficient <- plain(keys$coefficient) %in% plain(name)
    if (any(same_coefficient)) {
      return(keys$label[same_coefficient])
    }
    same_variable <- plain(variables) %in% plain(name)
    if (sum(same_variable) == 1) {
      return(keys$label[keys$term %in% terms[same_variable]])
    }
  }
  keys$label[text_match(name, list(keys$label), seq_len(nrow(keys)))]
}

#' Labels under each heading, in any of several models
#' @param heading_rows from `find_predictors()`
#' @keywords internal
#' @noRd
heading_groups <- function(predictor_headings, heading_rows) {
  lapply(
    rlang::set_names(names(predictor_headings)),
    \(h) unique(unlist(lapply(heading_rows, \(r) r[[h]])))
  )
}

#' Put rows of a parameter table under headings
#'
#' Predictors stay in their part of the table (e.g., the count model of a
#' zero-inflated model, or the fixed effects of a mixed model), and each part
#' has its own headings. The constant and predictors without a heading go
#' first.
#' @param d table, whose labels are in `column`
#' @param groups named list of labels under each heading
#' @param known labels of all the coefficients
#' @keywords internal
#' @noRd
add_predictor_headings <- function(d, groups, known, column = 1) {
  labels <- as.character(d[[column]])
  indent <- sub("^(\u2003*).*$", "\\1", labels)
  level <- nchar(indent)
  plain <- text_clean(labels)
  n <- length(labels)
  above <- vapply(seq_len(n), \(i) max(0L, which(level[seq_len(i - 1)] < level[i])), 1L)
  random <- logical(n)
  for (i in seq_len(n)) {
    random[i] <- startsWith(labels[i], paste0(indent[i], "Random effects")) || (above[i] > 0 && random[above[i]])
  }
  is_known <- plain %in% known & !random
  pieces <- as.list(seq_len(n))
  new_labels <- as.list(labels)
  for (parent in unique(above[is_known & plain %in% unlist(groups)])) {
    # Rows after the last coefficient (e.g., random effects without a
    # heading, or fit statistics) are left where they are
    rows <- which(above == parent & is_known)
    rows <- seq(min(rows), max(rows))
    if (any(above[rows] != parent)) {
      rows <- rows[above[rows] == parent]
    }
    in_group <- lapply(groups, \(g) {
      at <- rows[plain[rows] %in% g]
      at[order(match(plain[at], g))]
    })
    in_group <- in_group[lengths(in_group) > 0]
    first <- setdiff(rows, unlist(in_group))
    order <- first
    text <- labels[first]
    for (h in names(in_group)) {
      at <- in_group[[h]]
      # (NA is the row of a heading)
      order <- c(order, NA, at)
      text <- c(text, paste0(indent[rows[1]], h), paste0("\u2003", labels[at]))
    }
    pieces[rows] <- list(integer(0))
    new_labels[rows] <- list(character(0))
    pieces[[rows[1]]] <- order
    new_labels[[rows[1]]] <- text
  }
  order <- unlist(pieces)
  out <- d[order, ]
  out[[column]] <- unlist(new_labels)
  is_heading <- is.na(order)
  for (i in setdiff(seq_along(out), column)) {
    if (is.character(out[[i]])) out[[i]][is_heading] <- ""
  }
  for (a in setdiff(names(attributes(d)), c("names", "row.names", "class"))) {
    attr(out, a) <- attr(d, a, exact = TRUE)
  }
  if (!is.null(attr(d, "rule_above", exact = TRUE))) {
    attr(out, "rule_above") <- match(attr(d, "rule_above", exact = TRUE), order)
  }
  if (!is.null(attr(d, "apa7_text", exact = TRUE))) {
    attr(out, "apa7_text")$n_rows <- nrow(out)
  }
  attr(out, "no_format_columns") <- union(attr(d, "no_format_columns", exact = TRUE), colnames(d)[column])
  out
}
