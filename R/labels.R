# Abbreviations and variable names of column formats ----

#' The abbreviation of a column format as "term = definition" (or NA)
#' @keywords internal
#' @noRd
abbreviation_text <- function(x) {
  a <- column_abbreviations(x@name, stats::setNames(list(x), x@name))
  if (length(a) == 0) NA_character_ else paste0(names(a), " = ", a)
}

#' Format variable names and model terms for display (FMT-8)
#'
#' @param x character vector of names or model terms (e.g., `"ses [High]"`)
#' @param pattern,replacement optional final substitution
#' @param formatter unused
#' @param labels named character vector of labels, named by the variables.
#'   Each variable name in `x` (outside the brackets of factor levels) is
#'   replaced by its label, which is used as written (FMT-9).
#' @keywords internal
#' @noRd
variable_name_formatter <- function(
  x,
  pattern = NULL,
  replacement = NULL,
  formatter = NULL,
  labels = NULL
) {
  missing_x <- is.na(x)
  if (is.null(labels)) {
    labels <- active_labels()
  }
  # Labels of whole transformed terms (e.g., "log(hp)" for "hp [log]")
  transformed <- transformed_term_labels(x, labels)
  x <- transformed$x
  labels <- transformed$labels
  labelled <- label_placeholders(x, labels)
  x <- labelled$x

  # Rules are applied in order: specific exponent rules must come before the
  # generic caret rule, which would otherwise consume their carets
  pre_p2r <- c(
    `\\(Intercept\\)` = the$intercept_text,
    ` \\[linear\\]$` = "",
    ` \\[quadratic\\]$` = " Apasevencaret 2 Apasevencaret",
    ` \\[cubic\\]$` = " Apasevencaret 3 Apasevencaret",
    # poly() terms (e.g., "x [1st degree]", "x [2nd degree]")
    ` \\[1st degree\\]$` = "",
    ` \\[(\\d+)(?:st|nd|rd|th) degree\\]$` = " Apasevencaret \\1 Apasevencaret",
    # Exponents, with (x^2^) or without (x^2, from I(x^2)) a closing caret
    `\\^(\\d+)\\^` = " Apasevencaret \\1 Apasevencaret",
    `\\^(\\d+)` = " Apasevencaret \\1 Apasevencaret",
    `\\^` = "Apasevencaret",
    `\\u2013` = "Apasevenendash ",
    # Ordinal thresholds (e.g., "Low|High")
    ` ?\\| ?` = " Apasevenpipe ",
    # Transformed predictors (e.g., "hp [log]" for log(hp)) are not factor
    # levels: "Hp (log)"
    ` \\[(log|log1p|log2|log10|sqrt|exp)\\]` = " Apasevenlparen\\1Apasevenrparen",
    ` \\[([^]]+)\\]` = "Apasevenendash \\1",
    `\\&numsp;` = "Apasevennumsp",
    `\\&nbsp;` = "Apasevennbsp",
    # "vs." in paired-test labels (e.g., "Pre vs. Post")
    ` vs\\. ` = " Apasevenvs "
  )

  post_p2r <- c(
    ` ?Apasevenendash ?` = "\u2013",
    `Apasevenlparen` = "(",
    `Apasevenrparen` = ")",
    ` ?Apasevenpipe ?` = " | ",
    ` ?Apasevenvs ?` = " vs. ",
    ` Apasevendotspace` = ".\u2007",
    `Apasevendotspace` = ".\u2007",
    `Apasevennumsp` = "\u2007",
    `Apaseventhinsp` = "\u2009",
    `Apasevennbsp` = "\u00A0",
    `\\(` = " (",
    `\\)` = ") ",
    `^ \\(` = "(",
    `\\) $` = ")",
    ` Apasevencaret (\\d+) Apasevencaret` = "^\\1^",
    # Other carets (e.g., "Income^a^") are as they were
    `Apasevencaret` = "^"
  )

  x <- x |>
    stringr::str_replace_all(pre_p2r) |>
    stringr::str_replace_all("\\.\u2007", "Apasevendotspace") |>
    stringr::str_replace_all("\u2007", "Apasevennumsp") |>
    stringr::str_replace_all("\u00A0", "Apasevennbsp") |>
    stringr::str_replace_all("\u2009", "Apaseventhinsp")

  # Code-like words become words in sentence case; display names keep their
  # case (FMT-8)
  x <- vapply(
    strsplit(x, " ", fixed = TRUE),
    \(words) paste(vapply(words, code_word_text, ""), collapse = " "),
    "",
    USE.NAMES = FALSE
  )

  x <- x |>
    stringr::str_replace_all(post_p2r) |>
    stringr::str_replace_all(" {2,}", " ") |>
    stringr::str_trim() |>
    stringr::str_replace_all(" \u00D7 ", "\u00D7") |>
    stringr::str_replace_all("\u00D7", " \u00D7 ") |>
    # The first letter of the label, of a factor level (after an en dash), of
    # each term of an interaction (after x or a colon without a space)
    stringr::str_replace_all("(^|\u2013|\u00D7 |(?<=\\p{L}):)(\\p{Ll})", \(m) {
      n <- nchar(m)
      paste0(substring(m, 1, n - 1), toupper(substring(m, n)))
    })

  for (i in seq_along(labelled$keys)) {
    x <- gsub(labelled$keys[i], labelled$labels[i], x, fixed = TRUE)
  }

  if (!is.null(pattern) && !is.null(replacement)) {
    x <- stringr::str_replace_all(x, pattern, replacement)
  }
  x[missing_x] <- NA_character_
  x
}

#' Replace variable names in terms with placeholders for their labels
#'
#' Whole variable names (longest first) outside the brackets of factor
#' levels are replaced by placeholders (e.g., "Apasevenlabelbz") that the
#' formatter leaves alone, so that the labels can be put back as written.
#' @param x character vector of names or terms
#' @param labels named character vector of labels, or `NULL`
#' @returns list of `x` with placeholders, the placeholders (`keys`), and
#'   their `labels`
#' @keywords internal
#' @noRd
label_placeholders <- function(x, labels) {
  labels <- labels[!is.na(labels) & nzchar(names(labels) %||% character(0))]
  if (length(labels) == 0 || length(x) == 0) {
    return(list(x = x, keys = character(0), labels = character(0)))
  }
  # parameters::format_parameters() writes the periods and underscores of
  # variable names as spaces in model terms (e.g., "avg.ed" as "avg ed", and
  # "read_comp [High]" as "read comp [High]"), so those forms are labeled too
  spaced <- labels[grepl("[._]", names(labels))]
  if (length(spaced) > 0) {
    names(spaced) <- gsub("[._]", " ", names(spaced))
    spaced <- spaced[!names(spaced) %in% names(labels) & !duplicated(names(spaced))]
    labels <- c(labels, spaced)
  }
  # A label that contains a labeled name as a whole word (e.g., hp = "Gross
  # hp") is kept as written, so that a name already labeled is not labeled
  # again when the formatter runs twice
  whole <- \(name) paste0(
    "(?<![\\p{L}\\p{N}._])",
    gsub("([][{}()+*^$|\\\\?.])", "\\\\\\1", name),
    "(?![\\p{L}\\p{N}._])"
  )
  name_patterns <- vapply(names(labels), whole, "")
  kept <- unique(unname(labels[vapply(labels, \(label) {
    !label %in% names(labels) &&
      any(vapply(name_patterns, grepl, NA, x = label, perl = TRUE))
  }, NA)]))
  if (length(kept) > 0) {
    labels <- c(labels, stats::setNames(kept, kept))
  }
  labels <- labels[order(-nchar(names(labels)))]
  keys <- paste0(
    "Apasevenlabel",
    chartr("0123456789", "abcdefghij", seq_along(labels)),
    "z"
  )
  # A name is whole when no letter, digit, period, or underscore touches it
  patterns <- vapply(names(labels), whole, "", USE.NAMES = FALSE)
  x <- vapply(x, \(term) {
    if (is.na(term)) {
      return(term)
    }
    # Factor levels in brackets (e.g., "[High]") are not variable names
    parts <- regmatches(term, gregexpr("\\[[^]]*\\]", term), invert = NA)[[1]]
    outside <- seq(1, length(parts), by = 2)
    for (i in seq_along(patterns)) {
      parts[outside] <- gsub(patterns[i], keys[i], parts[outside], perl = TRUE)
    }
    paste(parts, collapse = "")
  }, "", USE.NAMES = FALSE)
  list(x = x, keys = keys, labels = unname(labels))
}

#' Labels given for whole transformed terms
#'
#' parameters names `log(hp)` "hp \\[log\\]". A label named `"log(hp)"`
#' replaces that whole name, as written (FMT-9), through a placeholder
#' variable name that is labeled in its place.
#' @returns list of `x`, with labeled transformed terms replaced by
#'   placeholders, and `labels`, with the placeholders' labels added
#' @keywords internal
#' @noRd
transformed_term_labels <- function(x, labels) {
  # Raw terms (e.g., "log(hp)" in ANOVA tables) as parameters names them
  x <- gsub(
    "(?<![[:alnum:]._])(log|log1p|log2|log10|sqrt|exp)[(]([^(),]+)[)]",
    "\\2 [\\1]",
    x,
    perl = TRUE
  )
  pattern <- "^(log|log1p|log2|log10|sqrt|exp)[(](.+)[)]$"
  terms <- names(labels)[grepl(pattern, names(labels))]
  for (i in seq_along(terms)) {
    term <- terms[i]
    shown <- paste0(sub(pattern, "\\2", term), " [", sub(pattern, "\\1", term), "]")
    key <- paste0("Apaseventerm", chartr("0123456789", "abcdefghij", i), "z")
    hit <- !is.na(x) & grepl(shown, x, fixed = TRUE)
    if (any(hit)) {
      x[hit] <- gsub(shown, key, x[hit], fixed = TRUE)
      labels[[key]] <- labels[[term]]
    }
  }
  list(x = x, labels = labels)
}

#' Merge the labels of a call over the default labels (FMT-9)
#'
#' @param labels named character vector of labels given to a table function,
#'   or `NULL`
#' @param column_formats [column_formats()] object given to the table
#'   function, whose `labels` are added to the labels in effect, or `NULL`
#' @param arg,call name of the argument and the calling function, for errors
#' @returns named character vector: the labels in effect (the defaults, or
#'   those of an enclosing table function), then those of `column_formats`,
#'   then the call's labels, each added or replacing the earlier ones
#' @keywords internal
#' @noRd
resolve_labels <- function(labels = NULL, column_formats = NULL, data = NULL, arg = "labels", call = rlang::caller_env()) {
  check_labels(labels, arg = arg, call = call)
  merge_labels(with_attribute_labels(active_labels(), data), column_formats, labels)
}

#' Labels of variables from their "label" attributes (FMT-9)
#'
#' Data imported with haven (e.g., from SPSS) or labeled with the labelled
#' package keep each variable's label in a `"label"` attribute. Unless
#' `apa7_defaults(label_attributes = FALSE)`, these are the labels of the
#' variables that no other label names.
#' @param data data frame, or `NULL`
#' @returns named character vector of labels
#' @keywords internal
#' @noRd
attribute_labels <- function(data) {
  if (!isTRUE(getOption("apa7.label_attributes", TRUE)) || !is.data.frame(data) || ncol(data) == 0) {
    return(character(0))
  }
  out <- vapply(data, \(x) {
    label <- attr(x, "label", exact = TRUE)
    if (is.character(label) && length(label) == 1 && !is.na(label) && nzchar(trimws(label))) {
      label
    } else {
      NA_character_
    }
  }, character(1))
  out[!is.na(out) & nzchar(names(out))]
}

#' Labels in effect, with those of the "label" attributes of `data` added for
#' variables that they do not name
#' @keywords internal
#' @noRd
with_attribute_labels <- function(base, data = NULL) {
  attr_labels <- attribute_labels(data)
  if (length(attr_labels) == 0) {
    return(base)
  }
  attr_labels[names(base)] <- base
  attr_labels
}

#' The data of a model, for its variables' "label" attributes
#' @keywords internal
#' @noRd
model_data <- function(fit) {
  if (
    !isTRUE(getOption("apa7.label_attributes", TRUE)) || is.null(fit) || is.list(fit) && !is.object(fit) ||
      # emmeans output does not keep the data
      is_emmeans_output(fit)
  ) {
    return(NULL)
  }
  tryCatch(
    suppressWarnings(suppressMessages(insight::get_data(fit, verbose = FALSE))),
    error = function(e) NULL
  )
}

#' Add labels up: later ones are added or replace earlier ones by variable
#' @param base named character vector of labels
#' @param column_formats [column_formats()] object whose labels come next, or
#'   `NULL`
#' @param labels named character vector of labels that come last, or `NULL`
#' @keywords internal
#' @noRd
merge_labels <- function(base, column_formats = NULL, labels = NULL) {
  out <- base
  for (extra in list(if (!is.null(column_formats)) column_formats@labels, labels)) {
    if (length(extra) > 0) {
      out[names(extra)] <- extra
    }
  }
  out
}

#' The labels in effect: those of the table function being run, or the
#' default labels set with [apa7_defaults()] (FMT-9)
#' @keywords internal
#' @noRd
active_labels <- function() {
  the$call_labels %||% the$column_formats@labels
}

#' Use the labels of a table function's call until it returns (FMT-9)
#'
#' Model tables format names in many helpers, which read the labels in
#' effect through `active_labels()` (the default of
#' `variable_name_formatter(labels = )`). This sets them for the calling
#' function: the labels in effect (or those of `column_formats`, if given),
#' with the call's `labels` added or replacing them. They are restored when
#' the calling function returns, so a list method passes its labels to the
#' methods it calls.
#' @param labels named character vector of labels given to the table
#'   function, or `NULL`
#' @param column_formats [column_formats()] object given to the table
#'   function, or `NULL`
#' @param fit model whose data's `"label"` attributes label variables that
#'   no other label names, or `NULL`
#' @param env frame of the table function
#' @keywords internal
#' @noRd
local_call_labels <- function(labels = NULL, column_formats = NULL, fit = NULL, env = parent.frame()) {
  check_labels(labels, call = env)
  data <- model_data(fit)
  if (
    is.null(labels) && is.null(column_formats) &&
      length(attribute_labels(data)) == 0 && length(active_labels()) == 0
  ) {
    return(invisible(NULL))
  }
  old <- the$call_labels
  merged <- merge_labels(
    with_attribute_labels(active_labels(), data),
    column_formats,
    labels
  )
  the$call_labels <- keep_whole_names(merged, colnames(data))
  do.call(
    base::on.exit,
    list(substitute(the$call_labels <- old, list(old = old)), add = TRUE),
    envir = env
  )
  invisible(NULL)
}

#' Keep names that contain the name of a labeled variable (e.g., "Age at entry"
#' when `Age` has a label)
#'
#' In a model term, a name with spaces looks like several words. With a label of
#' its own, which is its formatted name, no word inside it is labeled.
#' @param labels named character vector of labels
#' @param variables names of the variables of the model
#' @returns `labels`, with those of such variables added
#' @keywords internal
#' @noRd
keep_whole_names <- function(labels, variables) {
  others <- setdiff(variables, names(labels))
  others <- others[make.names(others) != others]
  # (A model frame can have columns such as log(hp))
  others <- others[vapply(others, \(v) is.null(name_expression(v)), logical(1))]
  others <- others[label_placeholders(others, labels)$x != others]
  if (length(others) > 0) {
    labels[others] <- format_with_labels(others, character(0))
  }
  labels
}

#' Check a named character vector of labels
#' @keywords internal
#' @noRd
check_labels <- function(labels, arg = "labels", call = rlang::caller_env()) {
  if (is.null(labels)) {
    return(invisible(NULL))
  }
  if (!is.character(labels) || (length(labels) > 0 && (is.null(names(labels)) ||
    anyNA(names(labels)) || any(!nzchar(names(labels))) || anyNA(labels)))) {
    cli::cli_abort(
      c(
        "{.arg {arg}} must be a character vector of labels named by the variables.",
        i = "For example, {.code c(ses = \"Socioeconomic status\")}."
      ),
      call = call
    )
  }
  if (anyDuplicated(names(labels))) {
    cli::cli_abort(
      "{.arg {arg}} has more than one label for {.val {unique(names(labels)[duplicated(names(labels))])}}.",
      call = call
    )
  }
  invisible(NULL)
}

#' Display names of variables: label, formatted name, or name (FMT-9)
#'
#' @param x character vector of variable names
#' @param labels named character vector of labels (already merged with
#'   `resolve_labels()`)
#' @param format if `TRUE`, names without a label are formatted with
#'   `formatter`
#' @param formatter function that formats names (the `Variable` column
#'   format's formatter by default)
#' @param terms the names in `x` that are computed from variables, as a list of
#'   expressions named by them (from `formula_columns()`). If `NULL`, a name is
#'   one if it is R code (e.g., `log(hp)`). A label is used for a whole name, or
#'   for a variable in a computed term, but not for a word in another name.
#' @returns character vector of display names
#' @keywords internal
#' @noRd
display_names <- function(x, labels = NULL, format = TRUE, formatter = NULL, terms = NULL) {
  if (is.null(formatter)) {
    formatter <- the$column_formats$Variable@formatter
  }
  out <- x
  has_label <- !is.na(x) & x %in% names(labels)
  out[has_label] <- unname(labels[x[has_label]])
  if (!format || all(has_label)) {
    return(out)
  }
  given <- !is.null(terms)
  if (!given) {
    terms <- stats::setNames(lapply(x, name_expression), x)
  }
  is_term <- !has_label & x %in% names(purrr::compact(terms))
  plain <- !has_label & !is_term
  out[plain] <- format_with_labels(x[plain], character(0), formatter)
  for (i in which(is_term)) {
    out[i] <- term_text(x[i], terms[[x[i]]], labels, formatter, as_code = given)
  }
  out
}

#' The expression of a name that is R code with variables (e.g., `log(hp)` or
#' `wt:hp`), or `NULL`
#'
#' Names with other operators (e.g., "pre-test") are names of variables.
#' @keywords internal
#' @noRd
name_expression <- function(x) {
  e <- tryCatch(str2lang(x), error = function(e) NULL)
  operators <- c("+", "-", "*", "/", "^", "<", ">", "<=", ">=", "==", "!=", "&", "|", "!", "~", "$", "@")
  if (is.call(e) && length(all.vars(e)) > 0 && !(deparse1(e[[1]]) %in% operators)) e
}

#' Format names with only these labels in effect
#' @keywords internal
#' @noRd
format_with_labels <- function(x, labels, formatter = the$column_formats$Variable@formatter) {
  if (length(x) == 0) {
    return(character(0))
  }
  old <- the$call_labels
  on.exit(the$call_labels <- old, add = TRUE)
  the$call_labels <- labels
  formatter(x)
}

#' Display text of a term that is computed from variables
#'
#' Arithmetic, comparisons, and transforms such as `log()` are formatted as in
#' model tables (e.g., "Hp (log)"). With `as_code`, other calls are shown as
#' they are written (e.g., `cut(age, 3)`), with the labels of their variables.
#' @param name the term, as text
#' @param expr the term, as an expression
#' @keywords internal
#' @noRd
term_text <- function(name, expr, labels, formatter, as_code) {
  vars <- all.vars(expr)
  code <- as_code && !is_simple_term(expr)
  # (Words in names with spaces are not variables)
  own <- vars[vars %in% names(labels) | make.names(vars) != vars]
  shown <- stats::setNames(display_names(own, labels, format = !code, formatter = formatter, terms = list()), own)
  if (!code) {
    # (Labels can name a whole transform, e.g., "log(hp)")
    whole_terms <- labels[grepl("(", names(labels), fixed = TRUE)]
    return(format_with_labels(name, c(shown, whole_terms[setdiff(names(whole_terms), own)]), formatter))
  }
  found <- label_placeholders(name, shown)
  for (i in seq_along(found$keys)) {
    found$x <- gsub(found$keys[i], found$labels[i], found$x, fixed = TRUE)
  }
  found$x
}

#' Does a term have only operators and transforms such as `log()`?
#' @keywords internal
#' @noRd
is_simple_term <- function(e) {
  if (!is.call(e)) {
    return(TRUE)
  }
  f <- deparse1(e[[1]])
  if (f %in% c("log", "log1p", "log2", "log10", "sqrt", "exp")) {
    # The formatter reads transforms of one argument without parentheses
    return(length(e) == 2 && is.null(names(e)) && !grepl("(", deparse1(e[[2]]), fixed = TRUE))
  }
  operators <- c("(", "+", "-", "*", "/", "^", ":", "<", ">", "<=", ">=", "==", "!=", "&", "|", "!")
  f %in% operators && all(vapply(as.list(e)[-1], is_simple_term, logical(1)))
}

#' The display text of one word of a variable name
#'
#' A code-like word (snake_case, dot.case, camelCase, or PascalCase, e.g.,
#' `reading_comp`, `parental.income`, `readingComp`, or `ReadingComp`)
#' becomes words in
#' lowercase, except words in capitals (e.g., `SAT_V` gives "SAT V"). Other
#' words, including display names such as "Reading" or "lbs)", are returned
#' as they are. Brackets and punctuation around a word are kept, and the parts
#' of a word joined by colons (e.g., `wt:hp`) or by placeholders are treated
#' separately.
#' Capitalizing the first letter of the label is left to the caller.
#' @param word one word, without spaces
#' @keywords internal
#' @noRd
code_word_text <- function(word) {
  # Colons and the placeholders of variable_name_formatter() (e.g.,
  # "Apasevenendash") separate words
  separators <- "Apaseven[a-z]+|:"
  if (grepl(separators, word)) {
    parts <- regmatches(word, gregexpr(separators, word), invert = NA)[[1]]
    words <- seq(1, length(parts), by = 2)
    parts[words] <- vapply(parts[words], code_word_text, "")
    return(paste(parts, collapse = ""))
  }
  if (!nzchar(word)) {
    return(word)
  }
  m <- regmatches(word, regexec("^([[(]*)(.*?)([])},;.]*)$", word))[[1]]
  core <- m[3]
  # Abbreviations with periods (e.g., "U.S" or "e.g") are not dot.case
  snake <- grepl("^[A-Za-z0-9]+(?:[._][A-Za-z0-9]+)+$", core, perl = TRUE) &&
    !grepl("^[A-Za-z](?:\\.[A-Za-z])+$", core)
  # camelCase, or PascalCase whose first word has at least three letters (so
  # that names such as "McDonald" or "DeVries" are kept)
  camel <- grepl("^[a-z][a-z0-9]*(?:[A-Z][a-z0-9]+)+$", core) ||
    grepl("^[A-Z][a-z]{2,}[a-z0-9]*(?:[A-Z][a-z0-9]+)+$", core)
  if (!snake && !camel) {
    return(word)
  }
  if (camel) {
    core <- gsub("([a-z0-9])([A-Z])", "\\1 \\2", core)
  }
  words <- strsplit(core, "[._ ]")[[1]]
  in_caps <- grepl("^[A-Z][A-Z0-9]*$", words)
  words[!in_caps] <- tolower(words[!in_caps])
  paste0(m[2], paste(words, collapse = " "), m[4])
}
