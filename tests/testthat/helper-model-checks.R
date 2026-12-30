# Checks that every kind of model table must pass (TEST-8). model_problems()
# makes every table of an example (helper-models.R) and returns what is wrong
# with them, each with the ID of the rule in dev/CONVENTIONS.md.

# Warnings ----

#' Leave out warnings that R gives about code of other packages
#'
#' R-devel deprecates functions and arguments before the packages that use them
#' change (e.g., `.Names` in pscl, in December 2026). (apa7 does not use
#' `.Deprecated()`, so its own warnings are kept.)
ignore_deprecated <- function(code) {
  withCallingHandlers(code, deprecatedWarning = \(w) invokeRestart("muffleWarning"))
}

# Table cells and headers ----

#' What is wrong with the cells and headers of a table?
#' @param spanners whether the names of the columns have spanners (TAB-1)
table_problems <- function(tbl, spanners = FALSE) {
  if (!inherits(tbl, "apa7_tbl")) {
    return("RET-1: not an apa7_tbl")
  }
  if (nrow(tbl) == 0) {
    return("no rows")
  }
  helper <- grepl("^apa7breakcolumn|apa7(star|list)column$", colnames(tbl))
  headers <- colnames(tbl)[!helper]
  if (spanners) headers <- gsub("^([^_]+)_", "\\1 ", headers)
  values <- as.character(unlist(as.data.frame(tbl)[-1], use.names = FALSE))
  values <- values[!is.na(values)]
  empty <- vapply(as.data.frame(tbl)[!helper], \(x) all(is.na(x) | trimws(x) == ""), NA)
  found <- function(cells) paste0(" (", paste(utils::head(unique(cells), 3), collapse = "; "), ")")
  missing <- grep("\\b(NA|NaN|Inf)\\b", values, value = TRUE)
  hyphen <- grep("(^|[^0-9A-Za-z])-[.0-9]", values, value = TRUE)
  c(
    if (length(missing)) paste0("cells with NA, NaN, or Inf", found(missing)),
    if (length(hyphen)) paste0("FMT-2: negative numbers with a hyphen", found(hyphen)),
    if (any(grepl("_", headers))) paste0("TAB-1: headers with underscores", found(grep("_", headers, value = TRUE))),
    if (anyDuplicated(headers)) "columns with the same header",
    if (any(empty)) paste0("columns without values", found(headers[empty]))
  )
}

# Notes ----

#' What is wrong with the note of a table?
#' @param needs_n whether the note must give *N* (NOTE-6)
note_problems <- function(tbl, needs_n = TRUE) {
  note <- tryCatch(apa_note(tbl, collapse = NULL), error = \(e) NULL)
  if (is.null(note)) {
    return("RET-2: no note")
  }
  text <- paste(note, collapse = " ")
  cells <- as.character(unlist(as.data.frame(tbl), use.names = FALSE))
  # (Stars are escaped superscripts, in cells and in the note)
  has_stars <- any(grepl("^\\*", cells, fixed = TRUE))
  explained <- grepl("^\\*", text, fixed = TRUE)
  # Statistics of the table: headers of columns and labels of rows
  # (without column spanners)
  shown <- unique(trimws(c(sub("^[^_*]+_", "", colnames(tbl)), cells)))
  formats <- get("the", asNamespace("apa7"))$columns
  formats <- Filter(\(f) length(f@abbreviation) == 1 && !is.na(f@abbreviation) && nzchar(f@abbreviation), formats)
  symbols <- unique(vapply(formats, \(f) f@header, ""))
  defined <- vapply(symbols, \(h) grepl(paste0(h, "\u00a0=\u00a0"), text, fixed = TRUE), NA)
  is_shown <- vapply(symbols, \(h) any(shown == h | startsWith(shown, paste0(h, "("))), NA)
  c(
    if (any(!grepl("[.]$|\\)$", trimws(note)))) paste("NOTE-1: not a sentence:", note[!grepl("[.]$|\\)$", trimws(note))][1]),
    # (Notes of meta-analyses give the number of effect sizes)
    if (needs_n && !any(grepl("^\\*[Nk]\\*|[0-9] (studies|effect sizes)", note))) "NOTE-6: no sentence with N",
    if (grepl(" [=<>\u2264\u2265\u2260\u2248] ", text)) "NOTE-7: a comparison sign without non-breaking spaces",
    if (length(apa_note(tbl, collapse = NULL, exclude = c("n", "abbreviations", "probability", "methods")))) "NOTE-8: a sentence of no kind",
    if (has_stars && !explained) "stars that the note does not explain",
    # (The test may not be significant, but the table must have one)
    if (!has_stars && explained && !any(grepl("^&Delta;|^\\*(F|&chi;)\\*(\\^2\\^)?([(]|$)", shown))) {
      "a note that explains stars the table does not have"
    },
    if (any(is_shown & !defined)) paste("NOTE-3: not defined:", paste(symbols[is_shown & !defined], collapse = ", "))
  )
}

# Text ----

#' What is wrong with what apa_text() writes for the rows of a table?
text_problems <- function(tbl) {
  record <- attr(tbl, "apa7_text", exact = TRUE)
  if (is.null(record)) {
    return("RET-3: no values for apa_text()")
  }
  # Tables in parts (e.g., lists of models) name the part first, and results
  # under headings (e.g., of an outcome) the heading
  rows_of <- function(record, part = NULL) {
    if (!is.null(record$headings)) {
      return(unlist(Map(\(p, h) rows_of(p, c(part, h)), record$parts, record$headings), recursive = FALSE))
    }
    # (The fit of one model, and the test of two, are not named)
    if ((record$kind == "comparison" && !is.null(record$values$p)) || (record$kind == "fit" && length(record$parameters) == 1)) {
      return(list(part))
    }
    names <- record$names %||% record$parameters
    lapply(which(!is.na(names)), \(i) {
      heading <- (record$heading_names %||% record$heading)[i]
      c(part, if (!is.null(heading) && !is.na(heading)) heading, names[i])
    })
  }
  rows <- rows_of(record)
  text <- vapply(rows, \(row) {
    tryCatch(paste(apa_text(tbl, row), collapse = " "), error = \(e) paste("ERROR", conditionMessage(e)))
  }, "")
  # (Models without a test or R2 have text only for statistics asked for)
  text <- text[!grepl("has no test or", text, fixed = TRUE)]
  bad <- !nzchar(text) | grepl("ERROR|\\b(NA|NaN|Inf|NULL)\\b", text)
  if (any(bad)) paste0("RET-3: apa_text(): ", utils::head(text[bad], 2))
}

# All tables of an example ----

#' Problems of every table of an example
#' @param example an element of `model_examples`
#' @returns character vector, empty if the tables are right
model_problems <- function(example) {
  set.seed(1)
  utils::capture.output(fits <- suppressWarnings(suppressMessages(example$fit())))
  larger <- fits[[2]]
  out <- character(0)
  add <- function(what, problems) {
    if (length(problems)) out <<- c(out, paste0(what, ": ", problems))
  }
  if (class(larger)[1] != example$class) {
    add("example", paste("its class is", class(larger)[1], "and not", example$class))
  }
  # Make a table, keeping its warnings and errors as problems
  make <- function(what, code, fn) {
    warnings <- character(0)
    tbl <- withCallingHandlers(
      tryCatch({ utils::capture.output(z <- ignore_deprecated(code)); z }, error = \(e) e),
      warning = \(w) {
        warnings <<- c(warnings, conditionMessage(w))
        invokeRestart("muffleWarning")
      },
      message = \(m) invokeRestart("muffleMessage")
    )
    add(what, if (length(warnings)) paste("warning:", unique(warnings)))
    if (inherits(tbl, "error")) {
      add(what, paste("error:", conditionMessage(tbl)))
      call <- if (!is.null(tbl$call)) rlang::call_name(tbl$call)
      if (!identical(call, fn)) add(what, paste("CODE-2: the error names", call %||% "no function"))
      return(NULL)
    }
    tbl
  }
  check <- function(what, tbl, needs_n = TRUE, spanners = FALSE) {
    if (is.null(tbl)) return(invisible())
    add(what, table_problems(tbl, spanners))
    # (Tables of the fit of one model have a note only for some classes)
    if (needs_n || !is.null(attr(tbl, "apa_note", exact = TRUE))) add(what, note_problems(tbl, needs_n))
    add(what, text_problems(tbl))
  }

  parameters <- make("parameters", apa_parameters(larger), "apa_parameters")
  check("parameters", parameters)
  performance <- make("performance", apa_performance(larger), "apa_performance")
  check("performance", performance, needs_n = FALSE)
  rows <- make("list in rows", apa_parameters(fits), "apa_parameters")
  check("list in rows", rows)
  check("list in columns", make("list in columns", apa_parameters(fits, performance_layout = "columns"), "apa_parameters"))
  beside <- make("models side by side", apa_parameters(fits, models = "columns"), "apa_parameters")
  check("models side by side", beside, spanners = TRUE)
  # Every value of the stacked table is in the table side by side
  numbers <- \(tbl) {
    tbl <- as.data.frame(tbl)
    tbl <- tbl[setdiff(colnames(tbl), c("Model", "Variable", "Parameter"))]
    cells <- trimws(gsub("[^0-9.<]+", " ", unlist(tbl, use.names = FALSE)))
    cells[nzchar(cells)]
  }
  if (!is.null(beside)) {
    for (part in list("Model 1", "Model 2")) {
      if (!any(startsWith(colnames(beside), paste0(part, "_")))) add("models side by side", paste("no columns for", part))
    }
    if (nrow(beside) == 0 || anyDuplicated(paste(beside[[1]], do.call(paste, beside[-1])))) {
      add("models side by side", "duplicate rows")
    }
  }
  if (!is.null(beside) && "*SE*" %in% colnames(parameters)) {
    same <- make("same columns", apa_parameters(fits, predictor_parameters = c("Coefficient", "SE", "p")), "apa_parameters")
    same_beside <- make("same columns", apa_parameters(fits, predictor_parameters = c("Coefficient", "SE", "p"), models = "columns"), "apa_parameters")
    lost <- setdiff(numbers(same), numbers(same_beside))
    if (length(lost)) add("models side by side", paste("missing values", paste(utils::head(lost), collapse = "; ")))
  }
  if ("*SE*" %in% colnames(parameters)) {
    one_cell <- make("estimate and SE", apa_parameters(larger, predictor_parameters = c("Coefficient_SE", "p")), "apa_parameters")
    check("estimate and SE", one_cell)
    if (!is.null(one_cell) && !any(grepl("(*SE*)", colnames(one_cell), fixed = TRUE))) {
      add("estimate and SE", "no column with both")
    }
    with_ci <- make("estimate and CI", apa_parameters(larger, predictor_parameters = c("Coefficient_CI", "p")), "apa_parameters")
    check("estimate and CI", with_ci)
    if (!is.null(with_ci) && !any(grepl("% C(r)?I\\]", colnames(with_ci)))) {
      add("estimate and CI", "no column with both")
    }
    narrow <- make(
      "estimate and SE side by side",
      apa_parameters(fits, predictor_parameters = "Coefficient_SE", starred = "Coefficient", models = "columns"),
      "apa_parameters"
    )
    check("estimate and SE side by side", narrow, spanners = TRUE)
  }
  check("list of one", make("list of one", apa_parameters(fits[2]), "apa_parameters"))
  check("comparison", make("comparison", apa_performance_comparison(fits), "apa_performance_comparison"))
  check("comparison, all", make("comparison, all", apa_performance_comparison(fits, metrics = "all"), "apa_performance_comparison"))

  # The changes in fit are tested: errors in the tests give blank cells, which
  # hide them
  ns <- asNamespace("apa7")
  tested <- ns$rms_refits(fits)
  test <- ns$list_row_defaults(tested)$test
  if (!is.null(test)) {
    tests <- tryCatch(suppressWarnings(suppressMessages(ns$change_tests(tested, test))), error = \(e) NULL)
    if (is.null(tests) || !is.finite(tests$p[2])) add("list in rows", "TAB-7: no test of the change")
    first <- tryCatch(suppressWarnings(suppressMessages(ns$change_tests(tested[2], test))), error = \(e) NULL)
    if (is.null(first) || !is.finite(first$p[1])) add("list of one", "TAB-7: no test of the first model")
  }

  # Intervals have the default confidence level, unless their level is set when
  # the model is fit
  if (!inherits(larger, c("logistf", "rma"))) {
    columns <- c("Coefficient", "CI")
    given <- make("ci", apa_parameters(larger, predictor_parameters = columns, ci = .9), "apa_parameters")
    set <- withr::with_options(
      list(apa7.ci = .9),
      make("default ci", apa_parameters(larger, predictor_parameters = columns), "apa_parameters")
    )
    if (!any(grepl("90% C", colnames(set)))) {
      add("default ci", "ARG-2: `apa7_defaults(ci = )` does not set the confidence level")
    } else if (!identical(as.list(as.data.frame(given)), as.list(as.data.frame(set)))) {
      add("default ci", "ARG-2: `ci` and `apa7_defaults(ci = )` give different intervals")
    }
  }

  # Labels of variables are used in every table of coefficients
  term <- tryCatch(insight::find_predictors(larger, flatten = TRUE, effects = "fixed")[1], error = \(e) NULL)
  if (!is.null(term) && !is.na(term)) {
    labeled <- make("labels", apa_parameters(larger, labels = stats::setNames("Zebra label", term)), "apa_parameters")
    if (!is.null(labeled) && !any(grepl("Zebra label", unlist(as.data.frame(labeled)), fixed = TRUE))) {
      add("labels", paste("FMT-9: the label of", term, "is not used"))
    }
  }

  # A predictor can go under a heading, which adds only its row
  key <- if (!is.null(parameters)) ns$predictor_keys(parameters, larger)$term
  if (length(key)) {
    h <- list(`Zebra heading` = utils::tail(key[!is.na(key)], 1))
    plain <- \(tbl) sort(gsub("[\u2003 ]", "", do.call(paste, lapply(as.data.frame(tbl), \(x) ifelse(is.na(x), "", x)))))
    headed <- make("headings", apa_parameters(larger, predictor_headings = h), "apa_parameters")
    headed_beside <- make("headings side by side", apa_parameters(fits, models = "columns", predictor_headings = h), "apa_parameters")
    check("headings", headed)
    check("headings side by side", headed_beside, spanners = TRUE)
    for (pair in list(list(parameters, headed), list(beside, headed_beside))) {
      if (any(vapply(pair, is.null, NA))) next
      with_heading <- plain(pair[[2]])
      if (!"Zebraheading" %in% with_heading || !identical(plain(pair[[1]]), with_heading[with_heading != "Zebraheading"])) {
        add("headings", "the rows are not those of the table without headings")
      }
    }
  } else {
    add("headings", "no predictors are known")
  }

  # The largest table renders
  if (!is.null(rows)) {
    ft <- make("flextable", apa_flextable(rows), "apa_flextable")
    if (!is.null(ft) && !inherits(ft, "flextable")) add("flextable", "not a flextable")
  }
  unique(out)
}
