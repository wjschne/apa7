# The same hypothesis tests in several studies ----

#' Is `data` a list of data frames?
#' @keywords internal
#' @noRd
is_study_list <- function(data) {
  is.list(data) && !is.data.frame(data) && length(data) > 0 &&
    all(vapply(data, is.data.frame, logical(1)))
}

#' Names of the studies in a list
#'
#' A study without a name is named by its position.
#' @param what what each data frame is, for that name
#' @keywords internal
#' @noRd
study_labels <- function(data, what = "Study", call = rlang::caller_env()) {
  labels <- names(data) %||% rep("", length(data))
  unnamed <- is.na(labels) | trimws(labels) == ""
  labels[unnamed] <- paste(what, seq_along(data))[unnamed]
  if (anyDuplicated(labels) > 0) {
    cli::cli_abort(
      "Each {tolower(what)} needs its own name: {.val {unique(labels[duplicated(labels)])}} is used more than once.",
      call = call
    )
  }
  labels
}

#' Table of the same tests in several studies
#' @param data named list of data frames
#' @param formula two-sided formula, or `NULL` if it was not given
#' @param args other arguments of `apa_htest()`
#' @keywords internal
#' @noRd
htest_studies <- function(data, formula, args, call = rlang::caller_env()) {
  labels <- study_labels(data, call = call)
  if (!inherits(formula, "formula") || length(formula) != 3) {
    cli::cli_abort(
      c(
        "With several studies, {.arg formula} must be one two-sided formula.",
        i = "For example, {.code apa_htest(list(\"Study 1\" = d1, \"Study 2\" = d2), y1 + y2 ~ group)}."
      ),
      call = call
    )
  }
  if (!is.numeric(args$ci) || length(args$ci) != 1 || is.na(args$ci) || args$ci <= 0 || args$ci >= 1) {
    cli::cli_abort("{.arg ci} must be a number between 0 and 1.", call = call)
  }

  old <- the$htest_keep_parts
  the$htest_keep_parts <- TRUE
  on.exit(the$htest_keep_parts <- old, add = TRUE)
  run <- function(i, groups = NULL) {
    d <- data[[i]]
    f <- study_formula(formula, data, i, labels[i], call = call)
    if (!is.null(groups)) {
      d[[groups$name]] <- factor(d[[groups$name]], levels = groups$levels)
    }
    a <- args
    if (!is.null(names(a$equivalence))) {
      # (Bounds of outcomes that only other studies have)
      gone <- setdiff(term_names(formula[[2]]), term_names(f[[2]]))
      a$equivalence <- a$equivalence[setdiff(names(a$equivalence), gone)]
    }
    rlang::try_fetch(
      do.call(apa_htest, c(list(data = d, formula = f), a)),
      error = \(e) {
        cli::cli_abort("The tests of {.val {labels[i]}} could not be run.", parent = e, call = call)
      }
    )
  }
  tests <- lapply(seq_along(data), run)
  the$htest_keep_parts <- old

  # The groups are columns, so they must be the same in every study
  first <- tests[[1]]$parts
  groups <- first$groups
  if (!is.null(groups) && !first$paired) {
    for (i in seq_along(tests)[-1]) {
      own <- tests[[i]]$parts$groups
      if (identical(as.character(own), as.character(groups))) next
      # Tests of several groups name them only in the descriptive statistics
      two <- first$test %in% c("t", "wilcoxon", "yuen")
      if (!setequal(own, groups)) {
        if (!two && !isTRUE(args$descriptives)) next
        cli::cli_abort(
          c(
            "The groups of {.var {first$predictor_name}} must be the same in every study.",
            x = "{.val {labels[1]}} has {.val {as.character(groups)}}, and {.val {labels[i]}} has {.val {as.character(own)}}.",
            i = if (!two) "To leave out the descriptive statistics of the groups, use {.code descriptives = FALSE}."
          ),
          call = call
        )
      }
      if (first$predictor_name %in% colnames(data[[i]])) {
        the$htest_keep_parts <- TRUE
        tests[[i]] <- run(i, groups = list(name = first$predictor_name, levels = as.character(groups)))
        the$htest_keep_parts <- old
      } else {
        cli::cli_abort(
          "The groups of {.var {first$predictor_name}} must be in the same order in every study.",
          call = call
        )
      }
    }
  }

  terms <- term_names(formula[[2]])
  gather <- \(name) unlist(lapply(tests, \(x) x$parts[[name]]), recursive = FALSE)
  parts <- first
  parts$names <- gather("names")
  parts$bounds <- gather("bounds")
  parts$method_names <- unique(gather("method_names"))
  parts$alternative <- unique(gather("alternative"))
  one_outcome <- length(terms) == 1
  if (first$paired && !one_outcome) {
    # (A study can have only one of the pairs)
    parts$groups <- htest_pair_labels(args$pair_labels, terms, first$name_formatter, call = call)
    parts$pair <- NULL
  }
  one_kind_table(
    dplyr::bind_rows(lapply(tests, \(x) x$d)),
    parts,
    studies = list(
      labels = labels,
      n = vapply(tests, \(x) paste(unique(format(range(x$parts$n), big.mark = ",", trim = TRUE)), collapse = "\u2013"), ""),
      study = rep(seq_along(tests), vapply(tests, \(x) nrow(x$d), 1L)),
      outcome = if (one_outcome) tests[[1]]$d$Parameter
    )
  )
}

#' The terms joined by `+` or `cbind()` in the left side of a formula
#' @returns list of expressions
#' @keywords internal
#' @noRd
plus_terms <- function(e) {
  joined <- is.call(e) && (
    (identical(e[[1]], as.name("+")) && length(e) == 3) ||
      identical(e[[1]], as.name("(")) || identical(e[[1]], as.name("cbind"))
  )
  if (joined) unlist(lapply(as.list(e)[-1], plus_terms)) else list(e)
}

#' Names of the outcomes or pairs, as `equivalence` names them
#' @keywords internal
#' @noRd
term_names <- function(e) {
  vapply(plus_terms(e), \(x) {
    if (is.call(x) && identical(x[[1]], as.name("Pair"))) paste(all.vars(x), collapse = " vs. ") else deparse1(x)
  }, character(1))
}

#' The formula without the outcomes that only other studies have
#' @keywords internal
#' @noRd
study_formula <- function(formula, data, i, label, call = rlang::caller_env()) {
  terms <- plus_terms(formula[[2]])
  elsewhere <- unique(unlist(lapply(data[-i], colnames)))
  absent <- vapply(terms, \(e) {
    any(setdiff(all.vars(e), colnames(data[[i]])) %in% elsewhere)
  }, logical(1))
  if (!any(absent)) {
    return(formula)
  }
  left_out <- term_names(formula[[2]])[absent]
  if (all(absent)) {
    cli::cli_abort("{.val {label}} has no column{?s} {.val {left_out}}.", call = call)
  }
  cli::cli_inform(c(i = "{.val {label}} has no {.val {left_out}}, so {cli::qty(left_out)}{?it is/they are} left out of that study."))
  formula[[2]] <- Reduce(\(a, b) call("+", a, b), terms[!absent])
  formula
}

#' Number of cases in each test (or of blocks, for tests of conditions)
#' @keywords internal
#' @noRd
htest_n <- function(data, outcomes, predictor, block, groups) {
  vapply(outcomes, \(v) {
    complete <- stats::complete.cases(data[c(v, predictor, block)])
    if (is.null(block)) {
      return(sum(complete))
    }
    conditions <- tapply(
      as.character(data[[predictor]][complete]), as.character(data[[block]][complete]),
      \(x) length(unique(x))
    )
    sum(conditions == length(groups))
  }, numeric(1))
}

#' Note sentences about the studies of a table of tests: the outcome, if there
#' is only one, and the sample sizes
#' @keywords internal
#' @noRd
htest_studies_sentences <- function(record) {
  studies <- record$studies
  if (is.null(studies)) {
    return(NULL)
  }
  c(
    if (!is.null(studies$outcome) && !isTRUE(record$paired)) paste0("The outcome is ", studies$outcome, "."),
    paste0("*N* = ", and_list(paste0(studies$n, " (", studies$labels, ")")), ".")
  )
}
