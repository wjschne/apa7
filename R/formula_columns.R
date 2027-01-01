# Formulas of apa_htest() and apa_pairwise() whose terms are computed from the
# data (e.g., `log(y) ~ cut(x, 3)`)

#' Compute the terms of a formula that are not columns of the data
#'
#' Each term that is a call (e.g., `log(y)`) becomes a column of `data` with
#' the term as its name, and its place in the formula is taken by that name.
#' The code that follows then needs only names of columns.
#'
#' Terms that change only the type of a variable or the order of its levels
#' (e.g., `factor(g)`) keep the variable's name and label. On the left, `+` separates outcomes
#' (as do the arguments of `cbind()`). On the right, more than one variable is
#' left for the calling function to report.
#' @param data data frame
#' @param formula two-sided formula
#' @returns list with `data`, `formula`, and `terms` (the expressions of the
#'   computed columns, named by them, for `display_names()`)
#' @keywords internal
#' @noRd
formula_columns <- function(data, formula, call = rlang::caller_env()) {
  env <- environment(formula)
  if (is.null(env)) {
    env <- globalenv()
  }
  is_op <- \(e, ops) is.call(e) && is.name(e[[1]]) && as.character(e[[1]]) %in% ops
  bare <- function(e) {
    while (is_op(e, "(")) {
      e <- e[[2]]
    }
    e
  }
  use_i <- function(e) {
    text <- deparse1(e)
    cli::cli_abort(c(
      "{.arg formula} cannot have {.code {text}}, where the operator has another meaning in formulas.",
      i = "For the computed value, use {.code I({text})}."
    ), call = call)
  }

  terms <- list()
  type_only <- c(
    "factor", "as.factor", "ordered", "as.ordered", "relevel", "droplevels",
    "as.character", "as.numeric", "as.integer", "as.logical", "I"
  )
  # The variable whose type or levels a call changes (or the call itself)
  changed <- function(e) {
    while (is_op(e, c(type_only, "(")) && length(e) > 1) {
      e <- e[[2]]
    }
    e
  }

  column <- function(e) {
    e <- bare(e)
    vars <- all.vars(e)
    if (!is.call(e) || length(vars) == 0) {
      return(e)
    }
    in_data <- vars %in% colnames(data)
    # Constants can come from where the formula was made (as in lm())
    constant <- vapply(vars, \(v) {
      value <- get0(v, envir = env)
      !is.null(value) && !is.function(value)
    }, logical(1))
    missing_vars <- if (any(in_data)) vars[!in_data & !constant] else vars
    if (length(missing_vars) > 0) {
      cli::cli_abort(
        "{.arg data} has no {cli::qty(missing_vars)} column{?s} {.val {missing_vars}}.",
        call = call
      )
    }
    text <- deparse1(e)
    value <- tryCatch(
      eval(e, as.list(data), env),
      error = function(err) {
        reason <- conditionMessage(err)
        cli::cli_abort(c("{.code {text}} in {.arg formula} could not be computed.", x = "{reason}"), call = call)
      }
    )
    # (scale() gives a matrix with one column)
    if (is.matrix(value) && ncol(value) == 1) {
      value <- as.vector(value)
    }
    if (!is.atomic(value) || is.matrix(value) || length(value) != nrow(data)) {
      cli::cli_abort(
        "{.code {text}} in {.arg formula} must give one value for each row of {.arg data}.",
        call = call
      )
    }
    if (inherits(value, "AsIs")) {
      class(value) <- setdiff(class(value), "AsIs")
    }
    variable <- changed(e)
    same_variable <- is.name(variable) &&
      sum(all.names(formula, functions = FALSE) == as.character(variable)) == 1
    if (same_variable) {
      name <- as.character(variable)
      attr(value, "label") <- attr(data[[name]], "label", exact = TRUE)
    } else {
      # The label of the variable is not that of what was computed from it
      attr(value, "label") <- NULL
      term <- if (is_op(e, "I")) bare(e[[2]]) else e
      name <- gsub("`", "", deparse1(term), fixed = TRUE)
      if (is.call(term)) {
        terms[[name]] <<- term
      }
    }
    data[[name]] <<- value
    as.name(name)
  }

  outcomes <- function(e) {
    if (is_op(e, "+") && length(e) == 3) {
      if (is.numeric(bare(e[[2]])) || is.numeric(bare(e[[3]]))) {
        use_i(e)
      }
      return(call("+", outcomes(e[[2]]), outcomes(e[[3]])))
    }
    if (is_op(e, "cbind")) {
      return(Reduce(\(a, b) call("+", a, b), lapply(unname(as.list(e)[-1]), column)))
    }
    if (is_op(e, "Pair")) {
      return(as.call(c(e[[1]], lapply(as.list(e)[-1], column))))
    }
    column(e)
  }

  predictor <- function(e) {
    if (is_op(e, "|") && length(e) == 3) {
      return(call("|", predictor(e[[2]]), predictor(e[[3]])))
    }
    e <- bare(e)
    if (is_op(e, c("+", "-", "*", "/", "^", ":", "%in%"))) {
      # y ~ g - 1 has only the variable g, and y ~ a + b is an error later
      constant_only <- is_op(e, c("+", "-")) &&
        all(vapply(as.list(e)[-1], \(a) is.name(bare(a)) || identical(bare(a), 1) || identical(bare(a), 0), logical(1)))
      if (length(all.vars(e)) != 1 || constant_only) {
        return(e)
      }
      use_i(e)
    }
    column(e)
  }

  formula[[2]] <- outcomes(formula[[2]])
  formula[[3]] <- predictor(formula[[3]])
  list(data = data, formula = formula, terms = terms)
}

#' Run the test of one outcome, with its name in errors of other packages
#'
#' Errors such as "data are essentially constant" do not say which outcome
#' they are about.
#' @param expr the test
#' @param name name of the outcome
#' @param y,x values of the outcome and of the grouping variable (or `NULL`)
#' @keywords internal
#' @noRd
with_outcome_name <- function(expr, name, y, x = NULL, call = rlang::caller_env()) {
  withCallingHandlers(expr, error = function(e) {
    # apa7's own errors already say what is wrong
    if (inherits(e, "rlang_error")) {
      return()
    }
    reason <- conditionMessage(e)
    values <- y[!is.na(y)]
    small <- if (!is.null(x)) {
      n <- table(as.character(x[!is.na(y)]))
      names(n)[n < 2]
    }
    hint <- if (length(unique(values)) < 2) {
      if (length(values) == 0) "It has no values." else "It has the same value in every row."
    } else if (length(small) > 0 && length(small) < length(values) / 2) {
      "{cli::qty(small)}Group{?s} with only one value: {.val {small}}."
    }
    cli::cli_abort(
      c("The test of {.var {name}} could not be run.", x = "{reason}", i = hint),
      call = call
    )
  })
}
