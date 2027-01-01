# Descriptive statistics tables ----

#' Descriptive statistics table ("Table 1")
#'
#' Makes an APA-style table describing a sample: for each continuous
#' variable, its mean and standard deviation (or median and interquartile
#' range), and for each categorical variable, the number and percentage of
#' respondents at each level. With `by`, there is a column for each group and
#' one for the whole sample, and group differences can be tested. With two
#' grouping variables (e.g., in a factorial design), there is a column for each
#' combination of their groups.
#'
#' Numeric variables are continuous, and factors, character vectors, and
#' logical vectors are categorical (use `categorical` to treat numeric codes
#' as categories). Each categorical variable is introduced by a heading row,
#' with its levels indented below it, in factor level order (character
#' vectors are sorted).
#'
#' Percentages are of the nonmissing responses. By default, [apa_note()] lists
#' the number of missing values of each variable that has any; with
#' `missing = "row"`, each such variable gets a "Missing" row with the number
#' of missing values in each column instead. Rows whose `by` value is missing
#' are left out.
#'
#' With two variables in `by`, each group of the first has a heading that spans
#' the columns of the groups of the second. Combinations without respondents
#' are left out, and the note names them. If the table is too wide for the
#' page, leave out totals or use a landscape page (`apa_flextable(table_width =
#' "landscape")`). To test main effects and the interaction, use [apa_anova()].
#'
#' With `range = TRUE`, each continuous variable gets a "Range" row with its
#' minimum and maximum.
#'
#' With `summary_functions`, each statistic has a column of its own (e.g.,
#' *M*, *SD*, range, and skewness), and with `by`, each group's columns are
#' under a heading that spans them. Every variable must then be numeric.
#' Reliabilities can be added with `reliability`. Skewness and kurtosis are
#' those of [psych::skew()] and [psych::kurtosi()] (their type 3), and the
#' kurtosis of a normal distribution is 0. SPSS and SAS use other formulas
#' (type 2), which give slightly different values in small samples. For
#' those, use your own function (e.g., `list(Kurtosis = \\(x) psych::kurtosi(x,
#' type = 2))`).
#'
#' With `test = "auto"` (or `"chisq"` or `"fisher"`), a *p* column tests
#' group differences: Welch's *t* test
#' (two groups) or Welch's one-way ANOVA ([stats::oneway.test()], more groups)
#' for variables described by their mean, the Kruskal-Wallis test for
#' variables described by their median, and the chi-square test of
#' independence (without continuity correction) for categorical variables.
#' When an expected count of a categorical variable's table is below 5, the
#' chi-square approximation can be poor, so with `test = "auto"` Fisher's
#' exact test is used for that variable instead, and the note names the
#' variables tested this way. `test = "chisq"` and `test = "fisher"` use one
#' test for every categorical variable.
#' Many journals discourage testing baseline differences in randomized
#' trials, so tests are not shown by default.
#'
#' @param data data frame
#' @param variables variables to describe, in order: unquoted or quoted names
#'   (e.g., `c(age, income)` or `c("age", "income")`) or tidyselect helpers
#'   (e.g., `starts_with("item")` or `where(is.numeric)`). If `NULL`
#'   (default), all columns. The `by` variable is never described.
#' @param by one or two grouping variables, unquoted or quoted (e.g., `group`,
#'   `"group"`, or `c(condition, gender)`). If given, each group, or each
#'   combination of groups, gets a column.
#' @param total which totals are shown when there are groups: `TRUE` (default)
#'   for a column of the whole sample, `FALSE` for none, or `"all"` to add
#'   columns for each group of both variables when `by` has two
#' @param continuous how continuous variables are described: `"mean_sd"`
#'   (default) for *M* (*SD*), or `"median_iqr"` for *Mdn* (*IQR*). A named
#'   vector sets it for particular variables (e.g., `c(income =
#'   "median_iqr")`), and other variables use `"mean_sd"`.
#' @param categorical numeric variables to treat as categorical, selected
#'   like `variables`
#' @param labels named character vector of variable labels (e.g., `c(age =
#'   "Age (years)")`), used as written. They are added to the default labels
#'   set with [apa7_defaults()] (`labels`), and replace them for the variables
#'   they name. Variables without a label are named by their formatted names.
#' @param test tests of the differences between groups (requires `by`, with
#'   one variable):
#'   `"none"` (default) for no tests, or a column of *p*-values with
#'   categorical variables tested by Fisher's exact test when an expected
#'   count is below 5 and the chi-square test otherwise (`"auto"`), by the
#'   chi-square test (`"chisq"`), or by Fisher's exact test (`"fisher"`).
#'   Continuous variables are tested the same way in each case (see Details).
#'   `TRUE` is the same as `"auto"`, and `FALSE` the same as `"none"`.
#' @param missing where missing values are reported: `"note"` (default) in
#'   the note, or `"row"` in a "Missing" row below each variable that has
#'   missing values
#' @param range if `TRUE`, a "Range" row with the minimum and maximum is
#'   added below each continuous variable
#' @param summary_functions statistics to show in columns of their own, instead
#'   of *M* (*SD*) in one cell: a character vector (e.g., `c("n", "M", "SD",
#'   "Range", "Skewness", "Kurtosis")`) or a named list of functions (e.g.,
#'   `list(Mean = mean, SD = sd)`), as in [apa_cor()], which lists the names
#'   available. If `NULL` (default), statistics are combined in one cell.
#'   With `summary_functions`, `continuous` (one value for all variables) only
#'   chooses the `test`, and `"Range"` and `"n"` replace `range = TRUE` and
#'   `missing = "row"`.
#' @param reliability reliabilities to show in a column after the statistics
#'   of `summary_functions`: a numeric vector named by the variables (e.g.,
#'   `c(anxiety = .87)`), or a table made by [apa_reliability()] whose scales
#'   have the names of the variables
#' @param reliability_coefficient what the values of `reliability` are:
#'   `"alpha"`, `"omega"`, or your own words for the note (see [apa_cor()])
#' @param digits number of decimal places of means, standard deviations,
#'   medians, interquartile ranges, and ranges (unaffected by
#'   `apa7_defaults(accuracy = )`)
#' @param percent_digits number of decimal places of percentages
#' @param format_variable_names format variable names that have no label with
#'   the `Variable` column format
#'
#' @returns `apa7_tbl` (tibble)
#' @export
#' @examples
#' d <- mtcars
#' d$am <- factor(d$am, labels = c("Automatic", "Manual"))
#' d$cyl <- factor(d$cyl)
#' apa_descriptives(d, variables = c("mpg", "hp", "cyl"), by = "am")
#'
#' # Ranges and rows of missing values
#' d$hp[c(3, 8)] <- NA
#' apa_descriptives(d, variables = c("mpg", "hp", "cyl"), by = "am",
#'                  range = TRUE, missing = "row")
#'
#' # Unquoted names and tidyselect helpers work too
#' apa_descriptives(d, variables = c(mpg, starts_with("c")), by = am)
#'
#' # One column for each statistic
#' apa_descriptives(
#'   mtcars,
#'   variables = c(mpg, hp, wt),
#'   summary_functions = c("n", "M", "SD", "Range", "Skewness", "Kurtosis")
#' )
#'
#' # With the columns of each group under a heading
#' apa_descriptives(d, c(mpg, hp, wt), by = am, summary_functions = c("M", "SD", "Range"))
#'
#' # Two grouping variables
#' d$vs <- factor(d$vs, labels = c("V-shaped", "Straight"))
#' apa_descriptives(d, c(mpg, hp, wt), by = c(am, vs))
#'
#' # Medians for skewed variables, and tests of group differences
#' apa_descriptives(
#'   d,
#'   variables = c(mpg, hp, cyl),
#'   by = am,
#'   continuous = c(hp = "median_iqr"),
#'   test = "auto"
#' )
apa_descriptives <- function(
  data,
  variables = NULL,
  by = NULL,
  total = TRUE,
  continuous = "mean_sd",
  categorical = NULL,
  labels = NULL,
  test = c("none", "auto", "chisq", "fisher"),
  missing = c("note", "row"),
  range = FALSE,
  digits = 2,
  percent_digits = 1,
  format_variable_names = TRUE,
  summary_functions = NULL,
  reliability = NULL,
  reliability_coefficient = NULL
) {
  # TRUE and FALSE are shorthand for "auto" and "none"
  if (isTRUE(test)) {
    test <- "auto"
  } else if (isFALSE(test)) {
    test <- "none"
  }
  test <- rlang::arg_match(test, c("none", "auto", "chisq", "fisher"))
  categorical_test <- if (test == "none") "auto" else test
  test <- test != "none"
  missing <- rlang::arg_match(missing)
  if (!is.data.frame(data)) {
    cli::cli_abort("{.arg data} must be a data frame, not {.obj_type_friendly {data}}.")
  }
  data <- as.data.frame(data)
  # Columns can be given unquoted, quoted, or with tidyselect helpers
  by <- tryCatch(
    select_names(rlang::enquo(by), data),
    error = function(e) {
      cli::cli_abort("{.arg by} must be the name of a column of {.arg data}.", parent = e)
    }
  )
  if (length(by) == 0) {
    by <- NULL
  } else if (length(by) > 2) {
    cli::cli_abort("{.arg by} must be the names of one or two columns of {.arg data}, not {length(by)}.")
  }
  if (!(isTRUE(total) || isFALSE(total) || identical(total, "all"))) {
    cli::cli_abort("{.arg total} must be {.code TRUE}, {.code FALSE}, or {.val all}.")
  }
  variables_quo <- rlang::enquo(variables)
  variables <- if (rlang::quo_is_null(variables_quo)) {
    colnames(data)
  } else {
    select_names(variables_quo, data)
  }
  # The grouping variable is not also described
  variables <- setdiff(variables, by)
  if (length(variables) == 0) {
    cli::cli_abort("{.arg variables} must select at least one column of {.arg data} other than {.arg by}.")
  }
  categorical <- select_names(rlang::enquo(categorical), data)
  if (isTRUE(test) && is.null(by)) {
    cli::cli_abort("Tests of group differences need groups to compare. Give {.arg by}, or use {.code test = \"none\"}.")
  }
  if (test && length(by) == 2) {
    names_by <- vapply(by, \(v) deparse1(as.name(v), backtick = TRUE), "")
    cli::cli_abort(c(
      "{.arg test} compares the groups of one variable, and {.arg by} has two.",
      i = "Test main effects and the interaction with {.fn apa_anova}, e.g., {.code apa_anova(aov(outcome ~ {names_by[1]} * {names_by[2]}, data = data))}."
    ))
  }
  methods <- descriptives_methods(continuous, variables)
  in_columns <- length(summary_functions) > 0
  if (in_columns) {
    check_descriptives_columns(data, variables, categorical, continuous, range, missing)
    summary_functions <- resolve_summary_functions(summary_functions)
  } else if (!is.null(reliability)) {
    cli::cli_abort(c(
      "{.arg reliability} needs a table with one column for each statistic.",
      i = "Give {.arg summary_functions}, e.g., {.code summary_functions = c(\"M\", \"SD\")}."
    ))
  }

  # Groups (rows with a missing group are left out)
  n_dropped <- 0L
  if (!is.null(by)) {
    missing_group <- !stats::complete.cases(data[by])
    n_dropped <- sum(missing_group)
    data <- data[!missing_group, , drop = FALSE]
  }
  # Column subsets, with their headers: each group, then the whole sample
  columns <- descriptives_groups(data[by], total = total, in_columns = in_columns)
  subsets <- columns$subsets
  headers <- columns$headers

  # Labels of the call, merged over the default labels (FMT-9)
  labels <- resolve_labels(labels, data = data)
  label_of <- function(v) display_names(v, labels, format_variable_names)
  # Values inside combined cells such as "17.15 (3.83)" are not padded
  pct <- function(x) signs::signs(x, accuracy = .1^percent_digits)
  num <- function(x) signs::signs(x, accuracy = .1^digits, big.mark = ",")

  rows <- list()
  # The SD of one value cannot be computed
  no_sd <- FALSE
  missing_counts <- integer(0)
  fisher_variables <- character(0)
  # Indented row of counts of missing values in each column
  missing_row <- function(x, block) {
    extra <- tibble::tibble(Variable = "\u2003Missing")
    for (s in names(subsets)) {
      extra[[s]] <- as.character(sum(is.na(x[subsets[[s]]])))
    }
    if (test) {
      extra$p <- NA_real_
    }
    dplyr::bind_rows(block, extra)
  }
  for (v in if (!in_columns) variables) {
    x <- data[[v]]
    is_categorical <- v %in% categorical || is.factor(x) || is.character(x) || is.logical(x)
    if (!is_categorical && !is.numeric(x)) {
      cli::cli_abort("{.var {v}} is {.obj_type_friendly {x}}, which cannot be described.")
    }
    if (any(is.na(x))) {
      missing_counts[[label_of(v)]] <- sum(is.na(x))
    }
    if (is_categorical) {
      levels_v <- if (is.factor(x)) levels(x) else sort(unique(as.character(x[!is.na(x)])))
      xc <- as.character(x)
      block <- tibble::tibble(Variable = c(paste0(label_of(v), ", *n* (%)"), paste0("\u2003", levels_v)))
      for (s in names(subsets)) {
        xs <- xc[subsets[[s]] & !is.na(xc)]
        counts <- vapply(levels_v, \(l) sum(xs == l), integer(1))
        percents <- if (length(xs) > 0) 100 * counts / length(xs) else rep(NA_real_, length(counts))
        block[[s]] <- c(NA_character_, paste0(counts, " (", pct(percents), ")"))
      }
      if (test) {
        p_value <- descriptives_test(xc, data[[by]], "categorical", categorical_test)
        if (identical(attr(p_value, "test"), "fisher")) {
          fisher_variables <- c(fisher_variables, label_of(v))
        }
        block$p <- c(as.numeric(p_value), rep(NA_real_, length(levels_v)))
      }
    } else {
      method <- methods[[v]]
      suffix <- if (method == "median_iqr") ", *Mdn* (*IQR*)" else ", *M* (*SD*)"
      block <- tibble::tibble(Variable = paste0(label_of(v), suffix))
      for (s in names(subsets)) {
        xs <- x[subsets[[s]] & !is.na(x)]
        block[[s]] <- if (length(xs) == 0) {
          NA_character_
        } else if (method == "median_iqr") {
          paste0(num(stats::median(xs)), " (", num(stats::IQR(xs)), ")")
        } else {
          no_sd <- no_sd || length(xs) == 1
          paste0(num(mean(xs)), " (", if (length(xs) == 1) "\u2014" else num(stats::sd(xs)), ")")
        }
      }
      if (test) {
        block$p <- descriptives_test(x, data[[by]], method)
      }
      if (range) {
        extra <- tibble::tibble(Variable = "\u2003Range")
        for (s in names(subsets)) {
          xs <- x[subsets[[s]] & !is.na(x)]
          extra[[s]] <- if (length(xs) == 0) NA_character_ else paste0(num(min(xs)), "\u2013", num(max(xs)))
        }
        if (test) {
          extra$p <- NA_real_
        }
        block <- dplyr::bind_rows(block, extra)
      }
    }
    if (missing == "row" && any(is.na(x))) {
      block <- missing_row(x, block)
    }
    rows[[v]] <- block
  }
  d <- dplyr::bind_rows(rows)
  if (in_columns) {
    missing_counts <- vapply(data[variables], \(x) sum(is.na(x)), integer(1))
    names(missing_counts) <- label_of(variables)
    # (Without the column of n)
    missing_counts <- missing_counts[missing_counts > 0 & !any(c("n", "N") %in% names(summary_functions))]
    reliability <- variable_reliability(reliability, reliability_coefficient, variables, label_of(variables))
    d <- descriptives_columns(
      data[variables],
      subsets = subsets,
      headers = if (!is.null(by)) headers,
      functions = summary_functions,
      digits = digits
    )
    statistics <- unique(attr(d, "statistics"))
    d <- dplyr::bind_cols(tibble::tibble(Variable = label_of(variables)), d)
    if (!all(is.na(reliability$values))) {
      d[[reliability$header]] <- align_chr(
        reliability$values,
        accuracy = .1^digits,
        trim_leading_zeros = TRUE,
        format_integers = TRUE
      )
    }
    if (test) {
      d$p <- vapply(variables, \(v) descriptives_test(data[[v]], data[[by]], methods[[v]]), numeric(1))
    }
  }

  if (test) {
    d$p <- the$column_formats$p@formatter(d$p)
    d$p[is.na(d$p) | trimws(d$p) == "NA"] <- ""
  }
  d <- dplyr::mutate(d, dplyr::across(dplyr::everything(), \(v) ifelse(is.na(v), "", v)))

  if (!in_columns) {
    colnames(d)[match(names(subsets), colnames(d))] <- headers
  }
  if (test) {
    colnames(d)[colnames(d) == "p"] <- "*p*"
  }

  attr(d, "no_format_columns") <- "Variable"
  attr(d, "apa_note") <- note_record(
    "descriptives",
    methods = unique(unname(methods[variables[!(variables %in% categorical) &
      !purrr::map_lgl(data[variables], \(x) is.factor(x) || is.character(x) || is.logical(x))]])),
    any_categorical = any(variables %in% categorical) ||
      any(purrr::map_lgl(data[variables], \(x) is.factor(x) || is.character(x) || is.logical(x))),
    missing = if (missing == "note") missing_counts,
    missing_rows = missing == "row" && length(missing_counts) > 0,
    range = isTRUE(range),
    fisher = fisher_variables,
    categorical_test = categorical_test,
    n_dropped = n_dropped,
    by = if (is.null(by)) NULL else label_of(by),
    test = isTRUE(test),
    empty_groups = columns$empty,
    no_sd = no_sd,
    n_groups = columns$n_groups,
    statistics = if (in_columns) statistics,
    n = if (in_columns && is.null(by)) nrow(data),
    # (Without your own words, the header says enough)
    reliability = if (in_columns && !all(is.na(reliability$values)) &&
      !identical(reliability$description, "reliability coefficients")) {
      stats::setNames(reliability$description, reliability$header)
    }
  )
  as_apa7_tbl(d)
}

# Groups ----

#' The columns of a table: which rows of the data each describes, and its header
#'
#' With two grouping variables, there is a column for each combination, under a
#' spanner for each level of the first (TAB-1: an underscore separates a
#' spanner from what is under it).
#' @param groups data frame of the grouping variables, without missing values,
#'   with 0 to 2 columns
#' @param total `TRUE` (the whole sample), `FALSE`, or `"all"` (also each
#'   level of both variables)
#' @param in_columns whether each statistic has a column of its own
#' @returns list with `subsets` (named list of logical vectors, whose names
#'   are only keys, because a level can have any name), `headers`, `empty`
#'   (combinations without cases), and `n_groups`
#' @keywords internal
#' @noRd
descriptives_groups <- function(groups, total, in_columns, call = rlang::caller_env()) {
  values <- lapply(groups, as.character)
  levels <- lapply(groups, \(g) {
    if (is.factor(g)) levels(droplevels(g)) else sort(unique(as.character(g)))
  })
  if (any(lengths(levels) < 2)) {
    cli::cli_abort(
      "{.arg by} must have at least 2 groups{if (length(levels) > 1) ' in each variable'}.",
      call = call
    )
  }
  clean <- \(x) gsub("_", " ", x, fixed = TRUE)
  subsets <- list()
  headers <- empty <- character(0)
  add <- function(label, rows, symbol = "n", open = " (", close = ")") {
    n <- format(sum(rows), big.mark = ",")
    subsets[[paste0("column", length(subsets) + 1)]] <<- rows
    headers <<- c(headers, paste0(label, open, "*", symbol, "* = ", n, close))
  }
  everyone <- rep(TRUE, nrow(groups))
  if (length(levels) < 2) {
    for (l in unlist(levels)) {
      add(clean(l), values[[1]] == l)
    }
    if (length(levels) == 0 || !isFALSE(total)) {
      add("Total", everyone, "N")
    }
  } else {
    for (a in levels[[1]]) {
      for (b in levels[[2]]) {
        rows <- values[[1]] == a & values[[2]] == b
        if (any(rows)) {
          add(paste0(clean(a), "_", clean(b)), rows)
        } else {
          empty <- c(empty, paste0(clean(a), " \u00d7 ", clean(b)))
        }
      }
      if (identical(total, "all")) {
        add(paste0(clean(a), "_Total"), values[[1]] == a)
      }
    }
    if (identical(total, "all")) {
      for (b in levels[[2]]) {
        add(paste0("Total_", clean(b)), values[[2]] == b)
      }
      add("Total_Total", everyone, "N")
    } else if (total && in_columns) {
      # In two rows, so that the statistics below line up with the others
      add("Total", everyone, "N", open = "_", close = "")
    } else if (total) {
      add("Total", everyone, "N")
    }
  }
  list(subsets = subsets, headers = headers, empty = empty, n_groups = length(unlist(levels)))
}

# One column for each statistic ----

#' Check the arguments of a table with one column for each statistic
#' @keywords internal
#' @noRd
check_descriptives_columns <- function(data, variables, categorical, continuous, range, missing, call = rlang::caller_env()) {
  numeric <- vapply(data[variables], is.numeric, logical(1)) & !(variables %in% categorical)
  if (!all(numeric)) {
    cli::cli_abort(
      c(
        "With {.arg summary_functions}, every variable must be numeric: {.val {variables[!numeric]}} {?is/are} categorical.",
        i = "Choose numeric ones, e.g., {.code variables = where(is.numeric)}, and describe the others in another table."
      ),
      call = call
    )
  }
  if (length(continuous) != 1 || !is.null(names(continuous))) {
    cli::cli_abort(
      "With {.arg summary_functions}, {.arg continuous} must be one value for all variables, because it only chooses the test.",
      call = call
    )
  }
  if (isTRUE(range)) {
    cli::cli_abort(
      "With {.arg summary_functions}, show ranges with {.val Range} instead of {.code range = TRUE}.",
      call = call
    )
  }
  if (missing == "row") {
    cli::cli_abort(
      "With {.arg summary_functions}, show the number of nonmissing values with {.val n} instead of {.code missing = \"row\"}.",
      call = call
    )
  }
}

#' Columns of statistics, for each group
#' @param data data frame of the variables
#' @param subsets named list of logical vectors (rows of each group)
#' @param headers headings of the groups, or `NULL` if there are none
#' @param functions named list of functions
#' @returns tibble with a row for each variable, with attribute `statistics`
#'   (the header of each statistic)
#' @keywords internal
#' @noRd
descriptives_columns <- function(data, subsets, headers, functions, digits, call = rlang::caller_env()) {
  statistics <- NULL
  blocks <- lapply(seq_along(subsets), \(i) {
    block <- lapply(functions, \(fn) {
      values <- lapply(data, \(x) {
        x <- x[subsets[[i]]]
        if (all(is.na(x))) {
          # Only counts can be computed
          value <- tryCatch(suppressWarnings(apply_summary(fn, x)), error = \(e) NA_real_)
          return(if (is.integer(value) && length(value) == 1) value else NA_real_)
        }
        summary_value(apply_summary(fn, x), digits, call = call)
      })
      values <- unlist(values, use.names = FALSE)
      if (is.double(values)) {
        # Padded to line up on the decimal point
        values[is.nan(values)] <- NA_real_
        values <- align_chr(values, accuracy = .1^digits, format_integers = TRUE)
      }
      values
    })
    # An underscore would start another row of headers
    names(block) <- gsub("_", " ", names(functions), fixed = TRUE)
    block <- apa_format_columns(tibble::as_tibble(block))
    statistics <<- colnames(block)
    if (!is.null(headers)) {
      colnames(block) <- paste0(headers[i], "_", colnames(block))
    }
    block
  })
  structure(dplyr::bind_cols(blocks), statistics = statistics)
}

# Summaries and tests of each variable ----

#' How each continuous variable is described
#' @keywords internal
#' @noRd
descriptives_methods <- function(continuous, variables, call = rlang::caller_env()) {
  allowed <- c("mean_sd", "median_iqr")
  bad <- setdiff(unname(continuous), allowed)
  if (length(bad) > 0) {
    cli::cli_abort("{.arg continuous} must be {.or {.val {allowed}}}, not {.val {bad}}.", call = call)
  }
  methods <- stats::setNames(rep("mean_sd", length(variables)), variables)
  if (is.null(names(continuous))) {
    methods[] <- continuous[1]
  } else {
    unknown <- setdiff(names(continuous), variables)
    if (length(unknown) > 0) {
      cli::cli_abort("{.arg continuous} names unknown variables: {.val {unknown}}.", call = call)
    }
    methods[names(continuous)] <- continuous
  }
  methods
}

#' p-value of a test of group differences
#' @keywords internal
#' @noRd
descriptives_test <- function(x, g, method, categorical_test = "auto", call = rlang::caller_env()) {
  ok <- !is.na(x) & !is.na(g)
  x <- x[ok]
  g <- droplevels(as.factor(g[ok]))
  if (method == "categorical") {
    tab <- table(x, g)
    expected <- outer(rowSums(tab), colSums(tab)) / sum(tab)
    use_fisher <- categorical_test == "fisher" ||
      (categorical_test == "auto" && any(expected < 5))
    if (use_fisher) {
      p <- tryCatch(
        stats::fisher.test(tab, workspace = 2e7)$p.value,
        error = function(e) {
          cli::cli_warn(c(
            "Fisher's exact test could not be computed for a table with {nrow(tab)} rows and {ncol(tab)} columns, so its {.emph p}-value is missing.",
            i = "Use {.code test = \"chisq\"} for the chi-square test."
          ), call = call)
          NA_real_
        }
      )
      return(structure(p, test = "fisher"))
    }
  }
  result <- tryCatch(
    suppressWarnings(switch(
      method,
      categorical = stats::chisq.test(table(x, g), correct = FALSE)$p.value,
      median_iqr = stats::kruskal.test(x, g)$p.value,
      mean_sd = if (nlevels(g) == 2) {
        stats::t.test(x ~ g)$p.value
      } else {
        oneway_test(x, g)$p.value
      }
    )),
    error = function(e) NA_real_
  )
  result
}

# Note sentences ----

# Statistics that need a definition, by their headers (M, SD, and n do not)
statistic_definitions <- c(
  "Med" = "median",
  "*Mdn*" = "median",
  "IQR" = "interquartile range",
  "MAD" = "median absolute deviation",
  "Var" = "variance"
)

#' @keywords internal
#' @noRd
descriptives_note_sentences <- function(record) {
  sentences <- character(0)
  described <- c(
    if ("mean_sd" %in% record$methods) "*M* (*SD*)",
    if ("median_iqr" %in% record$methods) "*Mdn* (*IQR*)"
  )
  parts <- c(
    if (length(described) > 0 && is.null(record$statistics)) paste0(paste(described, collapse = " or "), " for continuous variables"),
    if (isTRUE(record$any_categorical)) "*n* (%) for categorical variables"
  )
  if (length(parts) > 0) {
    sentences <- c(sentences, paste0("Values are ", paste(parts, collapse = " and "), "."))
  }
  if (isTRUE(record$any_categorical)) {
    sentences <- c(sentences, "Percentages are of nonmissing responses.")
  }
  if (!is.null(record$n)) {
    sentences <- c(sentences, paste0("*N* = ", format(record$n, big.mark = ","), "."))
  }
  if (isTRUE(record$range) || "Range" %in% record$statistics) {
    sentences <- c(sentences, "Ranges are the minimum and maximum.")
  }
  if (isTRUE(record$missing_rows)) {
    sentences <- c(sentences, "Missing rows give the number of missing values.")
  }
  if (length(record$missing) > 0) {
    sentences <- c(
      sentences,
      paste0(
        "Missing values: ",
        and_list(paste0(format(record$missing, big.mark = ",", trim = TRUE), " for ", names(record$missing))),
        "."
      )
    )
  }
  if (isTRUE(record$n_dropped > 0)) {
    sentences <- c(
      sentences,
      # A sentence should not begin with a numeral (APA style)
      paste0(
        "Respondents with a missing value of ", paste(record$by, collapse = " or "),
        " (*n* = ", format(record$n_dropped, big.mark = ","), ") are not included."
      )
    )
  }
  if (length(record$empty_groups) > 0) {
    sentences <- c(
      sentences,
      paste0(
        "Combinations of ", paste(record$by, collapse = " and "),
        " without respondents are not shown: ", and_list(record$empty_groups), "."
      )
    )
  }
  if (isTRUE(record$no_sd)) {
    sentences <- c(sentences, "A dash means that there was only one value, so the standard deviation cannot be computed.")
  }
  if (isTRUE(record$test)) {
    tests <- c(
      if ("mean_sd" %in% record$methods) {
        paste0(
          if (isTRUE(record$n_groups == 2)) "Welch's *t* tests" else "Welch's one-way ANOVAs",
          " (", if (length(described) > 1) "variables described by *M* (*SD*)" else "continuous variables", ")"
        )
      },
      if ("median_iqr" %in% record$methods) {
        paste0(
          "Kruskal", intToUtf8(8211), "Wallis tests (",
          if (length(described) > 1) "variables described by *Mdn* (*IQR*)" else "continuous variables", ")"
        )
      },
      if (isTRUE(record$any_categorical)) {
        if (identical(record$categorical_test, "fisher")) {
          "Fisher's exact tests (categorical variables)"
        } else {
          "chi-square tests of independence (categorical variables)"
        }
      }
    )
    sentences <- c(
      sentences,
      paste0("*p*-values are from ", and_list(tests), " comparing the groups of ", record$by, ".")
    )
    fisher <- record$fisher
    if (!identical(record$categorical_test, "fisher") && length(fisher) > 0) {
      sentences <- c(
        sentences,
        paste0(
          "Fisher's exact test was used instead for ",
          and_list(fisher),
          ", which had expected counts below 5."
        )
      )
    }
  }
  abbreviations <- c(
    if ("median_iqr" %in% record$methods && is.null(record$statistics)) {
      c("*Mdn*" = "median", "*IQR*" = "interquartile range")
    },
    statistic_definitions[names(statistic_definitions) %in% record$statistics],
    record$reliability
  )
  c(sentences, abbreviation_sentence(abbreviations))
}
