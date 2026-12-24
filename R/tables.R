# Break, list, and star columns ----

#' Add break columns
#'
#' Inserts an empty column after (or before) each selected column. In
#' [apa_flextable()], empty columns separate groups of columns, such as
#' those under different column spanners.
#'
#' @param data data.frame or tibble
#' @param ... columns after which break columns are inserted: unquoted or
#'   quoted names, or tidyselect helpers (e.g., `ends_with("_mean")`)
#' @param .before if `TRUE`, break columns are inserted before the selected
#'   columns instead of after them (default: `FALSE`)
#' @param omit_first if `TRUE`, no break column is inserted at the first
#'   selected column
#' @param omit_last if `TRUE`, no break column is inserted at the last
#'   selected column
#' @param d deprecated; use `data`
#'
#' @return data.frame or tibble
#' @export
#'
#' @examples
#' d <- data.frame(x_n = 3, x_mean = 4,
#'             y_n = 5, y_mean = 6,
#'             z_n = 4, z_mean = 4)
#' # Unquoted variable names
#' add_break_columns(d, x_mean)
#'
#' # Character vector
#' add_break_columns(d, c("y_n", "z_n"),  .before = TRUE)
#'
#' # Tidyselect function (contains, starts_with, ends_with,
#' # matches, num_range, all_of, any_of)
#' # Insert columns after all columns
#' # ending with "_mean" except the last instance
#' add_break_columns(d,
#'                   dplyr::ends_with("_mean"),
#'                   omit_last = TRUE)
add_break_columns <- function(
  data,
  ...,
  .before = FALSE,
  omit_first = FALSE,
  omit_last = FALSE,
  d
) {
  selection <- rlang::enquos(...)
  if (!missing(d)) {
    warn_renamed_arg("d", "data", "add_break_columns")
    # With `d` named, the first unnamed argument (a selection) went to `data`
    if (!missing(data)) {
      selection <- c(list(rlang::enquo(data)), selection)
    }
    data <- d
  }
  # Columns that do not exist are ignored; break columns follow the column order
  selected <- names(tidyselect::eval_select(
    rlang::expr(c(!!!selection)),
    data,
    allow_rename = FALSE,
    strict = FALSE
  ))
  where_names <- colnames(data)[colnames(data) %in% selected]

  if (omit_first && length(where_names) > 0) {
    where_names <- where_names[-1]
  }

  if (omit_last && length(where_names) > 0) {
    where_names <- where_names[-length(where_names)]
  }

  if (length(where_names) == 0) {
    return(data)
  }

  # Numbered after any break columns that the data already have
  existing <- grep("^apa7breakcolumn[0-9]+$", colnames(data), value = TRUE)
  last <- max(0, as.integer(sub("^apa7breakcolumn", "", existing)))
  blank_names <- paste0("apa7breakcolumn", last + seq_along(where_names))

  where_numbers <- seq(1, ncol(data))[colnames(data) %in% where_names]
  shifter <- 1L - .before * 1L
  keys <- insert_at(
    colnames(data),
    ats = where_numbers + shifter,
    values = blank_names
  )
  data[, blank_names] <- NA
  data[, keys]
}

#' Make a column into a list column
#'
#' @param data data.frame or tibble
#' @param ... Column name or tidyselect function. Select columns. Default is first column
#' @param type list type: `"1"` (default) for 1, 2, 3; `"a"` for a, b, c; `"A"` for A, B, C; `"i"` for i, ii, iii; or `"I"` for I, II, III
#' @param sep text between the list label and the item (default: `". "`, as in "1. ")
#' @param merge If `TRUE`, list columns will be united with their respective text columns.
#'
#' @return data.frame
#' @export
#'
#' @examples
#' d <- data.frame(x = letters[1:5], y = letters[2:6])
#' # default is first column
#' add_list_column(d) |>
#'   apa_flextable()
#' # select any column
#' add_list_column(d, y) |>
#'   apa_flextable()
#' add_list_column(d, type = "a", sep = ") ") |>
#'  apa_flextable()
#' add_list_column(d, merge = TRUE)
add_list_column <- function(
  data,
  ...,
  type = c("1", "a", "A", "I", "i"),
  sep = ".\u00A0",
  merge = FALSE
) {
  type <- match.arg(type)
  # l <- rlang::list2(...)
  nn <- colnames(dplyr::select(data, ...))
  if (length(nn) == 0 && length(colnames(data))) {
    nn <- colnames(data)[1]
  }
  k <- nrow(data)
  vseq <- seq_len(k)

  if (type == "1") {
    vl <- paste0(vseq, sep)
  } else if (tolower(type) == "i") {
    rmn <- utils::as.roman(vseq)
    if (type == "i") {
      rmn <- tolower(rmn)
    }
    vl <- paste0(rmn, sep, recycle0 = TRUE)
  } else {
    vl <- paste0(rep_letters(vseq, type = type), sep, recycle0 = TRUE)
  }

  for (n in nn) {
    vn <- paste0(n, "apa7listcolumn")
    if (merge) {
      data[n] <- paste0(vl, data[[n]])
    } else {
      data[vn] <- vl
      data <- dplyr::relocate(
        data,
        dplyr::all_of(vn),
        .before = dplyr::all_of(n)
      )
    }
  }
  data
}

#' Adds stars next to a column based on p-values
#'
#' @param data data.frame or tibble
#' @param ... Column name or tidyselect function. Select columns
#' @param p Column name or tidyselect function. Select p-value column name. The column may have numbers or text formatted by [apa_p()].
#' @param merge merge and balance columns (default: `FALSE`)
#' @param star text for each star. If it is not the default, `prefix` is not used.
#' @inheritParams p2stars
#'
#' @return data.frame
#' @export
#'
#' @examples
#' data.frame(b = c(1.4,2.2),
#'            p = c(.54, .02)) |>
#'  add_star_column(b, p)
add_star_column <- function(
  data,
  ...,
  p = "p",
  merge = FALSE,
  superscript = TRUE,
  star = "\\*",
  alpha = c(0.05, .01, .001),
  first_alpha_marginal = FALSE,
  add_trailing_space = FALSE,
  prefix = "\\"
) {
  p_names <- colnames(dplyr::select(data, {{ p }}))
  where_names <- colnames(dplyr::select(data, ...))

  if (length(p_names) == 0) {
    cli::cli_abort("{.arg p} must select a column of {.arg data}.") # nocov
  }

  if (length(where_names) == 0) {
    cli::cli_abort("{.arg ...} must select at least one column of {.arg data}.") # nocov
  }

  # In the order of the data, however they were selected
  where_names <- colnames(data)[colnames(data) %in% where_names]
  star_names <- paste0(where_names, "apa7starcolumn")

  where_numbers <- seq(1, ncol(data))[colnames(data) %in% where_names]
  keys <- insert_at(
    colnames(data),
    ats = where_numbers + 1,
    values = star_names
  )
  p_stars <- p2stars(
    data[[p_names]],
    first_alpha_marginal = first_alpha_marginal,
    superscript = superscript,
    alpha = alpha,
    add_trailing_space = add_trailing_space,
    prefix = prefix
  )

  one_star <- paste0(prefix, "*")
  if (star != "\\*") {
    p_stars <- gsub(one_star, star, p_stars, fixed = TRUE)
    one_star <- star
  }

  for (wn in where_names) {
    sn <- paste0(wn, "apa7starcolumn")
    data[, sn] <- ifelse(data[[wn]] == "" | is.na(data[[wn]]), "", p_stars)
  }

  data <- data[, keys]

  if (merge) {
    for (wn in where_names) {
      sn <- paste0(wn, "apa7starcolumn")
      stars <- data[[sn]]
      # One figure space for each star (or dagger)
      k <- stringr::str_count(stars, stringr::fixed(one_star)) +
        stringr::str_count(stars, stringr::fixed("\u2020")) * (one_star != "\u2020")
      script <- ifelse(superscript & k > 0, "^", "")
      merged <- paste0(script, strrep("&numsp;", k), script, data[[wn]], stars, recycle0 = TRUE)
      merged[is.na(data[[wn]])] <- NA
      data[[wn]] <- merged
      data[sn] <- NULL
    }
  }
  data
}

#' Add columns that separate significance stars from numbers
#'
#' @param data data.frame or tibble
#' @param ... Column name or tidyselect function. Select columns
#' @param superscript make stars superscript
#' @param star character to use for stars (default: "\\*")
#' @param star_replace character to replace stars with (default: "\\\\*")
#'
#' @return data.frame or tibble
#' @export
#'
#' @examples
#' tibble::tibble(x = c(".45", ".58*", ".68**"),
#'                y = c(1,2,3),
#'                z = 4:6) |>
#'                separate_star_column(x)
separate_star_column <- function(
  data,
  ...,
  superscript = TRUE,
  star = "\\*",
  star_replace = "\\\\*"
) {
  apa7rownumber <- apa7starvalue <- apa7starname <- apa7starcolumn <- NULL

  selection <- rlang::enquos(...)
  .dots <- if (length(selection) == 0) {
    colnames(data)
  } else {
    names(tidyselect::eval_select(rlang::expr(c(!!!selection)), data, allow_rename = FALSE))
  }
  ss <- ifelse(superscript, "^", "")

  d <- data |>
    dplyr::mutate(dplyr::across(dplyr::all_of(.dots), as.character)) |>
    dplyr::mutate(apa7rownumber = dplyr::row_number()) |>
    tidyr::pivot_longer(
      cols = dplyr::all_of(.dots),
      names_to = "apa7starname",
      values_to = "apa7starvalue"
    ) |>
    dplyr::mutate(
      apa7starcolumn = stringr::str_extract(
        apa7starvalue,
        paste0("[", star, "]+")
      ) |>
        stringr::str_replace_all(star, star_replace),
      apa7starvalue = stringr::str_remove_all(apa7starvalue, star)
    ) |>
    dplyr::mutate(
      apa7starcolumn = ifelse(
        is.na(apa7starcolumn),
        apa7starcolumn,
        paste0(ss, apa7starcolumn, ss)
      )
    ) |>
    tidyr::pivot_wider(
      names_from = apa7starname,
      values_from = c(apa7starvalue, apa7starcolumn),
      names_glue = "{apa7starname}_{.value}",
      names_vary = "slowest"
    ) |>
    dplyr::select(-apa7rownumber) |>
    dplyr::rename_with(\(.x) stringr::str_remove(.x, "_apa7starvalue")) |>
    dplyr::rename_with(
      \(.x) stringr::str_replace(.x, "_apa7starcolumn", "apa7starcolumn")
    )

  # names of star columns
  star_keys <- d |>
    dplyr::select(dplyr::ends_with("apa7starcolumn")) |>
    colnames()

  # names of  variable with accompanying star columns
  r_keys <- stringr::str_remove(star_keys, "apa7starcolumn$")

  # all columns
  c_names <- colnames(data)

  # reordered columns with star columns
  c_names_reordered <- purrr::map(c_names, \(cn) {
    if (cn %in% r_keys) {
      paste0(cn, c("", "apa7starcolumn"))
    } else {
      cn
    }
  }) |>
    unlist()

  # Return reordered columns
  dplyr::select(d, dplyr::all_of(c_names_reordered))
}

# Correlation tables ----

#' APA-formatted correlation table
#'
#' @param data data.frame or tibble with variables to be correlated, or the
#'   output of [correlation::correlation()] (see Details)
#' @param alpha *p*-value thresholds for significance stars, from largest to
#'   smallest (default: `c(.05, .01, .001)`, for one, two, and three stars).
#'   With `bold_significant = TRUE`, only the first is used.
#' @param digits number of decimal places of the correlations (unaffected by
#'   `apa7_defaults(accuracy = )`)
#' @param bold_significant if `TRUE`, correlations with *p* below the first
#'   `alpha` are bolded instead of starred. If `FALSE` (default), they are not.
#' @param star_significant if `TRUE` (default), significant correlations get
#'   stars (one for each `alpha` they are below). Ignored when
#'   `bold_significant = TRUE`. Model tables such as [apa_parameters()] do the
#'   same with their `starred` and `bolded` arguments.
#' @param significance_note if `TRUE` (default), the note explains the stars
#'   (or the bolding) when any correlation is significant
#' @param output,note,font_family,font_size,text_color,border_color,border_width,line_spacing,table_width
#'   deprecated. If any is given, a flextable is returned as in apa7 0.2.0,
#'   with a warning (except `output = "tibble"`, which returns the table).
#'   Pass the table to [apa_flextable()] instead, which takes the same styling
#'   arguments, with `note = TRUE` for the note or a character string for a
#'   note of your own.
#' @param p_value deprecated; use `alpha`
#' @param summary_functions Any named list of functions that summarize data columns (e.g., `list(Mean = mean, SD = sd)`). Can also be a character vector of function names (e.g., `c("n", "M", "SD")`). Functions available in a character vector: IQR, Interquartile Range, Kurtosis, MAD, Median Absolute Deviation, M, Mean, Med, Median, n, N, Quantile, Range, SD, Skewness, Var, Variance
#' @param keep_empty_star_columns if `TRUE` (default), every correlation
#'   column keeps its star column, even when no correlation in it is
#'   significant, so that the columns have the same width. If `FALSE`, empty
#'   star columns are removed.
#' @param column_formats [column_formats()] object that formats the summary
#'   columns (e.g., *M* and *SD*). If `NULL` (default), the column formats
#'   set with [apa7_defaults()].
#' @param method kind of correlation (e.g., `"pearson"`, `"spearman"`,
#'   `"kendall"`, `"biweight"`, or `"percentage"`), passed to
#'   [correlation::correlation()]. Not used for [correlation::correlation()]
#'   output.
#' @param p_adjust method of adjusting the *p*-values (and so the stars) for
#'   multiple comparisons (e.g., `"holm"`, `"bonferroni"`, or `"fdr"`).
#'   Unlike [correlation::correlation()], the default is `"none"`. Not used
#'   for [correlation::correlation()] output.
#' @param partial if `TRUE`, partial correlations, each controlling for all
#'   other variables in the table. Not used for [correlation::correlation()]
#'   output.
#' @param format_variable_names if `TRUE` (default), code-like variable names
#'   (e.g., `reading_comp`) are formatted with the `Variable` column format
#'   ("Reading comp"), and names that are already written for display (e.g.,
#'   "Reading comprehension") are kept. If `FALSE`, every name is shown as it
#'   is.
#' @param labels named character vector of variable labels, named by the
#'   column names (e.g., `c(reading_comp = "Reading comprehension")`), used
#'   as written. They are added to the default labels set with
#'   [apa7_defaults()] (`labels`, or the `labels` of `column_formats`), and
#'   replace them for the variables they name.
#' @param ... other arguments passed to [correlation::correlation()] (e.g.,
#'   `robust = TRUE`, `winsorize = .2`, or `multilevel = TRUE`). Not used for
#'   [correlation::correlation()] output.
#' @details
#' `apa_cor()` computes the correlations with [correlation::correlation()].
#' By default, they are Pearson correlations of all pairwise complete
#' observations, and the stars are for unadjusted *p*-values. Use `method`,
#' `p_adjust`, `partial`, and the other arguments of
#' [correlation::correlation()] for other kinds of correlations. The column
#' names of `data` are the variable names in the table (see
#' `format_variable_names`), and they can contain
#' spaces and symbols (e.g., `"Reading comprehension"`) for every kind of
#' correlation: `apa_cor()` gives the variables internal names while the
#' correlations are computed. Logical columns are correlated as 0 and 1.
#'
#' Partial correlations are tested with *N* - 2 - *k* degrees of freedom, where
#' *k* is the number of control variables, so that a partial Pearson
#' correlation has the same *p*-value as the coefficient of the predictor in a
#' regression with the same control variables. Through version 0.8.8,
#' [correlation::correlation()] itself uses *N* - 2, so `apa_cor()` computes
#' the tests again, also when its output is given as `data`. This applies to correlations tested with *t*
#' (Pearson, winsorized, biweight, and percentage bend correlations). Partial
#' rank correlations (e.g., Spearman and Kendall) and multilevel correlations
#' keep the tests of the correlation package, which do not take the number of
#' control variables into account.
#'
#' The output of [correlation::correlation()] can also be passed as `data`.
#' The table shows its correlations and *p*-values, and the summary columns
#' are computed from the data that [correlation::correlation()] keeps with
#' its results. Note that [correlation::correlation()] uses Holm's method by
#' default, so the stars are for adjusted *p*-values unless
#' `p_adjust = "none"`, and that its partial and multilevel correlations do
#' not accept variable names with spaces. For those, use
#' `apa_cor(data, partial = TRUE)` instead.
#'
#' `apa_cor()` returns an `apa7_tbl`, which is displayed as an APA-style
#' table in documents (see [apa7_tbl]). [apa_note()] writes its note: what
#' kind of correlations are shown (unless they are ordinary Pearson
#' correlations), how the *p*-values were adjusted for multiple comparisons,
#' and what the stars or bold values mean. With apaquarto, use the
#' `apa-note` chunk option (e.g., `#| apa-note: !expr apa7::apa_note(tbl)`).
#' Otherwise, use `apa_flextable(tbl, note = TRUE)`. Correlations computed by
#' group, between two sets of variables, or with Bayesian methods are not yet
#' supported.
#'
#' In apa7 0.2.0 and earlier, `apa_cor()` computed the correlations with
#' [psych::corTest()]. Its `adjust` argument is still accepted as
#' `p_adjust`, with a warning, and `use = "complete"` removes incomplete
#' rows, with a warning. Until apa7 0.3.0, `apa_cor()` returned a flextable
#' with the note below it, and it took the arguments that style a flextable.
#' These arguments still work, with a warning.
#' @importFrom rlang .data
#'
#' @references
#' Benjamini, Y., & Hochberg, Y. (1995). Controlling the false discovery
#' rate: A practical and powerful approach to multiple testing. *Journal of the
#' Royal Statistical Society: Series B (Methodological), 57*(1), 289--300.
#' \doi{10.1111/j.2517-6161.1995.tb02031.x}
#'
#' Holm, S. (1979). A simple sequentially rejective multiple test
#' procedure. *Scandinavian Journal of Statistics, 6*(2), 65--70.
#' @return `apa7_tbl` (tibble)
#' @export
#'
#' @examples
#' tbl <- apa_cor(mtcars[, c("mpg", "am", "gear", "carb")])
#' tbl
#' apa_note(tbl)
#'
#' # A flextable with the note below it, for documents without apaquarto
#' apa_flextable(tbl, note = TRUE)
#'
#' # Significant correlations in bold instead of starred
#' apa_cor(mtcars[, c("mpg", "am", "gear", "carb")], bold_significant = TRUE)
#'
#' # Partial Spearman correlations, with variable names that have spaces
#' d <- mtcars[, c("mpg", "wt", "hp")]
#' names(d) <- c("Miles per gallon", "Weight (1000 lbs)", "Gross horsepower")
#' apa_cor(d, method = "spearman", partial = TRUE)
#'
#' # Output of correlation::correlation()
#' correlation::correlation(trees, method = "spearman") |>
#'   apa_cor()
apa_cor <- function(
  data,
  alpha = c(.05, .01, .001),
  digits = 2,
  bold_significant = FALSE,
  star_significant = TRUE,
  significance_note = TRUE,
  keep_empty_star_columns = TRUE,
  summary_functions = list(M = mean, SD = stats::sd),
  column_formats = NULL,
  method = "pearson",
  p_adjust = "none",
  partial = FALSE,
  format_variable_names = TRUE,
  labels = NULL,
  ...,
  output,
  note,
  font_family,
  font_size,
  text_color,
  border_color,
  border_width,
  line_spacing,
  table_width,
  p_value
) {
  if (!missing(p_value)) {
    warn_renamed_arg("p_value", "alpha", "apa_cor")
    alpha <- p_value
  }
  # Arguments of apa7 0.2.0, when apa_cor() returned a flextable
  styling_args <- c(
    "font_family", "font_size", "text_color", "border_color", "border_width",
    "line_spacing", "table_width"
  )
  given <- c("output", "note", styling_args)[c(
    !missing(output), !missing(note), !missing(font_family),
    !missing(font_size), !missing(text_color), !missing(border_color),
    !missing(border_width), !missing(line_spacing), !missing(table_width)
  )]
  value <- name <- Variable <- k <- NULL
  if (is.null(column_formats)) {
    column_formats <- the$column_formats
  }

  if (bold_significant) {
    star_significant <- FALSE
  }

  # Correlations are computed by correlation::correlation(), here or by the
  # user beforehand
  if (!inherits(data, "easycorrelation")) {
    data <- correlation_from_data(
      data,
      method = method,
      p_adjust = p_adjust,
      partial = partial,
      ...
    )
  }
  parts <- correlation_parts(data)
  ct <- parts$ct
  data <- parts$data
  if (is.null(data)) {
    # Without the data, there is nothing to summarize
    summary_functions <- NULL
    data <- tibble::as_tibble(
      stats::setNames(rep(list(numeric(0)), length(parts$vars)), parts$vars)
    )
  }
  v_names <- colnames(data)
  v_seq <- seq_len(ncol(data))
  # Names shown in the table: labels (FMT-9), or code-like names
  # reformatted (FMT-8)
  v_display <- display_names(
    v_names,
    labels = resolve_labels(labels, column_formats, data = data),
    format = format_variable_names,
    formatter = column_formats$Variable@formatter
  )

  R <- apply(
    X = ct$r,
    MARGIN = 2,
    FUN = signs::signs,
    accuracy = .1^digits,
    trim_leading_zeros = TRUE
  )

  if (bold_significant) {
    p <- ifelse(c(ct$p) <= alpha[1], "**", "")
    R <- matrix(paste0(p, c(R), p), nrow = length(v_names))
    colnames(R) <- v_names
    rownames(R) <- v_names
  }

  R[upper.tri(R)] <- NA
  diag(R) <- "\u2014"
  if (!star_significant || bold_significant) {
    # Without star columns, the values are padded to line up on the decimal
    R <- pad_correlations(R)
  }

  R <- tibble::as_tibble(R)

  star_names <- paste0(v_names, "apa7starcolumn")
  remove_star_columns <- star_names

  if (star_significant && !bold_significant) {
    my_p <- c(ct$p)
    p <- character(length = length(my_p))

    p_note <- character(length(alpha))
    ii <- 0
    for (pv in alpha) {
      ii <- ii + 1
      p_note[ii] <- paste0(
        "^",
        paste0(rep("\\*", ii), collapse = ""),
        "\u00A0^*p*&nbsp;\u2264&nbsp;",
        stringr::str_remove(as.character(pv), "^0")
      )

      p[my_p <= pv] <- paste0(p[my_p <= pv], "\\*")
    }

    p[nchar(p) > 0] <- paste0("^", p[nchar(p) > 0], "^")

    Rstar <- matrix(p, nrow = length(v_names))

    colnames(Rstar) <- star_names
    rownames(Rstar) <- star_names

    Rstar[upper.tri(Rstar, diag = TRUE)] <- ""
    Rstar <- tibble::as_tibble(Rstar)

    k_p <- Rstar |>
      tidyr::pivot_longer(dplyr::everything()) |>
      dplyr::mutate(k = stringr::str_count(value, "\\*")) |>
      dplyr::arrange(k) |>
      dplyr::pull(k) |>
      unique()

    remove_star_columns <- Rstar |>
      dplyr::summarise(
        dplyr::across(dplyr::everything(), \(x) max(nchar(x)))
      ) |>
      tidyr::pivot_longer(dplyr::everything()) |>
      dplyr::filter(value == 0) |>
      dplyr::pull(name)

    if (length(star_names) != length(remove_star_columns)) {
      if (keep_empty_star_columns) {
        remove_star_columns <- ""
      }
    }
  } else {
    kP <- ct$p
    kP[upper.tri(kP)] <- NA
    k_p <- c(kP)
    k_p <- k_p[!is.na(k_p)]
    k_p <- k_p[k_p <= alpha[1]]
    k_p <- (length(k_p) > 0) * 1
  }

  if (length(summary_functions) > 0 && !all(is.na(summary_functions))) {
    if (is.character(summary_functions)) {
      summary_functions <- the$summary_functions[summary_functions]
    }
    d_msd <- tibble::enframe(summary_functions) |>
      dplyr::mutate(
        value = purrr::map(.data$value, \(fn) {
          new_fn <- purrr::possibly(\(x) fn(x, na.rm = TRUE))

          safe_fn <- function(x) {
            res <- new_fn(x)
            if (is.null(res)) {
              res <- fn(x) # nocov
            }
            res
          }

          data |>
            dplyr::summarise(
              dplyr::across(dplyr::everything(), safe_fn)
            )
        })
      ) |>
      tidyr::pivot_wider() |>
      dplyr::reframe(
        dplyr::across(
          dplyr::everything(),
          unlist
        )
      ) |>
      dplyr::mutate(Variable = v_display) |>
      dplyr::select(Variable, dplyr::everything()) |>
      dplyr::mutate(
        dplyr::across(
          dplyr::where(is.double),
          # Padded to line up on the decimal point
          \(x) align_chr(x, accuracy = .1^digits, format_integers = TRUE)
        )
      ) |>
      dplyr::mutate(
        apa7listcolumn = paste0(
          dplyr::row_number(),
          ".\u2009"
        ),
        .before = Variable
      )
  } else {
    d_msd <- tibble::tibble(Variable = v_display) |>
      dplyr::mutate(
        apa7listcolumn = paste0(
          dplyr::row_number(),
          ".\u2009"
        ),
        .before = Variable
      )
  }

  colnames(R) <- v_seq

  if (star_significant && !bold_significant) {
    v_names_star <- rbind(
      v_seq,
      paste0(v_names, "apa7starcolumn")
    ) |>
      c()

    R <- cbind(R, Rstar) |>
      dplyr::select(dplyr::all_of(v_names_star))

    if (!keep_empty_star_columns && nchar(remove_star_columns) > 0) {
      R <- R |>
        dplyr::select(-dplyr::all_of(remove_star_columns))
    }
  }

  star_names <- star_names[!(star_names %in% remove_star_columns)]

  d_R <- dplyr::bind_cols(d_msd, R)

  # Summary columns get their formats and headers (e.g., *M*), and the
  # variable names, already formatted, are left alone
  cf <- column_formats
  cf$Variable <- NULL
  d_R <- apa_format_columns(d_R, column_formats = cf)

  attr(d_R, "cortest") <- ct
  attr(d_R, "no_format_columns") <- "Variable"
  # apa_flextable() lays out the table with cor_layout()
  attr(d_R, "apa7_cor_layout") <- list(
    starred = star_significant && !bold_significant,
    number_chars = max(nchar(d_msd[["apa7listcolumn"]]))
  )
  attr(d_R, "apa_note") <- list(
    table = "cor",
    sentences = parts$sentences,
    show_significance = significance_note &&
      (bold_significant || star_significant) &&
      any(k_p > 0),
    bolded = bold_significant,
    cutoff = sub("^0", "", formatC(alpha[1], digits = 2, format = "fg")),
    star_note = if (star_significant && !bold_significant && any(k_p > 0)) {
      paste0(p_note[k_p], collapse = ". ")
    }
  )
  attr(d_R, "apa7_text") <- correlation_text(parts$pairs, v_names, v_display, digits, column_formats)
  d_R <- as_apa7_tbl(d_R)

  if (length(given) > 0) {
    d_R <- cor_deprecated_flextable(
      d_R,
      given = given,
      output = if (missing(output)) "flextable" else output,
      note = if (missing(note)) TRUE else note,
      styling = mget(intersect(given, styling_args))
    )
  }
  d_R
}

# Flextables in APA style ----

#' Convert data to flextable consistent with APA style
#'
#' The `apa_flextable` function formats a data frame and converts it to a
#' flextable in APA style. See Details for the steps it takes.
#'
#' @details
#' With a few minor details omitted, `apa_flextable` does roughly this:
#'
#' 1. Adds a break column between adjacent column spanners, if
#'    `add_breaks_between_spanners = TRUE` and `separate_headers = TRUE`. A
#'    break column is a narrow blank column without borders, so the rules
#'    under adjacent spanners do not touch.
#' 2. If `auto_format_columns = TRUE`, turns columns of whole numbers (e.g.,
#'    degrees of freedom) into integers so that they have no decimals. Then
#'    formats the columns with [apa_format_columns()]. Columns named in
#'    `no_format_columns`, or in a `"no_format_columns"` attribute of the data
#'    (set by functions such as [apa_loadings()]), are left as they are.
#' 3. Makes the flextable. With `row_title_column`, it first restructures the
#'    data with [flextable::as_grouped_data()], and each row title gets a rule
#'    above it (`row_title_border`).
#' 4. Separates the headers into spanners and deckered heads, if
#'    `separate_headers = TRUE`.
#' 5. Left-aligns the first column and centers the columns of numbers.
#' 6. Applies [apa_style()] to style the table and convert markdown, if
#'    `apa_style = TRUE`.
#' 7. Aligns the row titles (`row_title_align`) and indents the rows under
#'    them (`left_column_padding`).
#' 8. Sets the column widths with [pretty_widths()], if `pretty_widths = TRUE`.
#' 9. Lines up numbers padded by [align_chr()] on their decimal points.
#' 10. Draws a rule above the rows named in a `"rule_above"` attribute of the
#'    data (set by functions such as [apa_loadings()] and [apa_chisq()]).
#' 11. Adds the note, if `note` is given. It is added last so that a long note
#'    does not widen the columns.
#'
#' For a step-by-step version of this process, see the article
#' [Building Tables by Hand](https://wjschne.github.io/apa7/articles/summarize.html).
#'
#' @param data data.frame or tibble
#' @param row_title_column column whose values become heading rows that group
#'   the rows below them (unquoted or quoted name, or a tidyselect helper). The
#'   column itself is not displayed. Rows should already be sorted by it.
#' @param row_title_align alignment of the heading rows: `"left"` (default),
#'   `"center"`, or `"right"`
#' @param row_title_prefix text placed before each heading (e.g., `"Group"`
#'   gives "Group A")
#' @param row_title_sep text between `row_title_prefix` and the heading
#'   (default: a space)
#' @param row_title_border border drawn around each group of rows: a list of
#'   `color`, `style`, and `width` (in points), as in [officer::fp_border()]
#' @param left_column_padding left padding of the first column's body rows, in points, which indents them under left-aligned heading rows (only used with `row_title_column` and `row_title_align = "left"`)
#' @param col_keys columns to display, in order (default: all columns of
#'   `data`), passed to [flextable::flextable()]
#' @param cwidth,cheight initial cell width and height in inches, passed to
#'   [flextable::flextable()]. With `pretty_widths = TRUE` (default), the
#'   widths are then fitted to the contents and `table_width`.
#' @param apa_style if `TRUE` (default), [apa_style()] is applied (fonts,
#'   borders, spacing, and markdown)
#' @param separate_headers if `TRUE` (default), column names with an
#'   underscore become two header rows: the part before it is a column
#'   spanner over the columns that share it (e.g., `Model 1_B` and
#'   `Model 1_SE` share a "Model 1" spanner)
#' @param auto_format_columns if `TRUE` (default), columns whose names have a
#'   format in `column_formats` (e.g., `p`, `SE`, or `R2`) are formatted and
#'   given APA headers with [apa_format_columns()]
#' @param column_formats a [column_formats()] object. If `NULL` (default), the
#'   column formats set with [apa7_defaults()].
#' @param pretty_widths if `TRUE` (default), column widths are fitted to the
#'   contents and to `table_width` with [pretty_widths()]
#' @param no_format_columns Column name or tidyselect function. selected columns are not formatted. Columns named in a `"no_format_columns"` attribute of `data` (set by functions such as [apa_loadings()]) are not formatted either. Likewise, a rule is drawn above the first body row whose first-column text matches a `"rule_above"` attribute of `data`.
#' @param add_breaks_between_spanners if `TRUE` (default), a narrow empty
#'   column separates adjacent column spanners (see `separate_headers`), so
#'   that their rules do not touch
#' @param note table note placed below the table, after "*Note*.". The note is single-spaced. If `TRUE`, the note is written by [apa_note()] from what a table function such as [apa_anova()], [apa_parameters()], or [apa_loadings()] recorded. A character string is used as the note (markdown is allowed), and `NULL` or `FALSE` (default) adds no note. Use this for documents that are not made with apaquarto. With apaquarto, use the `apa-note` chunk option instead (e.g., `#| apa-note: !expr apa7::apa_note(tbl)`), so that the note is placed and styled by apaquarto and is not added twice.
#' @inheritParams apa_style
#' @param no_markdown_columns_header column headers that are not treated as
#'   markdown. If `NULL` (default), every header is treated as markdown. (In
#'   [apa_style()], the default is `no_markdown_columns`. Here it differs
#'   because numeric columns are added to `no_markdown_columns`, and their
#'   headers still need markdown.)
#' @param ... passed to [apa_style()]. Every argument of [apa_style()] is also
#'   an argument of `apa_flextable()`, so this is rarely needed.
#'
#' @references
#' American Psychological Association. (2020). *Publication manual of the
#' American Psychological Association* (7th ed.). \doi{10.1037/0000165-000}
#' @return flextable::flextable
#' @export
#'
#' @examples
#' # Means and SDs, with a heading row for each transmission type
#' d <- mtcars
#' d$am <- factor(d$am, levels = 0:1, labels = c("Automatic", "Manual"))
#' d[, c("am", "mpg", "hp", "wt")] |>
#'   tidyr::pivot_longer(-am, names_to = "Variable") |>
#'   dplyr::summarise(Mean = mean(value), SD = sd(value), .by = c(am, Variable)) |>
#'   dplyr::arrange(am) |>
#'   apa_flextable(row_title_column = am, row_title_align = "center")
#'
#' # Widths for a landscape page, one column of a two-column page, and 10 cm
#' \donttest{
#' fit <- lm(mpg ~ wt + hp, data = mtcars)
#' apa_flextable(apa_parameters(fit), table_width = "landscape")
#' apa_flextable(apa_parameters(fit), table_width = "column")
#' apa_flextable(apa_parameters(fit), table_width = c(cm = 10))
#' }
apa_flextable <- function(
  data,
  row_title_column = NULL,
  row_title_align = "left",
  row_title_prefix = "",
  row_title_sep = " ",
  row_title_border = list(
    color = "gray20",
    style = "solid",
    width = 1
  ),
  left_column_padding = 20,
  col_keys = colnames(data),
  cwidth = .75,
  cheight = .25,
  header_align_vertical = c("top", "middle", "bottom"),
  separate_headers = TRUE,
  apa_style = TRUE,
  font_family = NULL,
  font_size = NULL,
  text_color = "black",
  border_color = "black",
  border_width = 0.5,
  line_spacing = NULL,
  horizontal_padding = 3,
  table_align = "left",
  layout = "autofit",
  table_width = NULL,
  markdown = TRUE,
  markdown_header = markdown,
  markdown_body = markdown,
  no_markdown_columns = NULL,
  no_markdown_columns_header = NULL,
  no_format_columns = NULL,
  auto_format_columns = TRUE,
  column_formats = NULL,
  pretty_widths = TRUE,
  add_breaks_between_spanners = TRUE,
  note = NULL,
  ...
) {
  # Correlation tables from apa_cor() are laid out by cor_layout()
  cor_layout_record <- attr(data, "apa7_cor_layout", exact = TRUE)
  # Read before the data are changed: dplyr::mutate() drops the attributes
  # of data frames that are not tibbles (e.g., lists of models from
  # apa_parameters(), of class grouped_data)
  note_source <- data
  rule_above <- attr(data, "rule_above", exact = TRUE)
  table_width <- resolve_table_width(table_width)
  if (is.null(line_spacing)) {
    line_spacing <- the$line_spacing
  }
  if (is.null(font_size)) {
    font_size <- the$font_size
  }
  # Prevent check warning
  column_n <- row_title <- value <- name <- newname <-
    cnames <- cnames_no_sep <- spanner_deckered <-
      deckered <- spanner <- name1 <- name <- value <-
        break_column <- NULL

  rtc <- rlang::enquo(row_title_column)

  rtc_val <- tryCatch(
    names(suppressWarnings(tidyselect::eval_select(rtc, data))),
    error = function(e) NULL
  )

  row_title_column <- dplyr::select(data, dplyr::all_of(rtc_val)) |>
    colnames()

  if (is.null(rtc_val)) {
    row_title_column <- dplyr::select(
      data,
      {{ row_title_column }}
    ) |>
      colnames()
  } else {}

  header_align_vertical <- match.arg(header_align_vertical)

  no_markdown_columns_header <- dplyr::select(
    data,
    {{ no_markdown_columns_header }}
  ) |>
    colnames()

  no_format_columns <- dplyr::select(data, {{ no_format_columns }}) |>
    colnames()

  # Tables such as apa_loadings() mark columns that must not be reformatted
  no_format_columns <- union(
    no_format_columns,
    intersect(attr(data, "no_format_columns", exact = TRUE), colnames(data))
  )

  # Get default column formats
  if (is.null(column_formats)) {
    column_formats <- the$column_formats
  }

  if (row_title_prefix == "") {
    row_title_sep <- ""
  }

  # Use tidyselect to find column names
  numeric_columns <- dplyr::select(data, dplyr::where(is.numeric)) |> colnames()

  # if (!is.null(no_markdown_columns)) {
  no_markdown_columns <- dplyr::select(data, {{ no_markdown_columns }}) |>
    colnames()
  # } else {
  # no_markdown_columns <- character(0)
  # }
  no_markdown_columns <- unique(c(no_markdown_columns, numeric_columns))

  if (!is.null(no_markdown_columns_header)) {
    no_markdown_columns_header <- dplyr::select(
      data,
      {{ no_markdown_columns_header }}
    ) |>
      colnames()
  }

  # Insert breaks between column spanners
  if (add_breaks_between_spanners && separate_headers) {
    cf_names <- column_formats@get_column_names
    cf_names_no_sep <- stringr::str_replace_all(cf_names, "_", "apa7separator")
    names(cf_names_no_sep) <- cf_names

    brk_col <- tibble::tibble(
      cnames = colnames(data),
      cnames_no_sep = stringr::str_replace_all(cnames, cf_names_no_sep)
    ) |>
      # Split on last underscore
      dplyr::mutate(
        spanner_deckered = purrr::map(
          cnames_no_sep,
          \(x) stringr::str_split_fixed(x, "_(?=[^_]*$)", 2)
        )
      ) |>
      dplyr::mutate(
        spanner = purrr::map_chr(spanner_deckered, 1),
        deckered = purrr::map_chr(spanner_deckered, 2)
      ) |>
      dplyr::mutate(
        break_column = deckered != "" &
          dplyr::lag(deckered) != "" &
          spanner != dplyr::lag(spanner)
      ) |>
      dplyr::filter(break_column) |>
      dplyr::pull(cnames)

    if (length(brk_col) > 0) {
      data <- add_break_columns(data, dplyr::all_of(brk_col), .before = TRUE)
    }
  }

  # Convert data that are like integers into integers
  data <- dplyr::mutate(
    data,
    dplyr::across(
      dplyr::where(\(x) rlang::is_integerish(x) & !is.factor(x)),
      as.integer
    )
  )

  if (auto_format_columns) {
    cn_before <- colnames(data)
    formatted <- format_columns(
      data,
      column_formats = column_formats,
      no_format_columns = no_format_columns
    )
    data <- formatted$data
    kv <- tibble::tibble(
      name = names(formatted$names),
      newname = unname(formatted$names)
    )

    # Columns that formatting combined or dropped (e.g., CI_low and CI_high)
    dropped <- setdiff(cn_before, names(formatted$names))
    col_keys <- tibble::tibble(name = setdiff(col_keys, dropped)) |>
      dplyr::left_join(kv, by = dplyr::join_by(name)) |>
      dplyr::mutate(newname = ifelse(is.na(newname), name, newname)) |>
      dplyr::pull(newname)
  }

  is_docx <- knitr::pandoc_to("docx")

  if (is_docx) {
    d <- data # nocov
  } else {
    d <- dplyr::select(data, -dplyr::starts_with("apa7breakcolumn"))
  }

  if (length(row_title_column) == 0) {
    ft <- flextable::flextable(
      d,
      col_keys = col_keys,
      cwidth = cwidth,
      cheight = cheight,
      theme_fun = flextable::theme_apa
    )
  } else {
    d <- flextable::as_grouped_data(d, groups = row_title_column)

    d$row_title <- d[, row_title_column]
    d <- tidyr::fill(d, !!row_title_column)

    d <- d |>
      dplyr::mutate(column_n = dplyr::n(), .by = !!row_title_column) |>
      dplyr::filter(column_n > 2 | is.na(row_title)) |>
      dplyr::select(-column_n)

    ft <- flextable::flextable(
      d,
      col_keys = col_keys[!(col_keys %in% row_title_column)],
      cwidth = cwidth,
      cheight = cheight,
      theme_fun = flextable::theme_apa
    ) |>
      flextable::mk_par(
        i = ~ !is.na(row_title),
        value = flextable::as_paragraph(
          row_title_prefix,
          row_title_sep,
          row_title
        )
      ) |>
      flextable::merge_h(i = ~ !is.na(row_title))

    if (!anyNA(row_title_border)) {
      ft <- ft |>
        flextable::surround(
          i = ~ !is.na(row_title),
          border.top = row_title_border
        )
    }
  }

  if (separate_headers) {
    ft <- flextable::separate_header(ft, split = "[_]")
  }
  if (!is_docx) {
    ft <- flextable::empty_blanks(ft)
  }

  ft <- flextable::align(ft, j = 1)
  center_me <- lapply(d, is_numeric_like) |> names()
  center_me <- center_me[center_me %in% ft$col_keys]
  if (length(center_me) > 0) {
    ft <- flextable::align(ft, j = center_me, align = "center")
  }
  cnames <- colnames(data)
  if (length(cnames) > 2) {
    if (cnames[1] == "Model" && cnames[2] == "Variable") {
      # Model is not a column when it is the row_title_column
      ft <- flextable::align(
        ft,
        j = intersect(c("Model", "Variable"), ft$col_keys),
        part = "all"
      )
    }
  }


  if (apa_style) {
    ft <- apa_style(
      ft,
      font_family = font_family,
      font_size = font_size,
      text_color = text_color,
      border_color = border_color,
      border_width = border_width,
      line_spacing = line_spacing,
      horizontal_padding = horizontal_padding,
      table_align = table_align,
      layout = layout,
      table_width = table_width,
      markdown = markdown,
      markdown_header = markdown_header,
      markdown_body = markdown_body,
      no_markdown_columns = no_markdown_columns,
      no_markdown_columns_header = no_markdown_columns_header,
      separate_headers = separate_headers,
      header_align_vertical = header_align_vertical,
      ...
    )
  }

  if ("row_title" %in% colnames(d)) {
    ft <- flextable::align(
      ft,
      i = ~ !is.na(row_title),
      align = row_title_align,
      part = "body"
    )
    if (row_title_align == "left") {
      ft <- flextable::padding(
        ft,
        j = 1,
        i = ~ is.na(row_title),
        padding.left = left_column_padding
      )
    }
  } else {
    ft <- flextable::align(ft, j = 1, part = "body")
  }
  if (pretty_widths) {
    ft <- pretty_widths(ft, table_width = table_width)
  }

  if (is.null(font_family)) {
    font_family <- the$font_family
  }
  ft <- align_padded_columns(
    ft,
    d,
    font_family = font_family,
    font_size = font_size,
    horizontal_padding = horizontal_padding
  )

  # Tables such as apa_loadings() name rows that need a rule above them
  ft <- add_rule_above(
    ft,
    rule_above,
    border_color = border_color,
    border_width = border_width
  )

  # Correlation tables from apa_cor() have a layout of their own
  if (!is.null(cor_layout_record)) {
    ft <- cor_layout(
      ft,
      cor_layout_record,
      table_width = table_width,
      font_size = if (is.null(font_size)) the$font_size else font_size
    )
  }

  # Added last so that the note does not affect column widths
  text <- note_text(note_source, note)
  ft <- add_note_footer(
    ft,
    text,
    font_family = font_family,
    font_size = font_size,
    text_color = text_color,
    horizontal_padding = horizontal_padding
  )
  # References cited in the note go in the document's reference list
  ft <- add_note_citations(ft, text)

  class(ft) <- unique(c("apaflextable", class(ft)))

  ft
}

# Parameter tables of linear and generalized linear models ----

#' format model parameters in APA style
#'
#' @param fit a fitted model: `lm`, `glm` (including `MASS::glm.nb`), `aov`,
#'   `aovlist`, afex (`afex_aov`, `mixed`), ordinal (`MASS::polr`, `ordinal::clm`), mixed
#'   (`lme4::lmer`, `lme4::glmer`, `glmmTMB::glmmTMB`, `nlme::lme`), generalized
#'   least squares (`nlme::gls`), generalized
#'   additive (`mgcv::gam`, `mgcv::bam`), structural equation (`lavaan`),
#'   meta-analysis (`metafor::rma`), multinomial (`nnet::multinom`),
#'   zero-inflated and hurdle (`pscl::zeroinfl`, `pscl::hurdle`), beta
#'   (`betareg::betareg`), quantile (`quantreg::rq`), robust (`MASS::rlm`,
#'   `robustbase::lmrob`, `robustbase::glmrob`), linear with robust standard errors
#'   (`estimatr::lm_robust`), survival (`survival::coxph`, including
#'   penalized Cox models with frailties, `survival::survreg`, `rms::psm`),
#'   mixed-effects Cox (`coxme::coxme`), conditional logistic (`survival::clogit`),
#'   rms (`rms::ols`, `rms::lrm`, `rms::orm`, refit as `lm`, `glm`, or
#'   `ordinal::clm` models),
#'   Tobit (`AER::tobit`, `censReg::censReg`, `VGAM::vglm` with the
#'   `VGAM::tobit` family),
#'   ordinal mixed (`ordinal::clmm`), generalized estimating equations
#'   (`geepack::geeglm`, `gee::gee`), survey-weighted (`survey::svyglm`, `survey::svyolr`, `survey::svycoxph`),
#'   instrumental-variable (`ivreg::ivreg`), fixed-effects (`fixest::feols`,
#'   `fixest::feglm`, and several estimations at once, `fixest_multi`), panel
#'   (`plm::plm`), weighted for covariate balance (WeightIt, e.g.,
#'   `WeightIt::glm_weightit`), Firth logistic (`logistf::logistf`), robust linear mixed (`robustlmm::rlmer`), pooled after multiple imputation (`mice`: `mira` and
#'   `mipo` objects of `lm`, `glm`, `lme4::lmer`, and `lme4::glmer` analyses), or multivariate linear
#'   (`lm(cbind(y1, y2) ~ x)`) models, or a named list of models of the same
#'   kind (see
#'   `performance_parameters`)
#' @param predictor_parameters columns to display, in order, named as in
#'   [parameters::model_parameters()]: `"Parameter"`, `"Coefficient"`, `"SE"`,
#'   `"Std_Coefficient"` (standardized coefficient, \eqn{\beta}{beta}), `"CI"`, `"t"`,
#'   `"z"`, `"Chi2"` (Firth logistic regressions), `"df_error"`, `"p"`, and, for models with a log or logit link,
#'   `"Exp_Coefficient"` and `"Exp_CI"`. If named vector, column names will be vector names. Columns not present in the model output (e.g., `t` for a model tested with *z*) are silently dropped. For lists of models, `NULL` (default) uses the default for each model's class. Add `"CI"` to show confidence intervals as \[*LL*, *UL*\] (headed, e.g., "95% CI"), and, for `glm`, `polr`, and `clm` models, `"Exp_CI"` to show confidence intervals of exponentiated coefficients (headed, e.g., "95% CI for *OR*"). Confidence intervals are not shown by default, except for Firth logistic regressions (`logistf`).
#' @param starred columns to which significance stars are added (e.g., `"Coefficient"` or `"p"`). `NULL` or `NA` for none.
#' @param bolded columns whose values are bolded when *p* \eqn{\le}{<=} .05
#'   (e.g., `"Coefficient"`). `NULL` or `NA` (default) for none.
#' @param column_formats [column_formats()] object to format columns. If `NULL` (default), the column formats set with [apa7_defaults()].
#' @param labels named character vector of variable labels, named by the
#'   variables (e.g., `c(ses = "Socioeconomic status")`). Each variable is
#'   named by its label, as written, in the terms (e.g., `ses [High]` becomes
#'   "Socioeconomic status–High", and an interaction with `grade` becomes
#'   "Socioeconomic status × Grade"), headings, and note. Factor levels are
#'   not labeled. They are added to the default labels set with
#'   [apa7_defaults()] (`labels`, or the `labels` of `column_formats`), and
#'   replace them for the variables they name.
#' @param t_with_df if `TRUE` (default), the *t* column header includes the degrees of freedom (e.g., *t*(29)), and the *df* column is dropped, when all rows have the same *df*. If `FALSE`, *t* and *df* are separate columns.
#' @param equivalence equivalence bounds of coefficients, named by the
#'   predictors: a single number *x* for \eqn{-x} and \eqn{x}, or two numbers
#'   for the lower and upper bounds (e.g.,
#'   `list(age = .5, group = c(-1, 3))`). When the table shows exponentiated
#'   coefficients (e.g., odds ratios), the bounds are ratios. `NULL` (default)
#'   means no equivalence tests. Not for lists of models. See **Equivalence
#'   tests**.
#' @param ... arguments passed to methods. For `lm`, `glm`, `polr`, `clm`, `stanreg`, and `brmsfit` models, further arguments are passed to [parameters::model_parameters()]. For example, `vcov = "HC3"` gives heteroskedasticity-consistent (robust) standard errors, and the test statistics, *p*-values, and confidence intervals are based on them. In lists of most models, so are the tests of the change in fit (see Details). `vcov = ~school` gives standard errors clustered by school (see Details). `ci = .90` sets the confidence level.
#' @param performance_parameters for lists of models, model comparison metrics passed to [apa_performance_comparison()]. If `NULL`, no metrics are added. By default, they depend on the kind of model and the layout (see Details): in rows (`performance_layout = "rows"`), each model's fit, its change, the test of the change (with its degrees of freedom in the label and its stars), and an information criterion; in columns, `R2` and `deltaR2` (and, for mixed models, `R2_conditional` and `deltaR2_conditional`, with `R2` the marginal *R*^2^), except for models without a valid *R*^2^ or nested tests: `R2`, `deltaR2`, and `AIC` for GAMs, `R1` and `AIC` for quantile regressions, `Pillai` for multivariate regressions, `Sigma_robust` for `rlm`, `QIC` for generalized estimating equations, `AIC` for `gls`, `zeroinfl`, and `hurdle` models, `R2`, `ELPD`, and `LOOIC` for Bayesian models, `Concordance` for survey-weighted Cox models, and, for instrumental-variable and `fixest` models, the residual *SD* (IV models) or *R*^2^ and the within *R*^2^ (linear `fixest` models) or McFadden's pseudo-*R*^2^ and *AIC* (`fixest` GLMs), and, for panel regressions (`plm`), *R*^2^ (and the within *R*^2^ for within models).
#' @details
#' For lists of models in rows (the default layout), each model's statistics
#' follow its parameters, and the first model is tested against a model with
#' only a constant (and the random effects of mixed models). The test row is
#' starred, and the note defines it. The defaults by kind of model are:
#'
#' | Models | Fit | Test of the change | Also |
#' |---|---|---|---|
#' | `lm`; `glm` with an estimated dispersion | *R*^2^ and \eqn{\Delta R^2}{Delta R^2} | *F* | |
#' | `glm` with a fixed dispersion (e.g., binomial, Poisson) | pseudo-*R*^2^ | likelihood ratio \eqn{\chi^2}{chi^2} | *AIC* |
#' | `polr`, `clm`, `multinom`, `betareg` | pseudo-*R*^2^ | likelihood ratio \eqn{\chi^2}{chi^2} | *AIC* |
#' | `zeroinfl`, `hurdle` | | likelihood ratio \eqn{\chi^2}{chi^2} | *AIC* |
#' | Mixed models (`lme4`, `glmmTMB`, `nlme`, `clmm`) | marginal and conditional *R*^2^ | likelihood ratio \eqn{\chi^2}{chi^2} | *AIC* |
#' | `coxph`, `clogit`, `survreg`, `psm` | Nagelkerke's *R*^2^ and *C* | likelihood ratio \eqn{\chi^2}{chi^2} (Cox models: the first model against a model with no predictors) | *AIC* |
#' | Meta-analyses (`metafor::rma` and `rma.mv`) | \eqn{R^2}{R^2}, the proportion of heterogeneity explained by the moderators (not for `rma.mv`) | likelihood ratio \eqn{\chi^2}{chi^2} (models with different moderators are refit by maximum likelihood) | *AIC* |
#' | Robust mixed models (`rlmer`) | marginal and conditional *R*^2^ | robust Wald *F* of the added fixed effects | |
#' | Mixed-effects Cox models (`coxme`) | | likelihood ratio \eqn{\chi^2}{chi^2} of the integrated partial likelihoods (the first model against a model with only the random effects) | *AIC* |
#' | `tobit` | Nagelkerke's *R*^2^ | likelihood ratio \eqn{\chi^2}{chi^2} | *AIC* |
#' | `lmrob` | robust *R*^2^ and its change | robust Wald \eqn{\chi^2}{chi^2} | |
#' | `glmrob` | | robust Wald \eqn{\chi^2}{chi^2} | |
#' | WeightIt models (e.g., `lm_weightit`) | | Wald \eqn{\chi^2}{chi^2} of the added terms, for models with the same weights | |
#' | Firth logistic regressions (`logistf`) | Tjur's *R*^2^ | penalized likelihood ratio \eqn{\chi^2}{chi^2} | |
#' | `lm_robust` | *R*^2^ and \eqn{\Delta R^2}{Delta R^2} | robust Wald *F* of the added coefficients | |
#' | `rlm` | robust residual scale | none | |
#' | `rq` | *R*^1^ | Wald *F* of the added coefficients ([quantreg::anova.rq()]) | *AIC* |
#' | GEE (`geeglm`, `gee`) | QIC | Wald \eqn{\chi^2}{chi^2} of the added terms | |
#' | Survey-weighted Gaussian GLMs (`svyglm`) | *R*^2^ and \eqn{\Delta R^2}{Delta R^2} | design-based Wald *F* of the added terms | |
#' | Other survey-weighted GLMs (e.g., binomial, Poisson) | Nagelkerke's pseudo-*R*^2^ | design-based Wald *F* of the added terms | |
#' | Survey-weighted ordinal models (`svyolr`) | McFadden's pseudo-*R*^2^ | design-based Wald *F* of the added terms | |
#' | Survey-weighted Cox models (`svycoxph`) | *C* | design-based Wald *F* of the added terms | |
#' | Pooled models after multiple imputation (`mira`) | pooled *R*^2^ and \eqn{\Delta R^2}{Delta R^2} (`lm` analyses only) | pooled Wald *F* of the added terms (`mice::D1()`; for one coefficient, the square of its pooled *t* test) | |
#' | Pooled mixed models (`mira` of `lmer` and `glmer`) | marginal and conditional *R*^2^, averaged | pooled Wald *F* of the added fixed effects | |
#' | Instrumental-variable models (`ivreg`, and `fixest` models with instruments) | residual *SD* | Wald *F* of the added coefficients | |
#' | Linear fixed-effects models (`fixest::feols`) | *R*^2^ and the within *R*^2^ | Wald *F* of the added coefficients (the first model against a model with only the fixed effects) | |
#' | Panel regressions (`plm`) | *R*^2^, and the within *R*^2^ for fixed-effects (within) models | Wald *F* of the added coefficients, from the covariance matrix of `vcov` (the first model against a model with only the fixed effects for within models) | |
#' | Fixed-effects GLMs (`fixest::feglm`, `fixest::fepois`) | McFadden's pseudo-*R*^2^ | Wald *F* of the added coefficients | *AIC* |
#' | Multivariate regressions (`mlm`) | | approximate *F* of Pillai's trace for the added terms ([stats::anova.mlm()]) | |
#' | GAMs (`mgcv`) | *R*^2^ and \eqn{\Delta R^2}{Delta R^2} | none | *AIC* |
#' | Generalized least squares (`gls`) | | likelihood ratio \eqn{\chi^2}{chi^2} (refit by ML) | *AIC* |
#' | Bayesian models (`stanreg`, `brmsfit`) | Bayesian *R*^2^ | none | ELPD and LOOIC |
#'
#' With other standard errors (`vcov`), lists of models have Wald tests instead
#' of the tests above, from the same covariance matrix as the standard errors
#' of the coefficients: *F* for `lm`, `ivreg`, `fixest`, and `plm` models and
#' for `glm` models with an estimated dispersion, and
#' \eqn{\chi^2}{chi^2} for other `glm` models and for ordinal, parametric
#' survival, Tobit, `gls`, zero-inflated, and hurdle models. The tests of
#' multivariate, `lmrob`, `glmrob`, and mixed models (except `clmm`) do not use
#' `vcov`, as the note says.
#'
#' Which values of `vcov` a model can use depends on the model. Names such as
#' `"HC3"` need a model that the sandwich package supports: `lm`, `glm`,
#' `ivreg`, and multivariate models (and `fixest` and `plm` models, with their
#' own packages). A formula (e.g., `vcov = ~school`) gives cluster-robust
#' standard errors, from `sandwich::vcovCL()`, for these models and for `polr`,
#' `clm`, zero-inflated, and hurdle models. (For `plm` models, which are
#' clustered by unit, use a name such as `"HC1"`.) Other models that use
#' `vcov`, such as `clmm`, `survreg`, Tobit, and `gls` models, need a
#' covariance matrix or, in lists, a function that computes one from a model.
#'
#' Lists of different kinds of models show the fit of each model, without changes
#' in fit or tests, as the note says. Such models are not nested, or have
#' likelihoods that cannot be compared (e.g., a Cox model and a parametric
#' survival model, `lm` and `lmrob` models, a model with and one without random
#' effects, or `glm` models with different links). Poisson and negative
#' binomial models can be tested against each other. Give
#' `performance_parameters` to choose the statistics yourself.
#' @param performance_layout for lists of models, where the model comparison metrics go: `"rows"` (default) adds a row for each metric below the model's parameters (and random effects), labeled in the variable column (e.g., *R*^2^ and \eqn{\Delta R^2}{Delta R^2}) with its value in the first value column, as in many hierarchical regression tables, and metrics without a value (e.g., the change in *R*^2^ of the first model) are left out; `"columns"` (the default before apa7 0.3.0) adds a column for each metric, with its value on the model's heading row.
#'
#' @return `apa7_tbl` (tibble)
#' @export
#'
#' @examples
#' lm(mpg ~ cyl + wt, data = mtcars) |>
#'    apa_parameters() |>
#'    apa_flextable()
#'
#' # Confidence intervals with robust (HC3) standard errors
#' \donttest{
#' if (requireNamespace("sandwich", quietly = TRUE)) {
#'   lm(mpg ~ cyl + wt, data = mtcars) |>
#'     apa_parameters(
#'       predictor_parameters = c("Parameter", "Coefficient", "SE", "CI", "t", "df_error", "p"),
#'       vcov = "HC3"
#'     ) |>
#'     apa_flextable()
#' }
#' }
#'
#' # Hierarchical regression: a list of models, with R-squared and its
#' # change in rows below each model's parameters
#' models <- list(
#'   `Model 1` = lm(mpg ~ cyl, data = mtcars),
#'   `Model 2` = lm(mpg ~ cyl + wt, data = mtcars)
#' )
#' apa_parameters(models)
#'
#' # The same statistics in columns
#' \donttest{
#' apa_parameters(models, performance_layout = "columns")
#' }
#' @section Other models:
#' Each method was built and tested for particular kinds of models. A model
#' of another class that inherits a method (e.g., a model that is also a
#' `glm`) gets that method's table with a warning, once per session, because
#' its labels, tests, or note may not fit the model; check the table before
#' reporting it. Objects that no method handles give an error. When the
#' easystats packages support the model, the error suggests a basic table
#' without an apa7 note (`parameters::model_parameters(fit) |> apa_format_columns() |>
#' apa_flextable()`). To ask for support of a model, open an issue at
#' <https://github.com/wjschne/apa7/issues>.
#' @section Equivalence tests:
#' With `equivalence`, the table of an `lm()`, `glm()`, `MASS::glm.nb()`,
#' `lme4::lmer()`, or `lme4::glmer()` model adds a test of whether a
#' coefficient is too small to matter: two one-sided tests (Schuirmann, 1987;
#' Lakens, 2017) of whether it is above the lower bound and below the upper
#' bound. The column *p*~equiv~ has the larger of their two *p*-values, so a
#' small value supports equivalence. Choose the bounds before seeing the data.
#'
#' Coefficients can be in different units, so `equivalence` is a list named by
#' the predictors (e.g., `list(age = .5, group = 2)`), and only the predictors
#' that it names are tested. A name is a variable or term of the model's formula (which
#' covers all levels of a factor), or one coefficient (e.g., `"groupB"`),
#' whose bounds replace those of its term. Models with one predictor do not
#' need the name.
#'
#' When the table shows exponentiated coefficients (e.g., odds ratios), the
#' bounds are ratios: `1.25` means ratios between 1/1.25 = 0.80 and 1.25. The
#' test is on the log scale. With `exponentiate = FALSE`, the bounds are on
#' the scale of *B*.
#'
#' The table also gets a confidence interval of each coefficient, by default a
#' 90% interval (change it with `ci`), which is inside the bounds exactly when
#' *p*~equiv~ is less than .05. The tests use the standard errors and degrees
#' of freedom of the table, including robust standard errors (`vcov`). For
#' `glm()` models, the intervals are Wald intervals, because the profile
#' likelihood intervals that are shown otherwise can disagree with the test.
#' @references
#' Lakens, D. (2017). Equivalence tests: A practical primer for *t* tests,
#' correlations, and meta-analyses. *Social Psychological and Personality
#' Science, 8*(4), 355--362. \doi{10.1177/1948550617697177}
#'
#' Schuirmann, D. J. (1987). A comparison of the two one-sided tests procedure
#' and the power approach for assessing the equivalence of average
#' bioavailability. *Journal of Pharmacokinetics and Biopharmaceutics, 15*(6),
#' 657--680. \doi{10.1007/BF01068419}
#' @order 1
apa_parameters <- function(
  fit,
  predictor_parameters = c(
    "Coefficient",
    "SE",
    "Std_Coefficient",
    "t",
    "df_error",
    "p"
  ),
  starred = NA,
  bolded = NA,
  column_formats = NULL,
  t_with_df = TRUE,
  ...,
  labels = NULL
) {
  vcov <- list(...)[["vcov"]]
  if (!is.null(vcov)) {
    is_list <- is.list(fit) && !is.object(fit)
    if (!is_list) {
      warn_vcov_ignored(fit, vcov)
    }
    clustered <- cluster_vcov(if (is_list) fit else list(fit), vcov, list(...)[["vcov_args"]])
    if (!is.null(clustered)) {
      # The same call, so that methods see which arguments were given
      new_call <- match.call()
      new_call[[1]] <- quote(apa7::apa_parameters)
      new_call$fit <- fit
      new_call$vcov <- clustered$vcov
      new_call$vcov_args <- clustered$vcov_args
      return(eval(new_call, parent.frame()))
    }
  }
  if (!is.null(list(...)[["equivalence"]])) {
    check_equivalence_model(fit)
  }
  UseMethod("apa_parameters")
}

#' @export apa_parameters.lm
#' @export
#' @rdname apa_parameters
apa_parameters.lm <- function(
  fit,
  predictor_parameters = c(
    "Parameter",
    "Coefficient",
    "SE",
    "Std_Coefficient",
    "t",
    "df_error",
    "p"
  ),
  starred = NA,
  bolded = NA,
  column_formats = NULL,
  t_with_df = TRUE,
  equivalence = NULL,
  ...,
  labels = NULL
) {
  local_call_labels(labels, column_formats, fit)
  check_model_class(fit, "apa_parameters", "lm")
  # Prevent warnings
  Parameter <- Std_Coefficient <- NULL

  names(predictor_parameters) <- NULL

  # Get and format parameters
  d_b <- parameters::model_parameters(fit, ...) |>
    tibble::as_tibble()
  coefficients <- d_b$Parameter
  d_b <- dplyr::mutate(d_b, Parameter = format_model_terms(fit))
  equivalence_note <- NULL
  if (!is.null(equivalence)) {
    added <- add_coefficient_equivalence(
      d_b,
      fit,
      coefficients,
      equivalence,
      predictor_parameters = predictor_parameters,
      column_formats = column_formats %||% the$column_formats,
      df = d_b$df_error,
      ci = list(...)[["ci"]]
    )
    d_b <- added$d_b
    predictor_parameters <- added$predictor_parameters
    equivalence_note <- added$note
  }

  # Get standardized parameters and merge them into other parameters
  if ("Std_Coefficient" %in% predictor_parameters) {
    d_std <- basic_standardized(fit) |>
      # The constant's beta is 0 by construction, so it is left blank (FMT-10)
      dplyr::mutate(Std_Coefficient = dplyr::if_else(
        Parameter == "(Intercept)", NA_real_, Std_Coefficient
      )) |>
      dplyr::mutate(Parameter = format_model_terms(fit)) |>
      dplyr::select(Parameter, Std_Coefficient)

    d_b <- d_b |>
      dplyr::left_join(d_std, by = dplyr::join_by(Parameter))
  }

  format_apa_parameters(
    d_b,
    predictor_parameters = predictor_parameters,
    starred = starred,
    bolded = bolded,
    column_formats = column_formats,
    t_with_df = t_with_df,
    note = list(
      n = model_n_sentence(fit),
      vcov = describe_vcov(list(...)[["vcov"]], list(...)[["vcov_args"]]),
      equivalence = equivalence_note
    ),
    text = list(kind = "coefficients")
  )
}

#' @param exponentiate if `NULL` (default), exponentiated coefficients are added when the model's link function is logit or log (i.e., odds ratios, risk ratios, or incidence rate ratios); for beta regression models, only for a logit link of the mean; for parametric survival models (`survival::survreg`, `rms::psm`), when the distribution models log time (time ratios). Cox models (`survival::coxph`) default to `TRUE` (hazard ratios), as do conditional logistic regressions (`survival::clogit`, odds ratios), Firth logistic regressions (`logistf`), and the multinomial and Cox models of WeightIt. Pooled estimates from `mice::pool()` (`mipo`) default to `FALSE`, because the link function of their analyses is not stored. If `TRUE`, exponentiated coefficients are always added. If `FALSE`, they are never added.
#' @details
#' For `glm` objects (including `MASS::glm.nb`), the test statistic is *z* for families with a fixed dispersion parameter (binomial, Poisson, negative binomial) and *t* for families with an estimated dispersion parameter (Gaussian, Gamma, inverse Gaussian, quasi families). Whichever statistic applies is displayed. The exponentiated coefficient column (`Exp_Coefficient`) is labeled *OR* for logit links, *IRR* for log links in count models (Poisson, quasi-Poisson, negative binomial), *RR* for log links in binomial models, and Exp(*B*) otherwise.
#' @export apa_parameters.glm
#' @export
#' @rdname apa_parameters
#' @order 2
#' @examples
#' # Equivalence test: Is the coefficient of horsepower between -0.05 and 0.05?
#' lm(mpg ~ wt + hp, data = mtcars) |>
#'    apa_parameters(equivalence = list(hp = .05))
#' # Logistic regression, with odds ratios
#' glm(am ~ wt + hp, data = mtcars, family = binomial) |>
#'    apa_parameters()
apa_parameters.glm <- function(
  fit,
  predictor_parameters = c(
    "Parameter",
    "Coefficient",
    "SE",
    "Exp_Coefficient",
    "t",
    "z",
    "df_error",
    "p"
  ),
  starred = NA,
  bolded = NA,
  column_formats = NULL,
  t_with_df = TRUE,
  exponentiate = NULL,
  equivalence = NULL,
  ...,
  labels = NULL
) {
  local_call_labels(labels, column_formats, fit)
  check_model_class(fit, "apa_parameters", "glm")
  glm_parameters_table(
    fit,
    predictor_parameters = predictor_parameters,
    starred = starred,
    bolded = bolded,
    column_formats = column_formats,
    t_with_df = t_with_df,
    exponentiate = exponentiate,
    equivalence = equivalence,
    ...
  )
}

#' The table of a glm (also of glmrob models, whose note replaces its own)
#' @keywords internal
#' @noRd
glm_parameters_table <- function(
  fit,
  predictor_parameters,
  starred,
  bolded,
  column_formats,
  t_with_df,
  exponentiate,
  ...,
  equivalence = NULL,
  call = rlang::caller_env()
) {
  # Prevent warnings
  Parameter <- Std_Coefficient <- Coefficient <- NULL

  if (is.null(column_formats)) {
    column_formats <- the$column_formats
  }

  names(predictor_parameters) <- NULL

  link <- stats::family(fit)$link
  if (is.null(exponentiate)) {
    exponentiate <- link %in% c("logit", "log")
  }

  parameter_args <- list(...)
  if (!is.null(equivalence)) {
    # Equivalence tests have their own (Wald) intervals
    parameter_args <- parameter_args[setdiff(names(parameter_args), "ci")]
    parameter_args["ci"] <- list(NULL)
  }
  d_b <- rlang::inject(parameters::model_parameters(fit, !!!parameter_args)) |>
    tibble::as_tibble()
  coefficients <- d_b$Parameter
  d_b <- dplyr::mutate(d_b, Parameter = format_model_terms(fit))

  # With an estimated dispersion, the statistic is t, but with its default
  # profile intervals parameters takes p from the normal distribution
  dots <- list(...)
  if (has_estimated_dispersion(fit) && is.null(dots$ci_method)) {
    dots$ci <- NULL
    d_b$p <- rlang::inject(parameters::model_parameters(
      fit,
      !!!dots,
      ci = NULL,
      ci_method = "residual"
    ))$p
  }

  equivalence_note <- NULL
  text <- list(kind = "coefficients")
  if (!is.null(equivalence)) {
    ratio <- if (exponentiate && any(c("Exp_Coefficient", "Exp_CI") %in% predictor_parameters)) ratio_name(fit)
    added <- add_coefficient_equivalence(
      d_b,
      fit,
      coefficients,
      equivalence,
      predictor_parameters = predictor_parameters,
      column_formats = column_formats,
      df = if (has_estimated_dispersion(fit)) stats::df.residual(fit) else Inf,
      ci = list(...)[["ci"]],
      ratio = ratio,
      wald = TRUE,
      call = call
    )
    d_b <- added$d_b
    predictor_parameters <- added$predictor_parameters
    equivalence_note <- added$note
    if (!is.null(ratio)) text$default <- ratio_text_statistics
  }

  if (exponentiate) {
    d_b <- add_exp_columns(d_b, predictor_parameters)
    # Label exponentiated coefficients by link
    column_formats <- label_exp_columns(
      column_formats,
      exp_coefficient_label(fit)
    )
  }

  if ("Std_Coefficient" %in% predictor_parameters) {
    d_std <- basic_standardized(fit) |>
      # The constant's beta is 0 by construction, so it is left blank (FMT-10)
      dplyr::mutate(Std_Coefficient = dplyr::if_else(
        Parameter == "(Intercept)", NA_real_, Std_Coefficient
      )) |>
      dplyr::mutate(Parameter = format_model_terms(fit)) |>
      dplyr::select(Parameter, Std_Coefficient)

    d_b <- d_b |>
      dplyr::left_join(d_std, by = dplyr::join_by(Parameter))
  }

  # z tests have infinite df, which should not be displayed
  if ("df_error" %in% colnames(d_b) && all(is.infinite(d_b$df_error))) {
    d_b$df_error <- NULL
  }

  format_apa_parameters(
    d_b,
    predictor_parameters = predictor_parameters,
    starred = starred,
    bolded = bolded,
    column_formats = column_formats,
    t_with_df = t_with_df,
    note = list(
      n = model_n_sentence(fit),
      vcov = describe_vcov(list(...)[["vcov"]], list(...)[["vcov_args"]]),
      equivalence = equivalence_note
    ),
    text = text
  )
}

# Statistics of apa_text() when the equivalence bounds are ratios
ratio_text_statistics <- c("Exp_Coefficient", "Exp_CI", "t", "z", "p", "p_equivalence")

# Parameter tables of ordinal models ----

#' @param thresholds for ordinal models, if `TRUE` (default), threshold (cutpoint) rows are displayed below the predictors. For `lavaan` models, if `TRUE`, a section for the thresholds of ordinal indicators is added (`FALSE` by default).
#' @details
#' For ordinal regression models (`MASS::polr` and `ordinal::clm`), coefficients are tested with Wald *z* tests. (`parameters` reports *t* for `polr`, but the test is asymptotically normal, and `clm` reports *z* for the same model.) With a logit link, exponentiated coefficients are cumulative odds ratios, labeled *OR*. Threshold rows show only the estimate, its standard error, and its confidence interval, because their exponentiated values are not odds ratios, and testing whether a threshold equals 0 is not meaningful. Confidence intervals (`"CI"`, `"Exp_CI"`) are Wald *z* intervals, consistent with the *z* tests.
#' @export
#' @rdname apa_parameters
#' @examples
#' \donttest{
#' if (requireNamespace("MASS", quietly = TRUE) &&
#'     requireNamespace("carData", quietly = TRUE)) {
#'   MASS::polr(poverty ~ gender + age, data = carData::WVS, Hess = TRUE) |>
#'     apa_parameters()
#' }
#' }
apa_parameters.polr <- function(
  fit,
  predictor_parameters = c(
    "Parameter",
    "Coefficient",
    "SE",
    "Exp_Coefficient",
    "z",
    "p"
  ),
  starred = NA,
  bolded = NA,
  column_formats = NULL,
  t_with_df = TRUE,
  exponentiate = NULL,
  thresholds = TRUE,
  ...,
  labels = NULL
) {
  local_call_labels(labels, column_formats, fit)
  check_model_class(fit, "apa_parameters", "polr")
  link <- if (fit$method == "logistic") "logit" else fit$method
  apa_parameters_ordinal(
    fit,
    link = link,
    predictor_parameters = predictor_parameters,
    starred = starred,
    bolded = bolded,
    column_formats = column_formats,
    t_with_df = t_with_df,
    exponentiate = exponentiate,
    thresholds = thresholds,
    ...
  )
}

#' @export
#' @rdname apa_parameters
apa_parameters.clm <- function(
  fit,
  predictor_parameters = c(
    "Parameter",
    "Coefficient",
    "SE",
    "Exp_Coefficient",
    "z",
    "p"
  ),
  starred = NA,
  bolded = NA,
  column_formats = NULL,
  t_with_df = TRUE,
  exponentiate = NULL,
  thresholds = TRUE,
  ...,
  labels = NULL
) {
  local_call_labels(labels, column_formats, fit)
  check_model_class(fit, "apa_parameters", "clm")
  apa_parameters_ordinal(
    fit,
    link = as.character(fit$link),
    predictor_parameters = predictor_parameters,
    starred = starred,
    bolded = bolded,
    column_formats = column_formats,
    t_with_df = t_with_df,
    exponentiate = exponentiate,
    thresholds = thresholds,
    ...
  )
}

# Parameter tables of lme4 and glmmTMB models ----

#' @param random for mixed models, if `TRUE` (default), random-effect standard deviations and correlations (and the residual standard deviation, for linear mixed models) are displayed below the fixed effects.
#' @param effect_headings for mixed models, if `TRUE` (default), the fixed and random effects are introduced by heading rows ("Fixed effects" and "Random effects"), with the effects indented below them. Headings are added only when random effects are displayed. The random-effects heading names the statistic of the *SD* (or variance) rows (e.g., "Random effects (*SD*)"), and each cluster (grouping factor) gets a subheading with its terms indented below it; correlation (or covariance) rows name their own statistic (e.g., "*r* (Constant, Days)"). Without headings, each random-effect label names its cluster and statistic (e.g., "Subject: *SD* (Days)").
#' @param random_scale for mixed models, `"sd"` (default) displays random effects as standard deviations (*SD*) and correlations (*r*), and `"variance"` displays them as variances (*Var*) and covariances (*Cov*).
#' @details
#' For mixed models fit with `lme4` (`lmer` and `glmer`), fixed effects are displayed as for `lm` and `glm` models. For linear mixed models, *t* tests and confidence intervals use Kenward-Roger degrees of freedom by default (`ci_method = "kenward"`, which requires the pbkrtest package); pass another `ci_method` (e.g., `"satterthwaite"`, which requires lmerTest, or `"wald"`) to change this. When the degrees of freedom differ across fixed effects, they are shown in a *df* column rather than in the *t* column header. Random-effect rows show only the estimated standard deviation (*SD*) or correlation (*r*), or with `random_scale = "variance"`, the variance (*Var*) or covariance (*Cov*), grouped by cluster (grouping factor) under a subheading for each cluster, with nested clusters named, e.g., "Classroom in School". The fixed and random effects are introduced by heading rows (`effect_headings = TRUE`). The random-effects heading names the statistic of the *SD* or variance rows (e.g., "Random effects (*SD*)"), and correlation or covariance rows name their own (e.g., "*r* (Constant, Days)"). [apa_note()] defines the symbols.
#' @export
#' @rdname apa_parameters
#' @examples
#' \donttest{
#' if (requireNamespace("lme4", quietly = TRUE) &&
#'     requireNamespace("pbkrtest", quietly = TRUE)) {
#'   lme4::lmer(Reaction ~ Days + (Days | Subject), data = lme4::sleepstudy) |>
#'     apa_parameters()
#' }
#' }
apa_parameters.merMod <- function(
  fit,
  predictor_parameters = c(
    "Parameter",
    "Coefficient",
    "SE",
    "Exp_Coefficient",
    "t",
    "z",
    "df_error",
    "p"
  ),
  starred = NA,
  bolded = NA,
  column_formats = NULL,
  t_with_df = TRUE,
  exponentiate = NULL,
  random = TRUE,
  effect_headings = TRUE,
  random_scale = c("sd", "variance"),
  equivalence = NULL,
  ...,
  labels = NULL
) {
  local_call_labels(labels, column_formats, fit)
  check_model_class(fit, "apa_parameters", "merMod")
  if (is.null(column_formats)) {
    column_formats <- the$column_formats
  }
  names(predictor_parameters) <- NULL
  random_scale <- match.arg(random_scale)

  dots <- list(...)
  is_glmm <- inherits(fit, "glmerMod")
  if (!is_glmm && is.null(dots$ci_method)) {
    dots$ci_method <- "kenward"
  }

  d_b <- do.call(
    parameters::model_parameters,
    c(list(fit, effects = "fixed"), dots)
  ) |>
    tibble::as_tibble()

  # Format variable names here, because random-effect labels are built below
  name_formatter <- column_formats$Parameter@formatter
  original_names <- d_b$Parameter
  d_b$Parameter <- name_formatter(format_model_terms(fit))

  if (is_glmm && is.null(exponentiate)) {
    exponentiate <- stats::family(fit)$link %in% c("logit", "log")
  }
  equivalence_note <- ratio <- NULL
  if (!is.null(equivalence)) {
    if (is_glmm && exponentiate && any(c("Exp_Coefficient", "Exp_CI") %in% predictor_parameters)) {
      ratio <- ratio_name(fit)
    }
    shown_formats <- column_formats
    shown_formats$Parameter@formatter <- \(x, ...) x
    added <- add_coefficient_equivalence(
      d_b,
      fit,
      original_names,
      equivalence,
      predictor_parameters = predictor_parameters,
      column_formats = shown_formats,
      df = d_b$df_error %||% Inf,
      ci = dots[["ci"]],
      ratio = ratio
    )
    d_b <- added$d_b
    predictor_parameters <- added$predictor_parameters
    equivalence_note <- added$note
  }

  if (is_glmm) {
    if (exponentiate) {
      d_b <- add_exp_columns(d_b, predictor_parameters)
      column_formats <- label_exp_columns(
        column_formats,
        exp_coefficient_label(fit)
      )
    }
  }

  # z tests have infinite df, which should not be displayed
  if ("df_error" %in% colnames(d_b) && all(is.infinite(d_b$df_error))) {
    d_b$df_error <- NULL
  }
  # Before the rows of random effects, which have no tests, are added
  text <- fixed_effects_text(d_b, original_names, column_formats)
  if (!is.null(ratio)) text$default <- ratio_text_statistics

  random_abbreviations <- NULL
  if (random) {
    d_r <- parameters::model_parameters(fit, effects = "random", ci = NULL) |>
      tibble::as_tibble()
    random_rows <- random_effect_rows(
      d_r,
      name_formatter,
      column_formats@accuracy,
      scale = random_scale,
      symbols_in_labels = !effect_headings
    )
    kinds <- attr(random_rows, "kinds")
    text$random <- attr(random_rows, "text")
    random_abbreviations <- random_effect_abbreviations(random_scale, kinds)
    d_b$Coefficient <- signs::signs(d_b$Coefficient, accuracy = column_formats@accuracy)
    d_b <- mixed_effect_sections(
      d_b,
      random_rows,
      headings = effect_headings,
      random_heading = random_effects_heading(random_scale, kinds)
    )
  }

  # Names were formatted above
  column_formats$Parameter@formatter <- \(x, ...) x

  format_apa_parameters(
    d_b,
    predictor_parameters = predictor_parameters,
    starred = starred,
    bolded = bolded,
    column_formats = column_formats,
    t_with_df = t_with_df,
    note = list(
      n = model_n_sentence(fit),
      vcov = used_vcov_sentence(fit, ...),
      df_method = if (!is_glmm) dots$ci_method,
      random_abbreviations = random_abbreviations,
      equivalence = equivalence_note
    )
  ) |>
    labels_formatted() |>
    set_text(text)
}

#' @details
#' For mixed models fit with `glmmTMB::glmmTMB()`, fixed effects are tested with *z* tests, and random effects are displayed as for `lme4` models. Coefficients of log and logit links are exponentiated by default (e.g., *IRR* for Poisson and negative binomial models). When the model has a zero-inflation part (`ziformula`) or a dispersion part (`dispformula`), each part is introduced by a heading row ("Conditional model", "Zero-inflation model", or "Dispersion model"), and only the conditional model's coefficients are exponentiated. A dispersion parameter that is not modeled (i.e., without a `dispformula`) is not displayed.
#' @export
#' @rdname apa_parameters
#' @examples
#' \donttest{
#' if (requireNamespace("glmmTMB", quietly = TRUE)) {
#'   data(Salamanders, package = "glmmTMB")
#'   glmmTMB::glmmTMB(
#'     count ~ mined + (1 | site),
#'     ziformula = ~ mined,
#'     family = poisson,
#'     data = Salamanders
#'   ) |>
#'     apa_parameters()
#' }
#' }
apa_parameters.glmmTMB <- function(
  fit,
  predictor_parameters = c(
    "Parameter",
    "Coefficient",
    "SE",
    "Exp_Coefficient",
    "t",
    "z",
    "df_error",
    "p"
  ),
  starred = NA,
  bolded = NA,
  column_formats = NULL,
  t_with_df = TRUE,
  exponentiate = NULL,
  random = TRUE,
  effect_headings = TRUE,
  random_scale = c("sd", "variance"),
  ...,
  labels = NULL
) {
  local_call_labels(labels, column_formats, fit)
  check_model_class(fit, "apa_parameters", "glmmTMB")
  if (is.null(column_formats)) {
    column_formats <- the$column_formats
  }
  names(predictor_parameters) <- NULL

  random_scale <- match.arg(random_scale)
  mp <- parameters::model_parameters(fit, effects = "fixed", ...)
  d_b <- tibble::as_tibble(mp)
  if (!("Component" %in% colnames(d_b))) {
    d_b$Component <- "conditional"
  }
  # A dispersion parameter that is not modeled has no standard error
  d_b <- d_b[!(d_b$Component == "dispersion" & is.na(d_b$SE)), ]

  # Format variable names here, because headings and random-effect labels are
  # built below
  name_formatter <- column_formats$Parameter@formatter
  pretty <- repair_colon_levels(attr(mp, "pretty_names"), fit)
  labels <- unname(pretty[d_b$Parameter])
  labels[is.na(labels)] <- d_b$Parameter[is.na(labels)]
  original_names <- d_b$Parameter
  d_b$Parameter <- name_formatter(labels)

  # Only the conditional model is exponentiated (e.g., IRR), because the
  # zero-inflation and dispersion parts have other links and meanings
  if (is.null(exponentiate)) {
    exponentiate <- stats::family(fit)$link %in% c("logit", "log")
  }
  if (exponentiate) {
    d_b <- add_exp_columns(d_b, predictor_parameters)
    not_conditional <- d_b$Component != "conditional"
    for (col in intersect(c("Exp_Coefficient", "Exp_CI_low", "Exp_CI_high"), colnames(d_b))) {
      d_b[[col]][not_conditional] <- NA
    }
    column_formats <- label_exp_columns(
      column_formats,
      exp_coefficient_label(fit)
    )
  }

  # z tests have infinite df, which should not be displayed
  if ("df_error" %in% colnames(d_b) && all(is.infinite(d_b$df_error))) {
    d_b$df_error <- NULL
  }
  component_headings <- c(
    conditional = "Conditional model",
    zero_inflated = "Zero-inflation model",
    dispersion = "Dispersion model"
  )
  # Before the rows of random effects, which have no tests, are added
  text <- fixed_effects_text(d_b, original_names, column_formats, headings = component_headings)

  d_r <- NULL
  random_abbreviations <- NULL
  # Models without random effects (e.g., a beta regression with a dispersion
  # formula) have no random-effect rows
  if (random && length(insight::find_random(fit, flatten = TRUE)) == 0) {
    random <- FALSE
  }
  if (random) {
    d_r <- parameters::model_parameters(fit, effects = "random", ci = NULL) |>
      tibble::as_tibble()
    if (!("Component" %in% colnames(d_r))) {
      d_r$Component <- "conditional"
    }
    d_b$Coefficient <- signs::signs(d_b$Coefficient, accuracy = column_formats@accuracy)
    # Rows are made for each part, because covariances use the SDs of the
    # same part
    d_r <- purrr::map(unique(d_r$Component), \(component) {
      part <- d_r[d_r$Component == component, ]
      rows <- random_effect_rows(
        part,
        name_formatter,
        column_formats@accuracy,
        scale = random_scale,
        symbols_in_labels = !effect_headings
      )
      kinds <- attr(rows, "kinds")
      rows$Component <- component
      rows$.kinds <- paste(kinds, collapse = " ")
      rows
    })
    text$random <- random_parts_text(
      purrr::map(d_r, \(rows) attr(rows, "text")),
      component = purrr::map_chr(d_r, \(rows) rows$Component[1]),
      headings = component_headings
    )
    d_r <- dplyr::bind_rows(d_r)
    random_abbreviations <- random_effect_abbreviations(
      random_scale,
      unlist(strsplit(unique(d_r$.kinds), " ", fixed = TRUE))
    )
  }

  # Each part of the model: fixed effects, then random effects
  components <- intersect(
    c("conditional", "zero_inflated", "dispersion"),
    c(d_b$Component, d_r$Component)
  )
  # Fixed and random effects get headings in every part when any part has
  # random effects
  any_random <- !is.null(d_r) && nrow(d_r) > 0
  pieces <- purrr::map(components, \(component) {
    fixed <- d_b[d_b$Component == component, ]
    fixed$Component <- NULL
    random_rows <- if (is.null(d_r)) NULL else d_r[d_r$Component == component, ]
    kinds <- character(0)
    if (!is.null(random_rows)) {
      kinds <- unlist(strsplit(unique(random_rows$.kinds), " ", fixed = TRUE))
      random_rows$Component <- NULL
      random_rows$.kinds <- NULL
    }
    mixed_effect_sections(
      fixed,
      random_rows,
      headings = effect_headings && any_random,
      always = TRUE,
      random_heading = random_effects_heading(random_scale, kinds)
    )
  })
  if (length(components) > 1) {
    pieces <- purrr::map2(pieces, components, \(piece, component) {
      piece$Parameter <- paste0("\u2003", piece$Parameter)
      dplyr::bind_rows(
        tibble::tibble(Parameter = component_headings[[component]]),
        piece
      )
    })
  }
  d_b <- dplyr::bind_rows(pieces)

  # Names were formatted above
  column_formats$Parameter@formatter <- \(x, ...) x

  format_apa_parameters(
    d_b,
    predictor_parameters = predictor_parameters,
    starred = starred,
    bolded = bolded,
    column_formats = column_formats,
    t_with_df = t_with_df,
    note = list(
      n = model_n_sentence(fit),
      vcov = used_vcov_sentence(fit, ...),
      components = setdiff(components, "conditional"),
      random_abbreviations = random_abbreviations
    )
  ) |>
    labels_formatted() |>
    set_text(text)
}

# Parameter tables of nlme models ----

#' @details
#' For linear mixed models fit with `nlme::lme()`, fixed effects are tested with *t* tests whose degrees of freedom are computed by nlme from the grouping levels at which each effect varies, and random effects are displayed as for `lme4` models. Parameters of residual correlation structures (`correlation`, e.g., `nlme::corAR1()`) and variance functions (`weights`, e.g., `nlme::varIdent()`) are displayed below the residual *SD*, and [apa_note()] names the structures.
#' @export
#' @rdname apa_parameters
#' @examples
#' \donttest{
#' if (requireNamespace("nlme", quietly = TRUE)) {
#'   nlme::lme(
#'     distance ~ age + Sex,
#'     random = ~ 1 | Subject,
#'     correlation = nlme::corAR1(),
#'     data = nlme::Orthodont
#'   ) |>
#'     apa_parameters()
#' }
#' }
apa_parameters.lme <- function(
  fit,
  predictor_parameters = c(
    "Parameter",
    "Coefficient",
    "SE",
    "t",
    "df_error",
    "p"
  ),
  starred = NA,
  bolded = NA,
  column_formats = NULL,
  t_with_df = TRUE,
  random = TRUE,
  effect_headings = TRUE,
  random_scale = c("sd", "variance"),
  ...,
  labels = NULL
) {
  local_call_labels(labels, column_formats, fit)
  if (inherits(fit, "glmmPQL")) {
    cli::cli_abort(c(
      "{.fn apa_parameters} does not support {.cls glmmPQL} models.",
      i = "Fit generalized linear mixed models with {.fn lme4::glmer} or {.fn glmmTMB::glmmTMB}."
    ))
  }
  check_model_class(fit, "apa_parameters", "lme")
  if (is.null(column_formats)) {
    column_formats <- the$column_formats
  }
  names(predictor_parameters) <- NULL

  random_scale <- match.arg(random_scale)
  d_b <- parameters::model_parameters(fit, effects = "fixed", ...) |>
    tibble::as_tibble()

  # Format variable names here, because random-effect labels are built below
  name_formatter <- column_formats$Parameter@formatter
  original_names <- d_b$Parameter
  d_b$Parameter <- name_formatter(format_model_terms(fit))

  # Before the rows of random effects, which have no tests, are added
  text <- fixed_effects_text(d_b, original_names, column_formats)

  residual <- lme_residual_structures(
    fit,
    name_formatter,
    column_formats@accuracy,
    scale = random_scale
  )

  random_abbreviations <- NULL
  if (random) {
    d_r <- parameters::model_parameters(fit, effects = "random", ci = NULL) |>
      tibble::as_tibble()
    d_b$Coefficient <- signs::signs(d_b$Coefficient, accuracy = column_formats@accuracy)
    random_rows <- random_effect_rows(
      d_r,
      name_formatter,
      column_formats@accuracy,
      scale = random_scale,
      symbols_in_labels = !effect_headings
    )
    kinds <- attr(random_rows, "kinds")
    text$random <- attr(random_rows, "text")
    random_abbreviations <- random_effect_abbreviations(random_scale, kinds)
    # Residual correlations and variance functions are random-effect
    # parameters, too
    d_b <- mixed_effect_sections(
      d_b,
      dplyr::bind_rows(random_rows, residual$rows),
      headings = effect_headings,
      random_heading = random_effects_heading(random_scale, kinds)
    )
  }

  # Names were formatted above
  column_formats$Parameter@formatter <- \(x, ...) x

  format_apa_parameters(
    d_b,
    predictor_parameters = predictor_parameters,
    starred = starred,
    bolded = bolded,
    column_formats = column_formats,
    t_with_df = t_with_df,
    note = list(
      n = model_n_sentence(fit),
      vcov = used_vcov_sentence(fit, ...),
      df_method = "nlme",
      residual = residual$note,
      random_abbreviations = random_abbreviations
    )
  ) |>
    labels_formatted() |>
    set_text(text)
}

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
  ...,
  labels = NULL
) {
  local_call_labels(labels, column_formats, fit)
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
  performance_missing <- missing(performance_parameters)
  starred_missing <- missing(starred)

  # Mixed models also show the conditional R2 and its change by default
  if (
    missing(performance_parameters) &&
      all(purrr::map_lgl(fit, \(m) inherits(m, c("merMod", "rlmerMod", "glmmTMB", "lme", "clmm")) || is_mice_mixed(m)))
  ) {
    performance_parameters <- c(
      "R2",
      "deltaR2",
      "R2_conditional",
      "deltaR2_conditional"
    )
  }

  # GAMs: nested tests are not well defined for penalized smooths, so models
  # are compared by R2 and AIC, without p-values or stars
  if (all(purrr::map_lgl(fit, \(m) inherits(m, "gam")))) {
    if (missing(performance_parameters)) {
      performance_parameters <- c("R2", "deltaR2", "AIC")
    }
    if (missing(starred)) {
      starred <- NA
    }
  }
  # Robust regressions fit with rlm: compared by the robust scale, without
  # tests
  if (all(purrr::map_lgl(fit, \(m) inherits(m, "rlm")))) {
    if (missing(performance_parameters)) {
      performance_parameters <- "Sigma_robust"
    }
    if (missing(starred)) {
      starred <- NA
    }
  }
  # Quantile regression models: compared by R1 and AIC in columns (with
  # Wald tests in the rows layout)
  if (all(purrr::map_lgl(fit, \(m) inherits(m, "rq")))) {
    if (missing(performance_parameters)) {
      performance_parameters <- c("R1", "AIC")
    }
    if (missing(starred)) {
      starred <- NA
    }
  }
  # Instrumental-variable, fixed-effects, and panel models: compared without
  # changes in R2, which are not valid for IV models (with Wald tests in the
  # rows layout)
  if (
    all(purrr::map_lgl(fit, \(m) inherits(m, "ivreg"))) ||
      all(purrr::map_lgl(fit, \(m) inherits(m, "fixest"))) ||
      all(purrr::map_lgl(fit, \(m) inherits(m, "plm")))
  ) {
    if (missing(performance_parameters)) {
      performance_parameters <- econ_default_metrics(fit)
    }
    if (missing(starred)) {
      starred <- NA
    }
  }
  # Survey-weighted Cox models: compared by the concordance (with
  # design-based Wald tests in the rows layout)
  if (all(purrr::map_lgl(fit, \(m) inherits(m, "svycoxph")))) {
    if (missing(performance_parameters)) {
      performance_parameters <- "Concordance"
    }
    if (missing(starred)) {
      starred <- NA
    }
  }
  # Multivariate models: compared by Pillai's trace of the added terms (with
  # its approximate F test in the rows layout)
  if (all(purrr::map_lgl(fit, \(m) inherits(m, "mlm")))) {
    if (missing(performance_parameters)) {
      performance_parameters <- "Pillai"
    }
    if (missing(starred)) {
      starred <- NA
    }
  }
  # Generalized least squares and zero-inflated and hurdle models: compared
  # by AIC (with likelihood ratio tests in the rows layout)
  if (
    all(purrr::map_lgl(fit, \(m) inherits(m, "gls"))) ||
      all(purrr::map_lgl(fit, \(m) inherits(m, c("zeroinfl", "hurdle"))))
  ) {
    if (missing(performance_parameters)) {
      performance_parameters <- "AIC"
    }
    if (missing(starred)) {
      starred <- NA
    }
  }
  # Bayesian models: compared by R2 and expected predictive accuracy, without
  # tests
  if (all(purrr::map_lgl(fit, \(m) inherits(m, c("stanreg", "brmsfit"))))) {
    if (missing(performance_parameters)) {
      performance_parameters <- c("R2", "ELPD", "LOOIC")
    }
    if (missing(starred)) {
      starred <- NA
    }
  }
  # GEE models (geeglm and gee): compared by QIC (with Wald tests in the rows
  # layout)
  if (all(purrr::map_lgl(fit, \(m) inherits(m, "gee")))) {
    if (missing(performance_parameters)) {
      performance_parameters <- "QIC"
    }
    if (missing(starred)) {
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
  # Models of different kinds have no changes in fit (TAB-7)
  test_left_out <- FALSE
  if (!are_comparable(fit)) {
    test_left_out <- !is.null(row_defaults$test) ||
      any(c("deltaR2", "deltaR2_conditional", "F", "Chi2", "p") %in% performance_parameters)
    row_defaults$test <- NULL
    performance_parameters <- setdiff(
      performance_parameters,
      c("deltaR2", "deltaR2_conditional", "F", "Chi2", "df", "p")
    )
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
  d_fit <- dplyr::bind_rows(model_tables, .id = "Model")

  # Each model was aligned separately; re-align values across all models.
  # Skip Model and the variable-name column that follows it.
  value_columns <- setdiff(colnames(d_fit), colnames(d_fit)[1:2])
  ci_value_columns <- value_columns[purrr::map_lgl(d_fit[value_columns], is_ci_md)]
  d_fit <- d_fit |>
    dplyr::mutate(
      dplyr::across(dplyr::all_of(ci_value_columns), realign_ci),
      dplyr::across(
        dplyr::all_of(setdiff(value_columns, ci_value_columns)) &
          dplyr::where(is.character),
        align_chr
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
  # The tests in rows give their own warning below
  compare_models <- function(...) {
    withCallingHandlers(
      apa_performance_comparison(...),
      apa7_few_imputations = function(w) {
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
      se = if (tests_have_se(fit)) dots[["se"]]
    )
    note_formats <- attr(comparison, "column_formats", exact = TRUE) %||% column_formats
    # The first model has no change to report (apa_performance_comparison()
    # gives its R2 as its change, which is blank here only when starred)
    change_columns <- grep("^&Delta;", colnames(comparison), value = TRUE)
    if (length(change_columns) > 0 && nrow(comparison) > 0) {
      comparison[1, change_columns] <- NA
    }
    if (performance_layout == "rows") {
      # The labels of the parameters are formatted here, so that the labels
      # of the statistics (e.g., "*R*^2^") are not formatted as variable names
      if (is.null(attr(d_fit, "no_format_columns", exact = TRUE))) {
        label_format <- (column_formats %||% the$column_formats)[[colnames(d_fit)[2]]]
        if (!is.null(label_format)) {
          labels <- d_fit[[2]]
          filled <- !is.na(labels) & labels != ""
          labels[filled] <- label_format@formatter(labels[filled])
          d_fit[[2]] <- labels
        }
      }
      tests <- NULL
      if (!is.null(row_defaults$test)) {
        changes <- change_tests(
          unname(fit),
          row_defaults$test,
          se = list(...)$se %||% "nid",
          vcov = if (use_vcov) dots[["vcov"]],
          vcov_args = dots[["vcov_args"]]
        )
        if (row_defaults$test == "mice") {
          warn_few_imputations(changes$df2, fit)
        }
        tests <- test_rows(changes, names(fit), row_defaults$test)
      }
      extra_headers <- vapply(
        row_defaults$extra,
        \(m) {
          f <- note_formats[[m]] %||% the$columns[[m]]
          if (is.null(f)) m else f@header
        },
        character(1)
      )
      d_fit <- performance_rows(d_fit, comparison, tests = tests, after_tests = extra_headers) |>
        flextable::as_grouped_data(groups = "Model") |>
        dplyr::mutate(dplyr::across(.cols = dplyr::where(is.character), \(x) dplyr::replace_values(x, from = NA, to = "")))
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
  if (
    (show_performance && performance_layout == "rows") ||
      any(purrr::map_lgl(model_tables, \(x) !is.null(attr(x, "no_format_columns", exact = TRUE))))
  ) {
    attr(d_fit, "no_format_columns") <- colnames(d_fit)[2]
  }

  record <- merge_parameters_note_records(
    label_prior_sentences(
      purrr::map(model_tables, \(x) attr(x, "apa_note", exact = TRUE)),
      names(fit)
    ),
    performance = if (show_performance) shown_statistics(performance_parameters, comparison, note_formats),
    performance_starred = show_performance && any(starred %in% performance_parameters),
    column_formats = note_formats
  )
  record <- add_rms_note_sentences(record, fit)
  record$model_sentences <- drop_shorter_random_sentence(record$model_sentences)
  # The test rows are defined, and their stars explained
  if (show_performance && performance_layout == "rows" && !is.null(row_defaults$test)) {
    mixed <- all(purrr::map_lgl(fit, \(m) inherits(m, c("merMod", "rlmerMod", "glmmTMB", "lme", "clmm", "coxme")) || is_mice_mixed(m)))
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
  if (show_performance) {
    # (Wald tests with vcov use the models as they were fit)
    record$refit <- list_refit(fit, comparison, if (!use_vcov) changes)
    record$changes_left_out <- test_left_out
    if (!test_left_out && !is.null(row_defaults$test %||% changes)) {
      record$untested <- c(
        random_effects_differ_sentence(fit), weights_differ_sentence(fit), logistf_untested_sentence(fit),
        rlmer_untested_sentence(fit)
      )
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

# Performance tables ----

#' format model performance metrics in APA style
#'
#' @param fit a fitted model of any class that [apa_parameters()] accepts
#'   (except `aov`, `aovlist`, `afex_aov`, and `mixed`), or a named list of models
#' @param metrics fit statistics to display, named as in
#'   [performance::model_performance()] (e.g., `"R2"`, `"R2_adjusted"`,
#'   `"AIC"`, `"BIC"`, `"RMSE"`, `"Sigma"`). The defaults depend on the
#'   model: `R2` and `Sigma` for `lm`; `R2` (a pseudo-*R*^2^) and `AIC` for
#'   `glm`, ordinal, multinomial, zero-inflated, and hurdle models;
#'   `R2_marginal`, `R2_conditional`, and `ICC` for mixed models;
#'   `R2_adjusted`, `Deviance_explained`, and `AIC` for generalized additive
#'   models; and the fit indices listed under `apa_performance.lavaan()` for
#'   `lavaan` models. For meta-analyses and lists, `NULL` (default) chooses
#'   them.
#' @param column_formats column_formats object to format columns. If NULL, the default column_formats is used.
#' @param labels named character vector of variable labels, named by the
#'   variables (e.g., `c(education = "Years of education")`), for the tables
#'   that name variables: the outcomes of multivariate linear models and the
#'   instrumented predictors in the tests of instrumental-variable models.
#'   They are added to the default labels set with [apa7_defaults()] (and the
#'   `labels` of `column_formats`), and replace them for the variables they
#'   name. For lists of models, they apply to every model.
#'
#' @references
#' McFadden, D. (1974). Conditional logit analysis of qualitative choice
#' behavior. In P. Zarembka (Ed.), *Frontiers in econometrics* (pp. 105--142).
#' Academic Press.
#'
#' Nagelkerke, N. J. D. (1991). A note on a general definition of the
#' coefficient of determination. *Biometrika, 78*(3), 691--692.
#' \doi{10.1093/biomet/78.3.691}
#'
#' Nakagawa, S., & Schielzeth, H. (2013). A general and simple method for
#' obtaining \eqn{R^2} from generalized linear mixed-effects models. *Methods
#' in Ecology and Evolution, 4*(2), 133--142.
#' \doi{10.1111/j.2041-210x.2012.00261.x}
#'
#' Satorra, A., & Bentler, P. M. (1994). Corrections to test statistics
#' and standard errors in covariance structure analysis. In A. von Eye & C. C.
#' Clogg (Eds.), *Latent variables analysis: Applications for developmental
#' research* (pp. 399--419). Sage.
#'
#' Tjur, T. (2009). Coefficients of determination in logistic regression
#' models---A new proposal: The coefficient of discrimination. *The American
#' Statistician, 63*(4), 366--372. \doi{10.1198/tast.2009.08210}
#'
#' Yuan, K.-H., & Bentler, P. M. (2000). Three likelihood-based methods
#' for mean and covariance structure analysis with nonnormal missing data.
#' *Sociological Methodology, 30*(1), 165--200. \doi{10.1111/0081-1750.00078}
#' @return `apa7_tbl` (tibble)
#' @export
#'
#' @examples
#' lm(mpg ~ cyl + wt, data = mtcars) |>
#'    apa_performance() |>
#'    apa_flextable()
#' @section Other models:
#' Each method was built and tested for particular kinds of models. A model
#' of another class that inherits a method (e.g., a model that is also a
#' `glm`) gets that method's table with a warning, once per session, because
#' its labels, tests, or note may not fit the model; check the table before
#' reporting it. Objects that no method handles give an error. When the
#' easystats packages support the model, the error suggests a basic table
#' without an apa7 note (`performance::model_performance(fit) |> apa_format_columns() |>
#' apa_flextable()`). To ask for support of a model, open an issue at
#' <https://github.com/wjschne/apa7/issues>.
#' @order 1
apa_performance <- function(
  fit,
  metrics = c("R2", "Sigma"),
  column_formats = NULL,
  labels = NULL
) {
  UseMethod("apa_performance")
}

#' @export
#' @rdname apa_performance
apa_performance.lm <- function(
  fit,
  metrics = c("R2", "Sigma"),
  column_formats = NULL,
  labels = NULL
) {
  local_call_labels(labels, column_formats, fit)
  check_model_class(fit, "apa_performance", "lm")
  performance_table(fit, metrics = metrics, column_formats = column_formats, text = has_fit_text(fit))
}

#' @details
#' For `glm` objects, `R2` is the pseudo-*R*^2^ that [performance::r2()] selects for the model family (e.g., Tjur's *R*^2^ for logistic regression and Nagelkerke's *R*^2^ for count models). The header names the pseudo-*R*^2^ that was used. Because the residual standard deviation is not meaningful for most GLMs, the default metrics are `R2` and `AIC`.
#' @export
#' @rdname apa_performance
apa_performance.glm <- function(
  fit,
  metrics = c("R2", "AIC"),
  column_formats = NULL,
  labels = NULL
) {
  local_call_labels(labels, column_formats, fit)
  check_model_class(fit, "apa_performance", "glm")
  performance_table(fit, metrics = metrics, column_formats = column_formats, text = has_fit_text(fit))
}

#' @export
#' @rdname apa_performance
apa_performance.polr <- apa_performance.glm

#' @export
#' @rdname apa_performance
apa_performance.clm <- apa_performance.glm

#' @details
#' For mixed models (`lme4::lmer`, `lme4::glmer`, `glmmTMB::glmmTMB`, and `nlme::lme`), the default metrics are the marginal *R*^2^ (variance explained by the fixed effects), the conditional *R*^2^ (fixed and random effects), and the intraclass correlation (ICC), as computed by [performance::model_performance()].
#' @export
#' @rdname apa_performance
apa_performance.merMod <- function(
  fit,
  metrics = c("R2_marginal", "R2_conditional", "ICC"),
  column_formats = NULL,
  labels = NULL
) {
  local_call_labels(labels, column_formats, fit)
  check_model_class(fit, "apa_performance", "merMod")
  performance_table(fit, metrics = metrics, column_formats = column_formats, text = is_mixed_model(fit))
}

#' @export
#' @rdname apa_performance
apa_performance.glmmTMB <- apa_performance.merMod

#' @export
#' @rdname apa_performance
apa_performance.lme <- apa_performance.merMod

#' @details
#' For a list of models, each model's metrics are displayed in a row, labeled in a `Model` column by the list's names (or "Model 1", "Model 2", ... for unnamed elements). If `metrics` is `NULL` (default), each model's default metrics are used.
#' @export
#' @rdname apa_performance
#' @examples
#' list(
#'   `Cylinders` = lm(mpg ~ cyl, data = mtcars),
#'   `Cylinders and weight` = lm(mpg ~ cyl + wt, data = mtcars)
#' ) |>
#'   apa_performance()
apa_performance.list <- function(
  fit,
  metrics = NULL,
  column_formats = NULL,
  labels = NULL
) {
  local_call_labels(labels, column_formats, fit)
  Model <- NULL
  names(fit) <- model_names(fit)
  tables <- purrr::map(
    fit,
    \(f1) {
      args <- list(f1, column_formats = column_formats)
      if (!is.null(metrics)) {
        args$metrics <- metrics
      }
      do.call(apa_performance, args)
    }
  )
  records <- purrr::map(tables, \(x) attr(x, "apa_note", exact = TRUE))
  d <- purrr::map(tables, tibble::as_tibble) |>
    dplyr::bind_rows(.id = "Model")
  # bind_rows() keeps the first model's values, which are not the list's (RET-3)
  fits <- purrr::map(tables, \(x) attr(x, "apa7_text", exact = TRUE))
  kinds <- unique(purrr::map_chr(fits, \(x) x$kind %||% "none"))
  attr(d, "apa7_text") <- if (identical(kinds, "htest")) {
    # Tests of instruments, named after the model
    text_parts(names(fit), fits, nrow(d))
  } else if (identical(kinds, "fit") && all(lengths(purrr::map(fits, "parameters")) == 1)) {
    # (Models with a row for each outcome or quantile have no single fit)
    text_parts(names(fit), NULL, nrow(d), fit = purrr::map(unname(fits), \(x) list(text = x, i = 1L)))
  }

  # Each model was aligned separately; re-align values across models
  value_columns <- setdiff(colnames(d), "Model")
  ci_columns <- value_columns[purrr::map_lgl(d[value_columns], is_ci_md)]
  d <- d |>
    dplyr::mutate(
      dplyr::across(dplyr::all_of(ci_columns), realign_ci),
      dplyr::across(
        dplyr::all_of(setdiff(value_columns, ci_columns)) & dplyr::where(is.character),
        align_chr
      )
    )

  # Fit-index tables of lavaan models keep their note
  if (length(records) > 0 && all(purrr::map_lgl(records, \(r) identical(r$table, "fit")))) {
    attr(d, "apa_note") <- merge_fit_note_records(records)
  }
  as_apa7_tbl(d)
}

# Model comparison tables ----

#' format model comparison metrics in APA style
#'
#' @param ... model fit objects, or a list of them. Models are labeled by the list's names (or the argument names), and "Model 1", "Model 2", ... for unnamed models.
#' @param metrics performance metrics. If `NULL` (default), R2, deltaR2, F, and p for models with an estimated dispersion parameter (e.g., `lm`, Gaussian or quasi-family `glm`), and R2, deltaR2, Chi2, df, and p for GLMs with a fixed dispersion parameter (binomial, Poisson, negative binomial); the defaults of other kinds of models are given in Details. Use "all" for all available metrics.
#' @param starred columns to which significance stars are added (e.g., `"Coefficient"` or `"p"`). `NULL` or `NA` for none.
#' @details
#' Nested models are compared with *F* tests ([performance::test_wald()]) unless every model is a GLM with a fixed dispersion parameter, in which case likelihood ratio tests ([performance::test_likelihoodratio()]) are used. The *F* tests of GLMs with an estimated dispersion parameter (e.g., Gamma and quasi families) are those of `anova(test = "F")`, with the dispersion of the largest model. For GLMs, `R2` is the pseudo-*R*^2^ that [performance::r2()] selects for the model family, and the header names it (e.g., *R*^2^~Tjur~).
#'
#' Models of different kinds (e.g., `lm` and `lmrob` models, or `glm` models with different links) are shown without changes in fit or tests, because they are not nested or have likelihoods that cannot be compared. The note says so.
#'
#' Robust regression models fit with `robustbase::lmrob` are compared with robust Wald tests ([robustbase::anova.lmrob()]), and `R2` is the robust *R*^2^; robust GLMs (`robustbase::glmrob`) are compared with robust Wald tests only ([robustbase::anova.glmrob()]), because they have no likelihood, and so are models weighted for covariate balance with WeightIt (e.g., `WeightIt::lm_weightit()`), when they have the same weights, with Wald tests of the added terms; models fit with `MASS::rlm` are compared by the robust residual scale, without tests.
#'
#' Cox proportional hazards models (`survival::coxph`) are compared with likelihood ratio tests, and `R2` is Nagelkerke's pseudo-*R*^2^. So are beta regression models (`betareg::betareg`), with Ferrari and Cribari-Neto's pseudo-*R*^2^. Multivariate regressions (`lm(cbind(y1, y2) ~ x)`, class `mlm`) with the same outcomes are compared by Pillai's trace (*V*) of the added terms and its approximate *F* test ([stats::anova.mlm()]). Quantile regression models (`quantreg::rq`) are compared by the Koenker-Machado *R*^1^, *AIC*, and Wald *F* tests of the added coefficients ([quantreg::anova.rq()]); lists of models with several quantiles give an error.
#'
#' Bayesian regression models (`rstanarm` and `brms`) are compared without tests, by the Bayesian *R*^2^, the expected log pointwise predictive density (ELPD), and each model's difference in ELPD from the best model (`ELPD_diff`, which is 0 for the best model) with its standard error (`ELPD_diff_SE`), from [loo::loo_compare()].
#'
#' Conditional logistic regressions (`survival::clogit`) and penalized Cox models (`coxph.penal`) are compared like Cox models, from their conditional or penalized partial likelihoods. Mixed-effects Cox models (`coxme::coxme`) are compared by *AIC*, *BIC*, and likelihood ratio tests of their integrated partial likelihoods. Parametric survival models (`survival::survreg` and `rms::psm`) are compared like Cox models, and Tobit models (`AER::tobit`) by Nagelkerke's *R*^2^ and likelihood ratio tests. Generalized estimating equations (`geepack::geeglm` and `gee::gee`) have no likelihood, so they are compared by QIC and Wald tests of the added terms (from geepack's `anova()`, or, for `gee` models, from the robust covariance matrix of the larger model). Survey-weighted GLMs (`survey::svyglm`) have no likelihood either, so they are compared by *R*^2^ and its change (Nagelkerke's pseudo-*R*^2^ alone for binomial and Poisson models) and design-based Wald *F* tests of the added terms (from `survey::regTermTest()`); with `"all"`, the design-based *AIC* (Lumley & Scott, 2015) is added; survey-weighted Cox models (`survey::svycoxph`) are compared by the concordance and the same tests. Pooled models after multiple imputation (`mice` `mira` objects) are compared by pooled Wald *F* tests of the added terms (`mice::D1()`, mice's default, or, for one coefficient, the square of its pooled *t* test) and, for `lm` analyses, by *R*^2^ pooled with `mice::pool.r.squared()` (Harel, 2009), or, for `lme4::lmer` and `lme4::glmer` analyses, by the averages of the marginal and conditional *R*^2^. Pooled mixed models whose random effects differ are not tested. Linear models with robust standard errors (`estimatr::lm_robust()`) are compared by *R*^2^ and its change and robust Wald *F* tests of the added coefficients, from each model's covariance matrix (with the number of clusters minus 1 as the denominator degrees of freedom when standard errors are clustered). Instrumental-variable models (`ivreg::ivreg()`, and `fixest` models with instruments) are compared by their residual *SD* and Wald *F* tests of the coefficients each model adds, from its covariance matrix (changes in *R*^2^ are not valid for them), and fixed-effects models (`fixest`) by *R*^2^ and the within *R*^2^ (McFadden's pseudo-*R*^2^ and *AIC* for GLMs) and Wald *F* tests from `fixest::wald()`, when they have the same fixed effects. Panel regressions (`plm::plm()`) are compared by *R*^2^ (and the within *R*^2^ for fixed-effects models) and Wald *F* tests of the coefficients each model adds, from the covariance matrix that `vcov` gives (plm's ordinary one by default), when they have the same estimator and effects. Firth logistic regressions (`logistf::logistf()`) are compared by Tjur's *R*^2^ and penalized likelihood ratio tests of the added terms. Robust mixed models (`robustlmm::rlmer()`) are compared by the marginal and conditional *R*^2^ and robust Wald *F* tests of the added fixed effects (`robustlmm::contrast_test()`), when they have the same cases, random effects, and robustness settings. Models of a class that [apa_performance()] has no table for give an error.
#'
#' Mixed models (`lme4::lmer`, `lme4::glmer`, `glmmTMB::glmmTMB`, `nlme::lme`, and `ordinal::clmm`) are compared with likelihood ratio tests. Models fit by restricted maximum likelihood (REML, the default of `lmer` and `lme`) are refit by maximum likelihood for these tests when their fixed effects differ, because REML likelihoods cannot compare such models. When only the random effects or the residual structure differ, `lme4` models are also refit, and the REML likelihoods of `lme` and `glmmTMB` models are compared, as `anova()` does for each. The information criteria (e.g., `AIC`) are those of the models that the tests compare. `R2` is the marginal *R*^2^ (variance explained by the fixed effects), and by default the conditional *R*^2^ (fixed and random effects) and its change (`R2_conditional`, `deltaR2_conditional`) are shown too, because adding random effects changes the conditional but not the marginal *R*^2^.
#'
#' Meta-analyses (`metafor::rma` and `metafor::rma.mv`) are compared with likelihood ratio tests, as in metafor's `anova()`. When their moderators differ, models fit by REML (metafor's default) or with an estimator that has no likelihood are refit by maximum likelihood for the tests and the information criteria. The default metrics are \eqn{\tau^2}{tau^2} (`"tau2"`) and the proportion of heterogeneity explained by the moderators (`"R2"`), both from the models as they were fit (not for `rma.mv` models), `"AIC"`, `"BIC"`, and the test (`"Chi2"`, `"df"`, and `"p"`). `"k"`, `"I2"`, and `"AICc"` are also available. Models fit to different effect sizes are shown without tests, with a warning.
#'
#' Nested `lavaan` models (e.g., the configural, metric, and scalar models of a measurement invariance analysis) are compared each with the one before it, so they should be listed from the least to the most constrained. Each row shows the fit of the model (any of the metrics of [apa_performance.lavaan()]), followed, under a "Change from previous model" spanner, by the chi-square difference test from [lavaan::lavTestLRT()] (`"deltaChi2"`, `"deltaChi2_df"`, `"p_deltaChi2"`) and the changes in fit indices (`"deltaCFI"`, `"deltaTLI"`, `"deltaRMSEA"`, `"deltaSRMR"`), shown with three decimals. The default metrics are `"Chi2"`, `"Chi2_df"`, `"CFI"`, `"RMSEA"`, `"RMSEA_CI"`, `"SRMR"`, `"deltaChi2"`, `"deltaChi2_df"`, `"p_deltaChi2"`, `"deltaCFI"`, and `"deltaRMSEA"`. With a robust estimator (e.g., MLR or WLSMV), the difference test is scaled (e.g., the Satorra-Bentler scaled difference test), and the changes in fit indices are computed from their robust versions. [apa_note()] names the difference test. `starred` is ignored for `lavaan` models.
#'
#' [apa_note()] gives the sample size (one sentence that names each model's
#' when they differ), defines the abbreviated headers and the test of the
#' change in fit, which compares each model with the one before it (the first
#' model is not tested), and explains the stars when `starred` is used.
#' @param column_formats column_formats object to format columns. If NULL, the default column_formats is used.
#' @param vcov,vcov_args the standard errors of the tests, as in
#'   [apa_parameters()] (e.g., `vcov = "HC3"`), whose Details list the models
#'   that can use them. The tests are then Wald tests. If `NULL` (default), the
#'   tests are those described in Details.
#' @param se for lists of quantile regressions (`quantreg::rq()`) or `gee::gee()`
#'   models, the kind of standard errors of the tests, as in
#'   [apa_parameters()]: `"nid"` (default), `"iid"`, `"ker"`, or `"boot"` for
#'   `rq`, and `"robust"` (default) or `"naive"` for `gee`.
#'
#' @references
#' Harel, O. (2009). The estimation of *R*^2^ and adjusted *R*^2^ in
#' incomplete data sets using multiple imputation. *Journal of Applied
#' Statistics, 36*(10), 1109--1118. \doi{10.1080/02664760802553000}
#'
#' Lumley, T., & Scott, A. (2015). AIC and BIC for modeling with complex
#' survey data. *Journal of Survey Statistics and Methodology, 3*(1), 1--18.
#' \doi{10.1093/jssam/smu021}
#'
#' Nagelkerke, N. J. D. (1991). A note on a general definition of the
#' coefficient of determination. *Biometrika, 78*(3), 691--692.
#' \doi{10.1093/biomet/78.3.691}
#'
#' Tjur, T. (2009). Coefficients of determination in logistic regression
#' models---A new proposal: The coefficient of discrimination. *The American
#' Statistician, 63*(4), 366--372. \doi{10.1198/tast.2009.08210}
#'
#' Satorra, A. (2000). Scaled and adjusted restricted tests in
#' multi-sample analysis of moment structures. In R. D. H. Heijmans, D. S. G.
#' Pollock, & A. Satorra (Eds.), *Innovations in multivariate statistical
#' analysis* (pp. 233--247). Kluwer Academic Publishers.
#' \doi{10.1007/978-1-4615-4603-0_17}
#'
#' Satorra, A., & Bentler, P. M. (2001). A scaled difference chi-square
#' test statistic for moment structure analysis. *Psychometrika, 66*(4),
#' 507--514. \doi{10.1007/BF02296192}
#'
#' Satorra, A., & Bentler, P. M. (2010). Ensuring positiveness of the
#' scaled difference chi-square test statistic. *Psychometrika, 75*(2),
#' 243--248. \doi{10.1007/s11336-009-9135-y}
#' @return `apa7_tbl` (tibble)
#' @export
#'
#' @examples
#' m1 <- lm(mpg ~ cyl, data = mtcars)
#' m2 <- lm(mpg ~ cyl + wt, data = mtcars)
#' apa_performance_comparison(list(Cylinders = m1, `Cylinders and weight` = m2)) |>
#'    apa_flextable()
#'
#' # Measurement invariance across schools
#' \donttest{
#' if (requireNamespace("lavaan", quietly = TRUE)) {
#'   model <- "visual =~ x1 + x2 + x3
#'             textual =~ x4 + x5 + x6
#'             speed =~ x7 + x8 + x9"
#'   hs <- lavaan::HolzingerSwineford1939
#'   apa_performance_comparison(
#'     Configural = lavaan::cfa(model, data = hs, group = "school"),
#'     Metric = lavaan::cfa(model, data = hs, group = "school",
#'                          group.equal = "loadings"),
#'     Scalar = lavaan::cfa(model, data = hs, group = "school",
#'                          group.equal = c("loadings", "intercepts"))
#'   )
#' }
#' }
apa_performance_comparison <- function(
  ...,
  metrics = NULL,
  starred = NA,
  column_formats = NULL,
  vcov = NULL,
  vcov_args = NULL,
  se = NULL
) {
  R2 <- Model <- pstar <- df <- df_diff <- Name <- NULL

  if (is.null(column_formats)) {
    column_formats <- the$column_formats
  }

  .dots <- rlang::list2(...)

  # Models may be passed individually or as a single (unclassed) list
  models <- .dots
  if (length(.dots) == 1 && is.list(.dots[[1]]) && !is.object(.dots[[1]])) {
    models <- .dots[[1]]
  }
  # Several fixest estimations at once: their models, named
  if (length(models) == 1 && inherits(models[[1]], "fixest_multi")) {
    models <- fixest_multi_models(models[[1]])
  }
  # rms models are refit as the models whose tables apa7 makes
  if (any(purrr::map_lgl(models, \(m) inherits(m, c("ols", "lrm", "orm"))))) {
    return(apa_performance_comparison(
      rms_refits(models),
      metrics = metrics,
      starred = starred,
      column_formats = column_formats,
      vcov = vcov,
      vcov_args = vcov_args,
      se = se
    ))
  }
  se <- test_se(models, se)
  clustered <- cluster_vcov(models, vcov, vcov_args)
  if (!is.null(clustered)) {
    vcov <- clustered$vcov
    vcov_args <- clustered$vcov_args
  }
  use_vcov <- tests_use_vcov(models, vcov, vcov_args)
  if (!is.null(vcov) && !use_vcov) {
    cli::cli_warn(c(
      "{.arg vcov} is ignored for these models.",
      i = "Their tests, or their standard errors, cannot use it."
    ))
  }
  purrr::walk(models, stop_glmrob_method)
  for (m in models) stop_flic(m)
  # Classes that would inherit methods that do not fit them
  unsupported <- purrr::keep(models, is_unsupported_model)
  if (length(unsupported) > 0) {
    stop_unsupported(unsupported[[1]])
  }
  # Classes without a fit-statistics table (e.g., ivreg) have unchecked tests
  stop_no_comparison(models)
  stop_multivariate_list(models)
  if (length(models) > 0 && all(purrr::map_lgl(models, \(m) inherits(m, "lavaan")))) {
    return(lavaan_performance_comparison(models, metrics, column_formats))
  }
  use_lrt <- all(purrr::map_lgl(models, has_fixed_dispersion))
  # Nested tests are not well defined for GAMs with penalized smooths
  is_gam <- length(models) > 0 && all(purrr::map_lgl(models, \(m) inherits(m, "gam")))
  # Quantile regression models are compared by R1, AIC, and Wald tests;
  # lists of models with several quantiles give an error
  stop_rqs_list(models)
  stop_tobit_list(models)
  is_rq <- length(models) > 0 && all(purrr::map_lgl(models, \(m) inherits(m, "rq")))
  # Mixed models have marginal and conditional R2
  is_mixed <- all(purrr::map_lgl(models, \(m) inherits(m, c("merMod", "rlmerMod", "glmmTMB", "lme", "clmm"))))
  conditional_r2 <- if (is_mixed) c("R2_conditional", "deltaR2_conditional")

  if (is.null(metrics) && is_gam) {
    metrics <- c("R2", "deltaR2", "AIC")
  }
  if (is_rq) {
    if (is.null(metrics)) {
      metrics <- c("R1", "AIC", "F", "df", "p")
    } else if (any(metrics == "all")) {
      metrics <- c("R1", "AIC", "BIC", "F", "df", "p")
    }
  }
  # Robust regressions: lmrob models with robust Wald tests, and rlm models
  # (whose F tests are not robust) without tests
  is_lmrob <- length(models) > 0 && all(purrr::map_lgl(models, \(m) inherits(m, "lmrob")))
  # Robust GLMs: robust Wald tests only (they have no likelihood)
  is_glmrob <- length(models) > 0 && all(purrr::map_lgl(models, \(m) inherits(m, "glmrob")))
  # Weighted for covariate balance (WeightIt): Wald tests only
  is_weightit <- length(models) > 0 && all(purrr::map_lgl(models, is_weightit_model))
  if (is_glmrob || is_weightit) {
    if (is.null(metrics) || any(metrics == "all")) {
      metrics <- c("Chi2", "df", "p")
    }
  }
  # Firth logistic regressions: Tjur's R2 and penalized likelihood ratio tests
  is_logistf <- is_logistf_list(models)
  if (is_logistf && (is.null(metrics) || any(metrics == "all"))) {
    metrics <- c("R2", "Chi2", "df", "p")
  }
  # Robust mixed models: marginal and conditional R2, and robust Wald tests
  # of the added fixed effects
  is_rlmer <- is_rlmer_list(models)
  if (is_rlmer) {
    rlmer_statistic <- if (rlmer_test_kind(models, null = FALSE) == "rlmer") "F" else "Chi2"
    if (is.null(metrics) || any(metrics == "all")) {
      metrics <- c(
        "R2", "deltaR2", "R2_conditional", "deltaR2_conditional",
        if (any(metrics == "all")) c("ICC", "Sigma"),
        rlmer_statistic, "df", "p"
      )
    }
  }
  is_rlm <- length(models) > 0 && all(purrr::map_lgl(models, \(m) inherits(m, "rlm")))
  if (is_lmrob) {
    if (is.null(metrics)) {
      metrics <- c("R2", "deltaR2", "Chi2", "df", "p")
    } else if (any(metrics == "all")) {
      metrics <- c("R2", "deltaR2", "R2_adjusted", "Sigma_robust", "Chi2", "df", "p")
    }
  }
  if (is_rlm && (is.null(metrics) || any(metrics == "all"))) {
    metrics <- "Sigma_robust"
  }
  # Bayesian models: R2, ELPD, and the difference in ELPD from the best
  # model, without tests
  is_bayes <- length(models) > 0 && all(purrr::map_lgl(models, \(m) inherits(m, c("stanreg", "brmsfit"))))
  if (is_bayes) {
    if (is.null(metrics)) {
      metrics <- c("R2", "ELPD", "ELPD_diff", "ELPD_diff_SE")
    } else if (any(metrics == "all")) {
      metrics <- c("R2", "R2_adjusted", "ELPD", "ELPD_diff", "ELPD_diff_SE", "LOOIC", "WAIC", "RMSE", "Sigma")
    }
  }
  # Mixed-effects Cox models: AIC, BIC, and likelihood ratio tests of the
  # integrated partial likelihoods
  is_coxme <- length(models) > 0 && all(purrr::map_lgl(models, \(m) inherits(m, "coxme")))
  if (is_coxme && (is.null(metrics) || any(metrics == "all"))) {
    metrics <- c("AIC", "BIC", "Chi2", "df", "p")
  }
  # Meta-analyses: heterogeneity, AIC, BIC, and likelihood ratio tests
  is_meta <- length(models) > 0 && all(purrr::map_lgl(models, \(m) inherits(m, "rma")))
  if (is_meta) {
    purrr::walk(models, meta_check_class)
    # Models with several variance components, and equal-effects models, have
    # no single tau2
    has_tau2 <- any(purrr::map_lgl(models, \(m) !inherits(m, "rma.mv") && !(m$method %in% c("EE", "FE", "CE"))))
    has_r2 <- has_tau2 && any(purrr::map_lgl(models, \(m) !isTRUE(m$int.only)))
    heterogeneity <- c(if (has_tau2) "tau2", if (has_r2) "R2")
    if (is.null(metrics)) {
      metrics <- c(heterogeneity, "AIC", "BIC", "Chi2", "df", "p")
    } else if (any(metrics == "all")) {
      metrics <- c("k", if (has_tau2) c("tau2", "I2"), if (has_r2) "R2", "AIC", "AICc", "BIC", "Chi2", "df", "p")
    } else if (!has_r2) {
      metrics <- setdiff(metrics, c("R2", "deltaR2"))
    }
    column_formats <- meta_comparison_formats(column_formats)
  }
  # Generalized least squares: AIC, BIC, and likelihood ratio tests
  is_gls <- length(models) > 0 && all(purrr::map_lgl(models, \(m) inherits(m, "gls")))
  if (is_gls) {
    if (is.null(metrics)) {
      metrics <- c("AIC", "BIC", "Chi2", "df", "p")
    } else if (any(metrics == "all")) {
      metrics <- c("AIC", "AICc", "BIC", "Sigma", "Chi2", "df", "p")
    }
  }
  # Multivariate models: Pillai's trace of the added terms and its
  # approximate F test
  is_mlm <- length(models) > 0 && all(purrr::map_lgl(models, \(m) inherits(m, "mlm")))
  if (is_mlm && (is.null(metrics) || any(metrics == "all"))) {
    metrics <- c("Pillai", "F", "df", "p")
  }
  # GEE models: QIC and Wald tests of the added terms (no likelihood)
  # (gee::gee and geepack::geeglm models, which are also of class gee)
  is_gee <- length(models) > 0 && all(purrr::map_lgl(models, \(m) inherits(m, "gee")))
  if (is_gee) {
    if (is.null(metrics)) {
      metrics <- c("QIC", "Chi2", "df", "p")
    } else if (any(metrics == "all")) {
      metrics <- c("QIC", "QICu", "CIC", "Chi2", "df", "p")
    }
  }
  # Instrumental-variable and fixed-effects models: Wald F tests of the added
  # coefficients, from each model's covariance matrix
  is_econ <- length(models) > 0 && (
    all(purrr::map_lgl(models, \(m) inherits(m, "ivreg"))) ||
      all(purrr::map_lgl(models, \(m) inherits(m, "fixest"))) ||
      all(purrr::map_lgl(models, \(m) inherits(m, "lm_robust"))) ||
      all(purrr::map_lgl(models, \(m) inherits(m, "plm")))
  )
  if (is_econ) {
    if (is.null(metrics)) {
      metrics <- c(econ_default_metrics(models), "F", "df", "p")
    } else if (any(metrics == "all")) {
      metrics <- c(econ_default_metrics(models), "AIC", "BIC", "F", "df", "p")
    }
  }
  # Survey-weighted GLMs: design-based Wald F tests of the added terms (no
  # likelihood)
  is_svy <- length(models) > 0 && (
    all(purrr::map_lgl(models, \(m) inherits(m, "svyglm"))) ||
      all(purrr::map_lgl(models, \(m) inherits(m, "svyolr"))) ||
      all(purrr::map_lgl(models, \(m) inherits(m, "svycoxph")))
  )
  if (is_svy && inherits(models[[1]], "svycoxph")) {
    # Survey-weighted Cox models: the concordance (no likelihood or R2)
    if (is.null(metrics) || any(metrics == "all")) {
      metrics <- c("Concordance", "F", "df", "p")
    }
  } else if (is_svy) {
    # Ordinal survey models have no AIC, and changes in their pseudo-R2 are
    # not what the tests examine
    ordinal <- inherits(models[[1]], "svyolr")
    gaussian <- !ordinal && svy_gaussian(models)
    if (is.null(metrics)) {
      metrics <- c("R2", if (gaussian) "deltaR2", "F", "df", "p")
    } else if (any(metrics == "all")) {
      metrics <- c("R2", if (gaussian) "deltaR2", if (!ordinal) "AIC", "F", "df", "p")
    }
  }
  # Pooled models after multiple imputation: pooled Wald F tests (mice::D1())
  # of the added terms, and pooled R2 for lm analyses
  is_mice <- length(models) > 0 && all(purrr::map_lgl(models, \(m) inherits(m, "mira")))
  if (is_mice) {
    rlang::check_installed("mice", reason = "for comparisons of pooled models after multiple imputation.")
    is_mice_mixed_list <- all(purrr::map_lgl(models, is_mice_mixed))
    # mice::D1() needs mitml; the tests are computed where errors give empty
    # cells, so a missing package is reported here
    if (!is_mice_mixed_list) {
      rlang::check_installed("mitml", reason = "for pooled Wald tests (mice::D1()).")
    }
    purrr::walk(models, mice_first_analysis)
    mice_lm <- mice_lm_analyses(models)
    mice_fit <- if (is_mice_mixed_list) {
      c("R2", "deltaR2", "R2_conditional", "deltaR2_conditional")
    } else if (mice_lm) {
      c("R2", "deltaR2")
    }
    if (is.null(metrics)) {
      metrics <- c(mice_fit, "F", "df", "p")
    } else if (any(metrics == "all")) {
      metrics <- c(
        mice_fit,
        if (mice_lm) "R2_adjusted",
        if (is_mice_mixed_list) "ICC",
        "F",
        "df",
        "p"
      )
    }
    if (!is_mice_mixed_list) {
      column_formats <- mice_r2_formats(column_formats)
    }
  }
  if (is.null(metrics)) {
    metrics <- if (use_lrt) {
      c("R2", "deltaR2", conditional_r2, "Chi2", "df", "p")
    } else {
      c("R2", "deltaR2", conditional_r2, "F", "p")
    }
  }

  if (any(metrics == "all")) {
    metrics <- c(
      "R2",
      "deltaR2",
      conditional_r2,
      "R2_adjusted",
      "RMSE",
      # Sigma is fixed at 1 when dispersion is fixed
      if (!use_lrt) "Sigma",
      "AIC",
      "AICc",
      "BIC",
      if (use_lrt) "Chi2" else "F",
      "df",
      "p"
    )
  }

  # Models of different kinds have no changes in fit, tested or not (TAB-7)
  unlike <- !are_comparable(models)
  changes <- c("deltaR2", "deltaR2_conditional", "F", "Chi2", "df", "p")
  changes_left_out <- unlike && any(changes %in% metrics)
  if (unlike) {
    metrics <- setdiff(metrics, changes)
    starred <- NA
  }

  # Were the models refit by maximum likelihood for the tests?
  refit <- FALSE

  if (is_meta) {
    comparison <- if (length(models) > 1) meta_comparison_fits(models) else list(fits = NULL, refit = FALSE)
    refit <- comparison$refit
    if (is.null(comparison$fits)) {
      metrics <- setdiff(metrics, c("Chi2", "df", "p"))
    }
    cp <- dplyr::bind_cols(
      meta_comparison_statistics(models, comparison),
      meta_lr_tests(models, comparison)
    )
    if ("deltaR2" %in% metrics) {
      cp$deltaR2 <- c(cp$R2[1], diff(dplyr::coalesce(cp$R2, 0)))
    }
    cp <- tibble::add_column(cp, Name = paste("Model", seq_len(nrow(cp))), Model = class(models[[1]])[1], .before = 1)
  } else if (is_rq) {
    cp <- dplyr::bind_cols(
      dplyr::bind_rows(purrr::map(models, rq_performance)),
      rq_wald_tests(models, se = se %||% "nid")
    )
    cp <- tibble::add_column(cp, Name = paste("Model", seq_len(nrow(cp))), Model = "rq", .before = 1)
  } else if (is_mlm) {
    cp <- mlm_change_tests(models)
    cp <- tibble::add_column(cp, Name = paste("Model", seq_len(nrow(cp))), Model = "mlm", .before = 1)
  } else if (is_gee) {
    if (inherits(models[[1]], "geeglm")) {
      rlang::check_installed("geepack", reason = "for the QIC of generalized estimating equations.")
    }
    cp <- dplyr::bind_cols(
      dplyr::bind_rows(purrr::map(models, gee_performance)),
      gee_wald_tests(models, se = se %||% "robust")
    )
    cp <- tibble::add_column(cp, Name = paste("Model", seq_len(nrow(cp))), Model = class(models[[1]])[1], .before = 1)
  } else if (is_econ) {
    cp <- dplyr::bind_cols(
      dplyr::bind_rows(purrr::map(models, econ_performance)),
      coef_wald_tests(models, vcov = if (use_vcov) vcov, vcov_args = vcov_args)
    )
    pr2 <- use_pseudo_r2(cp, column_formats)
    cp <- pr2$data
    column_formats <- pr2$column_formats
    if ("deltaR2" %in% metrics && "R2" %in% colnames(cp)) {
      cp$deltaR2 <- c(cp$R2[1], diff(cp$R2))
    }
    cp <- tibble::add_column(cp, Name = paste("Model", seq_len(nrow(cp))), Model = class(models[[1]])[1], .before = 1)
  } else if (is_svy) {
    rlang::check_installed("survey", reason = "for comparisons of survey-weighted models.")
    cp <- dplyr::bind_cols(
      dplyr::bind_rows(purrr::map(models, svy_performance)),
      svy_wald_tests(models)
    )
    pr2 <- use_pseudo_r2(cp, column_formats)
    cp <- pr2$data
    column_formats <- pr2$column_formats
    if ("deltaR2" %in% metrics) {
      cp$deltaR2 <- c(cp$R2[1], diff(cp$R2))
    }
    cp <- tibble::add_column(cp, Name = paste("Model", seq_len(nrow(cp))), Model = class(models[[1]])[1], .before = 1)
  } else if (is_mice) {
    cp <- dplyr::bind_cols(
      dplyr::bind_rows(purrr::map(models, mice_performance)),
      mice_wald_tests(models)
    )
    warn_few_imputations(cp$df, models)
    if (is_mice_mixed_list) {
      warn_mixed_performance(cp, metrics, models)
      pr2 <- use_pseudo_r2(cp, column_formats)
      cp <- pr2$data
      column_formats <- mice_mixed_r2_formats(pr2$column_formats)
    }
    for (r2 in intersect(c("R2", "R2_conditional"), colnames(cp))) {
      cp[[paste0("delta", r2)]] <- c(cp[[r2]][1], diff(cp[[r2]]))
    }
    cp <- tibble::add_column(cp, Name = paste("Model", seq_len(nrow(cp))), Model = "mira", .before = 1)
  } else if (is_coxme) {
    cp <- dplyr::bind_cols(
      dplyr::bind_rows(purrr::map(models, coxme_fit_statistics)),
      coxme_lr_tests(models)
    )
    cp <- tibble::add_column(cp, Name = paste("Model", seq_len(nrow(cp))), Model = "coxme", .before = 1)
  } else if (is_weightit) {
    cp <- weightit_wald_tests(models)
    cp <- tibble::add_column(cp, Name = paste("Model", seq_len(nrow(cp))), Model = "weightit", .before = 1)
  } else if (is_logistf) {
    cp <- dplyr::bind_cols(
      dplyr::bind_rows(purrr::map(models, logistf_performance)),
      logistf_lr_tests(models)
    )
    pr2 <- use_pseudo_r2(cp, column_formats)
    cp <- pr2$data
    column_formats <- pr2$column_formats
    cp$deltaR2 <- c(cp$R2[1], diff(cp$R2))
    cp <- tibble::add_column(cp, Name = paste("Model", seq_len(nrow(cp))), Model = "logistf", .before = 1)
  } else if (is_rlmer) {
    tests <- rlmer_wald_tests(models)
    if (rlmer_statistic == "Chi2") {
      tests <- tibble::tibble(Chi2 = tests$F * tests$df_diff, df = tests$df_diff, p = tests$p)
    }
    cp <- dplyr::bind_cols(dplyr::bind_rows(purrr::map(models, rlmer_performance)), tests)
    pr2 <- use_pseudo_r2(cp, column_formats)
    cp <- pr2$data
    column_formats <- pr2$column_formats
    for (r2 in c("R2", "R2_conditional")) {
      cp[[paste0("delta", r2)]] <- c(cp[[r2]][1], diff(cp[[r2]]))
    }
    cp <- tibble::add_column(cp, Name = paste("Model", seq_len(nrow(cp))), Model = "rlmerMod", .before = 1)
  } else if (is_glmrob) {
    cp <- lmrob_wald_tests(models)
    cp <- tibble::add_column(cp, Name = paste("Model", seq_len(nrow(cp))), Model = "glmrob", .before = 1)
  } else if (is_rlm || is_lmrob) {
    cp <- dplyr::bind_rows(purrr::map(models, robust_performance))
    if (is_lmrob) {
      cp <- dplyr::bind_cols(cp, lmrob_wald_tests(models))
      cp$deltaR2 <- c(cp$R2_robust[1], diff(cp$R2_robust))
      pr2 <- use_pseudo_r2(cp, column_formats)
      cp <- pr2$data
      column_formats <- pr2$column_formats
    }
    cp <- tibble::add_column(cp, Name = paste("Model", seq_len(nrow(cp))), Model = class(models[[1]])[1], .before = 1)
  } else if (length(models) > 1) {
    # Counted by models, not by the length of the first argument, which is 1
    # for models that are S4 objects (e.g., lme4's)
    # Cox models have no residuals, so performance's residual-based metrics
    # (RMSE, Sigma) do not apply, as in apa_performance(); asking for them
    # gives NaN warnings when survey is loaded, because survey's deviance()
    # method for coxph is negative
    is_cox <- all(purrr::map_lgl(models, \(m) inherits(m, "coxph")))
    # Likelihoods of REML models with different fixed effects cannot be
    # compared, so the tests and the information criteria are those of refits
    fits <- if (is_gls) {
      ml_refit_gls(models)
    } else if (is_reml_list(models)) {
      mixed_comparison_fits(models)
    }
    refit <- !is.null(fits) && !identical(unname(fits), unname(models))
    cp <- if (any(purrr::map_lgl(models, bayes_is_multivariate))) {
      # (With an R2 for each outcome, these models have no R2 to compare)
      dplyr::bind_rows(purrr::map(models, \(m) bayes_multivariate_fit(m)[c("ELPD", "LOOIC")])) |>
        tibble::add_column(Name = paste("Model", seq_along(models)), Model = "brmsfit", .before = 1)
    } else {
      quiet_output(muffle_backtick_warning(performance::compare_performance(
        ...,
        metrics = if (is_cox) c("AIC", "AICc", "BIC", "R2") else "all"
      )))
    }
    cp <- cp |>
      tibble::as_tibble() |>
      correct_criteria(models, fits)
    # Multinomial models report McFadden's R2 as R2, and beta regression
    # models report Ferrari and Cribari-Neto's pseudo-R2 as R2
    if (all(purrr::map_lgl(models, \(m) inherits(m, "multinom"))) && "R2" %in% colnames(cp)) {
      cp <- dplyr::rename(cp, R2_McFadden = "R2")
    }
    if (all(purrr::map_lgl(models, \(m) inherits(m, "betareg"))) && "R2" %in% colnames(cp)) {
      cp <- dplyr::rename(cp, R2_pseudo = "R2")
    }

    # Robust GLMs have no likelihood, so no fit statistics
    # (in lists with other kinds of models)
    cp[purrr::map_lgl(models, \(m) inherits(m, c("glmrob", weightit_classes))), setdiff(colnames(cp), c("Name", "Model"))] <- NA

    # Firth logistic regressions have Tjur's R2 alone, as in their own tables
    for (i in which(purrr::map_lgl(models, \(m) inherits(m, "logistf")))) {
      cp[i, setdiff(colnames(cp), c("Name", "Model"))] <- NA
      cp$R2_Tjur[i] <- logistf_performance(models[[i]])$R2_Tjur
    }
    # Robust mixed models (in lists with other kinds of models)
    for (i in which(purrr::map_lgl(models, \(m) inherits(m, "rlmerMod")))) {
      d_i <- rlmer_performance(models[[i]])
      cp[i, setdiff(colnames(cp), c("Name", "Model"))] <- NA
      for (m in colnames(d_i)) cp[[m]][i] <- d_i[[m]]
    }
    if ("R2" %in% colnames(cp) && all(is.na(cp$R2))) {
      cp$R2 <- NULL
    }

    pr2 <- use_pseudo_r2(cp, column_formats)
    cp <- pr2$data
    column_formats <- pr2$column_formats

    # Likelihood ratio tests for fixed-dispersion GLMs, F tests otherwise
    # (none for GAMs, whose nested tests are not well defined)
    t_nested <- if (is_gam || is_bayes || unlike) {
      tibble::tibble(Name = cp$Name, Model = cp$Model)
    } else if (use_vcov) {
      w <- model_wald_tests(models, vcov = vcov, vcov_args = vcov_args)
      w[[if (use_lrt) "F" else "Chi2"]] <- NULL
      dplyr::bind_cols(tibble::tibble(Name = cp$Name, Model = cp$Model), w)
    } else if (!is.null(fits)) {
      dplyr::bind_cols(tibble::tibble(Name = cp$Name, Model = cp$Model), likelihood_tests(fits))
    } else if (is_reml_list(models)) {
      # A model could not be refit
      tibble::tibble(
        Name = cp$Name, Model = cp$Model,
        df = NA_real_, df_diff = NA_real_, Chi2 = NA_real_, p = NA_real_
      )
    } else if (is_glm_test_list(models)) {
      dplyr::bind_cols(tibble::tibble(Name = cp$Name, Model = cp$Model), glm_change_tests(models))
    } else if (use_lrt) {
      if (length(lrt_estimator(models)) > 0) {
        muffle_backtick_warning(performance::test_likelihoodratio(..., estimator = "ML"))
      } else {
        muffle_backtick_warning(performance::test_likelihoodratio(...))
      }
    } else {
      muffle_backtick_warning(performance::test_wald(...))
    }
    t_nested <- tibble::as_tibble(t_nested) |>
      dplyr::select(-dplyr::any_of("Criterion"))
    if ("F" %in% colnames(t_nested) && !use_vcov) {
      t_nested$df <- wald_error_df(t_nested$df)
    }

    # Some models have no R2 (e.g., binomial models of counts)
    if ("deltaR2" %in% metrics && "R2" %in% colnames(cp)) {
      cp <- cp |>
        dplyr::mutate(deltaR2 = ifelse(is.na(dplyr::lag(R2)), R2, R2 - dplyr::lag(R2)))
    }
    if (
      "deltaR2_conditional" %in% metrics &&
        "R2_conditional" %in% colnames(cp)
    ) {
      r2c <- cp$R2_conditional
      cp$deltaR2_conditional <- ifelse(
        is.na(dplyr::lag(r2c)),
        r2c,
        r2c - dplyr::lag(r2c)
      )
    }
    cp <- cp |>
      dplyr::left_join(t_nested, by = dplyr::join_by(Name, Model))
    if (is_bayes && any(c("ELPD_diff", "ELPD_diff_SE") %in% metrics)) {
      cp <- dplyr::bind_cols(cp, bayes_elpd_differences(models))
    }
  } else {
    cp <- quiet_output(muffle_backtick_warning(performance::performance(models[[1]], metrics = "all"))) |>
      correct_mixed_r2(models)
  }

  # Survival models: the concordance index of each model
  if (
    "Concordance" %in% metrics &&
      all(purrr::map_lgl(models, \(m) inherits(m, c("coxph", "survreg"))))
  ) {
    rlang::check_installed("survival", reason = "for the concordance of survival models.")
    cp$Concordance <- purrr::map_dbl(models, \(m) unname(survival::concordance(m)$concordance))
  }

  # For apa_text(), before stars are added
  text_supported <- have_comparison_text(models) || are_mixed_models(models)
  text <- if (length(models) > 1 && text_supported) {
    # R2 is not valid for instrumental-variable models, so text has none either
    is_iv <- any(purrr::map_lgl(models, \(m) inherits(m, "fixest") && fixest_is_iv(m)))
    # (nor for generalized least squares models)
    no_r2 <- is_iv || inherits(models[[1]], "gls")
    comparison_text(
      if (no_r2) dplyr::select(cp, -dplyr::matches("^(delta)?R2")) else cp,
      column_formats,
      model_names(models)
    )
  }

  starred <- starred[starred %in% colnames(cp)]
  starred <- starred[!is.na(starred) & starred != ""]
  if (length(starred) > 0) {
    p_empty <- is.na(cp$p)
    pstar <- p2stars(cp$p, superscript = TRUE)
    pstar[is.na(pstar)] <- ""
    # Each starred column is formatted, and then the stars are appended
    for (s_col in starred) {
      formatted <- if (is.null(column_formats[[s_col]])) {
        as.character(cp[[s_col]])
      } else {
        column_formats[[s_col]]@formatter(cp[[s_col]])
      }
      cp[[s_col]] <- ifelse(is.na(formatted), pstar, paste0(formatted, pstar))
    }
    cp[p_empty, starred] <- NA
    # Leave every change column blank where there is no test of the change
    delta_columns <- intersect(c("deltaR2", "deltaR2_conditional"), colnames(cp))
    if (any(starred %in% delta_columns)) {
      cp[p_empty, delta_columns] <- NA
    }
  }

  if ("Chi2" %in% colnames(cp) && all(c("df", "df_diff") %in% colnames(cp))) {
    # Chi-square tests report only the df of the difference
    cp$df <- align_chr(abs(cp$df_diff), accuracy = the$accuracy)
    cp$df[is.na(cp$df_diff)] <- NA
    cp$df_diff <- NULL
  } else if (all(c("df", "df_diff") %in% colnames(cp))) {
    cp <- cp |>
      dplyr::mutate(
        dplyr::across(c(df_diff, df), .fns = \(x) {
          xx <- align_chr(abs(x), accuracy = the$accuracy)
          xx[is.na(x)] <- NA
          xx
        })
      ) |>
      dplyr::mutate(df = paste0("(", df_diff, ", ", df, ")"))

    cp$df[is.na(cp$df_diff)] <- NA
    cp$df_diff <- NULL
  }


  # Use the names of a named list (or of named arguments) as model labels
  model_labels <- model_names(models)
  if (length(model_labels) != nrow(cp)) {
    model_labels <- paste("Model", seq_len(nrow(cp))) # nocov
  }

  shown <- intersect(metrics, colnames(cp))
  out <- cp |>
    dplyr::select(Model = Name, dplyr::any_of(metrics)) |>
    dplyr::mutate(Model = model_labels) |>
    apa_format_columns(column_formats) |>
    as_apa7_tbl()
  # The column formats used (e.g., with the pseudo-R2 named), for the notes of
  # apa_parameters() tables of lists of models
  attr(out, "column_formats") <- column_formats
  # The test of the change, as the code above computed it (RET-2, TAB-7)
  test <- if (is_rq) {
    "rq"
  } else if (is_mlm) {
    "mlm"
  } else if (is_gee) {
    "gee"
  } else if (is_econ) {
    "coef_wald"
  } else if (is_svy) {
    "svy"
  } else if (is_mice) {
    "mice"
  } else if (is_weightit) {
    "weightit"
  } else if (is_logistf) {
    logistf_test_kind(models)
  } else if (is_rlmer) {
    if (rlmer_statistic == "F") "rlmer" else "rlmer_wald"
  } else if (is_lmrob || is_glmrob) {
    "wald"
  } else if (is_rlm || is_bayes || length(models) < 2) {
    NULL
  } else if (is_gls || is_coxme || is_meta || use_lrt) {
    "chisq"
  } else {
    "F"
  }
  attr(out, "apa_note") <- comparison_note_record(
    models,
    model_labels,
    test = if (any(c("F", "Chi2") %in% shown)) test,
    abbreviations = column_abbreviations(shown, column_formats),
    starred = length(starred) > 0,
    # (Wald tests use the models as they were fit)
    refit = if (refit) intersect(c(if (!use_vcov) "Chi2", "AIC", "AICc", "BIC"), shown),
    vcov = if (use_vcov) vcov,
    vcov_args = vcov_args,
    se = se
  )
  attr(out, "apa_note")$changes_left_out <- changes_left_out
  if (any(c("F", "Chi2", "p") %in% shown)) {
    attr(out, "apa_note")$untested <- c(
      random_effects_differ_sentence(models), weights_differ_sentence(models), logistf_untested_sentence(models),
      rlmer_untested_sentence(models)
    )
  }
  attr(out, "apa7_text") <- text
  out
}

# APA style for flextables ----

#' Style `flextable::flextable` object according to APA style
#'
#' `apa_style()` applies the fonts, rules, spacing, and alignment of an APA-style
#' table to a flextable and converts markdown in its cells. [apa_flextable()]
#' calls it, so it is needed only for a flextable made some other way.
#'
#' @details
#' With a few minor details omitted, `apa_style()` does roughly this:
#'
#' 1. Separates the headers into column spanners and deckered heads at
#'    underscores, if `separate_headers = TRUE` and the header has one row.
#' 2. Sets the font, font size, and text color of every cell.
#' 3. Draws the three horizontal rules of an APA table: above the header, below
#'    the header, and below the body.
#' 4. Top-aligns the body cells, centers the header text, and aligns the
#'    header cells vertically with `header_align_vertical`.
#' 5. Adds space above and below each cell's text, (`line_spacing` - 1) times
#'    2/3 of the font size, so that rows have the spacing of `line_spacing`
#'    while text that wraps within a cell stays single-spaced. In Typst output,
#'    the space is a little larger, because Typst measures lines differently
#'    than Word does. The left and right padding is `horizontal_padding`.
#' 6. Styles apa7's helper columns. Break columns (from [add_break_columns()])
#'    are left empty. Star columns (from [add_star_column()] and
#'    [separate_star_column()]) and list columns (from [add_list_column()]) have
#'    no header and no padding on the side next to the column they belong to,
#'    so that the two read as one column.
#' 7. Sets the table's layout, alignment on the page, and width (`layout`,
#'    `table_align`, and `table_width`). In Word, the table is kept on the same
#'    page as the text that follows it.
#' 8. Converts markdown in the header and the body with
#'    [ftExtra::colformat_md()], except in the columns named in
#'    `no_markdown_columns_header` and `no_markdown_columns` and in cells that
#'    are already formatted.
#' 9. If the first column is named `Variable` or `Predictor`, left-aligns it.
#'
#' @param x a [flextable::flextable()]
#' @param font_family font family (e.g., `"Times New Roman"` or `"Arial"`). If
#'   `NULL` (default), the font set with `apa7_defaults(font_family = )`
#'   (Times New Roman unless changed).
#' @param font_size font size, in points. If `NULL` (default), the size set
#'   with `apa7_defaults(font_size = )` (12 unless changed).
#' @param text_color color of the text: an R color name (e.g., `"black"`, the
#'   default) or a hex code (e.g., `"#333333"`)
#' @param border_color color of the rules, in the same forms as `text_color`
#' @param border_width width of the rules, in points (default: 0.5)
#' @param line_spacing spacing between lines of the header and body (e.g., 2
#'   for double spacing or 1 for single spacing). If `NULL` (default), the
#'   spacing set with `apa7_defaults(line_spacing = )` (2 unless changed). Table
#'   notes are single-spaced.
#' @param horizontal_padding space to the left and right of each cell's
#'   contents, in points (default: 3)
#' @param markdown if `TRUE` (default), text in the header and body is
#'   converted from markdown (e.g., `*p*` becomes an italic *p*)
#' @param markdown_header,markdown_body whether the header or the body is
#'   converted from markdown (both default to `markdown`)
#' @param table_align alignment of the table on the page: `"left"` (default),
#'   `"center"`, or `"right"`
#' @param header_align_vertical vertical alignment of header text when header
#'   cells differ in height: `"top"` (default), `"middle"`, or `"bottom"`
#' @param layout `"autofit"` (default) lets the column widths adjust to the
#'   contents in Word; `"fixed"` keeps the widths as set (see
#'   [flextable::set_table_properties()])
#' @param table_width width of the table, in the same forms in every apa7
#'   function: a proportion from 0 to 1 of the default width (the full width
#'   of a portrait page unless changed with `apa7_defaults(table_width = )`),
#'   `"page"` (or `"portrait"`) for the full width of a portrait page,
#'   `"landscape"` for a landscape page, `"column"` for one column of a
#'   two-column page, or a named number: a proportion of one of these widths
#'   (e.g., `c(landscape = .8)`) or a width in `inches`, `cm`, or `mm` (e.g.,
#'   `c(inches = 5)`). With 0, the columns are only as wide as their contents
#'   need. If `NULL` (default), the width set by the code chunk's
#'   `apa7-width` option in Quarto (e.g., `#| apa7-width: landscape`, or
#'   `#| apa7-width: {landscape: .8}` for a named number) or `apa7.width`
#'   option in R Markdown, or `"page"` for a chunk with apaquarto's
#'   `apa-twocolumn: true`; otherwise, the `table_width` set with
#'   [apa7_defaults()] (1 unless changed). The widths of the pages and the column are set with
#'   the `page_width`, `landscape_width`, and `column_width` arguments of
#'   [apa7_defaults()]. A number greater than 1 is read as inches, with a
#'   warning to write it as `c(inches = )`.
#' @param no_markdown_columns body columns whose text is shown as it is, not
#'   converted from markdown (unquoted or quoted names, or tidyselect helpers)
#' @param no_markdown_columns_header column headers that are not converted
#'   from markdown. By default, the same columns as `no_markdown_columns`.
#' @param separate_headers if `TRUE` (default) and the table has one header
#'   row, column names with an underscore are split into a column spanner and
#'   a header (e.g., `Model 1_B` becomes "B" under a "Model 1" spanner)
#' @name apa_style
#' @references
#' American Psychological Association. (2020). *Publication manual of the
#' American Psychological Association* (7th ed.). \doi{10.1037/0000165-000}
#' @return flextable::flextable
#' @export
#'
#' @examples
#' d <- data.frame(x = 1:3, y = 4:6)
#' flextable::flextable(d) |>
#'   apa_style()
apa_style <- function(
  x,
  font_family = NULL,
  font_size = NULL,
  text_color = "black",
  border_color = "black",
  border_width = 0.5,
  line_spacing = NULL,
  horizontal_padding = 3,
  table_align = "left",
  header_align_vertical = c("top", "middle", "bottom"),
  layout = "autofit",
  table_width = NULL,
  markdown = TRUE,
  markdown_header = markdown,
  markdown_body = markdown,
  no_markdown_columns = NULL,
  no_markdown_columns_header = no_markdown_columns,
  separate_headers = TRUE
) {
  table_width <- resolve_table_width(table_width)
  if (is.null(line_spacing)) {
    line_spacing <- the$line_spacing
  }
  if (is.null(font_size)) {
    font_size <- the$font_size
  }
  header_align_vertical <- match.arg(header_align_vertical)

  if (is.null(font_family)) {
    font_family <- the$font_family
  }

  myborder <- list(
    color = border_color,
    width = border_width,
    style = "solid"
  )

  pd <- (line_spacing - 1) * font_size * 2 / 3

  # Typst sizes a line from cap height to baseline (about 0.66em) instead of
  # ascender to descender (about 1.15em in Word), so add the difference.
  if (isTRUE(knitr::pandoc_to("typst"))) {
    pd <- pd + font_size * 0.245
  }

  break_keys <- x$col_keys[grepl("^apa7breakcolumn", x$col_keys)]
  break_labels <- rep(" ", length(break_keys))
  names(break_labels) <- break_keys

  star_keys <- x$col_keys[grepl("apa7starcolumn$", x$col_keys)]
  star_match <- x$col_keys %in% star_keys
  r_match <- c(star_match[-1], star_match[1])
  r_keys <- x$col_keys[r_match]

  listcolumn_keys <- x$col_keys[grepl("apa7listcolumn$", x$col_keys)]
  listcolumn_match <- x$col_keys %in% listcolumn_keys
  l_match <- rev(c(rev(listcolumn_match)[-1], rev(listcolumn_match)[1]))
  l_keys <- x$col_keys[l_match]
  listcolumn_labels <- l_keys |> `names<-`(listcolumn_keys)

  if (flextable::nrow_part(x, "header") == 1 && separate_headers) {
    x <- flextable::separate_header(x, split = "[_]")
  }

  x <- x |>
    flextable::font(part = "all", fontname = font_family) |>
    flextable::color(color = text_color, part = "all") |>
    flextable::border(
      border.top = myborder,
      border.bottom = myborder,
      part = "header"
    ) |>
    flextable::hline_bottom(part = "body", border = myborder) |>
    flextable::hline_bottom(part = "header", border = myborder) |>
    flextable::fontsize(part = "all", size = font_size) |>
    flextable::valign(part = "all", valign = "top") |>
    flextable::align(part = "header", align = "center") |>
    flextable::line_spacing(space = 1, part = "all") |>
    flextable::padding(
      padding.top = pd,
      padding.bottom = pd,
      padding.left = horizontal_padding,
      padding.right = horizontal_padding,
      part = "all"
    ) |>
    flextable::padding(
      padding.top = 2,
      padding.bottom = 0,
      padding.left = horizontal_padding,
      padding.right = horizontal_padding,
      part = "footer"
    ) |>
    flextable::padding(j = star_keys, padding.left = 0, part = "body") |>
    flextable::padding(j = r_keys, padding.right = 0, part = "body") |>
    flextable::padding(j = r_keys, padding.right = 0, part = "header") |>
    flextable::padding(j = listcolumn_keys, padding.right = 0, part = "body") |>
    flextable::padding(
      j = listcolumn_keys,
      padding.right = 0,
      part = "header"
    ) |>
    flextable::padding(j = l_keys, padding.left = 0, part = "body") |>
    flextable::padding(j = l_keys, padding.left = 0, part = "header") |>
    flextable::align(j = star_keys, align = "left") |>
    flextable::align(j = listcolumn_keys, align = "right") |>
    flextable::align(
      j = r_keys,
      align = "right",
      part = "body"
    ) |>
    flextable::align(
      j = r_keys,
      align = "right",
      part = "header"
    ) |>
    flextable::align(
      j = l_keys,
      align = "left",
      part = "header"
    ) |>
    flextable::align(
      j = l_keys,
      align = "left",
      part = "body"
    )

  if (length(break_labels) > 0) {
    x <- flextable::void(x, j = break_keys, part = "body") |>
      flextable::labelizor(
        part = "header",
        labels = break_labels
      )
  }

  if (length(listcolumn_keys) > 0) {
    x <- flextable::void(
      x,
      j = listcolumn_keys,
      part = "header"
    )
  }

  if (length(star_keys) > 0) {
    x <- flextable::void(
      x,
      j = star_keys,
      part = "header"
    )
  }

  x <- flextable::set_table_properties(
    x,
    layout = layout,
    align = table_align,
    width = table_width$proportion,
    opts_word = list(keep_with_next = TRUE)
  )

  if (markdown_header) {
    # Make sure content is not already formatted
    dt <- x$header$content$data
    hh <- character(0)
    md_keys <- x$col_keys[
      !(x$col_keys %in%
        unique(c(listcolumn_keys, break_keys, no_markdown_columns_header)))
    ]
    for (ch in md_keys) {
      if (!(inherits(dt$header$content$data[[1, ch]], "chunk"))) {
        hh <- c(hh, ch)
      }
    }
    if (length(hh) > 0) {
      x <- ftExtra::colformat_md(
        x,
        j = dplyr::all_of(!!hh),
        part = "header"
      )
    }
  }
  if (markdown_body) {
    dt <- x$body$content$data
    hh <- character(0)
    md_keys <- x$col_keys[
      !(x$col_keys %in%
        unique(c(listcolumn_keys, break_keys, no_markdown_columns)))
    ]
    for (ch in md_keys) {
      if (!(inherits(dt$body$content$data[[1, ch]], "chunk"))) {
        hh <- c(hh, ch)
      }
    }
    if (length(hh) > 0) {
      x <- ftExtra::colformat_md(
        x,
        j = dplyr::all_of(!!hh),
        part = "body"
      )
    }
  }
  x <- flextable::valign(x, valign = header_align_vertical, part = "header")
  if (x$col_keys[1] == "Variable" || x$col_keys[1] == "Predictor") {
    x <- flextable::align(x, j = 1, align = "left", part = "body")
  }
  # Printed by knit_print.apaflextable()
  class(x) <- unique(c("apaflextable", class(x)))
  x
}

# Column widths ----

#' Fit column widths to the contents and the table width
#'
#' `pretty_widths()` sets each column's width to fit its contents and then
#' scales the widths so that the table has the width given by `table_width`.
#'
#' @details
#' The widths are first measured with [flextable::dim_pretty()], and no column
#' is narrower than `min_width`. If the table width is 0, these widths are kept.
#' Otherwise, they are scaled up or down in proportion so that they add up to
#' the table width, with two exceptions:
#'
#' * Break columns (from [add_break_columns()]) are kept at `min_width`.
#' * List columns (from [add_list_column()]) keep their measured width, and the
#'   column to the right of each one (the text of the list) gets the extra width
#'   instead.
#'
#' The table's layout is then set to `"fixed"`, so that Word keeps the widths.
#'
#' If `table_width` is `NULL` (default), the width is taken from the code
#' chunk's options or from [apa7_defaults()] (see the `table_width` argument).
#' With the defaults, the table is as wide as the text on a portrait page.
#'
#' @param x flextable
#' @inheritParams apa_flextable
#' @param min_width minimum width of columns
#' @param unit unit of the column widths: `in`, `cm`, or `mm`. A
#'   `table_width` greater than 1 (without a name) is read in this unit.
#' @return flextable::flextable
#' @export
#' @examples
#' ft <- flextable::flextable(head(mtcars[, 1:4]))
#' # Widths fitted to the contents
#' pretty_widths(ft)
#' # Widths stretched to a total of 4 inches
#' pretty_widths(ft, table_width = c(inches = 4))
pretty_widths <- function(
  x,
  min_width = 0.05,
  unit = c("in", "cm", "mm"),
  table_width = NULL
) {
  unit <- match.arg(unit, choices = c("in", "cm", "mm"))
  width <- resolve_table_width(table_width, unit = unit)
  # The total width in the requested unit (0 keeps the widths of the contents)
  table_width <- width$inches * c(`in` = 1, cm = 2.54, mm = 25.4)[[unit]]
  pwidth <- flextable::dim_pretty(x, unit = unit)$widths
  pwidth[pwidth < min_width] <- min_width
  if (table_width > 0) {
    # Are there breaks and lists?
    break_keys <- grepl("^apa7breakcolumn", x$col_keys)
    listcolumn_keys <- x$col_keys[grepl("apa7listcolumn$", x$col_keys)]
    if (length(listcolumn_keys) > 0) {
      listcolumn_match <- match(listcolumn_keys, x$col_keys)
      l_match <- listcolumn_match + 1
      l_keys <- x$col_keys[l_match]
      listcolumn_width_before <- pwidth[listcolumn_match]
    }

    nbreaks <- sum(break_keys)
    pwidth[!break_keys] <- pwidth[!break_keys] /
      sum(pwidth[!break_keys]) *
      (table_width - nbreaks * min_width)
    pwidth[break_keys] <- min_width

    if (length(listcolumn_keys) > 0) {
      # Give extra width to column right of list columns
      listcolumn_width_after <- pwidth[listcolumn_match]
      pwidth[listcolumn_match] <- listcolumn_width_before
      pwidth[l_match] <- pwidth[l_match] +
        listcolumn_width_after -
        listcolumn_width_before
    }
  }
  x_props <- x$properties
  x_props$layout <- "fixed"
  x_props$width <- width$proportion
  rlang::inject(flextable::set_table_properties(x, !!!x_props)) |>
    flextable::width(
      width = pwidth,
      unit = unit
    )
}

# Pivoting with name-first column names ----

#' A wrapper for tidyr::pivot_wider that creates column names as `name_variable` instead of `variable_name`
#'
#' `pivot_wider_name_first()` reshapes data from long to wide like
#' [tidyr::pivot_wider()], but it puts the value of `names_from` first in the
#' new column names (e.g., `Model 1_t` instead of `t_Model 1`). In
#' [apa_flextable()], the `names_from` values then become column spanners.
#'
#' @details
#' The new column names are made of `names_prefix`, the value of
#' `names_from`, `names_sep`, and the name of the `values_from` column, in
#' that order (e.g., `names_prefix = "Model "` gives `Model 1_t`). Only one
#' `names_from` column is allowed.
#'
#' Unlike in [tidyr::pivot_wider()], `names_vary` defaults to `"slowest"`,
#' which keeps the columns of each `names_from` value next to each other
#' (e.g., `Model 1_t`, `Model 1_p`, `Model 2_t`, `Model 2_p`). Two settings
#' keep [apa_flextable()] from making one spanner per `names_from` value:
#' `names_vary = "fastest"`, which interleaves the columns (`Model 1_t`,
#' `Model 2_t`, `Model 1_p`, `Model 2_p`), and a `names_sep` other than an
#' underscore, which [apa_flextable()] does not split into header rows.
#'
#' @inheritParams tidyr::pivot_wider
#' @param names_vary `"slowest"` (default) to keep the columns of each
#'   `names_from` value together, or `"fastest"` to interleave them (see
#'   [tidyr::pivot_wider()])
#' @return data.frame
#' @export
#' @examples
#' d <- data.frame(Model = 1:2, t = c(2.1, 0.8), p = c(.04, .45))
#' pivot_wider_name_first(d, names_from = Model, values_from = c(t, p),
#'                        names_prefix = "Model ")
#' # For comparison:
#' tidyr::pivot_wider(d, names_from = Model, values_from = c(t, p))
pivot_wider_name_first <- function(
  data,
  ...,
  id_cols = NULL,
  id_expand = FALSE,
  names_from = name,
  names_prefix = "",
  names_sep = "_",
  names_sort = FALSE,
  names_vary = "slowest",
  names_expand = FALSE,
  names_repair = "check_unique",
  values_from = value,
  values_fill = NULL,
  values_fn = NULL,
  unused_fn = NULL
) {
  name <- value <- NULL
  nf <- tidyselect::eval_select(data = data, rlang::enquo(names_from)) |>
    names()

  if (length(nf) > 1) {
    cli::cli_abort("Only one {.arg names_from} column is allowed.")
  }
  # Braces in the prefix and separator are literal text, not glue
  glue_literal <- function(s) {
    gsub("}", "}}", gsub("{", "{{", s, fixed = TRUE), fixed = TRUE)
  }

  tidyr::pivot_wider(
    data = data,
    ...,
    id_cols = {{ id_cols }},
    id_expand = id_expand,
    names_from = {{ names_from }},
    names_prefix = names_prefix,
    names_sep = names_sep,
    names_glue = paste0(
      glue_literal(names_prefix),
      "{",
      nf,
      "}",
      glue_literal(names_sep),
      "{.value}"
    ),
    names_sort = names_sort,
    names_vary = names_vary,
    names_expand = names_expand,
    names_repair = names_repair,
    values_from = {{ values_from }},
    values_fill = values_fill,
    values_fn = values_fn,
    unused_fn = unused_fn
  )
}

# Fit-index tables from the performance package ----

#' Evaluate an expression without what it prints
#'
#' performance prints (not as a message) that it cannot compute a statistic
#' (e.g., "Can't calculate log-loss."), which the table does not show.
#' @keywords internal
#' @noRd
quiet_output <- function(expr) {
  utils::capture.output(out <- expr)
  out
}

#' The fit-index table of apa_performance.lm(), which other methods share
#'
#' Called by the methods directly (not through apa_performance()), so that
#' only the method that R dispatched to checks the model's class (TAB-9).
#' @param text store the values that `apa_text()` reads (RET-3)?
#' @keywords internal
#' @noRd
performance_table <- function(
  fit,
  metrics = c("R2", "Sigma"),
  column_formats = NULL,
  text = FALSE
) {
  if (any(metrics == "all")) {
    metrics <- c("AIC", "AICc", "BIC", "R2", "R2_adjusted", "RMSE", "Sigma")
  }

  header <- name <- NULL

  if (is.null(column_formats)) {
    column_formats <- the$column_formats
  }

  names(metrics) <- NULL

  d <- quiet_output(muffle_backtick_warning(performance::model_performance(fit, metrics = "all"))) |>
    tibble::as_tibble() |>
    correct_criteria(list(fit))
  # Multinomial models report McFadden's R2 as R2
  if (inherits(fit, "multinom") && "R2" %in% colnames(d)) {
    d <- dplyr::rename(d, R2_McFadden = "R2")
  }

  out <- format_performance(d, metrics, column_formats)
  if (text) {
    attr(out, "apa7_text") <- fit_text(fit, d, column_formats)
  }
  out
}

# Inserting values and repeating letters ----

#' Insert values into a vector
#'
#' Like `R.utils::insert()`: each value is inserted before the element at the
#' matching position of the original vector (`length(x) + 1` appends).
#' @param x vector
#' @param ats positions in `x`, one per value
#' @param values values to insert
#' @keywords internal
#' @noRd
insert_at <- function(x, ats, values) {
  c(x, values)[order(c(seq_along(x), ats - 0.5))]
}

#' @noRd
#' @keywords internal
rep_letters <- function(i, type = c("a", "A")) {
  # https://stackoverflow.com/a/25881167/4513316
  if (any(i < 1)) {
    return(character(0))
  }
  type <- match.arg(type)
  if (type == "a") {
    letts <- letters
  } else {
    letts <- LETTERS
  }
  base10toA <- function(n, A) {
    stopifnot(n >= 0L)
    N <- length(A)
    j <- n %/% N
    if (j == 0L) A[n + 1L] else paste0(Recall(j - 1L, A), A[n %% N + 1L])
  }
  vapply(i - 1L, base10toA, character(1L), letts)
}

# Correlation table layout and notes ----

#' Flextable for the deprecated arguments of apa_cor()
#' @param given names of the deprecated arguments that were given
#' @param styling named list of the styling arguments that were given
#' @keywords internal
#' @noRd
cor_deprecated_flextable <- function(d, given, output, note, styling, call = rlang::caller_env()) {
  output <- rlang::arg_match0(output, c("flextable", "tibble"), arg_nm = "output", error_call = call)
  cli::cli_warn(
    c(
      "{.fn apa_cor} now returns a table that is displayed automatically, and its note comes from {.fn apa_note}. These arguments are deprecated: {.arg {given}}.",
      i = "Pass the table to {.fn apa_flextable} to style it, with {.code note = TRUE} for the note."
    ),
    call = call,
    .frequency = "regularly",
    .frequency_id = "apa7_cor_deprecated"
  )
  if (output == "tibble") {
    return(d)
  }
  if (is.null(note) || (length(note) == 1 && is.na(note))) {
    note <- TRUE
  }
  do.call(apa_flextable, c(list(d, note = note), styling))
}

#' Lay out an apa_cor() table
#'
#' The numbers of the variables are in a column of their own, under a
#' "Variable" header that spans them and the names. The correlation columns
#' (and their star columns) have equal widths, and the summary columns are
#' centered.
#' @param ft flextable made by apa_flextable()
#' @param layout the `apa7_cor_layout` attribute set by apa_cor()
#' @param table_width resolved table width (see resolve_table_width())
#' @keywords internal
#' @noRd
cor_layout <- function(ft, layout, table_width, font_size) {
  value <- name <- group <- width <- NULL
  keys <- ft$col_keys
  # A table changed after apa_cor() (e.g., with the numbers and names united
  # in one column) keeps the layout of apa_flextable()
  if (!all(c("apa7listcolumn", "Variable") %in% keys)) {
    return(ft)
  }
  star_keys <- keys[endsWith(keys, "apa7starcolumn")]
  r_keys <- keys[!is.na(suppressWarnings(as.integer(keys)))]
  # Summary columns (e.g., M and SD) hold plain numbers padded with figure
  # spaces to equal width, so centering them keeps the decimals aligned.
  # apa_flextable() instead left-aligns padded columns with a left padding
  # computed from the column width, which is off once the widths change
  # below, and in HTML, where browsers size columns to their contents.
  # Correlation columns without star columns are padded the same way.
  summary_keys <- setdiff(
    keys,
    c("apa7listcolumn", "Variable", if (isTRUE(layout$starred)) r_keys, star_keys)
  )
  if (length(summary_keys) > 0) {
    ft <- ft |>
      flextable::align(j = summary_keys, align = "center", part = "body") |>
      flextable::padding(
        j = summary_keys,
        padding.left = 3,
        padding.right = 3,
        part = "body"
      )
  }

  ft <- ft |>
    flextable::padding(j = "apa7listcolumn", padding.right = 0, padding.left = 0) |>
    flextable::padding(j = "Variable", padding.left = 0) |>
    flextable::align(align = "left", j = "Variable", part = "body") |>
    flextable::align(align = "right", j = "apa7listcolumn") |>
    flextable::set_header_labels(apa7listcolumn = "Variable") |>
    flextable::merge_h_range(j1 = "apa7listcolumn", j2 = "Variable", part = "header") |>
    flextable::autofit(add_w = 0, add_h = 0) |>
    pretty_widths(table_width = table_width)

  w <- ft$body$colwidths |>
    tibble::enframe() |>
    dplyr::mutate(
      group = dplyr::case_when(
        name %in% r_keys ~ "r",
        name %in% star_keys ~ "apa7starcolumn",
        TRUE ~ name
      )
    ) |>
    dplyr::mutate(width = max(value, na.rm = TRUE), .by = group) |>
    dplyr::pull(width)

  # With table_width = 0, the widths that fit the contents are kept
  if (table_width$inches > 0) {
    # The number column is as wide as its labels need, and the other
    # columns share the rest of the width in proportion to their widths,
    # so the total is the requested width
    number_width <- (.444 * font_size * layout$number_chars + 4) / 72
    rest <- max(table_width$inches - number_width, 0)
    w[-1] <- rest * w[-1] / sum(w[-1])
    w[1] <- number_width
  }
  ft <- flextable::width(ft, width = w)
  # Proportion of the container's width (autofit() and pretty_widths()
  # reset it)
  ft$properties$width <- table_width$proportion
  ft
}

#' @keywords internal
#' @noRd
cor_note_sentences <- function(record) {
  sentences <- record$sentences
  if (isTRUE(record$show_significance)) {
    sentences <- c(
      sentences,
      mark_note_kind("probability", if (isTRUE(record$bolded)) {
        paste0(
          "Correlations significant at *p* \u2264 ",
          record$cutoff,
          " are **bolded**."
        )
      } else {
        paste0(record$star_note, ".")
      })
    )
  }
  sentences
}

# Aligning padded columns ----

#' Align padded columns on one side
#'
#' Columns padded by [align_chr()] line up only if every cell's text starts at
#' the same position. In a centered cell, that requires the text on both sides
#' of the alignment character to have equal widths, which is hard to achieve
#' with superscripts and other glyphs of irregular width. Instead, body cells
#' of padded columns are left-aligned, so only the left side's padding matters.
#' A uniform left padding centers the widest cell under the header. An
#' inaccurate width estimate shifts all rows equally, so it does not misalign
#' them. A nearly equal right padding keeps the block centered where columns
#' are sized to their contents (HTML).
#' @param ft flextable
#' @param d data used to make `ft`
#' @keywords internal
#' @noRd
align_padded_columns <- function(
  ft,
  d,
  font_family,
  font_size,
  horizontal_padding
) {
  # Spaces that align_chr and num_pad use for padding
  pad_re <- "[\u2002-\u200a]|&numsp;"

  keys <- intersect(ft$col_keys[-1], colnames(d))

  # Leave value columns paired with star or list columns as apa_style sets them
  star_keys <- ft$col_keys[grepl("apa7starcolumn$", ft$col_keys)]
  list_keys <- ft$col_keys[grepl("apa7listcolumn$", ft$col_keys)]
  paired <- c(
    ft$col_keys[match(star_keys, ft$col_keys) - 1],
    ft$col_keys[match(list_keys, ft$col_keys) + 1]
  )
  keys <- keys[!grepl("apa7(starcolumn|listcolumn)$|^apa7breakcolumn", keys)]
  keys <- setdiff(keys, paired)

  # Skip row-title rows, which span the table
  rows <- seq_len(nrow(d))
  if ("row_title" %in% colnames(d)) {
    rows <- which(is.na(d$row_title))
  }
  if (length(rows) == 0) {
    return(ft)
  }

  for (k in keys) {
    v <- as.character(d[[k]])[rows]
    if (!any(grepl(pad_re, v))) {
      next
    }
    block_width <- max(md_text_width(v, font_family)) * font_size
    col_width <- ft$body$colwidths[[match(k, ft$col_keys)]] * 72
    padding_left <- max(horizontal_padding, (col_width - block_width) / 2)
    # Browsers size HTML table columns to their cells, so a right padding is
    # needed to balance the left one. It is smaller by the horizontal padding,
    # so that an underestimated text width does not make cells wrap where
    # the column width is fixed (e.g., Word).
    padding_right <- max(horizontal_padding, padding_left - horizontal_padding)
    ft <- ft |>
      flextable::align(i = rows, j = k, align = "left", part = "body") |>
      flextable::padding(
        i = rows,
        j = k,
        padding.left = padding_left,
        padding.right = padding_right,
        part = "body"
      )
  }
  ft
}

# Parameters of ordinal cumulative link models ----

#' Parameters of ordinal cumulative link models
#' @param link link function ("logit", "probit", ...)
#' @keywords internal
#' @noRd
apa_parameters_ordinal <- function(
  fit,
  link,
  predictor_parameters,
  starred,
  bolded,
  column_formats,
  t_with_df,
  exponentiate,
  thresholds,
  ...,
  d_b = NULL,
  note = NULL
) {

  if (is.null(column_formats)) {
    column_formats <- the$column_formats
  }
  names(predictor_parameters) <- NULL

  if (is.null(exponentiate)) {
    exponentiate <- link == "logit"
  }

  # (Models whose coefficients parameters does not give are passed as `d_b`)
  d_b <- d_b %||% (parameters::model_parameters(fit, ...) |>
    tibble::as_tibble() |>
    dplyr::mutate(Parameter = format_model_terms(fit)))

  # Thresholds are "alpha" (polr) or "intercept" (clm)
  # (parameters gives no component when there are no predictors)
  is_threshold <- if ("Component" %in% colnames(d_b)) {
    d_b$Component %in% c("alpha", "intercept")
  } else {
    rep(TRUE, nrow(d_b))
  }

  # Wald tests of ordinal models are asymptotically normal
  if ("t" %in% colnames(d_b)) {
    d_b <- dplyr::rename(d_b, z = "t")
    # Wald z intervals, consistent with the z test
    if (all(c("CI", "CI_low", "CI_high", "SE") %in% colnames(d_b))) {
      crit <- stats::qnorm((1 + d_b$CI) / 2)
      d_b$CI_low <- d_b$Coefficient - crit * d_b$SE
      d_b$CI_high <- d_b$Coefficient + crit * d_b$SE
    }
  }
  d_b$p <- 2 * stats::pnorm(-abs(d_b$z))
  d_b$df_error <- NULL

  if (exponentiate) {
    d_b <- add_exp_columns(d_b, predictor_parameters)
    exp_columns <- intersect(
      c("Exp_Coefficient", "Exp_CI_low", "Exp_CI_high"),
      colnames(d_b)
    )
    d_b[is_threshold, exp_columns] <- NA
    if (link == "logit") {
      column_formats <- label_exp_columns(
        column_formats,
        c(header = "*OR*", latex = "$OR$", abbreviation = "cumulative odds ratio")
      )
    }
  }

  # Testing whether a threshold equals 0 is not meaningful
  d_b$z[is_threshold] <- NA
  d_b$p[is_threshold] <- NA

  # Predictors first, then thresholds
  d_b <- d_b[order(is_threshold), ]
  if (!thresholds) {
    d_b <- d_b[!sort(is_threshold), ]
  }

  format_apa_parameters(
    d_b,
    predictor_parameters = predictor_parameters,
    starred = starred,
    bolded = bolded,
    column_formats = column_formats,
    t_with_df = t_with_df,
    note = c(
      note %||% list(
        n = model_n_sentence(fit),
        vcov = describe_vcov(list(...)[["vcov"]], list(...)[["vcov_args"]])
      ),
      list(thresholds = if (thresholds && any(is_threshold)) link)
    ),
    text = list(kind = "coefficients")
  )
}

# Marking formatted labels ----

#' Mark the first (label) column as already formatted
#'
#' Row labels such as "Subject: *SD* (Constant)" or headings such as
#' "Zero-inflation model" are formatted when the table is made. Formatting them
#' again in apa_flextable() would drop their punctuation and indentation.
#' @keywords internal
#' @noRd
labels_formatted <- function(d) {
  attr(d, "no_format_columns") <- union(
    attr(d, "no_format_columns", exact = TRUE),
    colnames(d)[1]
  )
  d
}

# Residual structures of nlme models ----

#' Rows and note sentences for the residual structures of an lme model
#'
#' @returns list with `rows` (a tibble of Parameter and formatted Coefficient)
#'   and `note` (character vector of sentences)
#' @keywords internal
#' @noRd
lme_residual_structures <- function(fit, formatter, accuracy, scale = "sd") {
  on_variance <- identical(scale, "variance")
  rows <- tibble::tibble(Parameter = character(0), Coefficient = character(0))
  note <- character(0)
  groups_text <- function(struct) {
    g <- nlme::getGroupsFormula(struct)
    if (is.null(g)) NULL else formatter(all.vars(g))
  }
  covariate_text <- function(struct) {
    v <- all.vars(nlme::getCovariateFormula(struct))
    if (length(v) == 0) "the fitted values" else paste(formatter(v), collapse = " and ")
  }

  # Correlation structure
  cs <- fit$modelStruct$corStruct
  if (!is.null(cs)) {
    cls <- class(cs)[1]
    values <- stats::coef(cs, unconstrained = FALSE)
    labels <- switch(
      cls,
      corAR1 = ,
      corCAR1 = "Residual autocorrelation (*\u03C6*)",
      corCompSymm = "Residual correlation (*\u03C1*)",
      paste0("Residual correlation: ", names(values))
    )
    rows <- dplyr::bind_rows(
      rows,
      tibble::tibble(
        Parameter = labels,
        Coefficient = signs::signs(values, accuracy = accuracy, trim_leading_zeros = TRUE)
      )
    )
    structure_name <- switch(
      cls,
      corAR1 = "a first-order autoregressive (AR(1))",
      corCAR1 = "a continuous-time first-order autoregressive (CAR(1))",
      corARMA = "an autoregressive moving-average (ARMA)",
      corCompSymm = "a compound-symmetric",
      corSymm = "an unstructured",
      corExp = "an exponential spatial",
      corGaus = "a Gaussian spatial",
      corLin = "a linear spatial",
      corRatio = "a rational quadratic spatial",
      corSpher = "a spherical spatial",
      paste0("a ", cls)
    )
    groups <- groups_text(cs)
    note <- c(
      note,
      paste0(
        "Residuals",
        if (length(groups) > 0) paste0(" within ", paste(groups, collapse = " and ")),
        " have ",
        structure_name,
        " correlation structure."
      )
    )
  }

  # Variance function
  vs <- fit$modelStruct$varStruct
  if (!is.null(vs)) {
    cls <- class(vs)[1]
    values <- stats::coef(vs, unconstrained = FALSE)
    if (cls == "varIdent") {
      all_values <- stats::coef(vs, unconstrained = FALSE, allCoef = TRUE)
      reference <- names(all_values)[!(names(all_values) %in% names(values))][1]
      rows <- dplyr::bind_rows(
        rows,
        tibble::tibble(
          Parameter = paste0(
            if (on_variance) "Residual variance ratio: " else "Residual *SD* ratio: ",
            names(values)
          ),
          Coefficient = signs::signs(if (on_variance) values^2 else values, accuracy = accuracy)
        )
      )
      groups <- groups_text(vs)
      what <- if (on_variance) "variance" else "*SD*"
      note <- c(
        note,
        paste0(
          "Each level of ",
          paste(groups, collapse = " and "),
          " has its own residual ", what, ". The residual ", what, " is that of ",
          reference,
          ", and the others are shown as ratios to it."
        )
      )
    } else if (length(values) > 0) {
      # On the variance scale, the power and exponent of the SD double
      labels <- switch(
        cls,
        varPower = if (on_variance) "Residual variance power (2*\u03B4*)" else "Residual *SD* power (*\u03B4*)",
        varExp = if (on_variance) "Residual variance exponent (2*\u03B4*)" else "Residual *SD* exponent (*\u03B4*)",
        paste0("Residual variance: ", names(values))
      )
      shown <- if (on_variance && cls %in% c("varPower", "varExp")) 2 * values else values
      rows <- dplyr::bind_rows(
        rows,
        tibble::tibble(
          Parameter = labels,
          Coefficient = signs::signs(shown, accuracy = accuracy)
        )
      )
    }
    note <- c(
      note,
      switch(
        cls,
        varIdent = NULL,
        varPower = paste0("Residual *SD*s are proportional to a power (*\u03B4*) of ", covariate_text(vs), "."),
        varExp = paste0("Residual *SD*s are an exponential function of ", covariate_text(vs), "."),
        varConstPower = paste0("Residual *SD*s are a constant plus a power of ", covariate_text(vs), "."),
        varFixed = paste0("Residual variances are proportional to ", covariate_text(vs), "."),
        paste0("Residual variances follow a ", cls, " variance function.")
      )
    )
  }
  list(rows = rows, note = note)
}

# Fixed and random effect rows ----

#' Fixed effects, then random effects, each under a heading row
#'
#' @param fixed rows of fixed effects
#' @param random rows of random effects (or NULL)
#' @param headings add "Fixed effects" and "Random effects" heading rows, with
#'   the effects indented below them
#' @param random_heading heading of the random effects (e.g., "Random effects
#'   (*SD*)")
#' @param always if `TRUE`, the fixed effects get their heading even when
#'   there are no random effects (for model parts without random effects in a
#'   table whose other parts have them)
#' @keywords internal
#' @noRd
mixed_effect_sections <- function(
  fixed,
  random = NULL,
  headings = TRUE,
  always = FALSE,
  random_heading = "Random effects"
) {
  has_random <- !is.null(random) && nrow(random) > 0
  if (!headings || (!has_random && !always)) {
    return(dplyr::bind_rows(fixed, random))
  }
  indent <- function(d) {
    d$Parameter <- paste0("\u2003", d$Parameter)
    d
  }
  pieces <- list(
    tibble::tibble(Parameter = "Fixed effects"),
    indent(fixed)
  )
  if (has_random) {
    pieces <- c(pieces, list(
      tibble::tibble(Parameter = random_heading),
      indent(random)
    ))
  }
  dplyr::bind_rows(pieces)
}

#' Rows for the random effects of a mixed model
#'
#' Converts `parameters` random-effect estimates (e.g., "SD (Days)" and
#' "Cor (Intercept~Days)" for group Subject, and "SD (Observations)" for the
#' residual) into labeled rows on the standard deviation or variance scale.
#' @param d_r random-effect parameters from parameters::model_parameters()
#' @param formatter formats term names (e.g., "(Intercept)" to "Constant")
#' @param accuracy accuracy of the coefficients
#' @param scale `"sd"` (standard deviations and correlations) or `"variance"`
#'   (variances and covariances)
#' @param symbols_in_labels if `TRUE` (no headings), each row is labeled with
#'   its cluster and statistic (e.g., "Subject: *SD* (Days)"). If `FALSE`,
#'   each cluster gets a subheading row with its terms indented below it
#'   (e.g., "Subject", then "Days"), and the heading above names the SD (or
#'   variance). Correlations (or covariances) always name their statistic
#'   (e.g., "*r* (Constant, Days)").
#' @returns tibble with `Parameter` and `Coefficient` (formatted), with
#'   `CI_low` and `CI_high` on the same scale when `d_r` has them (e.g.,
#'   credible intervals of Bayesian models; covariances only from draws), and a
#'   `kinds` attribute: the kinds of statistics in the rows (`"spread"` for
#'   SDs or variances, `"association"` for correlations or covariances)
#' @keywords internal
#' @noRd
random_effect_rows <- function(d_r, formatter, accuracy, scale = "sd", symbols_in_labels = FALSE) {
  terms <- stringr::str_match(d_r$Parameter, "^(SD|Cor) \\((.*)\\)$")
  type <- terms[, 2]
  inner <- terms[, 3]
  group <- d_r$Group
  value <- d_r$Coefficient
  is_cor <- !is.na(type) & type == "Cor"
  is_residual <- group == "Residual"
  symbols <- random_effect_symbols(scale)

  # parameters drops the parentheses around Intercept in these labels
  term_label <- function(x) {
    x[x == "Intercept"] <- "(Intercept)"
    formatter(x)
  }

  # Values on the requested scale: variances are squared SDs, and
  # covariances are correlations times the two SDs in the same cluster
  out_value <- value
  if (scale == "variance") {
    for (i in seq_len(nrow(d_r))) {
      if (is.na(type[i])) next # nocov
      if (is_cor[i]) {
        parts <- strsplit(inner[i], "~", fixed = TRUE)[[1]]
        sd_of <- function(term) {
          k <- which(!is_cor & group == group[i] & inner == term)
          if (length(k) == 0) NA_real_ else value[k[1]]
        }
        # (Bayesian models have the covariance's own median)
        out_value[i] <- if (is.null(d_r[["Covariance"]])) {
          value[i] * sd_of(parts[1]) * sd_of(parts[2])
        } else {
          d_r[["Covariance"]][i]
        }
      } else {
        out_value[i] <- value[i]^2
      }
    }
  }

  # Interval limits on the same scale. Squaring keeps the limits of an SD's
  # interval (SDs are positive), but a covariance's limits cannot be found
  # from those of the correlation and SDs, only from posterior draws.
  has_ci <- all(c("CI_low", "CI_high") %in% colnames(d_r))
  if (has_ci) {
    ci_low <- d_r$CI_low
    ci_high <- d_r$CI_high
    if (scale == "variance") {
      ci_low <- ifelse(is_cor, d_r[["Covariance_low"]] %||% NA_real_, ci_low^2)
      ci_high <- ifelse(is_cor, d_r[["Covariance_high"]] %||% NA_real_, ci_high^2)
    }
  }

  # Labels without the cluster: "Days", "*r* (Constant, Days)", "Residual"
  term_text <- purrr::map_chr(seq_len(nrow(d_r)), \(i) {
    if (is.na(type[i])) {
      return(d_r$Parameter[i]) # nocov
    }
    if (is_residual[i]) {
      return(if (symbols_in_labels) paste0("Residual ", symbols[["spread"]]) else "Residual")
    }
    parts <- term_label(strsplit(inner[i], "~", fixed = TRUE)[[1]])
    if (is_cor[i]) {
      paste0(symbols[["association"]], " (", paste(parts, collapse = ", "), ")")
    } else if (symbols_in_labels) {
      paste0(symbols[["spread"]], " (", parts, ")")
    } else {
      parts
    }
  })

  # Correlations have no leading zero; the others are formatted like
  # coefficients
  coef_chr <- character(nrow(d_r))
  bounded <- is_cor & scale == "sd"
  coef_chr[bounded] <- signs::signs(out_value[bounded], accuracy = accuracy, trim_leading_zeros = TRUE)
  coef_chr[!bounded] <- signs::signs(out_value[!bounded], accuracy = accuracy)

  cluster <- purrr::map_chr(group, \(g) cluster_label(g, formatter))
  if (symbols_in_labels) {
    labels <- ifelse(is_residual, term_text, paste0(cluster, ": ", term_text))
    rows <- tibble::tibble(Parameter = labels, Coefficient = coef_chr)
    if (has_ci) {
      rows$CI_low <- ci_low
      rows$CI_high <- ci_high
    }
  } else {
    # A subheading for each cluster, in order of appearance, with its terms
    # indented below it. The residual (and any residual structure added
    # later) is at the level of the clusters.
    clusters <- unique(group[!is_residual])
    pieces <- purrr::map(clusters, \(g) {
      k <- which(group == g & !is_residual)
      piece <- tibble::tibble(
        Parameter = c(cluster[k[1]], paste0("\u2003", term_text[k])),
        Coefficient = c(NA_character_, coef_chr[k])
      )
      if (has_ci) {
        piece$CI_low <- c(NA_real_, ci_low[k])
        piece$CI_high <- c(NA_real_, ci_high[k])
      }
      piece
    })
    residual_rows <- tibble::tibble(
      Parameter = term_text[is_residual],
      Coefficient = coef_chr[is_residual]
    )
    if (has_ci) {
      residual_rows$CI_low <- ci_low[is_residual]
      residual_rows$CI_high <- ci_high[is_residual]
    }
    rows <- dplyr::bind_rows(c(pieces, list(residual_rows)))
  }
  attr(rows, "kinds") <- c(if (any(!is_cor)) "spread", if (any(is_cor)) "association")
  names_in_model <- purrr::map_chr(strsplit(inner, "~", fixed = TRUE), \(x) {
    paste(ifelse(x == "Intercept", "(Intercept)", x), collapse = "~")
  })
  attr(rows, "text") <- random_effects_text(
    coef_chr,
    is_cor = is_cor,
    symbols = symbols,
    cluster = ifelse(is_residual, NA, cluster),
    group = group,
    term = term_text,
    name = ifelse(is_residual, "Residual", names_in_model)
  )
  rows
}

#' Name of a cluster (grouping factor), with nesting spelled out
#'
#' lme4 names nested clusters "inner:outer" (e.g., "Classroom:School" for
#' `(1 | School/Classroom)`), which becomes "Classroom in School".
#' @keywords internal
#' @noRd
cluster_label <- function(group, formatter) {
  parts <- strsplit(group, ":", fixed = TRUE)[[1]]
  paste(formatter(parts), collapse = " in ")
}

#' Symbols of random-effect statistics on each scale
#' @keywords internal
#' @noRd
random_effect_symbols <- function(scale = "sd") {
  if (scale == "variance") {
    c(spread = "*Var*", association = "*Cov*")
  } else {
    c(spread = "*SD*", association = "*r*")
  }
}

#' Definitions of the random-effect symbols in a table
#' @param kinds kinds of statistics shown (see random_effect_rows())
#' @keywords internal
#' @noRd
random_effect_abbreviations <- function(scale = "sd", kinds = c("spread", "association")) {
  symbols <- random_effect_symbols(scale)
  meanings <- if (scale == "variance") {
    c(spread = "variance", association = "covariance")
  } else {
    c(spread = "standard deviation", association = "correlation")
  }
  kinds <- intersect(c("spread", "association"), kinds)
  stats::setNames(unname(meanings[kinds]), unname(symbols[kinds]))
}

#' "Random effects (*SD*)"
#'
#' The heading names the statistic of the SD (or variance) rows. Correlation
#' (or covariance) rows name their own statistic.
#' @keywords internal
#' @noRd
random_effects_heading <- function(scale = "sd", kinds = c("spread", "association")) {
  if (!("spread" %in% kinds)) {
    return("Random effects") # nocov
  }
  paste0("Random effects (", random_effect_symbols(scale)[["spread"]], ")")
}

# Exponentiated coefficients ----

#' Add exponentiated coefficients and confidence limits
#' @keywords internal
#' @noRd
add_exp_columns <- function(d_b, predictor_parameters) {
  if ("Exp_Coefficient" %in% predictor_parameters) {
    d_b$Exp_Coefficient <- exp(d_b$Coefficient)
  }
  if (
    "Exp_CI" %in% predictor_parameters &&
      all(c("CI_low", "CI_high") %in% colnames(d_b))
  ) {
    d_b$Exp_CI_low <- exp(d_b$CI_low)
    d_b$Exp_CI_high <- exp(d_b$CI_high)
  }
  d_b
}

#' Label exponentiated columns (e.g., *OR*), unless the user customized them
#' @param label named character vector with `header`, `latex`, and
#'   (optionally) `abbreviation`
#' @keywords internal
#' @noRd
label_exp_columns <- function(column_formats, label) {
  if (
    !is.null(column_formats$Exp_Coefficient) &&
      identical(
        column_formats$Exp_Coefficient@header,
        the$columns$Exp_Coefficient@header
      )
  ) {
    column_formats$Exp_Coefficient@header <- label[["header"]]
    column_formats$Exp_Coefficient@latex <- label[["latex"]]
    if ("abbreviation" %in% names(label)) {
      column_formats$Exp_Coefficient@abbreviation <- label[["abbreviation"]]
    }
  }
  if (
    !is.null(column_formats$Exp_CI) &&
      identical(column_formats$Exp_CI@header, the$columns$Exp_CI@header)
  ) {
    column_formats$Exp_CI@header <- paste0(
      "{round(ci * 100, 2)}% CI for ",
      label[["header"]]
    )
    column_formats$Exp_CI@latex <- paste0(
      "{round(ci * 100, 2)}\\% CI for ",
      label[["latex"]]
    )
  }
  column_formats
}

#' @keywords internal
#' @noRd
exp_coefficient_label <- function(fit, fam = stats::family(fit)) {
  family <- tolower(fam$family)
  if (fam$link == "logit") {
    return(c(header = "*OR*", latex = "$OR$", abbreviation = "odds ratio"))
  }
  if (fam$link == "log") {
    if (grepl("poisson|negative binomial|neg_?binomial|nbinom|genpois|compois", family)) {
      return(c(
        header = "*IRR*",
        latex = "$IRR$",
        abbreviation = "incidence rate ratio"
      ))
    }
    if (grepl("binomial", family)) {
      return(c(header = "*RR*", latex = "$RR$", abbreviation = "risk ratio"))
    }
  }
  c(
    header = the$columns$Exp_Coefficient@header,
    latex = the$columns$Exp_Coefficient@latex
  )
}

# Formatting parameter tables ----

#' Format a model parameter tibble in APA style
#'
#' Shared by `apa_parameters` methods. `d_b` holds unformatted parameters with
#' `Parameter` and `p` columns. `text` (see `text_record()`) stores the values
#' that `apa_text()` reads (RET-3); without it, `apa_text()` does not support
#' the table.
#' @keywords internal
#' @noRd
format_apa_parameters <- function(
  d_b,
  predictor_parameters,
  starred = NA,
  bolded = NA,
  column_formats = NULL,
  t_with_df = TRUE,
  note = list(),
  text = NULL
) {
  # Prevent warnings
  pstar <- df_error <- header <- name <- NULL

  # Get column formats
  if (is.null(column_formats)) {
    column_formats <- the$column_formats
  }

  # Make sure Parameter is in the predictor_parameters
  if (!("Parameter" %in% predictor_parameters)) {
    predictor_parameters <- c("Parameter", predictor_parameters) # nocov
  }

  names(predictor_parameters) <- NULL

  # Before the headers get the degrees of freedom and the confidence level
  text_formats <- column_formats

  d_b_new <- d_b

  # Put df into t column name, if all parameters have the same df
  if (t_with_df) {
    if (
      all(c("t", "df_error") %in% colnames(d_b)) &&
        !is.null(column_formats$CI) &&
        ("t" %in% predictor_parameters) &&
        length(unique(round(stats::na.omit(d_b$df_error), 2))) == 1
    ) {
      # e.g., t(29), or t(17.03) for fractional (e.g., Kenward-Roger) df
      df <- paste0(
        "(",
        align_chr(
          max(d_b$df_error, na.rm = TRUE),
          accuracy = the$accuracy,
          drop0trailing = TRUE
        ),
        ")"
      )
      column_formats$t@header <- paste0(column_formats$t@header, df)

      if (stringr::str_detect(column_formats$t@latex, "\\$")) {
        column_formats$t@latex <- stringr::str_replace(
          column_formats$t@latex,
          "\\$$",
          paste0(df, "$")
        )
      } else {
        column_formats$t@latex <- paste0(column_formats$t@latex, df) # nocov
      }

      d_b_new <- d_b_new |>
        dplyr::select(-df_error)
    }
  }

  # Combine lower and upper bounds into one interval column. The CI level
  # (e.g., .95) fills in the header template.
  ci_columns <- c("CI", "Exp_CI")
  ci_level <- 0.95
  if ("CI" %in% colnames(d_b) && is.numeric(d_b$CI) && !all(is.na(d_b$CI))) {
    ci_level <- d_b$CI[!is.na(d_b$CI)][1]
  }
  for (ci_col in ci_columns) {
    bounds <- paste0(ci_col, c("_low", "_high"))
    if (
      ci_col %in% predictor_parameters &&
        all(bounds %in% colnames(d_b)) &&
        !is.null(column_formats[[ci_col]])
    ) {
      d_b_new[[ci_col]] <- column_formats[[ci_col]]@formatter(
        d_b[[bounds[1]]],
        d_b[[bounds[2]]]
      )
      column_formats[[ci_col]]@header <- as.character(
        glue::glue(column_formats[[ci_col]]@header, ci = ci_level)
      )
      column_formats[[ci_col]]@latex <- as.character(
        glue::glue(column_formats[[ci_col]]@latex, ci = ci_level)
      )
    } else {
      # The CI column from parameters holds the CI level, not an interval
      d_b_new[[ci_col]] <- NULL
    }
  }

  # Format columns
  for (pr in setdiff(predictor_parameters, ci_columns)) {
    if (!is.null(column_formats[[pr]])) {
      d_b_new <- dplyr::mutate(
        d_b_new,
        dplyr::across(
          dplyr::any_of(pr),
          column_formats[[pr]]@formatter
        )
      )
    }
  }

  # Before stars and bold
  formatted <- d_b_new[intersect(predictor_parameters, colnames(d_b_new))]

  # add starred column
  starred <- starred[starred %in% colnames(d_b_new)]
  is_starred <- length(starred) > 0 && !anyNA(starred) && all(starred != "")
  if (is_starred) {
    pstar <- p2stars(d_b$p, superscript = TRUE)
    pstar[is.na(pstar)] <- ""
    d_b_new <- d_b_new |>
      dplyr::mutate(
        dplyr::across(
          dplyr::all_of(starred),
          \(x) align_chr(paste0(ifelse(is.na(x), "", x), pstar))
        )
      )
  }

  # bold star
  is_bolded <- length(bolded) > 0 && !anyNA(bolded) && !all(bolded == "") &&
    any(bolded %in% colnames(d_b_new))
  if (is_bolded) {
    my_bold <- ifelse(d_b$p <= 0.05, "**", "")
    d_b_new <- d_b_new |>
      dplyr::mutate(
        dplyr::across(
          dplyr::any_of(bolded),
          \(x) tagger(x, my_bold)
        )
      )
  }

  prs <- column_formats@get_tibble

  pr_selector <- tibble::tibble(name = predictor_parameters) |>
    dplyr::left_join(prs, by = "name") |>
    dplyr::select(header, name) |>
    dplyr::mutate(header = ifelse(is.na(header), name, header)) |>
    tibble::deframe()

  shown <- pr_selector[pr_selector %in% colnames(d_b_new)]
  d_b_new <- dplyr::select(d_b_new, dplyr::any_of(pr_selector))
  attr(d_b_new, "apa_note") <- parameters_note_record(
    note,
    headers = stats::setNames(names(shown), shown),
    abbreviations = column_abbreviations(unname(shown), column_formats),
    starred = is_starred,
    bolded = is_bolded
  )
  if (!is.null(text)) {
    attr(d_b_new, "apa7_text") <- text_record(
      d_b,
      text_formats,
      text,
      labels = d_b_new[[1]],
      formatted = formatted
    )
  }
  as_apa7_tbl(d_b_new)
}

# Performance rows of lists of models ----

#' Model comparison statistics as rows below each model's parameters
#'
#' For `apa_parameters(performance_layout = "rows")`. Each statistic of
#' `comparison` (e.g., *R*^2^ and its change) becomes a row after the model's
#' parameters (and random effects), labeled with its header in the label
#' column and with its value in the first value column. Statistics without a
#' value (e.g., the change in *R*^2^ of the first model) are left out.
#' @param d_fit stacked parameter tables, with `Model` first and the labels
#'   second
#' @param comparison output of [apa_performance_comparison()]
#' @returns `d_fit` with the rows added, in the order of the models
#' @keywords internal
#' @noRd
performance_rows <- function(d_fit, comparison, tests = NULL, after_tests = character(0)) {
  label_column <- colnames(d_fit)[2]
  value_column <- colnames(d_fit)[3]
  statistics <- setdiff(colnames(comparison), "Model")
  models <- unique(d_fit$Model)
  pieces <- purrr::map(models, \(model) {
    values <- comparison[comparison$Model == model, statistics, drop = FALSE]
    values <- if (nrow(values) == 1) unlist(values[1, ], use.names = TRUE) else character()
    values <- values[!is.na(values) & trimws(values) != ""]
    rows <- tibble::tibble(
      Model = rep(model, length(values)),
      # (as.character() keeps the column when there are no statistics, e.g.,
      # for models with only a test)
      label = as.character(names(values)),
      value = unname(as.character(values))
    )
    # The test of the change goes after the fit statistics and before the
    # information criteria (e.g., AIC)
    if (!is.null(tests)) {
      after <- rows$label %in% after_tests
      rows <- dplyr::bind_rows(rows[!after, ], tests[tests$Model == model, ], rows[after, ])
    }
    names(rows) <- c("Model", label_column, value_column)
    dplyr::bind_rows(d_fit[d_fit$Model == model, , drop = FALSE], rows)
  })
  d <- dplyr::bind_rows(pieces)
  # The statistics share the column with the parameter estimates, so the
  # column is aligned again (but a column of confidence intervals is left as
  # it is)
  if (!is_ci_md(d_fit[[value_column]])) {
    blank <- is.na(d[[value_column]]) | d[[value_column]] == ""
    d[[value_column]][!blank] <- align_chr(d[[value_column]][!blank])
  }
  d[] <- lapply(d, \(x) if (is.character(x)) dplyr::replace_values(x, from = NA, to = "") else x)
  d
}

# Formatting performance tables ----

#' Format a one-row tibble of model performance metrics
#' @param d tibble of metrics (e.g., from [performance::model_performance()])
#' @param metrics names of the metrics to show, in order
#' @keywords internal
#' @noRd
format_performance <- function(d, metrics, column_formats) {
  header <- name <- NULL
  # GLMs report a pseudo-R2 under its own name
  pr2 <- use_pseudo_r2(d, column_formats)
  d <- pr2$data
  column_formats <- pr2$column_formats

  prs <- column_formats@get_tibble

  d_new <- d

  for (pr in metrics) {
    if (!is.null(column_formats[[pr]])) {
      d_new <- dplyr::mutate(
        d_new,
        dplyr::across(dplyr::any_of(pr), column_formats[[pr]]@formatter)
      )
    }
  }

  pr_selector <- tibble::tibble(name = metrics) |>
    dplyr::left_join(prs, by = "name") |>
    dplyr::select(header, name) |>
    dplyr::mutate(
      header = ifelse(
        is.na(header),
        name,
        header
      )
    ) |>
    tibble::deframe()

  d_new |>
    dplyr::select(dplyr::any_of(pr_selector)) |>
    as_apa7_tbl()
}

#' Use a pseudo-R2 as the R2 column
#'
#' `performance` names pseudo-R2 columns by type (e.g., `R2_Tjur`). Copies the
#' first one found into `R2` and labels the `R2` and `deltaR2` headers with the
#' type, unless `R2` already exists or the headers were customized.
#' @keywords internal
#' @noRd
use_pseudo_r2 <- function(data, column_formats) {
  pseudo <- c(
    R2_Tjur = "Tjur",
    R2_Nagelkerke = "Nagelkerke",
    R2_McFadden = "McFadden",
    R2_CoxSnell = "Cox\u2013Snell",
    # Beta regression: Ferrari and Cribari-Neto's pseudo-R2
    R2_pseudo = "pseudo",
    # Robust regression (lmrob): Renaud and Victoria-Feser's robust R2
    R2_robust = "robust",
    # Mixed models: variance explained by the fixed effects
    R2_marginal = "marginal"
  )
  found <- intersect(names(pseudo), colnames(data))
  if ("R2" %in% colnames(data) || length(found) == 0) {
    return(list(data = data, column_formats = column_formats))
  }
  found <- found[1]
  data$R2 <- data[[found]]
  label <- pseudo[[found]]
  for (cl in c("R2", "deltaR2")) {
    if (
      !is.null(column_formats[[cl]]) &&
        identical(column_formats[[cl]]@header, the$columns[[cl]]@header)
    ) {
      column_formats[[cl]]@header <- paste0(
        column_formats[[cl]]@header,
        "~",
        label,
        "~"
      )
      column_formats[[cl]]@latex <- sub(
        "\\$$",
        paste0("_{\\\\text{", label, "}}$"),
        column_formats[[cl]]@latex
      )
    }
  }
  # Define the pseudo-R2 in table notes, unless a definition was given
  definitions <- c(
    R2_Tjur = paste0("Tjur's coefficient of discrimination ", cite("tjurCoefficientsDeterminationLogistic2009")),
    R2_Nagelkerke = paste0("Nagelkerke's pseudo-*R*^2^ ", cite("nagelkerkeNoteGeneralDefinition1991")),
    R2_McFadden = paste0("McFadden's pseudo-*R*^2^ ", cite("mcfaddenConditionalLogitAnalysis1974")),
    R2_pseudo = paste0(
      "pseudo-*R*^2^, the squared correlation of the linear predictor and the link-transformed outcome ",
      cite("ferrariBetaRegressionModelling2004")
    ),
    R2_robust = paste0("robust *R*^2^ ", cite("renaudRobustCoefficientDetermination2010"))
  )
  if (
    found %in% names(definitions) &&
      !is.null(column_formats$R2) &&
      length(column_formats$R2@abbreviation) == 0
  ) {
    column_formats$R2@abbreviation <- definitions[[found]]
  }
  # The change in R2 names the same pseudo-R2
  if (
    !is.null(column_formats$deltaR2) && !is.null(column_formats$R2) &&
      identical(column_formats$deltaR2@abbreviation, the$columns$deltaR2@abbreviation)
  ) {
    column_formats$deltaR2@abbreviation <- paste0("change in ", column_formats$R2@header)
  }
  list(data = data, column_formats = column_formats)
}

# Comparing lists of models ----

#' Record what the note of a comparison of models needs (RET-2)
#'
#' A fit record (as for lavaan comparisons) with the sample size of each
#' model (one sentence when the models share it, NOTE-6), the definitions of
#' the abbreviated headers, the definition of the test of the change (as in
#' the rows of `apa_parameters()` lists, TAB-7, but without a test of the
#' first model), and whether stars were added.
#' @param test the kind of test (as in `test_row_definition()`), or NULL
#'   when no test is shown
#' @param refit names of the shown columns that are from models refit by
#'   maximum likelihood (`"Chi2"`, `"AIC"`, `"AICc"`, `"BIC"`)
#' @keywords internal
#' @noRd
comparison_note_record <- function(models, model_labels, test = NULL, abbreviations = character(0), starred = FALSE, refit = NULL, vcov = NULL, vcov_args = NULL, se = NULL) {
  by_model <- purrr::map_chr(models, \(m) {
    s <- tryCatch(model_n_sentence(m), error = function(e) NULL)
    if (length(s) == 1) s else NA_character_
  })
  n_text <- if (all(is.na(by_model))) {
    NULL
  } else if (length(unique(by_model)) == 1) {
    by_model[[1]]
  } else {
    combined_n_sentence(by_model, model_labels)
  }
  definition <- if (!is.null(test)) test_row_definition(test, first = FALSE, vcov = !is.null(vcov))
  # The definition of the test replaces the column's own (if any)
  abbreviations <- abbreviations[!(names(abbreviations) %in% names(definition))]
  record <- fit_note_record(abbreviations = c(abbreviations, definition))
  # N comes last (NOTE-6)
  record$n_text <- c(
    if (!is.null(test) && !is.null(vcov)) vcov_test_sentence(models[[1]], vcov, vcov_args),
    if (!is.null(test) && !is.null(se)) se_test_sentence(models[[1]], se),
    n_text
  )
  record$starred <- isTRUE(starred) && !is.null(test)
  # Which of the test and information criteria are from maximum likelihood
  # refits
  record$refit <- refit
  record
}

#' Does a model have a fixed dispersion parameter?
#'
#' Nested models with fixed dispersion (binomial, Poisson, negative binomial,
#' and ordinal cumulative link models) are compared with likelihood ratio tests
#' rather than F tests.
#' @keywords internal
#' @noRd
has_fixed_dispersion <- function(fit) {
  # GEE models (geeglm, and gee, which inherits from glm) have no likelihood,
  # so they get no likelihood ratio tests
  if (inherits(fit, "gee")) {
    return(FALSE)
  }
  # Nested mixed models are also compared with likelihood ratio tests
  if (inherits(fit, c("polr", "clm", "multinom", "zeroinfl", "hurdle", "merMod", "glmmTMB", "lme", "gls", "clmm", "coxph", "survreg", "betareg"))) {
    return(TRUE)
  }
  if (!inherits(fit, "glm")) {
    return(FALSE)
  }
  family <- stats::family(fit)$family
  family %in% c("binomial", "poisson") ||
    startsWith(family, "Negative Binomial")
}

#' Labels for a list of models
#'
#' Uses the list's names, and "Model 1", "Model 2", ... for unnamed elements.
#' @keywords internal
#' @noRd
model_names <- function(models, call = rlang::caller_env()) {
  default <- paste("Model", seq_along(models))
  labels <- names(models)
  if (is.null(labels)) {
    return(default)
  }
  unnamed <- is.na(labels) | labels == ""
  labels[unnamed] <- default[unnamed]
  repeated <- unique(labels[duplicated(labels)])
  if (length(repeated) > 0) {
    # Rows are matched to their models by name
    cli::cli_abort(
      c(
        "Each model in a list needs its own name.",
        x = "{.val {repeated}} {?names/name} more than one model.",
        i = if (any(unnamed)) "Models without a name are named by their position (e.g., {.val {default[unnamed][1]}})."
      ),
      call = call
    )
  }
  labels
}

# apa_style <- function(x,
#                       font_family = NULL,
#                       font_size = 12,
#                       text_color = "black",
#                       border_color = "black",
#                       border_width = 0.5,
#                       line_spacing = 2,
#                       horizontal_padding = 3,
#                       table_align = "left",
#                       header_align_vertical = c("top", "middle", "bottom"),
#                       layout = "autofit",
#                       table_width = 0,
#                       markdown = TRUE,
#                       markdown_header = markdown,
#                       markdown_body = markdown,
#                       no_markdown_columns = NULL,
#                       no_markdown_columns_header = no_markdown_columns,
#                       separate_headers = TRUE
# ) {
#   UseMethod("apa_style")
# }

# apa_style.gt_tbl <- function(
#     x,
#     font_family = NULL,
#     font_size = 12,
#     text_color = "black",
#     border_color = "black",
#     border_width = 0.5,
#     line_spacing = 2,
#     horizontal_padding = 3,
#     table_align = "left",
#     header_align_vertical = c("top", "middle", "bottom"),
#     layout = "autofit",
#     table_width = 0,
#     markdown = TRUE,
#     markdown_header = markdown,
#     markdown_body = markdown,
#     separate_headers = TRUE) {
#   if (is.null(font_family)) {
#     font_family <- the$font_family
#     }
#
#   pd <- (line_spacing - 1) * font_size * 2 / 3
#   k <- nrow(x$`_data`)
#
#   x |>
#     gt::tab_style(
#       gt::cell_borders(
#         style = "solid",
#         sides = c("bottom", "top"),
#         color = border_color,
#         weight = gt::px(border_width)),
#       locations = gt::cells_column_labels()) |>
#     gt::tab_style(
#       style = gt::cell_borders(
#         style = "hidden",
#         sides = "bottom"),
#       locations = gt::cells_body()) |>
#     gt::tab_options(
#       heading.border.bottom.color = border_color,
#       column_labels.border.bottom.color = border_color,
#       column_labels.border.bottom.width = border_width,
#       column_labels.border.top.color = border_color,
#       column_labels.border.top.width = border_width,
#       table.border.bottom.width = 0,
#       table.border.top.width = 0,
#       table_body.border.bottom.width = 0,
#       table_body.border.top.width = 0,
#       table_body.hlines.width = 0,
#       stub.border.width = 0,
#       row_group.border.top.width = 0,
#       heading.border.bottom.width = 0,
#       summary_row.border.width = 0,
#       footnotes.border.bottom.width = 0,
#       row_group.border.bottom.width = 0,
#       source_notes.border.bottom.width = 0,
#       stub_row_group.border.width = 0,
#       grand_summary_row.border.width = 0,
#       quarto.disable_processing = TRUE
#     ) |>
#     gt::tab_style(
#       style = gt::cell_borders(
#         sides = "bottom",
#         color = border_color,
#         style = "solid",
#         weight = gt::px(border_width)),
#       locations = gt::cells_body(rows = k)) |>
#     gt::opt_table_font(
#       font = font_family,
#       color = text_color,
#       size = gt::px(font_size * 4 / 3)) |>
#     gt::tab_options(
#       data_row.padding = gt::px(pd),
#       heading.padding = gt::px(pd),
#       column_labels.padding = gt::px(pd),
#       footnotes.padding = gt::px(pd),
#       row_group.padding = gt::px(pd),
#       summary_row.padding  = gt::px(pd),
#       grand_summary_row.padding = gt::px(pd),
#       source_notes.padding = gt::px(pd),
#       data_row.padding.horizontal = gt::px(
#         horizontal_padding * 4 / 3),
#       heading.padding.horizontal = gt::px(
#         horizontal_padding * 4 / 3),
#       column_labels.padding.horizontal = gt::px(
#         horizontal_padding * 4 / 3),
#       footnotes.padding.horizontal = gt::px(
#         horizontal_padding * 4 / 3),
#       row_group.padding.horizontal = gt::px(
#         horizontal_padding * 4 / 3),
#       summary_row.padding.horizontal = gt::px(
#         horizontal_padding * 4 / 3),
#       grand_summary_row.padding.horizontal = gt::px(
#         horizontal_padding * 4 / 3),
#       source_notes.padding.horizontal = gt::px(
#         horizontal_padding * 4 / 3),
#       ) |>
#     gt::sub_missing(missing_text = "")
# }

# Muffling insight warnings ----

#' Evaluate an expression without insight's warning about backticked names
#'
#' insight warns about variable names that must be quoted in backticks (e.g.,
#' `` `SAT-V` ``) whenever performance checks a model's formula. Tables are
#' easier to read with such names, and the performance metrics and tests
#' that apa7 uses give the same results with them, so this warning (and only
#' this one) is muffled. Other warnings pass through.
#' @param expr expression to evaluate
#' @returns the value of `expr`
#' @keywords internal
#' @noRd
muffle_backtick_warning <- function(expr) {
  withCallingHandlers(
    expr,
    warning = function(w) {
      if (grepl("syntactically invalid variable names", conditionMessage(w), fixed = TRUE)) {
        invokeRestart("muffleWarning")
      }
    }
  )
}
