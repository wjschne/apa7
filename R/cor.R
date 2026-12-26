# Correlation tables ----

#' APA-formatted correlation table
#'
#' @param data data.frame or tibble with variables to be correlated, or the
#'   output of [correlation::correlation()] (see Details). For two samples in
#'   one table, a named list of two of either (e.g., `list(Men = d_men, Women =
#'   d_women)`), with the same variables: the correlations of the first are
#'   below the diagonal, and those of the second above it.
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
#' @param summary_functions Any named list of functions that summarize data columns (e.g., `list(Mean = mean, SD = sd)`). Can also be a character vector of function names (e.g., `c("n", "M", "SD")`). Functions available in a character vector: IQR, Interquartile Range, Kurtosis, MAD, Median Absolute Deviation, M, Mean, Med, Median, n, N, Range, SD, Skewness, Var, Variance. A function that returns two numbers (e.g., `range`) gives an interval, such as "10.40–33.90"
#' @param keep_empty_star_columns if `TRUE` (default), every correlation
#'   column keeps its star column, even when no correlation in it is
#'   significant, so that the columns have the same width. If `FALSE`, empty
#'   star columns are removed (but not those that hold the closing parenthesis
#'   of a `reliability`).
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
#' @param reliability (not for two samples) reliabilities to show in parentheses on the diagonal: a
#'   numeric vector named by the variables (e.g., `c(anxiety = .87)`), or a
#'   table made by [apa_reliability()] whose scales have the names of the
#'   variables. Variables without a reliability (or with `NA`) have a dash, as
#'   all do by default (`NULL`).
#' @param reliability_coefficient what the values of `reliability` are, for
#'   the note: `"alpha"` (Cronbach's \eqn{\alpha}{alpha}), `"omega"`
#'   (McDonald's \eqn{\omega}{omega}), or your own words (e.g., `"test-retest
#'   correlations"`). For an [apa_reliability()] table, it chooses which of
#'   the two is shown. By default (`NULL`), `"alpha"` for such a table, and
#'   "reliability coefficients" for a vector.
#' @param by name of a grouping variable in `data` (e.g., `"school"`, or the
#'   person in a diary study), for correlations within groups below the
#'   diagonal and between groups above it (see Details)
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
#' A list of two samples has the summary columns of each under its name, and
#' the note says which triangle is which, with the sample size of each (or
#' its range, when pairs of variables have different numbers of cases). The
#' two can also be other kinds of results for the same variables, such as
#' ordinary and partial correlations from [correlation::correlation()]. The
#' variables have the order of the first. In [apa_text()], name the sample
#' before the variables (e.g., `c("Men", "ACT", "SATV")`).
#'
#' With `by`, the correlations within groups are those of the deviations from
#' the group means, tested with *N* - *J* - 1 degrees of freedom, where *J* is
#' the number of groups. The correlations between groups are those of the
#' group means, each group counted once. Sampling error in the means biases
#' them, more so when the groups are small and the intraclass correlations
#' are low: they can then resemble the correlations within groups. The
#' summary columns have the *SD* within groups (pooled), the *SD* of the
#' group means, and the intraclass correlation (*ICC*) from a linear mixed
#' model with random intercepts, which needs the lme4 package. An `SD` in
#' `summary_functions` gives both, other functions summarize all
#' cases, and `NULL` leaves out every summary, with the *ICC*. A variable
#' that does not vary within groups (e.g., the size of a school), or between
#' them, has blank cells at that level. Only Pearson correlations are
#' available, without `partial`. In [apa_text()], name the level first (e.g.,
#' `c("Within", "ses", "math")`).
#'
#' `apa_cor()` returns an `apa7_tbl`, which is displayed as an APA-style
#' table in documents (see [apa7_tbl]). [apa_note()] writes its note: what
#' kind of correlations are shown (unless they are ordinary Pearson
#' correlations), what the reliabilities on the diagonal are, how the *p*-values were adjusted for multiple comparisons,
#' and what the stars or bold values mean. With apaquarto, use the
#' `apa-note` chunk option (e.g., `#| apa-note: !expr apa7::apa_note(tbl)`).
#' Otherwise, use `apa_flextable(tbl, note = TRUE)`. Output of
#' [correlation::correlation()] for grouped data, correlations between two sets
#' of variables, and Bayesian correlations are not yet supported.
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
#'
#' McDonald, R. P. (1999). *Test theory: A unified treatment*. Lawrence
#' Erlbaum. \doi{10.4324/9781410601087}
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
#' # Reliabilities on the diagonal
#' items <- psych::bfi[c("A2", "A3", "A5", "C1", "C2", "C3")]
#' scales <- list(agreeableness = c("A2", "A3", "A5"), conscientiousness = c("C1", "C2", "C3"))
#' scores <- data.frame(lapply(scales, \(x) rowMeans(items[x])))
#' tbl <- apa_cor(scores, reliability = apa_reliability(items, scales))
#' tbl
#' apa_note(tbl)
#'
#' # The same, with reliabilities that are already known
#' apa_cor(
#'   scores,
#'   reliability = c(agreeableness = .72, conscientiousness = .63),
#'   reliability_coefficient = "alpha"
#' )
#'
#' # Two samples: men below the diagonal, and women above it
#' scores <- psych::sat.act[, c("age", "ACT", "SATV", "SATQ")]
#' tbl <- apa_cor(list(
#'   Men = scores[psych::sat.act$gender == 1, ],
#'   Women = scores[psych::sat.act$gender == 2, ]
#' ))
#' tbl
#' apa_note(tbl)
#' apa_text(tbl, c("Men", "ACT", "SATV"))
#'
#' # Pupils in schools: within schools below the diagonal, and between
#' # schools above it
#' if (requireNamespace("lme4", quietly = TRUE)) {
#'   pupils <- nlme::bdf[c("schoolNR", "IQ.verb", "ses", "langPOST")]
#'   apa_cor(pupils, by = "schoolNR")
#' }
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
  reliability = NULL,
  reliability_coefficient = NULL,
  by = NULL,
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

  # Two samples, or two levels, one in each triangle (R/cor_samples.R,
  # R/cor_levels.R)
  if (is_sample_list(data) || !is.null(by)) {
    what <- if (is.null(by)) "two samples" else "two levels ({.arg by})"
    if (length(given) > 0) {
      cli::cli_abort(paste0("Pass the table to {.fn apa_flextable} to style it. A table of ", what, " does not take {.arg {given}}."))
    }
    if (!is.null(reliability) || !is.null(reliability_coefficient)) {
      cli::cli_abort(c(
        paste0("{.arg reliability} cannot be used with ", what, "."),
        i = "The diagonal has room for the reliabilities of only one."
      ))
    }
  }
  if (!is.null(by)) {
    return(cor_levels(
      data,
      by = by,
      method = method,
      p_adjust = p_adjust,
      partial = partial,
      summary_functions = summary_functions,
      digits = digits,
      column_formats = column_formats,
      labels = labels,
      format_variable_names = format_variable_names,
      alpha = alpha,
      bold_significant = bold_significant,
      star_significant = star_significant,
      significance_note = significance_note,
      keep_empty_star_columns = keep_empty_star_columns,
      ...
    ))
  }
  if (is_sample_list(data)) {
    return(cor_samples(
      data,
      alpha = alpha,
      digits = digits,
      bold_significant = bold_significant,
      star_significant = star_significant,
      significance_note = significance_note,
      keep_empty_star_columns = keep_empty_star_columns,
      summary_functions = summary_functions,
      column_formats = column_formats,
      method = method,
      p_adjust = p_adjust,
      partial = partial,
      format_variable_names = format_variable_names,
      labels = labels,
      ...
    ))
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
  reliability <- variable_reliability(reliability, reliability_coefficient, v_names, v_display)

  R <- apply(
    X = ct$r,
    MARGIN = 2,
    FUN = signs::signs,
    accuracy = .1^digits,
    trim_leading_zeros = TRUE
  )

  # Correlations that cannot be computed (e.g., of a variable that does not
  # vary within groups) are blank
  unknown <- is.na(ct$r)
  ct_p <- ifelse(is.na(ct$p), 1, ct$p)
  R[unknown] <- ""

  if (bold_significant) {
    p <- ifelse(c(ct_p) <= alpha[1], "**", "")
    R <- matrix(paste0(p, c(R), p), nrow = length(v_names))
    colnames(R) <- v_names
    rownames(R) <- v_names
  }

  R[upper.tri(R)] <- NA
  # The closing parenthesis goes in the star column (if there is one), so that
  # reliabilities line up with the correlations below them
  starred <- star_significant && !bold_significant
  has_reliability <- !is.na(reliability$values)
  diag(R) <- ifelse(
    has_reliability,
    paste0(
      "(",
      signs::signs(reliability$values, accuracy = .1^digits, trim_leading_zeros = TRUE),
      if (!starred) ")"
    ),
    "\u2014"
  )
  if (!star_significant || bold_significant) {
    # Without star columns, the values are padded to line up on the decimal
    R <- pad_correlations(R)
  }

  R <- tibble::as_tibble(R)

  star_names <- paste0(v_names, "apa7starcolumn")
  remove_star_columns <- star_names

  if (star_significant && !bold_significant) {
    my_p <- c(ct_p)
    p <- character(length = length(my_p))

    p_note <- cor_star_notes(alpha)
    for (pv in alpha) {
      p[my_p <= pv] <- paste0(p[my_p <= pv], "\\*")
    }

    p[nchar(p) > 0] <- paste0("^", p[nchar(p) > 0], "^")

    Rstar <- matrix(p, nrow = length(v_names))

    colnames(Rstar) <- star_names
    rownames(Rstar) <- star_names

    Rstar[upper.tri(Rstar, diag = TRUE)] <- ""
    diag(Rstar)[has_reliability] <- ")"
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
    summary_functions <- resolve_summary_functions(summary_functions)
    call <- rlang::current_env()
    # (Not in mutate() or purrr::map(), which wrap errors, CODE-2)
    d_msd <- tibble::enframe(summary_functions)
    d_msd$value <- lapply(d_msd$value, \(fn) {
      tibble::as_tibble(lapply(data, \(x) summary_value(apply_summary(fn, x), digits, call = call)))
    })
    d_msd <- d_msd |>
      tidyr::pivot_wider() |>
      dplyr::reframe(
        dplyr::across(
          dplyr::everything(),
          \(x) unlist(x, use.names = FALSE)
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

    if (!keep_empty_star_columns) {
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
  attr(d_R, "apa_note") <- note_record(
    "cor",
    sentences = c(
      parts$sentences,
      if (any(has_reliability)) {
        paste0("Values in parentheses on the diagonal are ", reliability$description, ".")
      }
    ),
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

# Correlation table layout and notes ----

#' What one, two, ... stars mean
#' @keywords internal
#' @noRd
cor_star_notes <- function(alpha) {
  paste0(
    "^",
    strrep("\\*", seq_along(alpha)),
    "\u00A0^*p*&nbsp;\u2264&nbsp;",
    stringr::str_remove(as.character(alpha), "^0")
  )
}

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
    # (With spanners, the header has two rows, and the first one is shown)
    flextable::mk_par(i = 1, j = "apa7listcolumn", value = flextable::as_paragraph("Variable"), part = "header") |>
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
