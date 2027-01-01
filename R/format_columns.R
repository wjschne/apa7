# Formatting columns ----

#' Format data columns
#'
#' `apa_format_columns()` formats the columns of a data frame of results and
#' renames their headers in APA style, using a set of [column_formats()].
#' [apa_flextable()] calls it when `auto_format_columns = TRUE`.
#'
#' @details
#' Each column is matched by name to a [column_format()] in `column_formats`
#' (e.g., `p`, `SE`, `beta`, or `R2`). The values of a matched column are
#' formatted by the format's formatter, and its name is replaced by the
#' format's markdown header (e.g., `beta` becomes `*&beta;*`), or by its LaTeX
#' header if `latex_headers = TRUE`. Columns without a format, and columns
#' named in `no_format_columns`, are left as they are.
#'
#' If `format_separated_headers = TRUE` (default), a column name with a
#' separator (`sep`, an underscore by default) is matched by its last part, so
#' `Model 1_R2` is formatted like `R2` and becomes `Model 1_*R*^2^`. In
#' [apa_flextable()], the part before the separator becomes a column spanner.
#' Format names that contain an underscore themselves (e.g., `R2_adjusted`) are
#' matched whole.
#'
#' A few columns are matched by a pattern or combined:
#'
#' * `CI`, `CI_low`, and `CI_high` (e.g., from [parameters::parameters()])
#'   become a single column of intervals, with a header such as "95% CI" that
#'   gives the confidence level stored in `CI`. Prefixed columns are combined
#'   the same way for each column spanner (e.g., `Model 1_CI`,
#'   `Model 1_CI_low`, and `Model 1_CI_high` become `Model 1_95% CI`). A `CI`
#'   column without its bounds is left as it is.
#' * If there are `t` and `df_error` columns, and `df_error` is the same in every
#'   row, the degrees of freedom are moved into the `t` header (e.g., *t*(28)),
#'   and `df_error` is dropped. Otherwise, they stay in a *df* column after `t`.
#' * A column named like `t(28)` is formatted with the `t_df` format (and
#'   gets the header *t*(28)), and one named like `90% CI` with the
#'   `CI_percent` format.
#'
#' To see the default formats, run `column_formats()@get_tibble`. The article
#' [Building Tables by Hand](https://wjschne.github.io/apa7/articles/summarize.html)
#' shows how to change them.
#'
#' @param data data set (data.frame or tibble)
#' @param column_formats `column_formats` object. If NULL, the current default formatter set with [apa7_defaults()] will be used.
#' @param no_format_columns Column name or tidyselect function. selected columns are not formatted
#' @param rename_headers if `TRUE`, rename headers with markdown or latex
#' @param latex_headers if `TRUE`, rename headers with latex instead of markdown
#' @param format_separated_headers if `TRUE`, format headers with separated names. For example, if the formatter formats column `R2` as `*R*^2^`, then `Model 1_R2` becomes `Model 1_*R*^2^`)
#' @param sep separator for separated headers (default is "_")
#' @param accuracy numeric (default: NULL, uses the current default accuracy set with [apa7_defaults()]). If not NULL, sets the accuracy for the formatter.
#'
#' @return tibble
#' @export
#'
#' @examples
#' lm(mpg ~ cyl + wt, data = mtcars) |>
#'   parameters::parameters() |>
#'   apa_format_columns() |>
#'   apa_flextable()
apa_format_columns <- function(
  data,
  column_formats = NULL,
  no_format_columns = NULL,
  rename_headers = TRUE,
  latex_headers = FALSE,
  format_separated_headers = TRUE,
  sep = "_",
  accuracy = NULL
) {
  format_columns(
    data,
    column_formats = column_formats,
    no_format_columns = no_format_columns,
    rename_headers = rename_headers,
    latex_headers = latex_headers,
    format_separated_headers = format_separated_headers,
    sep = sep,
    accuracy = accuracy,
    call = rlang::current_env()
  )$data
}

# Formatting each column ----

#' Format data columns, and say which column became which
#'
#' The work of [apa_format_columns()]. Formatting can combine columns (e.g.,
#' `CI_low` and `CI_high` into `CI`) and drop them (e.g., `df_error` moves into
#' the `t` header), so the new names cannot be matched to the old ones by
#' position.
#' @inheritParams apa_format_columns
#' @param call environment of the function that the user called
#' @returns list of `data` (the formatted tibble) and `names` (the new column
#'   names, named by the old names of the columns that remain)
#' @keywords internal
#' @noRd
format_columns <- function(
  data,
  column_formats = NULL,
  no_format_columns = NULL,
  rename_headers = TRUE,
  latex_headers = FALSE,
  format_separated_headers = TRUE,
  sep = "_",
  accuracy = NULL,
  call = rlang::caller_env()
) {
  CI_low <- CI_high <- df_error <- name <- header <- column <- group <- value <- pattern_1 <- pattern_2 <- replace_1 <- replace_2 <- pattern <- type <- should_replace <- id <- replacer <- formatter <- name1 <- latex1 <- latex <- NULL

  no_format_columns <- data |>
    dplyr::select(dplyr::all_of(no_format_columns)) |>
    colnames()

  if (is.null(column_formats)) {
    cf <- the$column_formats
  } else {
    cf <- column_formats
  }

  if (!is.null(accuracy)) {
    cf@accuracy <- accuracy
  }

  # Make sure data is a tibble
  data <- tibble::as_tibble(data)

  # Get names
  data_names <- colnames(data)
  format_names <- names(cf)

  if (any(stringr::str_detect(data_names, "t\\((\\d+)\\)$"))) {
    t_df <- data_names[stringr::str_detect(data_names, "t\\((\\d+)\\)$")]

    # (There can be several, e.g., for models side by side)
    for (column_name in t_df) {
      cf[[column_name]] <- column_format(
        column_name,
        header = stringr::str_replace(column_name, "t", "*t*"),
        latex = stringr::str_replace(column_name, "t", "$t$"),
        formatter = cf[["t_df"]]@formatter
      )
    }
  }

  if (any(stringr::str_detect(data_names, "(\\d+)\\% CI$"))) {
    pci <- data_names[stringr::str_detect(data_names, "(\\d+)\\% CI$")]

    if (is.null(cf$CI_percent)) {
      cf$CI_percent <- the$column_formats$CI_percent
    }

    for (column_name in pci) {
      cf[[column_name]] <- column_format(
        column_name,
        header = column_name,
        latex = column_name |> stringr::str_replace("\\%", "\\%"),
        formatter = cf$CI_percent@formatter
      )
    }
  }

  # Treat underscores in column_format header names differently. Longer
  # names go first, so that a name containing another (e.g., `ELPD_diff_SE`
  # and `ELPD_diff`) is replaced whole.
  format_names <- format_names[order(-nchar(format_names))]
  temp_fix_names <- stringr::str_replace_all(
    string = format_names,
    pattern = "_",
    replacement = "apa7separator"
  ) |>
    `names<-`(format_names)

  d_formatter <- cf@get_tibble

  d_names <- tibble::tibble(column = data_names, name = data_names)

  if (format_separated_headers) {
    d_names <- d_names |>
      dplyr::mutate(
        name = stringr::str_replace_all(name, temp_fix_names) |>
          stringr::str_split_i(pattern = sep, i = -1) |>
          stringr::str_replace_all("apa7separator", "_")
      )
  }

  d_names <- dplyr::left_join(
    d_names,
    d_formatter,
    by = dplyr::join_by(name)
  ) |>
    dplyr::filter(!is.na(header))

  cls <- d_names |> dplyr::pull(column)

  if (length(no_format_columns) > 0) {
    cls <- cls[!(cls %in% no_format_columns)]
  }

  # Each CI column (e.g., `CI` or `Model 1_CI`) holds the confidence level,
  # and its bounds are in the columns of the same name ending in `_low` and
  # `_high` (e.g., `Model 1_CI_low`). They become one column of intervals.
  ci_columns <- d_names$column[d_names$name == "CI" & d_names$column %in% cls]
  if (!is.null(cf$CI)) {
    for (ci_column in ci_columns) {
      ci_low <- paste0(ci_column, "_low")
      ci_high <- paste0(ci_column, "_high")
      if (all(c(ci_low, ci_high) %in% colnames(data))) {
        # `ci` is used by the glue template of the header (e.g., "95% CI")
        ci <- max(data[[ci_column]], na.rm = TRUE)
        d_names[d_names$column == ci_column, "header"] <- glue::glue(
          cf$CI@header
        ) |>
          as.character()
        d_names[d_names$column == ci_column, "latex"] <- as.character(glue::glue(cf$CI@latex))
        data[[ci_column]] <- cf$CI@formatter(
          data[[ci_low]],
          data[[ci_high]],
          accuracy = column_accuracy(cf, "CI")
        )
        data[[ci_low]] <- NULL
        data[[ci_high]] <- NULL
      } else {
        # Without its bounds, a CI column holds only the confidence level,
        # which the interval formatter cannot format, so it is left as it is
        d_names <- d_names[d_names$column != ci_column, ]
      }
      cls <- cls[cls != ci_column]
    }
  }

  # A header made for values that were not combined here (e.g., `CI` in
  # `no_format_columns`) has nothing to fill its template
  d_names$header <- drop_header_template(d_names$header)
  d_names$latex <- drop_header_template(d_names$latex)

  has_t_df <- all(c("t", "df_error") %in% data_names) && "t" %in% cls
  t_df_error <- if (has_t_df) data$df_error[!is.na(data$df_error)]
  # (Equal to eight digits, because they can be computed)
  t_df_error <- unique(if (is.numeric(t_df_error)) signif(t_df_error, 8) else t_df_error)
  if (length(t_df_error) > 1) {
    data <- dplyr::relocate(data, df_error, .after = "t")
  } else if (has_t_df) {
    df <- if (length(t_df_error) == 1) paste0("(", align_chr(t_df_error, accuracy = the$accuracy), ")") else ""

    cf$t@header <- paste0(cf$t@header, df)

    if (stringr::str_detect(cf$t@latex, "\\$")) {
      cf$t@latex <- stringr::str_replace(cf$t@latex, "\\$$", paste0(df, "$"))
    } else {
      cf$t@latex <- paste0(cf$t@latex, df)
    }
    # The headers were looked up before the degrees of freedom were known
    d_names$header[d_names$column == "t"] <- cf$t@header
    d_names$latex[d_names$column == "t"] <- cf$t@latex

    data <- dplyr::select(data, -df_error)

    cls <- cls[cls != "df_error"]
  }

  # As in ANOVA tables
  for (error_df in d_names$column[d_names$name == "df_error" & d_names$column %in% colnames(data)]) {
    row <- d_names$column == error_df
    effect <- d_names$column == sub("df_error$", "df", error_df)
    if (any(effect) && d_names$header[row] == d_names$header[effect]) {
      d_names$header[row] <- "*df*~error~"
      d_names$latex[row] <- "$df_{\\text{error}}$"
    }
  }

  for (cl in cls) {
    f1 <- d_names |>
      dplyr::filter(column == cl) |>
      dplyr::pull(formatter)

    if (!is.null(f1)) {
      if (cl %in% colnames(data)) {
        data[[cl]] <- f1[[1]](data[[cl]])
      }
    }
  }

  # Names of the columns that remain, before any are renamed
  old_names <- colnames(data)
  renamed <- character(0)
  if (rename_headers) {
    if (latex_headers) {
      rcls <- cf@get_latex
    } else {
      rcls <- cf@get_headers
    }

    if (nrow(d_names) > 0) {
      rcls <- d_names |>
        dplyr::mutate(
          name1 = stringr::str_remove_all(
            name,
            c(`\\(` = "\\\\(", `\\)` = "\\\\)")
          ),
          # (In a replacement, two backslashes stand for one)
          latex1 = gsub("\\", "\\\\", latex, fixed = TRUE)
        ) |>
        dplyr::mutate(
          pattern_1 = paste0("^", name1, "$"),
          replace_1 = dplyr::if_else(
            rep(latex_headers, dplyr::n()),
            latex1,
            header
          ),
          pattern_2 = paste0("_", name1, "$"),
          replace_2 = paste0(
            "_",
            dplyr::if_else(rep(latex_headers, dplyr::n()), latex1, header)
          )
        ) |>
        dplyr::select(-name1, -latex1) |>
        dplyr::select(column, pattern_1, pattern_2, replace_1, replace_2) |>
        tidyr::pivot_longer(-column) |>
        tidyr::separate(name, c("name", "type")) |>
        tidyr::pivot_wider() |>
        dplyr::mutate(
          should_replace = stringr::str_detect(
            column,
            pattern
          )
        ) |>
        dplyr::select(-type) |>
        dplyr::filter(should_replace) |>
        dplyr::mutate(id = dplyr::row_number(), .by = column) |>
        dplyr::filter(id == 1) |>
        dplyr::mutate(
          replacer = stringr::str_replace(
            column,
            pattern,
            replace
          )
        ) |>
        dplyr::select(replacer, column) |>
        tibble::deframe()

      check_new_headers(colnames(data), rcls, call = call)
      data <- data |>
        dplyr::rename(dplyr::any_of(rcls))
      renamed <- rcls[rcls %in% old_names]
    }
  }
  # New names, named by old names (unchanged names map to themselves)
  names_now <- stats::setNames(old_names, old_names)
  names_now[unname(renamed)] <- names(renamed)
  list(data = data, names = names_now)
}

#' Remove the part of a header that is filled in when a column is made
#'
#' For example, "{round(ci * 100, 2)}% CI" becomes "CI", and "*t*({df})" becomes
#' "*t*".
#' @param x character vector of headers
#' @keywords internal
#' @noRd
drop_header_template <- function(x) {
  gsub("\\(\\{[^{}]*\\}\\)|\\{[^{}]*\\}\\\\?% ?", "", x)
}

#' Check that no two columns would get the same header
#' @param columns names of the columns
#' @param renamed the columns that get new names, named by those
#' @keywords internal
#' @noRd
check_new_headers <- function(columns, renamed, call = rlang::caller_env()) {
  headers <- columns
  matches <- match(columns, renamed)
  headers[!is.na(matches)] <- names(renamed)[matches[!is.na(matches)]]
  repeated <- headers[duplicated(headers)]
  if (length(repeated) > 0) {
    same <- columns[headers == repeated[1]]
    cli::cli_abort(
      c(
        "The columns {.val {same}} would have the same header, {.val {repeated[1]}}.",
        i = "Leave one of them out, rename it, or change its {.code header} in {.fn column_formats}."
      ),
      call = call
    )
  }
}
