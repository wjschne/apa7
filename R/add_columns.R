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
