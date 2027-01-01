# The column_format class ----
#' Column format class
#'
#' This class is used to define the format of columns in tables, including the name, header, latex representation, a formatter function, and what the header abbreviates.
#'
#' @details
#' A `column_format` is an S7 object. Its properties are read and changed with
#' `@` (e.g., `R2@header`, or `R2@formatter <- my_function`). Formats are
#' collected in a [column_formats()] object, in which each format is read,
#' added, or replaced with `$` (e.g., `column_formats()$p`). The table
#' functions use a format for every column with the same name as the format.
#'
#' @param name name of column
#' @param header markdown representation of header name. By default, the name.
#' @param latex latex representation of header name. By default, the name.
#' @param formatter function that formats the column values. It should take a vector of values and return a character vector of formatted values. By default, numbers are formatted as other numbers in tables are, and text is left as it is.
#' @param abbreviation what the header stands for, used by [apa_note()] to define the abbreviations in a table's note (e.g., `"standardized coefficient"` defines the `&beta;` header as `"&beta; = standardized coefficient"`). The term defined is the header, unless the string is named (e.g., `c(CI = "confidence interval")` defines "CI" for a header such as "95% CI"). Leave empty (the default) for symbols that need no definition, such as *M*, *SD*, *t*, and *p*.
#' @param accuracy rounding accuracy of this column (e.g., `.0001` for four decimals), whatever the `accuracy` of the other columns. It is given to `formatter`, which must have an `accuracy` argument. If `NULL` (default), the column follows the `accuracy` set with [apa7_defaults()] or [column_formats()].
#' @export
#' @return column_format object
#' @examples
#' R2 <- column_format(
#'          "R2",
#'          header = "*R*^2^",
#'          latex = "$R^2$",
#'          formatter = \(x, accuracy = .01, ...) {
#'                        align_chr(x,
#'                                  accuracy = accuracy,
#'                                  trim_leading_zeros = TRUE,
#'                                  ...)
#'                        })
#' R2
#' R2@header
#' R2@formatter(c(.123, .45))
#'
#' # Define an abbreviation in table notes
#' SS <- column_formats()$Sum_Squares
#' SS@abbreviation <- "sum of squares"
#'
#' # A column with its own number of decimals
#' my_formats <- column_formats()
#' my_formats$SE@accuracy <- .0001
#' lm(mpg ~ wt, data = mtcars) |>
#'   apa_parameters(column_formats = my_formats)
column_format <- new_class(
  "column_format",
  properties = list(
    name = class_character,
    header = new_property(class_character, default = quote(name)),
    latex = new_property(class_character, default = quote(name)),
    formatter = new_property(
      class = class_function,
      default = quote(default_column_formatter),
      setter = function(self, value) {
        # A new formatter keeps the accuracy of the column
        self@formatter <- set_formatter_accuracy(value, self@accuracy)
        self
      }
    ),
    abbreviation = class_character,
    # (After formatter, which it changes)
    accuracy = new_property(
      class = NULL | class_numeric,
      default = NULL,
      setter = function(self, value) {
        previous <- self@accuracy
        self@accuracy <- value
        if (is.null(self@formatter)) {
          return(self)
        }
        if (length(value) > 0 && !("accuracy" %in% names(formals(self@formatter)))) {
          cli::cli_abort(
            "To have an {.arg accuracy} of its own, a column format needs a {.arg formatter} with an {.arg accuracy} argument.",
            call = NULL
          )
        }
        # Without its own accuracy, the column follows the setting again
        follow <- length(value) == 0 && length(previous) > 0
        self@formatter <- set_formatter_accuracy(self@formatter, if (follow) the$accuracy else value)
        self
      }
    )
  ),
  validator = function(self) {
    if (length(self@abbreviation) > 1) {
      return("@abbreviation must be a single string (or empty)")
    }
    accuracy <- self@accuracy
    if (length(accuracy) > 1 || anyNA(accuracy) || any(accuracy <= 0)) {
      "@accuracy must be a single positive number, such as .01 (or NULL)"
    }
  }
)

#' The formatter of column formats without one
#' @keywords internal
#' @noRd
default_column_formatter <- function(x, accuracy = the$accuracy, ...) {
  if (is.numeric(x)) number_formatter_setting(x, accuracy = accuracy, ...) else as.character(x)
}

#' Write an accuracy into a formatter, as the default of its argument
#' @param accuracy number, or `NULL` to leave the formatter as it is
#' @keywords internal
#' @noRd
set_formatter_accuracy <- function(formatter, accuracy) {
  arguments <- formals(formatter)
  if (length(accuracy) == 0 || is.null(arguments)) {
    return(formatter)
  }
  arguments$accuracy <- accuracy
  formals(formatter) <- arguments
  formatter
}

#' Write an accuracy into the formatters of a list of column formats, except
#' those with an accuracy of their own
#' @keywords internal
#' @noRd
set_formats_accuracy <- function(formats, accuracy) {
  for (cf in formats) {
    if (length(cf@accuracy) == 0) {
      cf@formatter <- set_formatter_accuracy(cf@formatter, accuracy)
      formats[[cf@name]] <- cf
    }
  }
  formats
}

#' The accuracy of a column: its own, or that of the column formats
#' @param column_formats [column_formats()] object
#' @param column name of a column format
#' @keywords internal
#' @noRd
column_accuracy <- function(column_formats, column) {
  format <- column_formats[[column]]
  own <- if (!is.null(format)) format@accuracy
  if (length(own) > 0) own else column_formats@accuracy
}

as_tibble <- S7::new_external_generic(
  package = "tibble",
  name = "as_tibble",
  dispatch_args = "x"
)

method(as_tibble, column_format) <- function(x, ...) {
  tibble::tibble(
    name = x@name,
    header = x@header,
    latex = ifelse(is.null(x@latex), NA, x@latex),
    formatter = list(x@formatter),
    abbreviation = abbreviation_text(x)
  )
}

method(str, column_format) <- function(object, ...) {
  cli::cli_h2(S7_class(object)@name)
  print(tibble::as_tibble(object))
  invisible(object)
}

# Sets of column formats ----
#' Create a set of column formats
#'
#' Returns an S7 object that contains a list of `column_format` objects that can be used to format parameters in APA style.
#'
#' @details
#' Each [column_format()] in the list is named by the column it formats.
#' Formats are read, added, replaced, and removed with `$` (e.g.,
#' `my_formats$beta`, `my_formats$Predictor <- column_format("Predictor")`, or
#' `my_formats$beta <- NULL`), and the properties of a single format are read
#' and changed with `@` (e.g., `my_formats$p@header`). The `get_` properties
#' listed under Slots return the names, headers, formatters, and so on of all
#' the formats at once (e.g., `my_formats@get_tibble`).
#'
#' Use the object with the `column_formats` argument of [apa_flextable()],
#' [apa_format_columns()], and the table functions, or set it for every table
#' with `apa7_defaults(column_formats = my_formats)`.
#'
#' @param .data list of `column_format` objects
#' @param accuracy rounding accuracy of the formatters (e.g., `.01` for two decimals). If `NULL` (default), the `accuracy` set with [apa7_defaults()]. A format with its own `accuracy` (see [column_format()]) keeps it.
#' @param labels named character vector of variable labels, named by the
#'   variables (e.g., `c(parental_income = "Parental income", n_siblings =
#'   "Number of siblings")`), stored in the `labels` property. When these
#'   formats are set with `apa7_defaults(column_formats = )`, or given to a
#'   table function's `column_formats`, every table and note names these
#'   variables by their labels, as written. The `labels` argument of a table
#'   function adds to them and replaces them for the variables it names.
#'   `apa7_defaults(labels = )` sets them more simply.
#' @param variable_labels deprecated; use `labels`, with the variables as the
#'   names and the labels as the values
#' @param intercept_text,starred_columns deprecated, and never used. Set the
#'   label of the intercept row for all tables with
#'   `apa7_defaults(intercept_text = )`, and the columns that get stars with
#'   the `starred` argument of each table function.
#' @param custom_columns named list of [column_format()] objects that are added, or that replace the formats of the same name
#' @slot get_column_names getter for column names
#' @slot get_headers getter for column headers
#' @slot get_latex getter for column latex headers
#' @slot get_formatters getter for column formatters
#' @slot get_header_rename getter for column names with headers as names
#' @slot get_header_rename_latex getter for column names with latex headers as names
#' @slot get_tibble getter for tibble with column names, headers, latex headers, and formatters
#' @slot get_abbreviations getter for the abbreviations defined by the column formats, as a character vector of definitions named by the term defined
#'
#' @return column_formats
#' @export
#'
#' @examples
#' my_formats <- column_formats()
#' my_formats$Coefficient@formatter <- \(x) round(x, 2)
#' my_formats$Coefficient@formatter(2.214)
column_formats <- new_class(
  name = "column_formats",
  parent = class_list,
  properties = list(
    accuracy = new_property(
      name = "accuracy",
      class = class_double,
      setter = function(self, value) {
        self <- set_formats_accuracy(self, value)
        self@accuracy <- value
        self
      }
    ),
    labels = class_character,
    get_column_names = new_property(getter = \(self) {
      names(S7_data(self))
    }),
    get_headers = new_property(getter = \(self) {
      purrr::map_chr(S7_data(self), "header")
    }),
    get_latex = new_property(getter = \(self) {
      purrr::map_chr(
        S7_data(self),
        \(ap) ifelse(is.null(ap@latex), ap@name, ap@latex)
      )
    }),
    get_formatters = new_property(getter = \(self) {
      purrr::map(S7_data(self), "formatter")
    }),
    get_header_rename = new_property(getter = \(self) {
      v <- self@get_column_names
      names(v) <- self@get_headers
      v
    }),
    get_header_rename_latex = new_property(getter = \(self) {
      v <- self@get_column_names
      names(v) <- self@get_latex
      v
    }),
    get_tibble = new_property(getter = \(self) {
      tibble::tibble(
        name = self@get_column_names,
        header = self@get_headers,
        latex = self@get_latex,
        formatter = self@get_formatters
      )
    }),
    get_abbreviations = new_property(getter = \(self) {
      column_abbreviations(names(S7_data(self)), self)
    })
  ),
  constructor = function(
    .data = NULL,
    accuracy = NULL,
    labels = character(0),
    custom_columns = NULL,
    variable_labels,
    intercept_text,
    starred_columns
  ) {
    # Properties of apa7 0.2.0 that no function used
    unused <- c("intercept_text", "starred_columns")[c(!missing(intercept_text), !missing(starred_columns))]
    if (length(unused) > 0) {
      cli::cli_warn(
        c(
          "{.arg {unused}} {cli::qty(unused)}{?is/are} deprecated and {?has/have} no effect.",
          i = "Set the intercept label with {.code apa7_defaults(intercept_text = )}, and stars with the {.arg starred} argument of each table function."
        ),
        .frequency = "regularly",
        .frequency_id = "apa7_column_formats_unused"
      )
    }
    if (!missing(variable_labels)) {
      warn_renamed_arg("variable_labels", "labels", "column_formats")
      # variable_labels was named by the labels; labels is named by the
      # variables
      labels <- stats::setNames(names(variable_labels), unname(variable_labels))
    }
    if (is.null(.data)) {
      .data <- the$columns
    }
    if (is.null(accuracy)) {
      accuracy <- the$accuracy
    }
    .data <- set_formats_accuracy(.data, accuracy)

    if (!is.null(custom_columns)) {
      if (is.null(names(custom_columns))) {
        cli::cli_abort("{.arg custom_columns} must be a named list.")
      }
      .data[names(custom_columns)] <- custom_columns
    }

    S7::new_object(
      .data,
      accuracy = accuracy,
      labels = labels
    )
  }
)

method(str, column_formats) <- function(object, ...) {
  cat("<", S7_class(object)@name, ">\n", sep = "")
  cat("\tColumns\n")
  print(object@get_tibble)
  cat("\tProperties\n")
  pr <- prop_names(object)
  pr <- pr[stringr::str_starts(pr, "get_", TRUE)]
  cat(str(object = props(object, pr)))
  invisible(object)
}

method(print, column_formats) <- function(x, ...) {
  cli::cli_h2(S7_class(x)@name)
  print(x@get_tibble)
  invisible(x)
}

method(as_tibble, column_formats) <- function(x, ...) {
  x@get_tibble
}

# Setting defaults ----

#' Set defaults for apa7 package
#'
#' Sets options that apply to all apa7 tables. Settings that are not given
#' are left as they are.
#'
#' Each setting except `column_formats`, `number_formatter`, and
#' `trim_leading_zero` is stored as an R option (e.g.,
#' `apa7_defaults(page_width = "a4")` sets `options(apa7.page_width = "a4")`),
#' so it can also be set with [options()], including in an `.Rprofile` file
#' that runs at the start of every R session, before apa7 is loaded:
#'
#' | Argument | Option | Default |
#' |:---|:---|:---|
#' | `accuracy` | `apa7.accuracy` | `.01` |
#' | `font_family` | `apa7.font_family` | `"Times New Roman"` |
#' | `font_size` | `apa7.font_size` | `12` |
#' | `line_spacing` | `apa7.line_spacing` | `2` |
#' | `intercept_text` | `apa7.intercept_text` | `"Constant"` |
#' | `width_aware_padding` | `apa7.width_aware_padding` | `TRUE` |
#' | `page_width` | `apa7.page_width` | `6.5` |
#' | `landscape_width` | `apa7.landscape_width` | `NA` (from `page_width`) |
#' | `column_width` | `apa7.column_width` | `NA` (from `page_width`) |
#' | `table_width` | `apa7.table_width` | `1` |
#' | `print` | `apa7.print` | `"auto"` |
#' | `citations` | `apa7.citations` | `"auto"` |
#' | `label_attributes` | `apa7.label_attributes` | `TRUE` |
#' | `note_exclude` | `apa7.note_exclude` | `NA` (nothing) |
#' | `ci` | `apa7.ci` | `.95` |
#'
#' `column_formats`, `number_formatter`, `trim_leading_zero`, and `labels`
#' are objects that need apa7 to be loaded, so they are set only with
#' `apa7_defaults()` and last for the R session.
#'
#' When `page_width` and `table_width` are not set, a Quarto or R Markdown
#' document being rendered supplies them: its `papersize` sets the paper, and
#' apaquarto's `documentmode` sets the margins (0.75 inches on each side in
#' journal mode, `jou`, and 1.5 inches on the left in thesis mode). In
#' journal mode, which sets the text in two columns, tables are as wide as a
#' column by default, and their `font_size` is that of the text (10 points). A setting made with `apa7_defaults()` or [options()]
#' overrides the document. In Quarto's own `pdf` and `typst` formats, tables
#' are as wide as the text: the document's margins (`geometry` or `margin`)
#' are used, or Quarto's defaults, which are wider than 1 inch.
#'
#' The default column formats follow `accuracy`: changing it (with
#' `apa7_defaults()` or the `apa7.accuracy` option) changes the number of
#' decimals in tables. Setting `column_formats` without `accuracy` makes the
#' formats' own accuracy the `accuracy` setting. To give one column its own
#' number of decimals, set the `accuracy` of its [column_format()].
#'
#' @param accuracy rounding accuracy of numbers in tables (default: .01, for
#'   two decimals). Model tables such as [apa_parameters()] and [apa_anova()]
#'   use it. Descriptive tables such as [apa_descriptives()], [apa_cor()], and
#'   [apa_loadings()] have their own `digits` argument instead (`digits = 2`
#'   is the same as `accuracy = .01`).
#' @param font_family font family
#' @param font_size font size of tables and their notes, in points (default:
#'   12, or 10 in a document in apaquarto's journal mode)
#' @param line_spacing spacing between the lines of tables' headers and
#'   bodies: 2 (default) for double spacing, 1.5, or 1 for single spacing.
#'   APA style allows any of these in tables. Table notes are always
#'   single-spaced.
#' @param intercept_text label of the intercept row in regression tables (default: `"Constant"`)
#' @param column_formats a [column_formats()] object: the headers, formatters, and note definitions of table columns
#' @param number_formatter function that formats numbers that can exceed 1 in absolute value (e.g., coefficients, standard errors, and test statistics). It takes a numeric vector and `accuracy` and returns a character vector. By default, [align_chr()] with the `accuracy` setting.
#' @param trim_leading_zero function that formats numbers that cannot exceed 1 in absolute value (e.g., correlations, standardized coefficients, and *R*^2^), which APA style writes without a leading zero. By default, [align_chr()] with `trim_leading_zeros = TRUE`. Note that this is a function, unlike the `TRUE`/`FALSE` `trim_leading_zeros` argument of [align_chr()].
#' @param width_aware_padding if `TRUE` (default), [align_chr()] pads text to equal rendered width in `font_family` (when the font is installed). If `FALSE`, text is padded with one figure space per missing character.
#' @param page_width width of the text area of a portrait page, which tables
#'   fill with `table_width = "page"` (or `1`, by default): a number (in
#'   inches) or the name of a paper size, whose width less APA's 1-inch
#'   margins on each side is used (e.g., `"us-letter"` gives 6.5 inches, the
#'   default, and `"a4"` gives 6.27 inches). If not set, the width comes
#'   from the paper and margins of the document being rendered, if any (see
#'   Details). Paper sizes are those of Typst's
#'   `page` function (e.g., `"a4"`, `"a5"`, `"us-letter"`, `"us-legal"`,
#'   `"jis-b5"`); see <https://typst.app/docs/reference/layout/page/#parameters-paper>.
#' @param landscape_width width of the text area of a landscape page, in
#'   inches, which tables fill with `table_width = "landscape"`. If `NA`
#'   (default), the height of the paper named by `page_width` less 1-inch
#'   margins (9 inches for `"us-letter"` and 9.69 inches for `"a4"`). When
#'   `page_width` is a number, the paper is taken to have the proportions of
#'   letter-size paper.
#' @param column_width width of one column of a two-column page, in inches,
#'   which tables fill with `table_width = "column"`. If `NA` (default),
#'   the width of a column in apaquarto's two-column journal mode
#'   (`documentmode: jou`): the paper width less 0.75-inch margins, less a
#'   gutter of 4% between the columns, divided by 2 (3.36 inches for
#'   `"us-letter"` and 3.25 inches for `"a4"`). When `page_width` is a
#'   number, the paper is taken to be that number plus 1-inch margins.
#' @param table_width default width of tables, in any of the forms that the
#'   `table_width` argument of [apa_flextable()] takes: `1` (default) for the
#'   full width of a portrait page, a proportion of it (e.g., `.8`),
#'   `"page"`, `"landscape"`, `"column"`, or a named number (e.g.,
#'   `c(column = 1)`). In a two-column document, `table_width = "column"`
#'   makes tables as wide as a column, and a proportion given to a table
#'   function is then a proportion of the column. If not set, tables in a
#'   document in apaquarto's journal mode (`documentmode: jou`) are as wide as
#'   a column.
#' @param print how tables made by apa7 functions (see [apa7_tbl]) are
#'   displayed: `"auto"` (default) as tables in Quarto and R Markdown
#'   documents and as tibbles in the console, `"flextable"` as tables
#'   everywhere, or `"tibble"` as tibbles everywhere
#' @param citations how articles cited in table notes are written: `"auto"`
#'   (default), `"keys"`, `"text"`, or `"none"`. See [apa7_write_bib()].
#' @param labels default variable labels, a character vector named by the
#'   variables (e.g., `c(ses = "Socioeconomic status")`), stored as the
#'   `labels` property of the column formats (see [column_formats()]).
#'   `character(0)` removes them. Every table and note names these
#'   variables by their labels, as written, including in the terms of models
#'   (e.g., `ses [High]` becomes "Socioeconomic status–High"). The `labels`
#'   argument of a table function adds to them and replaces them for the
#'   variables it names.
#' @param label_attributes if `TRUE` (default), variables with a `"label"`
#'   attribute, as in data imported from SPSS, Stata, or SAS with haven, or
#'   labeled with the labelled package, are named by it, unless `labels` or
#'   the `labels` of a table function name them. If `FALSE`, the attribute is
#'   ignored.
#' @param note_exclude kinds of information to leave out of every table note:
#'   any of `"n"`, `"abbreviations"`, `"probability"`, `"methods"`, and
#'   `"citations"`, or `NA` (default) for complete notes. See the `exclude`
#'   argument of [apa_note()].
#' @param ci confidence level of the intervals in tables, notes, and text
#'   (default: .95), used where a function is not given its own `ci`. It does
#'   not change intervals computed before apa7 has them (e.g., those of
#'   metafor and logistf models, or modelbased output), the 90% interval of
#'   *RMSEA*, or the 90% intervals of equivalence tests.
#' @param reset if `TRUE`, reset all defaults (except as specified)
#'
#' @seealso [choose_options()] to be asked about the main settings one at a
#'   time, and [apa7_settings()] to list the values of all of them
#' @return the previous values of the settings that were changed (all of
#'   them with `reset = TRUE`), invisibly, as a list that restores them when
#'   passed back to `apa7_defaults()` (e.g., with [do.call()]). If
#'   `font_size`, `page_width`, or `table_width` was not set, its value is the
#'   default with a `"not_set"` attribute, so that restoring it lets the document
#'   being rendered supply it again.
#' @export
#'
#' @examples
#' old <- apa7_defaults(accuracy = .001)
#'
#' # Tables as wide as the text on A4 paper with 1-inch margins
#' apa7_defaults(page_width = "a4")
#'
#' # A two-column document: tables are as wide as a column unless a table
#' # asks for another width (e.g., table_width = "page" in apa_flextable())
#' apa7_defaults(table_width = "column")
#'
#' # Restore the earlier accuracy
#' do.call(apa7_defaults, old)
#'
#' # Default variable labels
#' apa7_defaults(labels = c(ses = "Socioeconomic status"))
#'
#' # Reset to package defaults
#' apa7_defaults(reset = TRUE)
apa7_defaults <- function(
  accuracy = NULL,
  font_family = NULL,
  font_size = NULL,
  line_spacing = NULL,
  intercept_text = NULL,
  column_formats = NULL,
  number_formatter = NULL,
  trim_leading_zero = NULL,
  width_aware_padding = NULL,
  page_width = NULL,
  landscape_width = NULL,
  column_width = NULL,
  table_width = NULL,
  print = NULL,
  citations = NULL,
  labels = NULL,
  label_attributes = NULL,
  note_exclude = NULL,
  ci = NULL,
  reset = FALSE
) {
  previous <- mark_not_set(apa7_current_defaults())

  # Settings that were not set when they were saved
  not_set <- character(0)
  for (arg in document_settings) {
    value <- get(arg)
    if (isTRUE(attr(value, "not_set", exact = TRUE))) {
      attr(value, "not_set") <- NULL
      # (Not if it was changed since, e.g., `old$font_size + 1`)
      if (identical(value, apa7_option_settings[[arg]]$default)) {
        not_set <- c(not_set, arg)
      }
      assign(arg, value)
    }
  }

  # Check values before changing anything
  if (!is.null(accuracy) && !(is.numeric(accuracy) && length(accuracy) == 1 && !is.na(accuracy) && accuracy > 0 && is.finite(accuracy))) {
    cli::cli_abort("{.arg accuracy} must be a single positive number (e.g., {.code .01}).")
  }
  if (!is.null(font_size) && !(is.numeric(font_size) && length(font_size) == 1 && !is.na(font_size) && font_size > 0 && is.finite(font_size))) {
    cli::cli_abort("{.arg font_size} must be a single positive number (points).")
  }
  if (!is.null(line_spacing) && !(is.numeric(line_spacing) && length(line_spacing) == 1 && !is.na(line_spacing) && line_spacing >= 1 && is.finite(line_spacing))) {
    cli::cli_abort("{.arg line_spacing} must be a single number of at least 1 (e.g., 1 for single spacing or 2 for double spacing).")
  }
  for (arg in c("font_family", "intercept_text")) {
    value <- get(arg)
    if (!is.null(value) && !(is.character(value) && length(value) == 1 && !is.na(value))) {
      cli::cli_abort("{.arg {arg}} must be a single character string.")
    }
  }
  if (!is.null(width_aware_padding) && !(isTRUE(width_aware_padding) || isFALSE(width_aware_padding))) {
    cli::cli_abort("{.arg width_aware_padding} must be {.code TRUE} or {.code FALSE}.")
  }
  if (!is.null(page_width)) {
    page_text_width(page_width)
  }
  for (arg in c("landscape_width", "column_width")) {
    value <- get(arg)
    if (!is.null(value) && !(length(value) == 1 && (is.na(value) || (is.numeric(value) && value > 0 && is.finite(value))))) {
      cli::cli_abort("{.arg {arg}} must be a single positive number (inches), or {.code NA} to compute it from {.arg page_width}.")
    }
  }
  if (!is.null(table_width)) {
    resolve_table_width(table_width)
  }
  if (!is.null(print) && !(is.character(print) && length(print) == 1 && print %in% c("auto", "flextable", "tibble"))) {
    cli::cli_abort("{.arg print} must be {.val auto}, {.val flextable}, or {.val tibble}.")
  }
  if (!is.null(citations)) {
    citations_mode(citations)
  }
  if (!is.null(note_exclude)) {
    note_exclude_kinds(note_exclude)
  }
  if (!is.null(ci) && !(is.numeric(ci) && length(ci) == 1 && isTRUE(ci > 0 && ci < 1))) {
    cli::cli_abort("{.arg ci} must be a single number between 0 and 1 (e.g., {.code .99}).")
  }
  if (!is.null(column_formats) && !is_column_formats(column_formats)) {
    cli::cli_abort(c(
      "{.arg column_formats} must be a {.fn column_formats} object, not {.obj_type_friendly {column_formats}}.",
      i = "To change one format, change it in the set: {.code my_formats <- column_formats()}, {.code my_formats$p <- column_format(\"p\")}, and then {.code apa7_defaults(column_formats = my_formats)}."
    ))
  }
  for (arg in c("number_formatter", "trim_leading_zero")) {
    value <- get(arg)
    if (!is.null(value) && !is.function(value)) {
      cli::cli_abort("{.arg {arg}} must be a function, not {.obj_type_friendly {value}}.")
    }
  }
  check_labels(labels)
  if (!is.null(label_attributes) && !(isTRUE(label_attributes) || isFALSE(label_attributes))) {
    cli::cli_abort("{.arg label_attributes} must be {.code TRUE} or {.code FALSE}.")
  }

  if (reset) {
    options(stats::setNames(
      rep(list(NULL), length(apa7_option_settings)),
      purrr::map_chr(apa7_option_settings, "option")
    ))
    the$column_formats <- column_formats()
    the$number_formatter <- default_number_formatter
    the$trim_leading_zero <- default_trim_leading_zero
    the$pvalue_formatter <- default_pvalue_formatter
  }

  settings <- list(
    accuracy = accuracy,
    font_family = font_family,
    font_size = font_size,
    line_spacing = line_spacing,
    intercept_text = intercept_text,
    width_aware_padding = width_aware_padding,
    page_width = page_width,
    landscape_width = landscape_width,
    column_width = column_width,
    table_width = table_width,
    print = print,
    citations = citations,
    label_attributes = label_attributes,
    note_exclude = note_exclude,
    ci = ci
  )
  for (name in names(settings)) {
    if (!is.null(settings[[name]])) {
      value <- if (!(name %in% not_set)) settings[[name]]
      options(stats::setNames(list(value), apa7_option_settings[[name]]$option))
    }
  }
  if (!is.null(column_formats)) {
    # The formats' accuracy becomes the accuracy setting, unless accuracy is
    # also given (then the formats follow it)
    if (is.null(accuracy) && length(column_formats@accuracy) == 1) {
      options(apa7.accuracy = column_formats@accuracy)
    }
    the$column_formats <- column_formats
  }
  if (!is.null(labels)) {
    the$column_formats@labels <- labels
  }
  if (!is.null(number_formatter)) {
    the$number_formatter <- number_formatter
  }
  if (!is.null(trim_leading_zero)) {
    the$trim_leading_zero <- trim_leading_zero
  }

  given <- names(previous)[!vapply(
    list(
      accuracy = accuracy, font_family = font_family, font_size = font_size,
      line_spacing = line_spacing, intercept_text = intercept_text,
      column_formats = column_formats, number_formatter = number_formatter,
      trim_leading_zero = trim_leading_zero, width_aware_padding = width_aware_padding,
      page_width = page_width, landscape_width = landscape_width,
      column_width = column_width, table_width = table_width,
      print = print, citations = citations, labels = labels,
      label_attributes = label_attributes, note_exclude = note_exclude,
      ci = ci
    )[names(previous)],
    is.null,
    logical(1)
  )]
  changed <- if (reset) names(previous) else given
  invisible(previous[changed])
}

# Renamed arguments ----

#' Warn about a renamed argument
#'
#' @param old,new old and new argument names
#' @param fn function name
#' @noRd
warn_renamed_arg <- function(old, new, fn, call = rlang::caller_env()) {
  cli::cli_warn(
    "The {.arg {old}} argument of {.fn {fn}} is deprecated. Use {.arg {new}} instead.",
    call = call,
    .frequency = "regularly",
    .frequency_id = paste0("apa7_", fn, "_", old)
  )
}

# Package settings (the) ----
the <- new.env(parent = emptyenv())
the$accuracy <- .01
the$intercept_text <- "Constant"
the$font_family <- "Times New Roman"
the$font_size <- 12
the$line_spacing <- 2
the$page_width <- 6.5
# Pad to equal rendered width in the$font_family (see num_pad)
the$width_aware_padding <- TRUE
# accuracy, intercept_text, font_family, font_size, line_spacing, page_width,
# and width_aware_padding are replaced when the package is loaded by active bindings that read the
# apa7.* options (see bind_option_settings())
# Superscripts and subscripts are drawn smaller than the base text. Word draws
# them at about 2/3 of the font size; browsers at about 0.83.
the$script_scale <- 2 / 3
default_number_formatter <- function(x, accuracy = the$accuracy, ...) {
  align_chr(x, accuracy = accuracy, ...)
}
the$number_formatter <- default_number_formatter

the$sci_number_formatter <- \(x, digits = 2, ...) {
  # (Text is formatted already)
  if (is.character(x)) {
    return(x)
  }
  sci_md(x, digits = digits, align = TRUE)
}
# Ratios and their intervals: scientific notation only for numbers that would
# round to 0 or that have more than three digits before the decimal point
ratio_md <- function(x, digits = 2) {
  # (Text is formatted already)
  if (is.character(x)) {
    return(x)
  }
  sci_md(x, digits = digits, lb = 0.5 * 10^-digits, ub = 999.5, align = TRUE)
}
default_pvalue_formatter <- function(x, accuracy = the$accuracy, ...) {
  max_digits <- 3
  min_digits <- round(-log10(accuracy))
  if (max_digits < min_digits) {
    max_digits <- min_digits
  }
  align_chr(
    apa_p(
      x,
      markdown = TRUE,
      min_digits = min_digits,
      max_digits = max_digits,
      ...
    ),
    format_numeric_character = FALSE
  )
}
the$pvalue_formatter <- default_pvalue_formatter

# (Proportions of exactly 0 or 1 are not counts, so they keep their decimals)
default_trim_leading_zero <- function(x, accuracy = the$accuracy, format_integers = TRUE, ...) {
  align_chr(x, accuracy = accuracy, trim_leading_zeros = TRUE, format_integers = format_integers, ...)
}
the$trim_leading_zero <- default_trim_leading_zero
# (From labels.R, which loads first)
the$variable_name_formatter <- variable_name_formatter

# The column formats call the current setting rather than a copy of the
# default, so that apa7_defaults(number_formatter = , trim_leading_zero = )
# changes the tables. The accuracy setter of column_formats rewrites the
# `accuracy` default of these wrappers, which pass it on.
number_formatter_setting <- function(x, accuracy = the$accuracy, ...) {
  the$number_formatter(x, accuracy = accuracy, ...)
}
trim_leading_zero_setting <- function(x, accuracy = the$accuracy, ...) {
  the$trim_leading_zero(x, accuracy = accuracy, ...)
}

the$summary_functions <- list(
  IQR = IQR,
  `Interquartile Range` = IQR,
  Kurtosis = psych::kurtosi,
  MAD = mad,
  `Median Absolute Deviation` = mad,
  M = mean,
  Mean = mean,
  Med = median,
  Median = median,
  n = function(x) sum(!is.na(x)),
  N = function(x) sum(!is.na(x)),
  Range = range,
  SD = sd,
  Skewness = psych::skew,
  Var = var,
  Variance = var
)

# Formats of each column ----
the$columns <- list(
  alpha = column_format(
    name = "alpha",
    header = "&alpha;",
    latex = "$\\alpha$",
    formatter = trim_leading_zero_setting
  ),
  AIC = column_format(
    name = "AIC",
    header = "*AIC*",
    latex = "$AIC$",
    formatter = number_formatter_setting,
    abbreviation = "Akaike information criterion"
  ),
  AICc = column_format(
    name = "AICc",
    header = "*AICc*",
    latex = "$AICc$",
    formatter = number_formatter_setting,
    abbreviation = "corrected Akaike information criterion"
  ),
  AIC_wt = column_format(
    name = "AIC_wt",
    header = "*AIC* weight",
    latex = "$AIC$ weight",
    formatter = number_formatter_setting
  ),
  AICc_wt = column_format(
    name = "AICc_wt",
    header = "*AICc* weight",
    latex = "$AICc$ weight",
    formatter = number_formatter_setting
  ),
  B = column_format(
    name = "B",
    header = "*B*",
    latex = "$B$",
    formatter = number_formatter_setting
  ),
  b = column_format(
    name = "b",
    header = "*b*",
    latex = "$b$",
    formatter = number_formatter_setting
  ),
  beta = column_format(
    name = "beta",
    header = "&beta;",
    latex = "$\\beta$",
    formatter = trim_leading_zero_setting
  ),
  BF = column_format(
    name = "BF",
    header = "BF~10~",
    latex = "$BF_{10}$",
    formatter = the$sci_number_formatter,
    abbreviation = c(BF = "Bayes factor")
  ),
  BIC = column_format(
    name = "BIC",
    header = "*BIC*",
    latex = "$BIC$",
    formatter = number_formatter_setting,
    abbreviation = "Bayesian information criterion"
  ),
  BICc = column_format(
    name = "BICc",
    header = "*BICc*",
    latex = "$BICc$",
    formatter = number_formatter_setting,
    abbreviation = "corrected Bayesian information criterion"
  ),
  BIC_wt = column_format(
    name = "BIC_wt",
    header = "*BIC* weight",
    latex = "$BIC$ weight",
    formatter = number_formatter_setting
  ),
  Chi2 = column_format(
    name = "Chi2",
    header = "*&chi;*^2^",
    latex = "$\\chi^2$",
    formatter = number_formatter_setting
  ),
  `Chi2 value` = column_format(
    name = "Chi2 value",
    header = "*&chi;*^2^",
    latex = "$\\chi^2$",
    formatter = number_formatter_setting
  ),
  Chi2_df = column_format(
    name = "Chi2_df",
    header = "*df*",
    latex = "$df$",
    formatter = number_formatter_setting
  ),
  chisq = column_format(
    name = "chisq",
    header = "*&chi;*^2^",
    latex = "$\\chi^2$",
    formatter = number_formatter_setting
  ),
  Chisq = column_format(
    name = "Chisq",
    header = "*&chi;*^2^",
    latex = "$\\chi^2$",
    formatter = number_formatter_setting
  ),
  Median = column_format(
    name = "Median",
    header = "*Mdn*",
    latex = "$Mdn$",
    formatter = number_formatter_setting,
    abbreviation = "posterior median"
  ),
  WAIC = column_format(
    name = "WAIC",
    header = "WAIC",
    latex = "WAIC",
    formatter = number_formatter_setting,
    abbreviation = "widely applicable information criterion"
  ),
  LOOIC = column_format(
    name = "LOOIC",
    header = "LOOIC",
    latex = "LOOIC",
    formatter = number_formatter_setting,
    abbreviation = "leave-one-out information criterion"
  ),
  ESS_tail = column_format(
    name = "ESS_tail",
    header = "*ESS*~tail~",
    latex = "$ESS_{tail}$",
    formatter = \(x, ...) align_chr(round(x), accuracy = 1),
    abbreviation = "tail effective sample size"
  ),
  ESS_bulk = column_format(
    name = "ESS_bulk",
    header = "*ESS*~bulk~",
    latex = "$ESS_{bulk}$",
    formatter = \(x, ...) align_chr(round(x), accuracy = 1),
    abbreviation = "bulk effective sample size"
  ),
  ESS = column_format(
    name = "ESS",
    header = "*ESS*",
    latex = "$ESS$",
    formatter = \(x, ...) align_chr(round(x), accuracy = 1),
    abbreviation = "effective sample size"
  ),
  ELPD = column_format(
    name = "ELPD",
    header = "ELPD",
    latex = "ELPD",
    formatter = number_formatter_setting,
    abbreviation = "expected log pointwise predictive density (leave-one-out)"
  ),
  ELPD_diff = column_format(
    name = "ELPD_diff",
    header = "&Delta;ELPD",
    latex = "$\\Delta$ELPD",
    formatter = number_formatter_setting,
    abbreviation = "difference in ELPD from the best model"
  ),
  ELPD_diff_SE = column_format(
    name = "ELPD_diff_SE",
    header = "*SE*~&Delta;ELPD~",
    latex = "$SE_{\\Delta \\text{ELPD}}$",
    formatter = number_formatter_setting,
    abbreviation = "standard error of the difference in ELPD"
  ),
  p_Chi2 = column_format(
    name = "p_Chi2",
    header = "*p*",
    latex = "$p$",
    formatter = the$pvalue_formatter
  ),
  CFI = column_format(
    name = "CFI",
    header = "CFI",
    latex = "CFI",
    formatter = trim_leading_zero_setting,
    abbreviation = "comparative fit index"
  ),
  CI = column_format(
    name = "CI",
    header = "{round(ci * 100, 2)}% CI",
    latex = "{round(ci * 100, 2)}\\% CI",
    formatter = \(l, u, accuracy = the$accuracy, ...) {
      ci_md(
        align_chr(l, accuracy = accuracy, ...),
        align_chr(u, accuracy = accuracy, ...),
        missing = is.na(l) | is.na(u)
      )
    },
    abbreviation = c(CI = "confidence interval")
  ),
  CI_high = column_format(
    name = "CI_high",
    header = "UL",
    latex = "UL",
    formatter = number_formatter_setting,
    abbreviation = "upper limit"
  ),
  CI_low = column_format(
    name = "CI_low",
    header = "LL",
    latex = "LL",
    formatter = number_formatter_setting,
    abbreviation = "lower limit"
  ),
  CI_percent = column_format(
    name = "CI_percent",
    header = "{p}% CI",
    latex = "{p}\\% CI",
    formatter = function(x, accuracy = the$accuracy) {
      x_split <- stringr::str_replace_all(
        x,
        c(`\\[` = "", `\\]` = "")
      ) |>
        stringr::str_split_fixed(",", n = 2)
      lb <- x_split[, 1] |> align_chr(accuracy = accuracy)
      ub <- x_split[, 2] |> align_chr(accuracy = accuracy)
      x_new <- paste0("[", lb, ", ", ub, "]")
      x_new[nchar(x) == 0 | is.na(x) | x == ""] <- NA
      x_new
    },
    abbreviation = c(CI = "confidence interval")
  ),
  cohens_d = column_format(
    name = "cohens_d",
    header = "Cohen's *d*",
    latex = "Cohen's $d$",
    formatter = number_formatter_setting
  ),
  Cohens_d = column_format(
    name = "Cohens_d",
    header = "Cohen's *d*",
    latex = "Cohen's $d$",
    formatter = number_formatter_setting
  ),
  Coefficient = column_format(
    name = "Coefficient",
    header = "*B*",
    latex = "$B$",
    formatter = number_formatter_setting
  ),
  Coefficient_SE = column_format(
    name = "Coefficient_SE",
    header = "*B* (*SE*)",
    latex = "$B$ ($SE$)",
    formatter = \(x, ...) x
  ),
  Coefficient_CI = column_format(
    name = "Coefficient_CI",
    header = "*B* [95% CI]",
    latex = "$B$ [95\\% CI]",
    formatter = \(x, ...) x
  ),
  Cohens_g = column_format(
    name = "Cohens_g",
    header = "Cohen's *g*",
    latex = "Cohen's $g$",
    formatter = trim_leading_zero_setting
  ),
  Cohens_w = column_format(
    name = "Cohens_w",
    header = "Cohen's *w*",
    latex = "Cohen's $w$",
    formatter = number_formatter_setting
  ),
  Cramers_v = column_format(
    name = "Cramers_v",
    header = "Cram\u00E9r's *V*",
    latex = "Cram\u00E9r's $V$",
    formatter = trim_leading_zero_setting
  ),
  cronbach = column_format(
    name = "cronbach",
    header = "Cronbach's &alpha;",
    latex = "Cronbach's $\\alpha$",
    formatter = trim_leading_zero_setting
  ),
  d_av = column_format(
    name = "d_av",
    header = "*d*~av~",
    latex = "$d_{\\text{av}}$",
    formatter = number_formatter_setting
  ),
  d_z = column_format(
    name = "d_z",
    header = "*d*~z~",
    latex = "$d_{\\text{z}}$",
    formatter = number_formatter_setting
  ),
  d_rm = column_format(
    name = "d_rm",
    header = "*d*~rm~",
    latex = "$d_{\\text{rm}}$",
    formatter = number_formatter_setting
  ),
  g_av = column_format(
    name = "g_av",
    header = "*g*~av~",
    latex = "$g_{\\text{av}}$",
    formatter = number_formatter_setting
  ),
  g_z = column_format(
    name = "g_z",
    header = "*g*~z~",
    latex = "$g_{\\text{z}}$",
    formatter = number_formatter_setting
  ),
  g_rm = column_format(
    name = "g_rm",
    header = "*g*~rm~",
    latex = "$g_{\\text{rm}}$",
    formatter = number_formatter_setting
  ),
  deltaR2 = column_format(
    name = "deltaR2",
    header = "&Delta;*R*^2^",
    latex = "$\\Delta R^2$",
    formatter = trim_leading_zero_setting,
    abbreviation = "change in *R*^2^"
  ),
  deltaR2_conditional = column_format(
    name = "deltaR2_conditional",
    header = "&Delta;*R*^2^~conditional~",
    latex = "$\\Delta R^2_{\\text{conditional}}$",
    formatter = trim_leading_zero_setting,
    abbreviation = "change in *R*^2^~conditional~"
  ),
  deltaAIC = column_format(
    name = "deltaAIC",
    header = "&Delta;*AIC*",
    latex = "$\\Delta AIC$",
    formatter = number_formatter_setting
  ),
  deltaBIC = column_format(
    name = "deltaBIC",
    header = "&Delta;*BIC*",
    latex = "$\\Delta BIC$",
    formatter = number_formatter_setting
  ),
  deltachi2 = column_format(
    name = "deltachi2",
    header = "&Delta;&chi;^2^",
    latex = "$\\Delta \\chi^2$",
    formatter = number_formatter_setting
  ),
  df = column_format(
    name = "df",
    header = "*df*",
    latex = "$df$",
    formatter = number_formatter_setting
  ),
  edf = column_format(
    name = "edf",
    header = "*edf*",
    latex = "$edf$",
    formatter = number_formatter_setting,
    abbreviation = "effective degrees of freedom"
  ),
  df_diff = column_format(
    name = "df_diff",
    header = "&Delta;*df*",
    latex = "$\\Delta df$",
    formatter = number_formatter_setting
  ),
  df_error = column_format(
    name = "df",
    header = "*df*",
    latex = "$df$",
    formatter = number_formatter_setting
  ),
  eta2 = column_format(
    name = "eta2",
    header = "*&eta;*^2^",
    latex = "$\\eta^2$",
    formatter = trim_leading_zero_setting,
    abbreviation = "eta squared"
  ),
  Eta2 = column_format(
    name = "eta2",
    header = "*&eta;*^2^",
    latex = "$\\eta^2$",
    formatter = trim_leading_zero_setting,
    abbreviation = "eta squared"
  ),
  Eta2_partial = column_format(
    name = "Eta2_partial",
    header = "*&eta;*^2^~p~",
    latex = "$\\eta^2_p$",
    formatter = trim_leading_zero_setting,
    abbreviation = "partial eta squared"
  ),
  Eta2_generalized = column_format(
    name = "Eta2_generalized",
    header = "*&eta;*^2^~G~",
    latex = "$\\eta^2_G$",
    formatter = trim_leading_zero_setting,
    abbreviation = paste0("generalized eta squared ", cite("olejnikGeneralizedEtaOmega2003"))
  ),
  Epsilon2 = column_format(
    name = "Epsilon2",
    header = "*&epsilon;*^2^",
    latex = "$\\epsilon^2$",
    formatter = trim_leading_zero_setting,
    abbreviation = "epsilon squared"
  ),
  Epsilon2_partial = column_format(
    name = "Epsilon2_partial",
    header = "*&epsilon;*^2^~p~",
    latex = "$\\epsilon^2_p$",
    formatter = trim_leading_zero_setting,
    abbreviation = "partial epsilon squared"
  ),
  Exp_Coefficient = column_format(
    name = "Exp_Coefficient",
    header = "Exp(*B*)",
    latex = "Exp($B$)",
    formatter = \(x, digits = 2, ...) ratio_md(x, digits = digits),
    abbreviation = "exponentiated coefficient"
  ),
  Exp_CI = column_format(
    name = "Exp_CI",
    header = "{round(ci * 100, 2)}% CI for Exp(*B*)",
    latex = "{round(ci * 100, 2)}\\% CI for Exp($B$)",
    formatter = \(l, u, digits = 2, ...) {
      ci_md(
        ratio_md(l, digits = digits),
        ratio_md(u, digits = digits),
        missing = is.na(l) | is.na(u)
      )
    },
    abbreviation = c(CI = "confidence interval")
  ),
  `F` = column_format(
    name = "F",
    header = "*F*",
    latex = "$F$",
    formatter = number_formatter_setting
  ),
  m = column_format(
    name = "m",
    header = "*m*",
    latex = "$m$",
    formatter = number_formatter_setting
  ),
  M = column_format(
    name = "M",
    header = "*M*",
    latex = "$M$",
    formatter = number_formatter_setting
  ),
  Mean = column_format(
    name = "Mean",
    header = "*Mean*",
    latex = "$Mean$",
    formatter = number_formatter_setting
  ),
  Mdn = column_format(
    name = "Mdn",
    header = "*Mdn*",
    latex = "$Mdn$",
    formatter = number_formatter_setting
  ),
  n = column_format(
    name = "n",
    header = "*n*",
    latex = "$n$",
    formatter = number_formatter_setting
  ),
  N = column_format(
    name = "N",
    header = "*N*",
    latex = "$N$",
    formatter = number_formatter_setting
  ),
  NFI = column_format(
    name = "NFI",
    header = "NFI",
    latex = "NFI",
    formatter = trim_leading_zero_setting,
    abbreviation = "normed fit index"
  ),
  omega = column_format(
    name = "omega",
    header = "&omega;",
    latex = "$\\omega$",
    formatter = trim_leading_zero_setting
  ),
  Omega2 = column_format(
    name = "Omega2",
    header = "*&omega;*^2^",
    latex = "$\\omega^2$",
    formatter = trim_leading_zero_setting,
    abbreviation = "omega squared"
  ),
  Omega2_partial = column_format(
    name = "Omega2_partial",
    header = "*&omega;*^2^~p~",
    latex = "$\\omega^2_p$",
    formatter = trim_leading_zero_setting,
    abbreviation = "partial omega squared"
  ),
  Mean_Square = column_format(
    name = "Mean_Square",
    header = "*MS*",
    latex = "$MS$",
    formatter = number_formatter_setting
  ),
  p = column_format(
    name = "p",
    header = "*p*",
    latex = "$p$",
    formatter = the$pvalue_formatter
  ),
  Parameter = column_format(
    name = "Parameter",
    header = "Variable",
    latex = "Variable",
    formatter = the$variable_name_formatter
  ),
  pd = column_format(
    name = "pd",
    header = "*pd*",
    latex = "$pd$",
    formatter = \(x, ...) align_chr(x, accuracy = .001, trim_leading_zeros = TRUE, format_integers = TRUE),
    abbreviation = "probability of direction"
  ),
  Pillai = column_format(
    name = "Pillai",
    header = "*V*",
    latex = "$V$",
    formatter = number_formatter_setting,
    abbreviation = paste0("Pillai's trace ", cite("pillaiNewTestCriteria1955"))
  ),
  ROPE_Percentage = column_format(
    name = "ROPE_Percentage",
    header = "% in ROPE",
    latex = "\\% in ROPE",
    formatter = \(x, ...) align_chr(100 * x, accuracy = .1, format_integers = TRUE),
    abbreviation = c(ROPE = "region of practical equivalence")
  ),
  Rhat = column_format(
    name = "Rhat",
    header = "*R\u0302*",
    latex = "$\\hat{R}$",
    formatter = \(x, ...) align_chr(x, accuracy = .01, format_integers = TRUE),
    abbreviation = "potential scale reduction factor"
  ),
  Wilks = column_format(
    name = "Wilks",
    header = "*&Lambda;*",
    latex = "$\\Lambda$",
    formatter = trim_leading_zero_setting,
    abbreviation = paste0("Wilks's lambda ", cite("wilksCertainGeneralizationsAnalysis1932"))
  ),
  Hotelling_Lawley = column_format(
    name = "Hotelling_Lawley",
    header = "*T*",
    latex = "$T$",
    formatter = number_formatter_setting,
    abbreviation = paste0("Hotelling", intToUtf8(8211), "Lawley trace")
  ),
  QIC = column_format(
    name = "QIC",
    header = "*QIC*",
    latex = "$QIC$",
    formatter = number_formatter_setting,
    abbreviation = paste0("quasi-likelihood under the independence model criterion ", cite("panAkaikesInformationCriterion2001"))
  ),
  QICu = column_format(
    name = "QICu",
    header = "*QIC*~u~",
    latex = "$QIC_u$",
    formatter = number_formatter_setting,
    abbreviation = "QIC without its penalty for the working correlation (for comparing mean models)"
  ),
  CIC = column_format(
    name = "CIC",
    header = "*CIC*",
    latex = "$CIC$",
    formatter = number_formatter_setting,
    abbreviation = "correlation information criterion"
  ),
  Roy = column_format(
    name = "Roy",
    header = "*&Theta;*",
    latex = "$\\Theta$",
    formatter = number_formatter_setting,
    abbreviation = "Roy's largest root"
  ),
  phi = column_format(
    name = "phi",
    header = "&phi;",
    latex = "$\\phi$",
    formatter = trim_leading_zero_setting
  ),
  Phi = column_format(
    name = "Phi",
    header = "&Phi;",
    latex = "$\\Phi$",
    formatter = number_formatter_setting
  ),
  r = column_format(
    name = "r",
    header = "*r*",
    latex = "$r$",
    formatter = trim_leading_zero_setting
  ),
  r_rank_biserial = column_format(
    name = "r_rank_biserial",
    header = "*r*~rb~",
    latex = "$r_{\\text{rb}}$",
    formatter = trim_leading_zero_setting,
    abbreviation = "rank-biserial correlation"
  ),
  rank_epsilon_squared = column_format(
    name = "rank_epsilon_squared",
    header = "*&epsilon;*^2^~R~",
    latex = "$\\epsilon^2_R$",
    formatter = trim_leading_zero_setting,
    abbreviation = "rank epsilon squared"
  ),
  rank_eta_squared = column_format(
    name = "rank_eta_squared",
    header = "*&eta;*^2^~H~",
    latex = "$\\eta^2_H$",
    formatter = trim_leading_zero_setting,
    abbreviation = "rank eta squared"
  ),
  rho = column_format(
    name = "rho",
    header = "&rho;",
    latex = "$\\rho$",
    formatter = trim_leading_zero_setting,
    abbreviation = "Spearman's rank correlation"
  ),
  R2 = column_format(
    name = "R2",
    header = "*R*^2^",
    latex = "$R^2$",
    formatter = trim_leading_zero_setting
  ),
  R1 = column_format(
    name = "R1",
    header = "*R*^1^",
    latex = "$R^1$",
    formatter = trim_leading_zero_setting,
    abbreviation = paste0(
      "Koenker",
      intToUtf8(8211),
      "Machado goodness of fit ",
      cite("koenkerGoodnessFitRelated1999")
    )
  ),
  Concordance = column_format(
    name = "Concordance",
    header = "*C*",
    latex = "$C$",
    formatter = trim_leading_zero_setting,
    abbreviation = paste0("concordance index ", cite("harrellEvaluatingYieldMedical1982"))
  ),
  R2_adjusted = column_format(
    name = "R2_adjusted",
    header = "adj*R*^2^",
    latex = "$\\text{adj}R^2$",
    formatter = trim_leading_zero_setting
  ),
  R2_conditional = column_format(
    name = "R2_conditional",
    header = "*R*^2^~conditional~",
    latex = "$R^2_{\\text{conditional}}$",
    formatter = trim_leading_zero_setting,
    abbreviation = "variance explained by fixed and random effects"
  ),
  R2_marginal = column_format(
    name = "R2_marginal",
    header = "*R*^2^~marginal~",
    latex = "$R^2_{\\text{marginal}}$",
    formatter = trim_leading_zero_setting,
    abbreviation = "variance explained by fixed effects"
  ),
  R2_within = column_format(
    name = "R2_within",
    header = "*R*^2^~within~",
    latex = "$R^2_{\\text{within}}$",
    formatter = trim_leading_zero_setting,
    abbreviation = "variance within the fixed-effect groups explained by the predictors"
  ),
  R2_within_adjusted = column_format(
    name = "R2_within_adjusted",
    header = "adj*R*^2^~within~",
    latex = "$\\text{adj}R^2_{\\text{within}}$",
    formatter = trim_leading_zero_setting,
    abbreviation = "adjusted within *R*^2^"
  ),
  Hedges_g = column_format(
    name = "Hedges_g",
    header = "Hedges' *g*",
    latex = "Hedges' $g$",
    formatter = number_formatter_setting
  ),
  Odds_ratio = column_format(
    name = "Odds_ratio",
    header = "*OR*",
    latex = "$OR$",
    formatter = number_formatter_setting,
    abbreviation = "odds ratio"
  ),
  Kendalls_W = column_format(
    name = "Kendalls_W",
    header = "Kendall's *W*",
    latex = "Kendall's $W$",
    formatter = trim_leading_zero_setting
  ),
  Xi = column_format(
    name = "Xi",
    header = "*&xi;*",
    latex = "$\\xi$",
    formatter = trim_leading_zero_setting,
    abbreviation = "explanatory measure of effect size"
  ),
  AKP = column_format(
    name = "AKP",
    header = "*d*~R~",
    latex = "$d_R$",
    formatter = number_formatter_setting,
    abbreviation = "robust standardized difference"
  ),
  Mt = column_format(
    name = "Mt",
    header = "*M*~t~",
    latex = "$M_t$",
    formatter = number_formatter_setting,
    abbreviation = "trimmed mean"
  ),
  h2 = column_format(
    name = "h2",
    header = "*h*^2^",
    latex = "$h^2$",
    formatter = trim_leading_zero_setting,
    abbreviation = "communality"
  ),
  Std_Loading = column_format(
    name = "Std_Loading",
    header = "&lambda;",
    latex = "$\\lambda$",
    formatter = trim_leading_zero_setting,
    abbreviation = "standardized factor loading"
  ),
  u2 = column_format(
    name = "u2",
    header = "*u*^2^",
    latex = "$u^2$",
    formatter = trim_leading_zero_setting,
    abbreviation = "uniqueness"
  ),
  Complexity = column_format(
    name = "Complexity",
    header = "Complexity",
    latex = "Complexity",
    formatter = number_formatter_setting,
    abbreviation = "Hofmann's complexity index"
  ),
  FMI = column_format(
    name = "FMI",
    header = "*FMI*",
    latex = "$FMI$",
    formatter = trim_leading_zero_setting,
    abbreviation = "fraction of missing information"
  ),
  ICC = column_format(
    name = "ICC",
    header = "ICC",
    latex = "ICC",
    formatter = trim_leading_zero_setting,
    abbreviation = "intraclass correlation coefficient"
  ),
  RMSE = column_format(
    name = "RMSE",
    header = "*RMSE*",
    latex = "$RMSE$",
    formatter = number_formatter_setting,
    abbreviation = "root mean square error"
  ),
  RMSEA = column_format(
    name = "RMSEA",
    header = "RMSEA",
    latex = "RMSEA",
    formatter = trim_leading_zero_setting,
    abbreviation = "root mean square error of approximation"
  ),
  SRMR = column_format(
    name = "SRMR",
    header = "SRMR",
    latex = "SRMR",
    formatter = trim_leading_zero_setting,
    abbreviation = "standardized root mean square residual"
  ),
  TLI = column_format(
    name = "TLI",
    header = "TLI",
    latex = "TLI",
    formatter = trim_leading_zero_setting,
    abbreviation = "Tucker\u2013Lewis index"
  ),
  s = column_format(
    name = "s",
    header = "*s*",
    latex = "$s$",
    formatter = number_formatter_setting
  ),
  SD = column_format(
    name = "SD",
    header = "*SD*",
    latex = "$SD$",
    formatter = number_formatter_setting
  ),
  SE = column_format(
    name = "SE",
    header = "*SE*",
    latex = "$SE$",
    formatter = number_formatter_setting
  ),
  Sum_Squares = column_format(
    name = "Sum_Squares",
    header = "*SS*",
    latex = "$SS$",
    formatter = number_formatter_setting
  ),
  SE_B = column_format(
    name = "SE_B",
    header = "*SE_B*",
    latex = "$SE~B$",
    formatter = number_formatter_setting
  ),
  Sigma = column_format(
    name = "Sigma",
    header = "&sigma;~*e*~",
    latex = "$\\sigma_{e}$",
    formatter = number_formatter_setting,
    abbreviation = "residual standard deviation"
  ),
  rho_sensitivity = column_format(
    name = "rho_sensitivity",
    header = "*&rho;*",
    latex = "$\\rho$",
    formatter = \(x, accuracy = NULL, ...) {
      align_chr(x, accuracy = accuracy, trim_leading_zeros = TRUE, format_integers = TRUE)
    },
    abbreviation = "correlation between the residuals of the mediator and outcome models"
  ),
  R2_residual_product = column_format(
    name = "R2_residual_product",
    header = "Residual *R*^2^ product",
    latex = "Residual $R^2$ product",
    formatter = \(x, accuracy = NULL, ...) {
      align_chr(x, accuracy = accuracy, trim_leading_zeros = TRUE, format_integers = TRUE)
    },
    abbreviation = c(
      "residual *R*^2^ product" = "product of the proportions of the residual variance of the mediator and of the outcome that the confounder would explain"
    )
  ),
  R2_total_product = column_format(
    name = "R2_total_product",
    header = "Total *R*^2^ product",
    latex = "Total $R^2$ product",
    formatter = \(x, accuracy = NULL, ...) {
      align_chr(x, accuracy = accuracy, trim_leading_zeros = TRUE, format_integers = TRUE)
    },
    abbreviation = c(
      "total *R*^2^ product" = "product of the proportions of their total variance"
    )
  ),
  Sigma_robust = column_format(
    name = "Sigma_robust",
    header = "*s*~robust~",
    latex = "$s_{\\text{robust}}$",
    formatter = number_formatter_setting,
    abbreviation = "robust residual scale"
  ),
  kappa = column_format(
    name = "kappa",
    header = "&kappa;",
    latex = "$\\kappa$",
    formatter = trim_leading_zero_setting
  ),
  # (Not "Difference", the header of other tables' columns)
  Mean_difference = column_format(
    name = "Mean_difference",
    header = "*M*~diff~",
    latex = "$M_{\\text{diff}}$",
    formatter = number_formatter_setting,
    abbreviation = "mean difference"
  ),
  p_equivalence = column_format(
    name = "p_equivalence",
    header = "*p*~equiv~",
    latex = "$p_{\\text{equiv}}$",
    formatter = the$pvalue_formatter
  ),
  SMD = column_format(
    name = "SMD",
    header = "*SMD*",
    latex = "$SMD$",
    formatter = number_formatter_setting,
    abbreviation = "standardized mean difference"
  ),
  V_ratio = column_format(
    name = "V_ratio",
    header = "*VR*",
    latex = "$VR$",
    formatter = number_formatter_setting,
    abbreviation = "ratio of variances"
  ),
  KS = column_format(
    name = "KS",
    header = "*KS*",
    latex = "$KS$",
    formatter = trim_leading_zero_setting,
    abbreviation = "Kolmogorov\u2013Smirnov statistic"
  ),
  Std_Coefficient = column_format(
    name = "Std_Coefficient",
    header = "&beta;",
    latex = "$\\beta$",
    formatter = trim_leading_zero_setting,
    abbreviation = "standardized coefficient"
  ),
  Std_Coefficient_CI = column_format(
    name = "Std_Coefficient_CI",
    header = "{round(ci * 100, 2)}% CI for &beta;",
    latex = "{round(ci * 100, 2)}\\% CI for $\\beta$",
    formatter = \(l, u, ...) {
      ci_md(
        trim_leading_zero_setting(l),
        trim_leading_zero_setting(u),
        missing = is.na(l) | is.na(u)
      )
    },
    abbreviation = c(CI = "confidence interval")
  ),
  t = column_format(
    name = "t",
    header = "*t*",
    latex = "$t$",
    formatter = number_formatter_setting
  ),
  t_df = column_format(
    name = "t_df",
    header = "*t*({df})",
    latex = "$t$({df})",
    formatter = number_formatter_setting
  ),
  tau = column_format(
    name = "tau",
    header = "&tau;",
    latex = "$\\tau$",
    formatter = number_formatter_setting
  ),
  V = column_format(
    name = "V",
    header = "*V*",
    latex = "$V$",
    formatter = number_formatter_setting
  ),
  Variable = column_format(
    name = "Variable",
    header = "Variable",
    latex = "Variable",
    formatter = the$variable_name_formatter
  ),
  W = column_format(
    name = "W",
    header = "*W*",
    latex = "$W$",
    formatter = number_formatter_setting
  ),
  z = column_format(
    name = "z",
    header = "*z*",
    latex = "$z$",
    formatter = number_formatter_setting
  )
)

the$column_formats <- column_formats()

# Option settings ----

#' Settings stored as R options
#'
#' Each has its option name, its default, and (for `page_width`) a function
#' that turns the stored value into what the package uses.
#' @keywords internal
#' @noRd
apa7_option_settings <- list(
  accuracy = list(option = "apa7.accuracy", default = .01),
  font_family = list(option = "apa7.font_family", default = "Times New Roman"),
  font_size = list(option = "apa7.font_size", default = 12, document = function() document_font_size()),
  line_spacing = list(option = "apa7.line_spacing", default = 2),
  intercept_text = list(option = "apa7.intercept_text", default = "Constant"),
  width_aware_padding = list(option = "apa7.width_aware_padding", default = TRUE),
  page_width = list(option = "apa7.page_width", default = 6.5, read = function(x) page_text_width(x)),
  landscape_width = list(option = "apa7.landscape_width", default = NA),
  column_width = list(option = "apa7.column_width", default = NA),
  table_width = list(option = "apa7.table_width", default = 1),
  print = list(option = "apa7.print", default = "auto"),
  citations = list(option = "apa7.citations", default = "auto"),
  label_attributes = list(option = "apa7.label_attributes", default = TRUE),
  note_exclude = list(option = "apa7.note_exclude", default = NA),
  ci = list(option = "apa7.ci", default = .95)
)

#' Current settings, as apa7_defaults() takes them
#' @keywords internal
#' @noRd
apa7_current_defaults <- function() {
  options_now <- lapply(apa7_option_settings, \(s) getOption(s$option, s$default))
  c(
    options_now[c("accuracy", "font_family", "font_size", "line_spacing", "intercept_text")],
    list(
      column_formats = the$column_formats,
      number_formatter = the$number_formatter,
      trim_leading_zero = the$trim_leading_zero
    ),
    options_now[c("width_aware_padding", "page_width", "landscape_width", "column_width", "table_width", "print", "citations")],
    list(labels = the$column_formats@labels),
    options_now[c("label_attributes", "note_exclude", "ci")]
  )
}

# The settings that the document being rendered supplies if they are not set.
# Set to their defaults, they override it. (The defaults of other settings do
# the same whether they are set or not.)
document_settings <- c("font_size", "page_width", "table_width")

#' Mark the settings that are not set, so that they can be unset again
#' @param values output of `apa7_current_defaults()`
#' @keywords internal
#' @noRd
mark_not_set <- function(values) {
  for (name in document_settings) {
    if (is.null(getOption(apa7_option_settings[[name]]$option))) {
      attr(values[[name]], "not_set") <- TRUE
    }
  }
  values
}

#' Is an object a set of column formats?
#'
#' (A function of its own because `apa7_defaults()` has an argument with the
#' name of the class.)
#' @keywords internal
#' @noRd
is_column_formats <- function(x) {
  S7::S7_inherits(x, column_formats)
}

#' Make the settings in `the` read and write their R options
#'
#' Called when the package is loaded, so that `the$accuracy` (and the other
#' settings stored as options) always gives the current option.
#' @keywords internal
#' @noRd
bind_option_settings <- function(env = the) {
  for (name in c("accuracy", "font_family", "font_size", "line_spacing", "intercept_text", "width_aware_padding", "page_width")) {
    setting <- apa7_option_settings[[name]]
    if (exists(name, envir = env, inherits = FALSE)) {
      rm(list = name, envir = env)
    }
    makeActiveBinding(
      name,
      local({
        setting <- setting
        function(value) {
          if (missing(value)) {
            stored <- getOption(setting$option)
            if (is.null(stored)) {
              from_document <- if (!is.null(setting$document)) setting$document()
              return(from_document %||% setting$default)
            }
            if (is.null(setting$read)) stored else setting$read(stored)
          } else {
            options(stats::setNames(list(value), setting$option))
          }
        }
      }),
      env
    )
  }

  # The default column formats follow the accuracy setting: when it changes,
  # the formats' accuracy (which is written into each formatter) is updated
  if (exists("column_formats", envir = env, inherits = FALSE)) {
    stored <- get("column_formats", envir = env)
    rm(list = "column_formats", envir = env)
  } else {
    stored <- column_formats() # nocov
  }
  env$.column_formats <- stored
  makeActiveBinding(
    "column_formats",
    function(value) {
      if (missing(value)) {
        cf <- env$.column_formats
        accuracy <- env$accuracy
        if (!isTRUE(all.equal(cf@accuracy, accuracy))) {
          cf@accuracy <- accuracy
          env$.column_formats <- cf
        }
        cf
      } else {
        env$.column_formats <- value
      }
    },
    env
  )
  invisible(env)
}
