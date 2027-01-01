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
#' 5. Left-aligns the first column and columns of long text (more than 25
#'    characters in some cell), and centers the others. The tables of apa7's
#'    functions have centered columns.
#' 6. Applies [apa_style()] to style the table and convert markdown, if
#'    `apa_style = TRUE`.
#' 7. Aligns the row titles (`row_title_align`) and indents the rows under
#'    them (`left_column_padding`). Row labels that start with em spaces are
#'    indented with padding, and rows with nothing but a label go across the
#'    table.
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
#' # Tall tables in Typst
#'
#' Quarto's `typst` format does not divide a table with a caption between
#' pages, even if it is taller than a page. To let it do so, add this to the
#' document's front matter (apaquarto does not need it):
#'
#' ```yaml
#' format:
#'   typst:
#'     include-in-header:
#'       - text: "#show figure: set block(breakable: true)"
#'       - text: "#show figure.caption: set block(sticky: true)"
#' ```
#'
#' @param data data.frame or tibble
#' @param row_title_column column whose values become heading rows that group
#'   the rows below them (unquoted or quoted name, or a tidyselect helper). The
#'   column itself is not displayed. Rows should already be sorted by it. A
#'   single row whose value is `""` has no heading.
#' @param row_title_align alignment of the heading rows: `"left"` (default),
#'   `"center"`, or `"right"`
#' @param row_title_prefix text placed before each heading (e.g., `"Group"`
#'   gives "Group A")
#' @param row_title_sep text between `row_title_prefix` and the heading
#'   (default: a space)
#' @param row_title_border border drawn above each row title except the first,
#'   which is below the rule under the headers: a list of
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
#' @param add_note sentences to add to the automatic note (markdown is allowed), such as how variables were centered. They go before the definitions of abbreviations and the meaning of stars. The automatic note is shown even if `note` is not `TRUE`. In contrast, text in `note` replaces the automatic note. If `NULL` (default), nothing is added. With apaquarto, use `add` in [apa_note()].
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
  add_note = NULL,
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
      # (Integers cannot be larger than this, or infinite)
      dplyr::where(\(x) rlang::is_integerish(x) && !is.factor(x) && !any(abs(x) > .Machine$integer.max, na.rm = TRUE)),
      as.integer
    )
  )

  if (auto_format_columns) {
    cn_before <- colnames(data)
    formatted <- format_columns(
      data,
      column_formats = column_formats,
      no_format_columns = no_format_columns,
      call = rlang::current_env()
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
      # (A group of one row without a name has no heading)
      dplyr::filter(column_n > 2 | is.na(row_title) | nzchar(trimws(as.character(row_title)))) |>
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
    ft <- flextable::separate_header(ft, split = "[_]") |>
      join_outer_spanners()
  }
  if (!is_docx) {
    ft <- flextable::empty_blanks(ft)
  }

  ft <- flextable::align(ft, j = 1)
  # Long text is easier to read when it starts at the left. (The tables of
  # apa7's functions have their own alignment.)
  is_long_text <- vapply(d, \(x) {
    !inherits(data, "apa7_tbl") && (is.character(x) || is.factor(x)) && !is_numeric_like(x) &&
      any(nchar(as.character(x)) > 25, na.rm = TRUE)
  }, logical(1))
  center_me <- setdiff(intersect(names(d), ft$col_keys), names(d)[is_long_text])
  left_me <- intersect(names(d)[is_long_text], ft$col_keys)
  if (length(left_me) > 0) {
    ft <- flextable::align(ft, j = left_me, align = "left")
  }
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

  text <- note_text(note_source, note, add_note)
  if (apa_style && markdown_header && markdown_body) {
    convert_table_markdown(ft, if (!is.null(text)) note_markdown(text))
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
    ft <- flextable::align(ft, j = 1, i = ~ is.na(row_title), align = "left", part = "body")
    if (row_title_align == "left") {
      ft <- flextable::padding(
        ft,
        j = 1,
        i = ~ is.na(row_title),
        padding.left = left_column_padding
      )
    }
  } else {
    # A row that starts with a number has no label (e.g., the fit of one model)
    first <- as.character(d[[ft$col_keys[1]]])
    no_labels <- nrow(d) == 1 && grepl("[0-9]", first) && !grepl("[[:alpha:]]", first)
    ft <- flextable::align(ft, j = 1, align = if (no_labels) "center" else "left", part = "body")
  }
  ft <- arrange_row_labels(
    ft,
    font_size = if (is.null(font_size)) the$font_size else font_size,
    horizontal_padding = horizontal_padding
  )
  if (pretty_widths) {
    tightened <- tighten_padding(ft, table_width, horizontal_padding, call = rlang::current_env())
    ft <- tightened$ft
    horizontal_padding <- tightened$horizontal_padding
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

#' Indent row labels with padding, and let headings go across the table
#'
#' Row labels are indented with em spaces, which indent only the first line of
#' a label that wraps. A heading (a row with nothing but a label) would wrap in
#' the first column, although the rest of its row is empty.
#' @param ft flextable
#' @keywords internal
#' @noRd
arrange_row_labels <- function(ft, font_size, horizontal_padding) {
  n <- flextable::nrow_part(ft, "body")
  keys <- ft$col_keys
  if (n == 0 || length(keys) == 0 || grepl("apa7(list|break|star)column", keys[1])) {
    return(ft)
  }
  texts <- cell_texts(ft, "body", keys)
  if (is.null(texts)) {
    return(ft)
  }
  texts <- matrix(texts, nrow = n)

  level <- nchar(sub("^(\u2003*).*$", "\\1", texts[, 1]))
  cells <- ft$body$content$data
  for (i in which(level > 0)) {
    txt <- cells[[i, keys[1]]]$txt
    left <- level[i]
    for (k in seq_along(txt)) {
      if (left == 0) break
      if (is.na(txt[k])) next
      spaces <- nchar(sub("^(\u2003*).*$", "\\1", txt[k]))
      txt[k] <- substring(txt[k], spaces + 1)
      left <- left - spaces
    }
    cells[[i, keys[1]]]$txt <- txt
  }
  ft$body$content$data <- cells
  for (l in setdiff(unique(level), 0)) {
    ft <- flextable::padding(ft, i = which(level == l), j = keys[1], padding.left = horizontal_padding + l * font_size)
  }

  if (length(keys) > 1) {
    is_blank <- matrix(!nzchar(trimws(texts, whitespace = "[\\h\\v]")), nrow = n)
    spans <- ft$body$spans
    whole <- rowSums(spans$rows != 1) == 0 & rowSums(spans$columns != 1) == 0
    for (i in which(whole & !is_blank[, 1] & rowSums(!is_blank) == 1)) {
      ft <- flextable::merge_at(ft, i = i, part = "body")
    }
  }
  ft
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

  # Lines in Word go from ascender to descender (about 1.15em). Where they are
  # lower in Typst, add the difference.
  if (isTRUE(knitr::pandoc_to("typst"))) {
    pd <- pd + font_size * (1.15 - typst_line_height()) / 2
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
    x <- flextable::separate_header(x, split = "[_]") |>
      join_outer_spanners()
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
    width = table_width$proportion
  )

  # Rows of PDF tables are as far apart as they are in Word, relative to those
  # of a double-spaced table with the document's font size, for which
  # flextable's `arraystretch` is 1.5
  document_size <- document_font_size() %||% 12
  row_height <- \(size, spacing) size * (1.15 + (spacing - 1) * 4 / 3)
  x$properties$opts_pdf$arraystretch <- round(max(
    1.5 * row_height(font_size, line_spacing) / row_height(document_size, 2),
    # (A line of text)
    0.95 * font_size / document_size
  ), 3)

  if (markdown_header && markdown_body) {
    convert_table_markdown(x)
  }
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
      x <- format_markdown_cells(x, hh, "header")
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
      x <- format_markdown_cells(x, hh, "body")
    }
  }
  x <- flextable::valign(x, valign = header_align_vertical, part = "header")
  if (x$col_keys[1] == "Variable" || x$col_keys[1] == "Predictor") {
    x <- flextable::align(x, j = 1, align = "left", part = "body")
  }
  # A note is not divided between pages in Word
  x$properties$opts_word$split <- FALSE
  x <- keep_rows_together(x, row_height = font_size * 1.15 + 2 * pd)
  # Printed by knit_print.apaflextable()
  class(x) <- unique(c("apaflextable", class(x)))
  x
}

#' Which rows of a flextable's body have text in only one cell?
#' @param x flextable
#' @keywords internal
#' @noRd
is_heading_row <- function(x) {
  n <- flextable::nrow_part(x, "body")
  texts <- cell_texts(x, "body", x$col_keys) %||% rep("", n * length(x$col_keys))
  texts <- matrix(trimws(texts), nrow = n)
  # (Merged cells show the text of the first)
  shown <- x$body$spans$rows[, match(x$col_keys, x$body$col_keys), drop = FALSE] > 0
  length(x$col_keys) > 1 & rowSums(nzchar(texts) & shown) == 1
}

#' Keep the rows of a table on one page in Word
#'
#' Word keeps a row on the page of the next one when its paragraphs say so.
#' (flextable's `opts_word` property says so only in tables added with
#' officer.) A table that fits on a page is kept whole. In a taller one, the
#' header stays with the first rows, a heading with the row below it, and the
#' last two rows with each other. The last row stays with what follows only if
#' that is the table's note: apaquarto's (`apa-note` chunk option), or, in
#' `add_note_footer()`, the footer.
#' @param x flextable
#' @param row_height height of a row with one line, in points
#' @keywords internal
#' @noRd
keep_rows_together <- function(x, row_height) {
  n <- flextable::nrow_part(x, "body")
  if (n == 0) {
    return(x)
  }
  n_header <- flextable::nrow_part(x, "header")
  paper <- page_paper()
  # (1-inch margins, the number and title, and the first line of the note)
  room <- ((if (is.null(paper)) 11 else typst_paper_heights[[paper]] / 25.4) - 2) * 72 - 90
  if ((n + n_header) * row_height <= room) {
    keep <- rep(TRUE, n)
  } else {
    keep <- is_heading_row(x) | seq_len(n) %in% c(1, n - 1)
  }
  keep[n] <- !is.null(knitr::opts_current$get("apa-note"))
  if (n_header > 0) {
    x <- flextable::keep_with_next(x, value = TRUE, part = "header")
  }
  if (any(keep)) {
    x <- flextable::keep_with_next(x, i = which(keep), value = TRUE, part = "body")
  }
  # For `drop_word_settings()`
  x$apa7_kept_rows <- kept_rows(x)
  x
}

#' Outer spanners go over the break columns between their inner spanners
#'
#' With three or more header rows (e.g., models under outcomes), the break
#' columns between the inner spanners would split the outer one, which would be
#' repeated above each.
#' @param ft flextable with separated headers
#' @keywords internal
#' @noRd
join_outer_spanners <- function(ft) {
  n_rows <- flextable::nrow_part(ft, "header")
  keys <- ft$col_keys
  is_break <- grepl("^apa7breakcolumn", keys)
  if (n_rows < 3 || !any(is_break)) {
    return(ft)
  }
  path <- strsplit(keys, "_", fixed = TRUE)
  # (The two lowest rows are the inner spanners and the headers)
  for (i in seq_len(n_rows - 2)) {
    outer <- vapply(path, \(p) if (length(p) > i + 1) paste(p[seq_len(i)], collapse = "_") else NA_character_, "")
    # A break column belongs to the spanner on both sides of it
    for (j in which(is_break)) {
      if (j > 1 && j < length(keys) && !is.na(outer[j - 1]) && identical(outer[j - 1], outer[j + 1])) {
        outer[j] <- outer[j - 1]
      }
    }
    runs <- rle(ifelse(is.na(outer), paste0("\r", seq_along(outer)), outer))
    last <- cumsum(runs$lengths)
    first <- last - runs$lengths + 1
    for (k in seq_along(first)) {
      columns <- first[k]:last[k]
      if (!any(is_break[columns]) || length(columns) < 2) next
      # Each break column was one cell from the top to the bottom. Now that
      # cell starts below the outer spanner, so that the lines under the inner
      # spanners do not touch.
      inside <- columns[is_break[columns]]
      ft$header$spans$columns[i:n_rows, inside] <- 1
      ft <- flextable::merge_at(ft, i = i, j = columns, part = "header")
      ft$header$spans$columns[(i + 1):n_rows, inside] <- c(n_rows - i, rep(0, n_rows - i - 1))
    }
  }
  ft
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
#' Otherwise, they are changed so that they add up to the table width. If the
#' table has room to spare, they are scaled up in proportion. If the table is
#' too wide, columns of words give up their width first, so that numbers stay
#' on one line, and so do confidence intervals if they can. (Only when the
#' longest word or number of each column does not fit are all columns
#' narrower than their contents.) There are two exceptions:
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
  needed <- needed_widths(x, unit = unit)
  pwidth <- needed$natural
  pwidth[pwidth < min_width] <- min_width
  slack <- width_slack * c(`in` = 1, cm = 2.54, mm = 25.4)[[unit]]
  is_break <- grepl("^apa7breakcolumn", x$col_keys)
  room <- table_width - sum(is_break) * min_width
  if (table_width > 0 && sum(pwidth[!is_break] + slack) > room) {
    # A table too wide for the page: columns of words give up their width first
    least <- lapply(needed$least, \(w) pmax(w, min_width)[!is_break])
    pwidth[!is_break] <- shrink_widths(pwidth[!is_break], least, room, slack)
    pwidth[is_break] <- min_width
  } else if (table_width > 0) {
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
  # flextable adds space on both sides of each column in .pdf documents, which
  # would make the table wider than its columns. The cells have padding.
  x_props$opts_pdf$tabcolsep <- 0
  x_props$opts_html <- nowrap_numbers(x, x_props$opts_html)
  rlang::inject(flextable::set_table_properties(x, !!!x_props)) |>
    flextable::width(
      width = pwidth,
      unit = unit
    )
}

#' Keep numbers and intervals on one line in HTML
#'
#' Browsers, unlike Word, break lines at the spaces that align numbers and
#' within intervals, and columns are narrower when the page is. A style keeps
#' the cells of columns of numbers on one line. Columns are counted from the
#' right, because merged cells are usually on the left.
#' @param x flextable
#' @param opts_html its HTML options, to which the style is added
#' @keywords internal
#' @noRd
nowrap_numbers <- function(x, opts_html) {
  cells <- x$body$content$data
  if (is.null(cells) || nrow(cells) == 0) {
    return(opts_html)
  }
  has_numbers <- vapply(seq_len(ncol(cells)), \(j) {
    text <- vapply(cells[, j], \(chunks) paste(chunks$txt[!is.na(chunks$txt)], collapse = ""), "")
    # (Merged cells, such as those of headings, are not the column's own)
    text <- text[x$body$spans$rows[, j] == 1]
    any(grepl("[0-9]", text)) && !any(grepl("[[:alpha:]]{2}", text))
  }, logical(1))
  if (!any(has_numbers)) {
    return(opts_html)
  }
  from_right <- rev(ncol(cells) + 1 - which(has_numbers))
  # The class limits the style to tables with the same columns of numbers
  class_name <- paste(c("apa7-nowrap", from_right), collapse = "-")
  if (class_name %in% strsplit(opts_html$extra_class %||% "", " ")[[1]]) {
    return(opts_html)
  }
  # (Headings that go across the table can wrap)
  selectors <- paste0(".", class_name, " tbody td:nth-last-child(", from_right, "):not([colspan])", collapse = ",")
  opts_html$extra_css <- paste0(opts_html$extra_css, selectors, "{white-space:nowrap;}")
  opts_html$extra_class <- paste(c(opts_html$extra_class, class_name), collapse = " ")
  opts_html
}

#' Put the columns closer together if their longest words do not fit
#'
#' Otherwise words and numbers would be split or printed over each other (e.g.,
#' in one column of a journal page). If that is not enough, a warning says how
#' to make room.
#' @param ft flextable
#' @param table_width resolved table width
#' @param horizontal_padding padding of its cells, in points
#' @returns list with `ft` and `horizontal_padding`
#' @keywords internal
#' @noRd
tighten_padding <- function(ft, table_width, horizontal_padding, call = rlang::caller_env()) {
  out <- list(ft = ft, horizontal_padding = horizontal_padding)
  room <- table_width$inches
  if (room <= 0) {
    return(out)
  }
  is_break <- grepl("^apa7breakcolumn", ft$col_keys)
  # (Break columns keep the least width of `pretty_widths()`)
  need <- \(x) sum(ifelse(is_break, 0.05, needed_widths(x)$least$broken + width_slack))
  needed <- need(ft)
  if (needed <= room) {
    return(out)
  }
  less <- max(horizontal_padding - 1, 0)
  for (part in c("header", "body")) {
    for (side in c("padding.left", "padding.right")) {
      padding <- ft[[part]]$styles$pars[[side]]$data
      # (Indented labels stay indented)
      padding[padding >= horizontal_padding] <- padding[padding >= horizontal_padding] - less
      ft[[part]]$styles$pars[[side]]$data <- padding
    }
  }
  needed <- needed - 2 * less / 72 * sum(!is_break)
  # (Widths are measured for the fonts of this computer, so not exactly)
  if (needed > room) {
    # For Typst (see `knit_print.apaflextable()`)
    ft$apa7_split_words <- TRUE
  }
  if (needed > 1.03 * room) {
    cli::cli_warn(
      c(
        "The table is too wide: its longest words and numbers need {round(needed, 1)} inches, and its width is {round(room, 1)} inches.",
        i = "They will be split or overlap. Make the table wider (e.g., {.code table_width = \"page\"} or {.val landscape}, or {.code #| apa-twocolumn: true} in a two-column document), its {.arg font_size} smaller, or show fewer columns."
      ),
      call = call
    )
  }
  list(ft = ft, horizontal_padding = min(horizontal_padding, 1))
}

#' Widths that the columns of a flextable need
#'
#' flextable measures only cells that are not merged, so the columns under a
#' spanner can be narrower than its longest word. They are widened by equal
#' amounts. The padding that centers a column of numbers is not counted,
#' because it changes with the width of the column.
#' @param x flextable
#' @returns list with `natural` (widths that fit the contents on one line) and
#'   `least` (see `least_widths()`), with a third vector, `numbers`, that
#'   keeps only numbers whole
#' @keywords internal
#' @noRd
needed_widths <- function(x, unit = "in") {
  for (k in intersect(names(x$apa7_padded_columns), x$col_keys)) {
    x <- replace_centering(x, k, x$apa7_padded_columns[[k]]$horizontal_padding)
  }
  x <- resize_scripts(x)
  natural <- flextable::dim_pretty(x, unit = unit)$widths
  least <- least_widths(x, unit = unit)
  for (spanner in spanner_widths(x, unit = unit)) {
    widen <- \(w) {
      w[spanner$columns] <- w[spanner$columns] +
        max(spanner$width - sum(w[spanner$columns]), 0) / length(spanner$columns)
      w
    }
    natural <- widen(natural)
    least <- lapply(least, widen)
  }
  # If words must be split, numbers still have their room
  least$numbers <- pmin(least$broken, number_widths(x, least$broken, unit = unit))
  list(natural = natural, least = least)
}

#' Give superscripts and subscripts the size that they have in documents
#'
#' flextable (0.10.5) measures them at half the size of the text, but Word
#' makes them about 65% as large, so stars were wider than their columns.
#' @param x flextable that is measured, not shown
#' @returns `x`, with scripts as ordinary text of that size
#' @keywords internal
#' @noRd
resize_scripts <- function(x) {
  for (part in c("header", "body")) {
    if (flextable::nrow_part(x, part) == 0) next
    cells <- x[[part]]$content$data
    sizes <- x[[part]]$styles$text$font.size$data
    for (k in seq_along(cells)) {
      script <- cells[[k]]$vertical.align %in% c("superscript", "subscript")
      if (any(script)) {
        size <- cells[[k]]$font.size
        size[is.na(size)] <- sizes[[k]]
        cells[[k]]$font.size[script] <- 0.67 * size[script]
        cells[[k]]$vertical.align[script] <- "baseline"
      }
    }
    x[[part]]$content$data <- cells
  }
  x
}

#' Widths that keep numbers whole but let words be split
#'
#' Headers and columns of words get at least 60% of the width of their longest
#' word.
#' @param x flextable
#' @param broken widths of the longest words
#' @returns numeric vector
#' @keywords internal
#' @noRd
number_widths <- function(x, broken, unit = "in") {
  texts <- cell_texts(x, "body", x$col_keys)
  n <- flextable::nrow_part(x, "body")
  if (is.null(texts) || n == 0) {
    return(broken)
  }
  texts <- matrix(texts, nrow = n)
  has_words <- apply(texts, 2, \(v) any(grepl("[[:alpha:]]{3}", v)))
  body <- least_widths(flextable::delete_part(x, "header"), unit = unit)$broken
  ifelse(has_words, 0.6 * broken, pmax(body, 0.6 * broken))
}

#' Width of the longest word of each column spanner
#' @returns list of lists with `columns` and `width`
#' @keywords internal
#' @noRd
spanner_widths <- function(x, unit = "in") {
  spans <- x$header$spans$rows
  if (flextable::nrow_part(x, "header") == 0 || !any(spans > 1)) {
    return(list())
  }
  spans <- spans[, match(x$col_keys, x$header$col_keys), drop = FALSE]
  # Each spanner is measured in the first of its columns
  x <- flextable::delete_part(x, "body") |>
    flextable::delete_part("footer")
  out <- list()
  for (i in which(rowSums(spans > 1) > 0)) {
    row <- x
    cells <- row$header$content$data
    first <- which(spans[i, ] > 1)
    cells[] <- lapply(seq_along(cells), \(k) {
      chunks <- cells[[k]]
      at <- arrayInd(k, dim(cells))
      chunks$txt <- if (at[1] == i && colnames(cells)[at[2]] %in% x$col_keys[first]) {
        gsub(" ", "\n", chunks$txt, fixed = TRUE)
      } else {
        ""
      }
      chunks
    })
    row$header$content$data <- cells
    row$header$spans$rows[] <- 1
    row$header$spans$columns[] <- 1
    widths <- flextable::dim_pretty(row, part = "header", unit = unit)$widths
    out <- c(out, lapply(first, \(j) list(columns = seq(j, length.out = spans[i, j]), width = widths[j])))
  }
  out
}

# Room added to columns that are as narrow as their contents, in inches,
# because widths are rounded in documents
width_slack <- 0.01

#' Least widths of the columns of a flextable
#'
#' A column can be as narrow as its longest word, because lines break only at
#' spaces. (In a narrower one, Word breaks within words and numbers.)
#' @param x flextable
#' @returns list of two numeric vectors: the widths that keep intervals (e.g.,
#'   "[0.19, 0.51]") on one line, and those that let them break
#' @keywords internal
#' @noRd
least_widths <- function(x, unit = "in") {
  lapply(c(whole = TRUE, broken = FALSE), \(keep_intervals) {
    for (part in c("header", "body")) {
      if (flextable::nrow_part(x, part) == 0) next
      cells <- x[[part]]$content$data
      cells[] <- lapply(cells, \(chunks) {
        if (keep_intervals && grepl("\\[.*,.*\\]", paste(chunks$txt, collapse = ""))) {
          return(chunks)
        }
        # flextable measures the lines of a cell separately
        chunks$txt <- gsub(" ", "\n", chunks$txt, fixed = TRUE)
        chunks
      })
      x[[part]]$content$data <- cells
    }
    flextable::dim_pretty(x, unit = unit)$widths
  })
}

#' Shrink columns to a total width, keeping words and numbers whole
#' @param natural widths that fit the contents on one line
#' @param least output of `least_widths()`. The first widths that fit are used.
#' @param room total width
#' @param slack added to the widths that contents need
#' @returns widths with the sum `room`. If not even the longest words fit, they
#'   are in proportion to the longest words.
#' @keywords internal
#' @noRd
shrink_widths <- function(natural, least, room, slack = width_slack) {
  natural <- natural + slack
  for (w in least) {
    w <- pmin(w + slack, natural)
    if (sum(w) <= room) {
      return(w + (natural - w) * (room - sum(w)) / max(sum(natural - w), .Machine$double.eps))
    }
  }
  w * room / sum(w)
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
    padding <- centering_padding(col_width, block_width, horizontal_padding)
    ft <- ft |>
      flextable::align(i = rows, j = k, align = "left", part = "body") |>
      flextable::padding(
        i = rows,
        j = k,
        padding.left = padding[["left"]],
        padding.right = padding[["right"]],
        part = "body"
      )
    # For `recenter_padded_columns()`
    ft$apa7_padded_columns[[k]] <- list(
      col_width = col_width,
      block_width = block_width,
      horizontal_padding = horizontal_padding
    )
  }
  ft
}

#' Padding that centers a block of text in a column
#'
#' Browsers size HTML table columns to their cells, so a right padding is
#' needed to balance the left one. It is smaller by the horizontal padding, so
#' that an underestimated text width does not make cells wrap where the column
#' width is fixed (e.g., Word).
#' @param col_width,block_width,horizontal_padding widths in points
#' @returns numeric vector with `left` and `right`
#' @keywords internal
#' @noRd
centering_padding <- function(col_width, block_width, horizontal_padding) {
  left <- max(horizontal_padding, (col_width - block_width) / 2)
  c(left = left, right = max(horizontal_padding, left - horizontal_padding))
}

#' Center padded columns again if their widths have changed
#'
#' The padding of `align_padded_columns()` depends on the width of the column.
#' In a column made narrower afterward (e.g., with [flextable::width()]), it
#' would leave too little room, and numbers would be broken over lines. This is
#' done when the table is printed. Padding that was changed is kept.
#' @param ft flextable made by [apa_flextable()]
#' @returns `ft`
#' @keywords internal
#' @noRd
recenter_padded_columns <- function(ft) {
  for (k in intersect(names(ft$apa7_padded_columns), ft$col_keys)) {
    was <- ft$apa7_padded_columns[[k]]
    # (The widths of the header and body are the same)
    now <- ft$body$colwidths[[match(k, ft$col_keys)]] * 72
    if (abs(now - was$col_width) < 0.01) {
      next
    }
    after <- centering_padding(now, was$block_width, was$horizontal_padding)
    ft <- replace_centering(ft, k, after[["left"]], after[["right"]])
  }
  ft
}

#' Replace the padding that centers a padded column
#'
#' Only cells that still have the padding of `align_padded_columns()` change.
#' @param ft flextable made by [apa_flextable()]
#' @param k name of a column in `ft$apa7_padded_columns`
#' @param left,right new padding, in points
#' @returns `ft`
#' @keywords internal
#' @noRd
replace_centering <- function(ft, k, left, right = left) {
  was <- ft$apa7_padded_columns[[k]]
  before <- centering_padding(was$col_width, was$block_width, was$horizontal_padding)
  now_left <- ft$body$styles$pars$padding.left$data[, k]
  now_right <- ft$body$styles$pars$padding.right$data[, k]
  same <- abs(now_left - before[["left"]]) < 0.01 & abs(now_right - before[["right"]]) < 0.01
  ft$body$styles$pars$padding.left$data[same, k] <- left
  ft$body$styles$pars$padding.right$data[same, k] <- right
  ft
}
