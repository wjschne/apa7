# LaTeX output ----

#' @exportS3Method knitr::knit_print
knit_print.apa7_latex <- function(x, ...) {
  res <- paste0('$$\n', x, '\n$$')
  knitr::asis_output(res)
}

#' @export
print.apa7_latex <- function(x, ...) {
  cat(unclass(x), "\n", sep = "")
  invisible(x)
}

#' Print a flextable made by apa7
#'
#' In PDF documents made with xelatex or lualatex, flextable writes the font
#' of each piece of text just before the text (e.g.,
#' `\\fontspec{Times New Roman} [0.12,`). LaTeX reads a bracket there as the
#' start of the font's options, so confidence intervals disappeared or stopped
#' the document from rendering. An empty group before the bracket prevents
#' this and prints nothing. It is added to the printed table, not to the
#' text of its cells, so that it also applies to changes made with flextable
#' functions after `apa_flextable()`.
#'
#' Headings are kept on the page of the row after them (see
#' `keep_latex_headings()` and `keep_typst_headings()`). In Typst, see also
#' `fix_typst_scripts()` and `join_typst_padding()`. In Word, see
#' `print_word_table()`.
#' @param x a flextable made by [apa_flextable()] or [apa_style()]
#' @param ... passed to [knitr::knit_print()]
#' @returns the printed flextable
#' @keywords internal
#' @noRd
#' @exportS3Method knitr::knit_print
knit_print.apaflextable <- function(x, ...) {
  class(x) <- setdiff(class(x), "apaflextable")
  x <- recenter_padded_columns(x)
  if (isTRUE(knitr::pandoc_to("docx"))) {
    return(print_word_table(x, ...))
  }
  out <- knitr::knit_print(x, ...)
  if (is.character(out) && isTRUE(knitr::pandoc_to("typst"))) {
    out[] <- out |>
      fix_typst_scripts(sizes = flextable_font_sizes(x)) |>
      join_typst_padding() |>
      keep_typst_headings(x)
    if (isTRUE(x$apa7_split_words)) {
      # Without this, words wider than their columns overlap
      out[] <- sub("#set par(justify: false)", "#set par(justify: false)\n#set text(hyphenate: true)", out, fixed = TRUE)
    }
    return(out)
  }
  if (!is.character(out) || !knitr::is_latex_output()) {
    return(out)
  }
  # Keeps the attributes (e.g., the LaTeX packages the table needs)
  out[] <- protect_latex_brackets(out) |>
    keep_latex_headings(x)
  out
}

#' Print a table in a Word document
#'
#' flextable (0.10.5) writes the address of a link where Word expects the
#' number of an entry in a list of links. Only officedown makes that list, so
#' Word says that other files are corrupted, and flextable gives a warning.
#' `link_word_fields()` changes the links. The warning is still given if the
#' table has images, which have the same problem.
#' @param x flextable
#' @param ... passed to [knitr::knit_print()]
#' @returns the printed flextable
#' @keywords internal
#' @noRd
print_word_table <- function(x, ...) {
  officedown <- isTRUE(knitr::opts_current$get("is_rdocx_document"))
  invalid <- NULL
  out <- withCallingHandlers(
    knitr::knit_print(x, ...),
    warning = \(w) {
      if (!officedown && grepl("images or hyperlinks", conditionMessage(w), fixed = TRUE)) {
        invalid <<- w
        rlang::cnd_muffle(w)
      }
    }
  )
  if (!is.character(out)) {
    return(out)
  }
  if (!officedown) {
    out[] <- link_word_fields(out)
  }
  if (!is.null(invalid) && any(grepl("r:(embed|link|id)=\"", out))) {
    rlang::cnd_signal(invalid)
  }
  out[] <- end_word_table(out)
  out
}

#' Write the links of a Word table as fields, which hold their own addresses
#' @param out string of Word XML
#' @keywords internal
#' @noRd
link_word_fields <- function(out) {
  gsub(
    "(?s)<w:hyperlink r:id=\"([^\"]*)\"[^>]*>(.*?)</w:hyperlink>",
    "<w:fldSimple w:instr=\" HYPERLINK &quot;\\1&quot; \">\\2</w:fldSimple>",
    out,
    perl = TRUE
  )
}

#' Put a paragraph after a table in Word documents made with Quarto
#'
#' Quarto puts a table that has a caption above it in a cell of another table
#' (quarto-dev/quarto-cli#10587; seen in 1.6.5 through 1.12.2).
#' Word says that a file is corrupted if a cell does not end with a
#' paragraph. The paragraph is empty and 1 point high. It is added to tables
#' without captions, too, because a caption can come from a div around the
#' chunk, which the chunk does not know about.
#' @param out string of Word XML in a raw block
#' @returns `out`, unchanged if the document is not made with Quarto or if a
#'   paragraph follows the table
#' @keywords internal
#' @noRd
end_word_table <- function(out) {
  if (is.null(knitr::opts_knit$get("quarto.version"))) {
    return(out)
  }
  # The table's note (apaquarto) stays on the page of the table
  keep <- if (is.null(knitr::opts_current$get("apa-note"))) "" else "<w:keepNext/>"
  paragraph <- paste0(
    "<w:p><w:pPr>",
    keep,
    '<w:spacing w:before="0" w:after="0" w:line="20" w:lineRule="exact"/>',
    '<w:rPr><w:sz w:val="2"/></w:rPr></w:pPr></w:p>'
  )
  sub("(?s)</w:tbl>(?!.*</w:tbl>)(?!\\s*<w:p[ >])", paste0("</w:tbl>", paragraph), out, perl = TRUE)
}

#' Put an empty group between a font and a bracket that follows it
#' @param x character vector of LaTeX
#' @keywords internal
#' @noRd
protect_latex_brackets <- function(x) {
  gsub("(\\\\fontspec\\{[^{}]*\\})\\s*\\[", "\\1 {}[", x)
}

#' Rows after which a page must not end: headings
#' @param x flextable
#' @returns logical vector. The last row is `FALSE`.
#' @keywords internal
#' @noRd
rows_kept_with_next <- function(x) {
  n <- flextable::nrow_part(x, "body")
  if (n == 0) {
    return(logical(0))
  }
  keep <- is_heading_row(x)
  keep[n] <- FALSE
  keep
}

#' Keep headings with the next row in LaTeX
#'
#' longtable lets `\\nopagebreak` follow the end of a row.
#' @param out string of LaTeX
#' @param x the flextable that it shows
#' @returns `out`, unchanged if its rows cannot be told apart
#' @keywords internal
#' @noRd
keep_latex_headings <- function(out, x) {
  keep <- rows_kept_with_next(x)
  if (!any(keep) || length(out) != 1) {
    return(out)
  }
  start <- regexpr("\\endhead", out, fixed = TRUE)
  if (start < 0) {
    return(out)
  }
  start <- start + attr(start, "match.length") - 1
  body <- substring(out, start + 1)
  ends <- gregexpr("\\\\\\\\(?=[ \\t]*(\\n|$))", body, perl = TRUE)[[1]]
  if (length(ends) != length(keep) + flextable::nrow_part(x, "footer")) {
    return(out)
  }
  for (at in rev(ends[which(keep)])) {
    body <- paste0(substring(body, 1, at + 1), "\\nopagebreak", substring(body, at + 2))
  }
  paste0(substring(out, 1, start), body)
}

#' Keep headings with the next row in Typst
#'
#' Typst (0.14) does not leave a second-level header at the end of a page.
#' Older versions have one header for each table, so the cells stay as they
#' are.
#' @inheritParams keep_latex_headings
#' @keywords internal
#' @noRd
keep_typst_headings <- function(out, x) {
  keep <- rows_kept_with_next(x)
  if (!any(keep) || length(out) != 1) {
    return(out)
  }
  lines <- strsplit(out, "\n", fixed = TRUE)[[1]]
  header <- grep("^  table\\.header\\($", lines)
  closing <- grep("^  \\),$", lines)
  if (length(header) != 1 || !any(closing > header)) {
    return(out)
  }
  cells <- grep("^  table\\.cell\\(", lines)
  cells <- cells[cells > min(closing[closing > header])]
  # Merged cells are written once
  columns <- match(x$col_keys, x$body$col_keys)
  spans <- x$body$spans
  row <- row(spans$rows)[, columns, drop = FALSE]
  written <- (spans$rows > 0 & spans$columns > 0)[, columns, drop = FALSE]
  row <- sort(row[written])
  if (length(cells) < length(row) || any(!grepl("\\],$", lines[cells[seq_along(row)]]))) {
    return(out)
  }
  # Headings that follow each other are one header
  runs <- rle(keep)
  last <- cumsum(runs$lengths)
  first <- last - runs$lengths + 1
  for (k in which(runs$values)) {
    own <- cells[seq_along(row)][row >= first[k] & row <= last[k]]
    lines[own[1]] <- paste0(
      "  ..((..cells) => if sys.version >= version(0, 14, 0) ",
      "{ (table.header(level: 2, repeat: false, ..cells),) } else { cells.pos() })(\n",
      lines[own[1]]
    )
    lines[own[length(own)]] <- paste0(lines[own[length(own)]], "\n  ),")
  }
  paste(lines, collapse = "\n")
}

#' Give superscripts and subscripts their full size in Typst
#'
#' flextable (0.10.5) makes the text of superscripts and subscripts 60% as
#' large as the cell's, and then Typst's `super()` and `sub()` make it smaller
#' again. Only sizes that are 60% of a size in the table are changed, so
#' nothing is when flextable no longer makes them smaller.
#' @param x character vector of Typst
#' @param sizes font sizes of the table's cells
#' @keywords internal
#' @noRd
fix_typst_scripts <- function(x, sizes) {
  for (size in unique(sizes)) {
    small <- gsub(".", "\\.", format(size * 0.6, trim = TRUE), fixed = TRUE)
    x <- gsub(
      paste0("(#(?:super|sub)\\[(?:#[a-z]+\\[)*#text\\([^)]*?size: )", small, "pt"),
      paste0("\\1", format(size, trim = TRUE), "pt"),
      x,
      perl = TRUE
    )
  }
  x
}

#' Font sizes of the cells of a flextable
#' @keywords internal
#' @noRd
flextable_font_sizes <- function(x) {
  sizes <- lapply(c("header", "body", "footer"), \(part) as.vector(x[[part]]$styles$text$font.size$data))
  sort(unique(unlist(sizes)), decreasing = TRUE)
}

#' Keep padding with the number after it in Typst
#'
#' The narrow spaces that align numbers (see `padding_spaces`) allow a line
#' break after them, which split intervals after the bracket. A word joiner
#' (U+2060) prevents it.
#' @keywords internal
#' @noRd
join_typst_padding <- function(x) {
  gsub("([\u2008-\u200a])(?=[^\\s\\]])", "\\1\u2060", x, perl = TRUE)
}

#' Display latex matrices
#'
#' @param x a matrix
#' @param bracket bracket around the matrix: `"["` (default) for square brackets, `"("` for parentheses, `"|"` for vertical bars (as for a determinant), or `""` for none
#' @param include_names if `TRUE` (default), the matrix's row and column names are displayed above and to the left of the matrix
#'
#' @returns character string of LaTeX, with class `apa7_latex`, which is
#'   displayed as a math block in Quarto and R Markdown documents and printed
#'   as LaTeX in the console
#' @export
#'
#' @examples
#' matrix_display(diag(2))
matrix_display <- function(
  x,
  bracket = c("[", "(", "|", ""),
  include_names = TRUE
) {
  # (match.arg() does not match "")
  if (!identical(bracket, "")) {
    bracket <- match.arg(bracket)
  }
  if (bracket == "") {
    # An invisible delimiter
    bracket <- rbracket <- "."
  } else {
    rbracket <- switch(bracket, `[` = "]", `(` = ")", `|` = "|")
  }

  if (include_names) {
    M <- paste0(
      "\\begin{array}{c c}\n",
      paste0(
        "& \\begin{array} {@{} ",
        paste0(rep("c", ncol(x)), collapse = " "),
        " @{}}\n    "
      ),
      paste0(colnames(x), collapse = " & "),
      "\n  \\end{array}\\\\",
      "\n\\begin{array}{c}\n  ",
      paste0(rownames(x), collapse = " \\\\ "),
      "\n\\end{array}\\hspace{-1em} &\n",
      "\\left",
      bracket,
      "\n",
      paste0(
        " \\begin{array} {@{} ",
        paste0(rep("c", ncol(x)), collapse = " "),
        " @{}}\n    "
      ),
      paste(
        apply(x, MARGIN = 1, FUN = paste0, collapse = " & "),
        collapse = "\\\\\n    "
      ),
      "\n  \\end{array}",
      "\\right",
      rbracket,
      "\n\\end{array}"
    )
  } else {
    M <- paste(
      apply(x, MARGIN = 1, FUN = paste0, collapse = " & "),
      collapse = "\\\\\n"
    )
    M <- paste0(
      "\\left", bracket, "\n",
      "\\begin{array} {@{} ", paste0(rep("c", ncol(x)), collapse = " "), " @{}}\n",
      M,
      "\n\\end{array}\n\\right", rbracket
    )
  }
  # M <- paste0("\\begin{", bracket, "}\n", M, "\n\\end{", bracket, "}")
  # A class of apa7's own, so that methods for other packages' "latex" class
  # (e.g., Hmisc's print.latex) do not apply
  class(M) <- c("apa7_latex", class(M))
  M
}
