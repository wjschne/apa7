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
#' `keep_latex_headings()` and `keep_typst_headings()`), and tables that fit on
#' a page are not split (see `keep_latex_table_whole()` and
#' `keep_typst_table_whole()`). In Typst, see also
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
  if (isTRUE(knitr::pandoc_to("typst")) || knitr::is_latex_output()) {
    x <- drop_word_settings(x)
  }
  out <- knitr::knit_print(x, ...)
  if (is.character(out) && isTRUE(knitr::pandoc_to("typst"))) {
    out[] <- out |>
      fix_typst_scripts(sizes = flextable_font_sizes(x)) |>
      join_typst_padding() |>
      keep_typst_headings(x) |>
      keep_typst_table_whole()
    warn_typst_figure(x)
    if (isTRUE(x$apa7_split_words)) {
      # Without this, words wider than their columns overlap
      out[] <- sub("(#set par\\(justify: false[^)]*\\))", "\\1\n#set text(hyphenate: true)", out)
    }
    return(out)
  }
  if (!is.character(out) || !knitr::is_latex_output()) {
    return(out)
  }
  # Keeps the attributes (e.g., the LaTeX packages the table needs)
  out[] <- protect_latex_brackets(out) |>
    end_latex_backslashes() |>
    name_latex_code_font() |>
    keep_latex_headings(x) |>
    keep_latex_table_whole(x) |>
    keep_latex_table_number()
  out
}

#' Drop settings that only Word uses
#'
#' From version 0.10.6, flextable gives a warning when it leaves out what a
#' format cannot show, and the warning is printed in the document. These are
#' settings that users did not choose: the rows that `keep_rows_together()` and
#' `add_note_footer()` keep together in Word (PDF and Typst have functions of
#' their own; see `knit_print.apaflextable()`), the fonts of other scripts,
#' which code in cells does not set, and the width of tables styled with
#' [apa_style()], which PDF tables do not use. Rows kept together by the user
#' are not changed.
#' @param x flextable
#' @returns `x`
#' @keywords internal
#' @noRd
drop_word_settings <- function(x) {
  if (!is.null(x$apa7_kept_rows) && identical(x$apa7_kept_rows, kept_rows(x))) {
    for (part in c("header", "body")) {
      if (flextable::nrow_part(x, part) > 0) {
        x <- flextable::keep_with_next(x, value = FALSE, part = part)
      }
    }
  }
  for (part in c("header", "body", "footer")) {
    if (flextable::nrow_part(x, part) > 0) {
      cells <- x[[part]]$content$data
      cells[] <- lapply(cells, \(chunks) {
        for (family in intersect(c("hansi.family", "eastasia.family", "cs.family"), names(chunks))) {
          same <- is.na(chunks[[family]]) & !is.na(chunks$font.family)
          chunks[[family]][same] <- chunks$font.family[same]
        }
        chunks
      })
      x[[part]]$content$data <- cells
    }
  }
  if (knitr::is_latex_output() && identical(x$properties$layout, "autofit") && identical(x$properties$width, 1)) {
    x$properties$width <- 0
  }
  x
}

#' Rows of a flextable that stay with the next one in Word
#' @returns list of logical vectors, one for each part
#' @keywords internal
#' @noRd
kept_rows <- function(x) {
  lapply(c(header = "header", body = "body"), \(part) {
    unname(as.vector(x[[part]]$styles$pars$keep_with_next$data))
  })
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

#' End the command for a backslash
#'
#' flextable (0.10.5) writes the text `\\alpha` as `\\textbackslashalpha`, which
#' is not a command, and a caret with a line break before it.
#' @param x character vector of LaTeX
#' @keywords internal
#' @noRd
end_latex_backslashes <- function(x) {
  x <- gsub("\\\\\\textasciicircum", "\\textasciicircum", x, fixed = TRUE)
  gsub("\\\\textbackslash(?=[A-Za-z])", "\\\\textbackslash{}", x, perl = TRUE)
}

#' Use the document's code font for code in cells
#'
#' ftExtra gives code the font "monospace", which is known to web browsers but
#' not to LaTeX.
#' @param x character vector of LaTeX
#' @keywords internal
#' @noRd
name_latex_code_font <- function(x) {
  gsub("\\\\fontspec\\{monospace\\}", "\\\\ttfamily{}", x)
}

#' Rows after which a page must not end
#'
#' Headings, and the last two rows if a note follows them.
#' @param x flextable
#' @returns logical vector
#' @keywords internal
#' @noRd
rows_kept_with_next <- function(x) {
  n <- flextable::nrow_part(x, "body")
  if (n == 0) {
    return(logical(0))
  }
  keep <- is_heading_row(x)
  has_note <- flextable::nrow_part(x, "footer") > 0
  keep[n] <- has_note
  if (n > 1 && has_note) {
    keep[n - 1] <- TRUE
  }
  keep
}

#' Keep headings with the next row, and the note with the last rows, in LaTeX
#'
#' longtable lets `\\nopagebreak` follow the end of a row. flextable writes the
#' note as the table's last foot (before the rows), which longtable can put on
#' a page without any rows, so the note is moved after the last row. A page can
#' also end after a line made with `\\cline`, so the line above the note is
#' made with `\\apasevenline`, which does not allow it.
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
  n <- length(keep)
  after <- \(text, pattern) {
    at <- regexpr(pattern, text, fixed = TRUE)
    if (at < 0) NA_integer_ else as.integer(at) + attr(at, "match.length")
  }
  start <- after(out, "\\endhead")
  if (is.na(start)) {
    return(out)
  }
  head <- substring(out, 1, start - 1)
  body <- substring(out, start)
  note <- ""
  foot <- "\\endlastfoot"
  if (keep[n]) {
    end <- after(body, foot)
    if (is.na(end)) {
      return(out)
    }
    note <- substring(body, 1, end - nchar(foot) - 1)
    body <- substring(body, end)
  }
  # (flextable 0.10.6 ends rows that stay with the next one with `\\*`)
  body <- gsub("\\\\\\\\\\*(?=[ \\t]*(\\n|$))", "\\\\\\\\\\\\nopagebreak", body, perl = TRUE)
  ends <- gregexpr("\\\\\\\\(?=(\\\\nopagebreak)?[ \\t]*(\\n|$))", body, perl = TRUE)[[1]]
  if (length(ends) != n) {
    return(out)
  }
  if (keep[n]) {
    rows <- substring(body, 1, ends[n] + 1)
    rest <- substring(body, ends[n] + 2)
    line <- "^\\s*\\\\ascline\\{([^{}]*)\\}\\{([^{}]*)\\}\\{1-([0-9]+)\\}"
    if (grepl(line, rest, perl = TRUE)) {
      rest <- sub(line, "\n\n\\\\apasevenline{\\1}{\\2}{\\3}\n\n", rest, perl = TRUE)
      head <- sub("\\begin{longtable", paste0(latex_line, "\n\n\\begin{longtable"), head, fixed = TRUE)
    }
    body <- paste0(rows, sub("\\end{longtable", paste0(trimws(note), "\n\n\\end{longtable"), rest, fixed = TRUE))
  }
  for (at in rev(ends[which(keep)])) {
    body <- paste0(substring(body, 1, at + 1), "\\nopagebreak", substring(body, at + 2))
  }
  paste0(head, body)
}

# A line across all columns with no page break before or after it. As with
# \\cline, it takes no room.
latex_line <- paste0(
  "\\providecommand{\\apasevenline}[3]{\\noalign{\\nobreak}",
  "\\multispan{#3}{\\color[HTML]{#2}\\leaders\\hrule height #1\\hfill}\\cr",
  "\\noalign{\\nobreak\\vskip-#1}}"
)

#' Start a table on the next page if it fits there but not on this one
#'
#' The room that the table needs is estimated from its lines of text. Not done
#' in apaquarto documents, in which the title is already on the page when the
#' table begins, and which have their own rule for the room below it.
#' @inheritParams keep_latex_headings
#' @keywords internal
#' @noRd
keep_latex_table_whole <- function(out, x) {
  if (length(out) != 1 || is_apaquarto_document() || !grepl("\\begin{longtable", out, fixed = TRUE)) {
    return(out)
  }
  lines <- table_lines(x)
  # Each row has the height of `\arraystretch` lines, and then come the
  # wrapped lines, the note, and the caption
  room <- sprintf(
    "\\dimexpr%d\\dimexpr\\arraystretch\\baselineskip\\relax+%d\\baselineskip\\relax",
    lines$rows,
    lines$wrapped + lines$note + 4L
  )
  ask <- paste0(
    "\\par\\ifinner\\else\\penalty10000\\ifdim", room, "<\\textheight",
    "\\ifdim", room, ">\\dimexpr\\pagegoal-\\pagetotal\\relax\\newpage\\fi\\fi\\fi\n\n"
  )
  sub("\\begin{longtable", paste0(ask, "\\begin{longtable"), out, fixed = TRUE)
}

#' Do not count tables without captions in LaTeX
#'
#' longtable numbers every table, so one without a caption left a gap in the
#' numbers of the others. A caption can come from a div around the chunk, which
#' the chunk does not know about, so LaTeX checks whether there was one, and if
#' not, gives the number back. The links to tables have names of their own, so
#' that two tables with the same number do not share one. Not done if the table
#' has a caption already, or in apaquarto documents.
#' @inheritParams keep_latex_headings
#' @keywords internal
#' @noRd
keep_latex_table_number <- function(out) {
  if (length(out) != 1 || is_apaquarto_document() || !grepl("\\begin{longtable", out, fixed = TRUE) ||
    grepl("\\caption", out, fixed = TRUE)) {
    return(out)
  }
  out <- sub("\\begin{longtable", paste0(latex_number_start, "\n\\begin{longtable"), out, fixed = TRUE)
  sub("(\\\\end\\{longtable\\*?\\})", paste0("\\1\n", gsub("\\", "\\\\", latex_number_end, fixed = TRUE)), out)
}

# `\\csname` is for names with an @
latex_number_start <- paste0(
  "\\begingroup\\gdef\\apasevencaption{0}",
  "\\xdef\\apasevennumber{\\number\\value{table}}",
  "\\expandafter\\let\\expandafter\\apasevenLTcaption\\csname LT@caption\\endcsname",
  "\\expandafter\\def\\csname LT@caption\\endcsname{\\noalign{\\gdef\\apasevencaption{1}}\\apasevenLTcaption}",
  "\\def\\theHtable{apaseven.\\number\\csname c@LT@tables\\endcsname}"
)
latex_number_end <- "\\endgroup\\ifnum\\apasevencaption=0 \\setcounter{table}{\\apasevennumber}\\fi"

#' Number of lines in a table
#' @param x flextable
#' @returns list with the number of `rows` (header and body), the lines added
#'   by `wrapped` text, and the lines of the `note`
#' @keywords internal
#' @noRd
table_lines <- function(x) {
  widths <- x$body$colwidths
  natural <- needed_widths(x)$natural
  wrapped <- 0
  n_body <- flextable::nrow_part(x, "body")
  # (Widths are measured for the longest cell of a column)
  narrow <- which(natural > widths + 0.05 & widths > 0)
  if (n_body > 0 && length(narrow) > 0) {
    characters <- vapply(
      narrow,
      \(j) vapply(x$body$content$data[, x$col_keys[j]], \(cell) sum(nchar(cell$txt), na.rm = TRUE), 0),
      numeric(n_body)
    )
    characters <- matrix(characters, nrow = n_body)
    longest <- pmax(apply(characters, 2, max), 1)
    lines <- ceiling(sweep(characters, 2, natural[narrow] / widths[narrow] / longest, `*`))
    wrapped <- sum(pmax(apply(lines, 1, max), 1) - 1)
  }
  note <- 0
  n_note <- flextable::nrow_part(x, "footer")
  if (n_note > 0) {
    cells <- x$footer$content$data[, x$col_keys[1]]
    text <- vapply(cells, \(cell) sum(nchar(cell$txt), na.rm = TRUE), 0)
    # (Letters are about 0.45 as wide as the size of the font)
    size <- max(x$footer$styles$text$font.size$data)
    note <- sum(ceiling(pmax(text, 1) * 0.45 * size / 72 / sum(widths)))
  }
  list(
    rows = as.integer(flextable::nrow_part(x, "header") + n_body),
    wrapped = as.integer(wrapped),
    note = as.integer(note)
  )
}

#' Keep a Typst table on one page if it fits
#'
#' The table goes in a block that can be divided only if it is taller than
#' the page, less the room for its number and title.
#' @inheritParams keep_latex_headings
#' @returns `out`, unchanged if the table is not found
#' @keywords internal
#' @noRd
keep_typst_table_whole <- function(out) {
  if (length(out) != 1) {
    return(out)
  }
  lines <- strsplit(out, "\n", fixed = TRUE)[[1]]
  start <- which(lines == "#table(")
  end <- which(lines == ")")
  if (length(start) != 1 || length(end) != 1 || end < start) {
    return(out)
  }
  lines[start] <- paste0("#layout(size => { let body = [\n", lines[start])
  lines[end] <- paste0(
    lines[end],
    "\n]\nblock(breakable: measure(block(width: size.width, body)).height > size.height - 90pt, body) })"
  )
  paste(lines, collapse = "\n")
}

#' Warn about a tall table in a Typst figure
#'
#' Quarto puts a table with a caption in a figure, which Typst does not divide
#' between pages unless it is told to. The rows that do not fit are printed on
#' top of each other. (apaquarto allows figures to be divided.)
#' @param x flextable
#' @keywords internal
#' @noRd
warn_typst_figure <- function(x) {
  label <- knitr::opts_current$get("label")
  captioned <- !is.null(knitr::opts_current$get("tbl-cap")) || (length(label) == 1 && startsWith(label, "tbl-"))
  if (!captioned || is_apaquarto_document()) {
    return(invisible())
  }
  if (flextable::nrow_part(x, "body") == 0) {
    return(invisible())
  }
  lines <- table_lines(x)
  # (Padding above and below, and a line)
  padding <- x$body$styles$pars$padding.top$data
  size <- max(x$body$styles$text$font.size$data)
  row_height <- if (length(padding) > 0) 2 * stats::median(padding) + typst_line_height() * size else size
  height <- lines$rows * row_height + (lines$wrapped + lines$note) * 1.3 * size
  paper <- page_paper() %||% "us-letter"
  room <- (typst_paper_heights[[paper]] / 25.4 - 2.5) * 72 - 30
  if (height <= room || typst_figures_divided()) {
    return(invisible())
  }
  # (The second keeps the caption on the page of the first rows)
  rules <- c("#show figure: set block(breakable: true)", "#show figure.caption: set block(sticky: true)")
  cli::cli_warn(c(
    "The table is taller than a page, and Typst does not divide a table with a caption between pages.",
    i = "Rows will be printed on top of each other. To allow Typst to divide tables, add this to the options of the {.val typst} format:",
    " " = "{.code include-in-header:}",
    " " = "{.code \u00a0\u00a0- text: \"{rules[1]}\"}",
    " " = "{.code \u00a0\u00a0- text: \"{rules[2]}\"}"
  ), call = NULL)
  invisible()
}

#' Does the document already let Typst divide figures?
#'
#' Looks for `breakable` in the document and in the Quarto and Typst files of
#' its folder.
#' @keywords internal
#' @noRd
typst_figures_divided <- function() {
  input <- knitr::current_input(dir = TRUE)
  if (is.null(input)) {
    return(FALSE)
  }
  folder <- dirname(input)
  if (!file.exists(input)) {
    # Quarto gives knitr a copy named .rmarkdown. knitr (1.53) says that it is
    # a .qmd file, even if the document is an .Rmd file
    input <- paste0(sub("\\.[^.]*$", "", input), c(".rmarkdown", ".Rmd", ".rmd"))
  }
  files <- c(input, list.files(folder, "\\.typ$|^_(quarto|metadata)\\.ya?ml$", full.names = TRUE))
  files <- files[!basename(files) %in% sub("\\.[^.]*$", ".typ", basename(input))]
  files <- files[file.exists(files)]
  any(vapply(files, \(f) any(grepl("figure.*breakable: *true", readLines(f, warn = FALSE), useBytes = TRUE)), NA))
}

#' Keep headings with the next row in Typst
#'
#' Typst (0.14) does not leave a second-level header at the end of a page.
#' It does leave one there if only the table's footer follows, so the note is
#' written as the last row, which cannot be divided between pages.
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
  footer <- "(?s)\n  table\\.footer\\(\n  repeat: false,\n(.*?)\n  \\),(?=\n)"
  if (grepl(footer, out, perl = TRUE)) {
    cells <- regmatches(out, regexec(footer, out, perl = TRUE))[[1]][2]
    cells <- gsub("(^|\n)  table\\.cell\\(", "\\1  table.cell(breakable: false, ", cells)
    at <- regexpr(footer, out, perl = TRUE)
    out <- paste0(substring(out, 1, at - 1), "\n", cells, substring(out, at + attr(at, "match.length")))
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

#' Height of a line of a flextable in Typst
#'
#' Before version 0.10.6, flextable leaves lines as Typst makes them, from cap
#' height to baseline. Later versions make them as high as in Word.
#' @returns share of the font size
#' @keywords internal
#' @noRd
typst_line_height <- function() {
  if (utils::packageVersion("flextable") < "0.10.6") 0.66 else 1.15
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
