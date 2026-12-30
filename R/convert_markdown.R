# Converting markdown with few starts of pandoc ----
#
# ftExtra converts markdown with pandoc, which it starts three times for the
# header, three times for the body, and twice for the note of a table. Pandoc
# can take seconds to start (e.g., where antivirus software scans it), so the
# text of a table is converted all at once, and what was converted is kept for
# the session.

#' Whether text must be converted by ftExtra with the rest of its part
#'
#' Citations and footnotes depend on the text around them, and images on files.
#' Links, code, and text with attributes change formats of the other cells (e.g.,
#' underlining from not set to `FALSE`). HTML, LaTeX, and blocks that are not
#' closed can run into other cells.
#' @keywords internal
#' @noRd
needs_context <- function(texts) {
  patterns <- c(
    "@", "\\^\\[", "\\[\\^", "!\\[",
    # Links, their definitions, and attributes
    "\\][({:]", "://", "www\\.", "mailto:",
    # Code, which can be indented
    "`", "~~~", "(^|\n)(    | {0,3}\t)",
    # HTML, LaTeX, and divs
    "<[A-Za-z/!?]", "\\\\[A-Za-z]", ":::"
  )
  grepl(paste(patterns, collapse = "|"), texts)
}

#' Convert markdown to flextable paragraphs
#' @param texts character vector
#' @returns list of data frames of chunks (see `flextable::as_paragraph()`), one
#'   for each text, from the cache if the text was converted before
#' @keywords internal
#' @noRd
convert_markdown <- function(texts) {
  texts[is.na(texts)] <- ""
  # What else the result depends on: the document's metadata, and pandoc
  context <- rlang::hash(list(
    rmarkdown::metadata,
    Sys.getenv("QUARTO_EXECUTE_INFO"),
    rmarkdown::pandoc_exec()
  ))
  if (!identical(the$markdown_context, context) || length(the$markdown_cache) > 5000) {
    the$markdown_cache <- list()
    the$markdown_context <- context
  }
  # (Names of lists cannot be empty)
  keys <- paste0("text:", texts)
  new <- which(!duplicated(keys) & !(keys %in% names(the$markdown_cache)))
  if (length(new) > 0) {
    converted <- unclass(ftExtra::as_paragraph_md(texts[new]))
    if (length(converted) != length(new)) {
      # One text ran into the next (e.g., code that is not closed)
      converted <- lapply(texts[new], \(x) unclass(ftExtra::as_paragraph_md(x))[[1]]) # nocov
    }
    the$markdown_cache[keys[new]] <- converted
  }
  unname(the$markdown_cache[keys])
}

#' Give chunks the formats that ftExtra gives them
#'
#' A format that none of the texts converted together has is `NA` (not set),
#' and otherwise it is `FALSE` for the chunks without it. Texts from the cache
#' were converted with others, so this is worked out again.
#' @param chunks list of data frames from `convert_markdown()`
#' @keywords internal
#' @noRd
set_unused_formats <- function(chunks) {
  for (format in c("italic", "bold", "underlined")) {
    used <- any(vapply(chunks, \(d) any(d[[format]] %in% TRUE), logical(1)))
    chunks <- lapply(chunks, \(d) {
      d[[format]][!(d[[format]] %in% TRUE)] <- if (used) FALSE else NA
      d
    })
  }
  structure(chunks, class = "paragraph")
}

#' The text of the cells of a flextable
#' @param ft flextable
#' @param part `"header"` or `"body"`
#' @param j names of columns
#' @returns character vector, by column, or `NULL` if a cell has an image
#' @keywords internal
#' @noRd
cell_texts <- function(ft, part, j) {
  cells <- ft[[part]]$content$data[, j]
  has_image <- vapply(cells, \(d) any(!vapply(d$img_data, \(i) is.null(i) || all(is.na(i)), logical(1))), logical(1))
  if (any(has_image)) {
    return(NULL)
  }
  vapply(cells, \(d) paste(d$txt[!is.na(d$txt)], collapse = ""), character(1), USE.NAMES = FALSE)
}

#' Convert the text of a whole table at once, before its parts need it
#' @param ft flextable
#' @param note text of the note, as `note_paragraph()` writes it, or `NULL`
#' @keywords internal
#' @noRd
convert_table_markdown <- function(ft, note = NULL) {
  texts <- c(
    unlist(lapply(c("header", "body"), \(part) cell_texts(ft, part, ft$col_keys))),
    note,
    # Of columns that are emptied
    ""
  )
  texts <- texts[!needs_context(texts)]
  convert_markdown(texts)
  invisible(NULL)
}

#' Keep short expressions in cells on one line (NOTE-7)
#'
#' "(*n* = 23)" does not break at its spaces, and in the body, a last word of
#' one or two characters (e.g., "Model 1") is not left alone on a line.
#' @param x flextable
#' @param j names of columns
#' @param part `"header"` or `"body"`
#' @keywords internal
#' @noRd
glue_cells <- function(x, j, part) {
  cells <- x[[part]]$content$data
  cells[, j] <- lapply(cells[, j], \(d) {
    d$txt <- nbsp_comparisons(d$txt)
    if (part == "body") {
      d$txt <- sub("(?<=[[:alpha:]]) (\\*?[[:alnum:]]{1,2}\\*?)$", "\u00a0\\1", d$txt, perl = TRUE)
    }
    d
  })
  x[[part]]$content$data <- cells
  x
}

#' Convert the markdown in cells, as `ftExtra::colformat_md()` does
#' @param x flextable
#' @param j names of columns
#' @param part `"header"` or `"body"`
#' @keywords internal
#' @noRd
format_markdown_cells <- function(x, j, part) {
  x <- glue_cells(x, j, part)
  texts <- cell_texts(x, part, j)
  if (is.null(texts) || length(texts) == 0 || any(needs_context(texts))) {
    return(ftExtra::colformat_md(x, j = dplyr::all_of(!!j), part = part))
  }
  paragraphs <- set_unused_formats(convert_markdown(texts))
  x <- rlang::inject(flextable::compose(
    x,
    i = !!seq_len(flextable::nrow_part(x, part)),
    j = !!j,
    part = !!part,
    value = !!paragraphs
  ))
  # As ftExtra marks its tables, for its knit_print() method
  structure(x, class = c("ftExtra", class(x)), citations = "")
}

#' The note of a table, as a flextable paragraph
#' @param text the note, without "Note."
#' @keywords internal
#' @noRd
note_paragraph <- function(text) {
  markdown_paragraph(note_markdown(text))
}

#' Markdown text as flextable paragraphs
#' @keywords internal
#' @noRd
markdown_paragraph <- function(text) {
  if (any(needs_context(text))) {
    return(ftExtra::as_paragraph_md(text))
  }
  set_unused_formats(convert_markdown(text))
}

#' @keywords internal
#' @noRd
note_markdown <- function(text) {
  paste0("*Note*. ", text)
}
