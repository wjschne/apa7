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

#' Escape what markdown reads as the start of a block
#'
#' Each cell is converted as a document of its own, so a label that starts like
#' a quotation ("> 65"), a list ("+", "- 3", "(a) Low", or "1."), a heading
#' ("# of items"), a line block ("| x"), or a fence of code would lose those
#' characters or have them replaced. Lists and code that are written over
#' several lines are not changed.
#' @param texts character vector
#' @returns `texts`, with backslashes before those characters
#' @keywords internal
#' @noRd
escape_blocks <- function(texts) {
  end <- "(?=[ \\t\n]|$)"
  # Numbers, letters, and Roman numerals. (Pandoc reads "p. 5" as a page.)
  number <- "(?!p\\. ?[0-9])(?:[0-9]+|[A-Za-z]|[ivxlcdm]+|[IVXLCDM]+|#)"
  item <- paste0("(?:[-+*]|\\(", number, "\\)|", number, "[.)])", end)
  # Another item on a later line makes it a list, and a second fence makes it code
  is_list <- grepl(paste0("^ {0,3}", item, "(?s:.*)\n *", item), texts, perl = TRUE)
  is_code <- grepl("^ {0,3}(```|~~~)(?s:.*)\\1", texts, perl = TRUE)
  # A rule is a line of three or more of the same character
  is_rule <- grepl("^ {0,3}([-*_])( *\\1){2,} *$", texts, perl = TRUE)

  texts[is_rule] <- gsub("([-*_])", "\\\\\\1", texts[is_rule])
  before <- \(pattern) sub(pattern, "\\1\\\\\\2", texts[change], perl = TRUE)
  change <- !is_rule & !is_list
  texts[change] <- before(paste0("^( {0,3})([-+*])", end))
  texts[change] <- before(paste0("^( {0,3})(\\(", number, "\\))", end))
  texts[change] <- before(paste0("^( {0,3}", number, ")([.)])", end))
  change <- !is_code
  texts[change] <- sub("^( {0,3})([`~])\\2\\2", "\\1\\\\\\2\\\\\\2\\\\\\2", texts[change])
  change <- rep(TRUE, length(texts))
  texts <- before("^( {0,3})(>)")
  texts <- before(paste0("^( {0,3})(#{1,6})", end))
  before(paste0("^()(\\|)", end))
}

#' Convert the text of a whole table at once, before its parts need it
#' @param ft flextable
#' @param note text of the note, as `note_paragraph()` writes it, or `NULL`
#' @keywords internal
#' @noRd
convert_table_markdown <- function(ft, note = NULL) {
  for (part in c("header", "body")) {
    ft <- escape_cells(glue_cells(ft, ft$col_keys, part), ft$col_keys, part)
  }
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

#' Escape the starts of blocks in cells
#' @inheritParams glue_cells
#' @keywords internal
#' @noRd
escape_cells <- function(x, j, part) {
  cells <- x[[part]]$content$data
  cells[, j] <- lapply(cells[, j], \(d) {
    # (A cell can have several pieces of text, which are converted together)
    with_text <- which(!is.na(d$txt))
    text <- paste(d$txt[with_text], collapse = "")
    escaped <- escape_blocks(text)
    if (!identical(text, escaped)) {
      d$txt[with_text] <- c(escaped, rep("", length(with_text) - 1))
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
  x <- glue_cells(x, j, part) |>
    escape_cells(j, part)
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
