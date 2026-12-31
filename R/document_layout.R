# Document metadata ----

#' Metadata of the Quarto or R Markdown document being rendered
#'
#' Quarto writes the resolved options of the format being rendered (the front
#' matter merged with `_quarto.yml`, the extension's defaults, and the
#' options of the format) to the JSON file named by the `QUARTO_EXECUTE_INFO`
#' environment variable. Without it (R Markdown, or Quarto without jsonlite),
#' the front matter is read from `rmarkdown::metadata`, with the options of
#' the format being rendered (e.g., `format: apaquarto-typst:`) merged in.
#' @returns a list, or `NULL` when no document is being rendered
#' @keywords internal
#' @noRd
document_metadata <- function() {
  if (!isTRUE(getOption("knitr.in.progress"))) {
    return(NULL)
  }
  info <- Sys.getenv("QUARTO_EXECUTE_INFO")
  if (nzchar(info) && file.exists(info) && requireNamespace("jsonlite", quietly = TRUE)) {
    key <- paste(info, file.mtime(info))
    if (!identical(the$document_metadata$key, key)) {
      format <- tryCatch(jsonlite::read_json(info)$format, error = function(e) NULL)
      the$document_metadata <- list(key = key, meta = format$metadata, identifier = format$identifier)
    }
    return(the$document_metadata$meta)
  }
  if (!requireNamespace("rmarkdown", quietly = TRUE)) {
    return(NULL)
  }
  meta <- tryCatch(rmarkdown::metadata, error = function(e) NULL)
  if (!is.list(meta) || length(meta) == 0) {
    return(NULL)
  }
  to <- knitr::opts_knit$get("rmarkdown.pandoc.to")
  formats <- meta$format
  if (is.list(formats) && length(to) == 1 && !is.null(names(formats))) {
    # e.g., typst or apaquarto-typst; pdf or apaquarto-pdf when rendered to
    # latex
    to_names <- c(to, if (to == "latex") "pdf")
    matches <- names(formats) %in% to_names |
      Reduce(`|`, lapply(to_names, \(t) endsWith(names(formats), paste0("-", t))))
    for (name in names(formats)[matches]) {
      if (is.list(formats[[name]])) {
        meta <- utils::modifyList(meta, formats[[name]])
      }
    }
  }
  meta
}

# Paper size and page layout ----

#' Typst's name for a paper size written in a document's `papersize`
#'
#' Pandoc and LaTeX write paper sizes several ways (e.g., `letter`,
#' `letterpaper`, `us-letter`, and `USLetter`), so the name is reduced to its
#' stem, as apaquarto does, and matched to Typst's names.
#' @returns a name in `typst_paper_widths`, or `NULL`
#' @keywords internal
#' @noRd
typst_paper_name <- function(x) {
  if (is.null(x) || length(x) == 0) {
    return(NULL)
  }
  x <- tolower(trimws(as.character(unlist(x))[1]))
  if (is.na(x)) {
    return(NULL)
  }
  if (x %in% names(typst_paper_widths)) {
    return(x)
  }
  stem <- gsub("[^a-z0-9]", "", x)
  stem <- sub("paper$", "", sub("^us", "", stem))
  latex <- c(letter = "us-letter", legal = "us-legal", executive = "us-executive", b5 = "iso-b5")
  if (stem %in% names(latex)) {
    return(latex[[stem]])
  }
  if (stem %in% names(typst_paper_widths)) {
    return(stem)
  }
  NULL
}

#' Page layout of the document being rendered
#'
#' The paper size (`papersize`) and apaquarto's `documentmode` of the
#' document being rendered. The mode sets the side margins: 0.75 inches each
#' in journal mode (`jou`), 1.5 inches on the left and 1 inch on the right in
#' thesis mode, and 1 inch each otherwise. A document without a `papersize`
#' is taken to be on letter-size paper, as apaquarto's are.
#' @returns `NULL` when no document is being rendered or it sets neither
#'   `papersize` nor `documentmode`; otherwise a list with `paper` (a Typst
#'   paper name), `mode` (`"man"`, `"jou"`, `"stu"`, `"doc"`, or `"thesis"`),
#'   and `margins` (the two side margins together, in inches)
#' @keywords internal
#' @noRd
document_layout <- function() {
  meta <- document_metadata()
  if (is.null(meta)) {
    return(NULL)
  }
  paper <- typst_paper_name(meta$papersize)
  mode <- meta$documentmode
  if (is.null(paper) && is.null(mode)) {
    return(NULL)
  }
  mode <- tolower(trimws(as.character(unlist(mode %||% "man"))[1]))
  aliases <- c(journal = "jou", manuscript = "man", document = "doc", student = "stu", dissertation = "thesis")
  if (mode %in% names(aliases)) {
    mode <- aliases[[mode]]
  }
  margins <- switch(mode, jou = 1.5, thesis = 2.5, 2)
  list(paper = paper %||% "us-letter", mode = mode, margins = margins)
}

#' Is the document being rendered made with apaquarto?
#' @keywords internal
#' @noRd
is_apaquarto_document <- function() {
  meta <- document_metadata()
  if (is.null(meta)) {
    return(FALSE)
  }
  target <- the$document_metadata$identifier[["target-format"]]
  !is.null(meta$documentmode) || any(startsWith(c(as.character(target), names(meta$format)), "apaquarto"))
}

#' Width of the text in Quarto's own PDF and Typst formats, in inches
#'
#' Their margins are wider than APA's 1 inch unless the document sets them.
#' The width of other formats (e.g., of a journal's extension) is not known.
#' @param paper Typst's name for the paper size
#' @returns a number, or `NULL` if the width is not known
#' @keywords internal
#' @noRd
quarto_text_width <- function(paper = "us-letter") {
  meta <- document_metadata()
  identifier <- the$document_metadata$identifier
  if (is.null(meta) || is.null(identifier) || !nzchar(Sys.getenv("QUARTO_EXECUTE_INFO"))) {
    return(NULL)
  }
  target <- identifier[["target-format"]]
  if (!identical(target, identifier[["base-format"]]) || !is.null(meta$documentmode)) {
    return(NULL)
  }
  width <- typst_paper_widths[[paper]] / 25.4
  text_width <- switch(
    target %||% "",
    typst = width - typst_side_margins(meta$margin),
    pdf = latex_text_width(meta, width)
  )
  if (length(text_width) == 1 && is.finite(text_width) && text_width > 0) text_width
}

#' Side margins of a Typst document, together, in inches
#' @param margin the document's `margin` (Quarto's default is 1.25 inches)
#' @returns a number, or `NA` if a margin cannot be read
#' @keywords internal
#' @noRd
typst_side_margins <- function(margin) {
  if (is.null(margin)) {
    return(2.5)
  }
  if (!is.list(margin)) {
    margin <- list(rest = margin)
  }
  side <- function(name) length_inches(margin[[name]] %||% margin$x %||% margin$rest %||% "1.25in")
  side("left") + side("right")
}

#' Width of the text of Quarto's LaTeX documents, in inches
#' @param meta metadata of the document
#' @param width width of the paper, in inches
#' @returns a number, or `NA` if the width is not known
#' @keywords internal
#' @noRd
latex_text_width <- function(meta, width) {
  geometry <- unlist(meta$geometry)
  if (length(geometry) > 0) {
    geometry <- trimws(unlist(strsplit(as.character(geometry), ",")))
    value <- function(names) {
      found <- sub("^[^=]*=\\s*", "", geometry[sub("\\s*=.*$", "", geometry) %in% names])
      if (length(found) > 0) length_inches(found[length(found)])
    }
    text_width <- value(c("textwidth", "width"))
    if (!is.null(text_width)) {
      return(text_width)
    }
    both <- value(c("hmargin", "margin"))
    left <- value(c("left", "lmargin", "inner")) %||% both
    right <- value(c("right", "rmargin", "outer")) %||% both
    if (is.null(left) || is.null(right)) {
      return(NA_real_)
    }
    return(width - left - right)
  }
  class <- as.character(meta$documentclass %||% "scrartcl")
  options <- as.character(unlist(meta$classoption))
  if (class %in% c("scrartcl", "scrreprt")) {
    # KOMA-Script divides the page into strips, of which margins take three
    div <- grep("^DIV=[0-9]+$", options, value = TRUE)
    if (length(options) > 0 && length(div) == 0) {
      return(NA_real_)
    }
    div <- if (length(div) > 0) as.numeric(sub("DIV=", "", div[1])) else 11
    return(width * (1 - 3 / div))
  }
  if (class %in% c("article", "report") && length(options) == 0) {
    points <- c("10pt" = 345, "11pt" = 360, "12pt" = 390)
    return(unname(points[as.character(meta$fontsize %||% "10pt")]) / 72.27)
  }
  NA_real_
}

#' A length such as "2.5cm" in inches
#' @param x string
#' @returns a number, or `NA` if it cannot be read
#' @keywords internal
#' @noRd
length_inches <- function(x) {
  parts <- regmatches(x, regexec("^\\s*([0-9.]+)\\s*(in|cm|mm|pt)\\s*$", as.character(x)))[[1]]
  if (length(parts) != 3) {
    return(NA_real_)
  }
  suppressWarnings(as.numeric(parts[2])) / c("in" = 1, cm = 2.54, mm = 25.4, pt = 72.27)[[parts[3]]]
}

#' Default font size of tables in the document being rendered
#'
#' apaquarto's journal mode sets its text in 10 points. (Its `fontsize`
#' metadata say 12 there too, so they are not used.)
#' @returns 10 in journal mode, and otherwise `NULL`
#' @keywords internal
#' @noRd
document_font_size <- function() {
  if (identical(document_layout()$mode, "jou")) 10
}
