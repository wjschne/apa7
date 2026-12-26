# Wrapping and indenting text ----

#' Return markdown text with hanging indent
#'
#' @param x text
#' @param indent number of `space` characters that indent the second and later lines
#' @param width maximum number of characters per line
#' @param space indenting character. If `NULL` (default), a non-breaking space.
#' @param newline text inserted at each line break (default: a markdown hard line break, a backslash followed by a newline)
#' @param whitespace_only if `TRUE`, lines break only at spaces. If `FALSE` (default), they can also break after hyphens and slashes (see [stringr::str_wrap()]).
#' @param wrap_equal_width if `TRUE`, lines are made roughly equal in width (see [str_wrap_equal()]). If `FALSE` (default), each line is filled up to `width`.
#'
#' @return character vector
#' @export
#'
#' @examples
#' hanging_indent(
#'   "Cohen, J. (1988). Statistical power analysis for the behavioral sciences (2nd ed.). Erlbaum."
#' )
hanging_indent <- function(
  x,
  indent = 4,
  width = 30,
  space = NULL,
  newline = "\\\\\n",
  whitespace_only = FALSE,
  wrap_equal_width = FALSE
) {
  if (is.null(space)) {
    space <- "\u00A0" # non-breaking space
  }
  indent_chr <- paste0(rep(space, indent), collapse = "")

  x <- stringr::str_replace_all(x, "\u2007", "\u2057")

  if (wrap_equal_width) {
    x <- str_wrap_equal(x, max_width = width)
  } else {
    x <- stringr::str_wrap(x, width = width, whitespace_only = whitespace_only)
  }
  stringr::str_replace_all(x, "\n", paste0(newline, indent_chr)) |>
    stringr::str_replace_all("\u2057", "\u2007")
}

#' Like `stringr::str_wrap`, but creates lines of roughly equal width
#'
#' Wraps text into as few lines as `max_width` allows, and chooses the line
#' breaks that make the widths of those lines as equal as possible, so that
#' the last line is not left with a word or two.
#'
#' @details
#' Lines break at spaces, and after slashes between words (e.g.,
#' `"reading/writing"`), but not at the slashes in web addresses, DOIs, numbers
#' (e.g., `"1/2"`), and abbreviations (e.g., `"n/a"`). Existing line breaks and
#' repeated spaces are replaced by single spaces, and non-breaking spaces are
#' kept. A word that is longer than `max_width` has a line of its own. Widths
#' are counted in characters, including any markdown markup.
#'
#' @param x character
#' @param max_width maximum number of characters per line
#' @param sep text inserted at each line break
#'
#' @return character
#' @export
#'
#' @examples
#' str_wrap_equal("This function splits the string into lines with roughly equal width.")
str_wrap_equal <- function(x, max_width = 30L, sep = "\n") {
  if (!is.numeric(max_width) || length(max_width) != 1 || is.na(max_width) || max_width < 1) {
    cli::cli_abort("{.arg max_width} must be a single number that is at least 1.")
  }
  purrr::map_chr(x, \(xi) wrap_equal_lines(as.character(xi), max_width, sep))
}

#' Wrap one string into the fewest lines, with widths as equal as possible
#'
#' The total width of the lines hardly depends on where they break, so the sum
#' of their squared widths is smallest when they are most equal. The best lines
#' for the first pieces of the text are found for each number of pieces in turn.
#' @keywords internal
#' @noRd
wrap_equal_lines <- function(x, max_width, sep) {
  if (is.na(x)) {
    return(NA_character_)
  }
  # Only ordinary white space separates words (not non-breaking spaces)
  words <- strsplit(x, "[ \t\r\n]+")[[1]]
  words <- words[nzchar(words)]
  if (length(words) == 0) {
    return("")
  }
  pieces <- purrr::map(words, split_at_slashes)
  # The space before each piece, if it is not the first of its line
  space <- unlist(purrr::map(pieces, \(p) c(" ", rep("", length(p) - 1))))
  pieces <- unlist(pieces)
  n <- length(pieces)
  # Position of the end of each piece in the text, and of its start
  end <- cumsum(stringr::str_length(pieces) + nchar(space))
  start <- end - stringr::str_length(pieces)

  # For the first i pieces (element i + 1): the fewest lines, the smallest sum
  # of squared widths, and the first piece of the last line
  lines <- c(0, rep(Inf, n))
  cost <- c(0, rep(Inf, n))
  first <- integer(n)
  for (i in seq_len(n)) {
    for (j in i:1) {
      width <- end[i] - start[j]
      if (width > max_width && j < i) {
        break
      }
      new_lines <- lines[j] + 1
      new_cost <- cost[j] + width^2
      if (new_lines < lines[i + 1] || (new_lines == lines[i + 1] && new_cost < cost[i + 1])) {
        lines[i + 1] <- new_lines
        cost[i + 1] <- new_cost
        first[i] <- j
      }
    }
  }

  # From the last line to the first
  out <- character(0)
  i <- n
  while (i > 0) {
    j <- first[i]
    space[j] <- ""
    out <- c(paste0(space[j:i], pieces[j:i], collapse = ""), out)
    i <- j - 1
  }
  paste(out, collapse = sep)
}

#' Split a word after the slashes where a line may break
#'
#' Slashes with at least two letters on both sides, but not those of web
#' addresses, DOIs, and HTML tags.
#' @keywords internal
#' @noRd
split_at_slashes <- function(word) {
  if (grepl("://|www\\.|10\\.[0-9]{4,}/|<|\\.[[:alpha:]]{2,}/", word)) {
    return(word)
  }
  strsplit(
    gsub("([[:alpha:]]{2}[*_]*/)(?=[*_]*[[:alpha:]]{2})", "\\1\n", word, perl = TRUE),
    "\n",
    fixed = TRUE
  )[[1]]
}

# Markdown tags ----

#' Surrounds text with tags unless empty
#'
#' @param x character vector
#' @param tag opening tag, e.g., `<span>` or `**`
#' @param right_tag closing tag. By default, the opening tag with `<` replaced by `</` (e.g., `<span>` becomes `</span>`), so markdown tags such as `**` close with themselves.
#'
#' @return character vector
#' @export
#'
#' @examples
#' x <- c("hello", "", NA)
#' tagger(x, "<span>")
#' bold_md(x)
#' italic_md(x)
#' superscript_md(x)
#' subscript_md(x)
#' header_md("Level 1")
#' header_md("Level 2", 2)
tagger <- function(x, tag = "<span>", right_tag = gsub("^<", "</", tag)) {
  x <- as.character(x)
  y <- paste0(tag, x, right_tag, recycle0 = TRUE)
  y[is.na(x)] <- NA
  y[!nzchar(x)] <- ""
  y
}

#' @rdname tagger
#' @export
bold_md <- function(x) {
  tagger(x, "**")
}

#' @rdname tagger
#' @export
italic_md <- function(x) {
  tagger(x, "*")
}

#' @rdname tagger
#' @export
superscript_md <- function(x) {
  tagger(x, "^")
}

#' @rdname tagger
#' @export
subscript_md <- function(x) {
  tagger(x, "~")
}

#' @rdname tagger
#' @param level heading level
#' @export
header_md <- function(x, level = 1) {
  tagger(x, paste0(paste0(rep("#", level), collapse = ""), " "), right_tag = "")
}

# Spanner labels in headers ----

#' Prepend column spanner labels to data column labels
#'
#' @param data data.frame or tibble
#' @param label character of column spanner
#' @param ... columns (i.e., one or more tidyselect functions and/or a vector of quoted or unquoted variable names)
#' @param relocate relocate columns with same spanner label to be adjacent
#'
#' @return data.frame or tibble
#' @export
#'
#' @examples
#' d <- data.frame(y = 1:3, x1 = 2:4, x2 = 3:5)
#'
#' # Unquoted variable names
#' column_spanner_label(d, "Label", c(x1, x2))
#' # Character values (quoted variable names)
#' column_spanner_label(d, "Label", c("x1", "x2"))
#' # Tidyselect function (e.g., starts_with, ends_with, contains)
#' column_spanner_label(d, "Label", dplyr::starts_with("x"))
#' # Tidyselect range
#' column_spanner_label(d, "Label", x1:x2)
#' # Selected variables are relocated after the first selected variable
#' column_spanner_label(d, "Label", c(x2, y))
column_spanner_label <- function(data, label, ..., relocate = TRUE) {
  cnames <- dplyr::select(data, ...) |> colnames()
  if (length(cnames) > 0) {
    if (relocate) {
      data <- dplyr::relocate(
        .data = data,
        dplyr::any_of(cnames),
        .after = cnames[1]
      )
    }
    dplyr::rename_with(
      .data = data,
      .fn = \(x) paste0(label, "_", x),
      .cols = dplyr::any_of(cnames)
    )
  } else {
    data
  }
}
