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
#' In Typst, see `fix_typst_scripts()` and `join_typst_padding()`.
#' @param x a flextable made by [apa_flextable()] or [apa_style()]
#' @param ... passed to [knitr::knit_print()]
#' @returns the printed flextable
#' @keywords internal
#' @noRd
#' @exportS3Method knitr::knit_print
knit_print.apaflextable <- function(x, ...) {
  class(x) <- setdiff(class(x), "apaflextable")
  out <- knitr::knit_print(x, ...)
  if (is.character(out) && isTRUE(knitr::pandoc_to("typst"))) {
    out[] <- out |>
      fix_typst_scripts(sizes = flextable_font_sizes(x)) |>
      join_typst_padding()
    return(out)
  }
  if (!is.character(out) || !knitr::is_latex_output()) {
    return(out)
  }
  # Keeps the attributes (e.g., the LaTeX packages the table needs)
  out[] <- protect_latex_brackets(out)
  out
}

#' Put an empty group between a font and a bracket that follows it
#' @param x character vector of LaTeX
#' @keywords internal
#' @noRd
protect_latex_brackets <- function(x) {
  gsub("(\\\\fontspec\\{[^{}]*\\})\\s*\\[", "\\1 {}[", x)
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
