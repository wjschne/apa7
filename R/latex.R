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
  bracket <- match.arg(bracket)
  if (bracket == "") {
    rbracket <- ""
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
    M <- paste0("\\left", bracket, " \n", M, "\n\\right", rbracket)
  }
  # M <- paste0("\\begin{", bracket, "}\n", M, "\n\\end{", bracket, "}")
  # A class of apa7's own, so that methods for other packages' "latex" class
  # (e.g., Hmisc's print.latex) do not apply
  class(M) <- c("apa7_latex", class(M))
  M
}
