# matrix_display ----

test_that("matrix_display() returns LaTeX with apa7's own class", {
  m <- matrix(1:4, 2, dimnames = list(c("a", "b"), c("x", "y")))
  out <- matrix_display(m)
  expect_s3_class(out, "apa7_latex")
  expect_false(inherits(out, "latex"))
  expect_match(out, "\\left[", fixed = TRUE)
  expect_match(out, "1 & 3", fixed = TRUE)
  expect_output(print(out), "\\begin{array}", fixed = TRUE)
  expect_s3_class(knitr::knit_print(out), "knit_asis")
})

test_that("matrix_display() works without names", {
  out <- matrix_display(diag(2), bracket = "(", include_names = FALSE)
  expect_equal(unclass(out), "\\left(\n\\begin{array} {@{} c c @{}}\n1 & 0\\\\\n0 & 1\n\\end{array}\n\\right)")
})

test_that("matrix_display() prints when Hmisc, with its own latex class, is loaded", {
  # mediation loads Hmisc, which has a print method for class "latex"
  skip_if_not_installed("mediation")
  requireNamespace("mediation", quietly = TRUE)
  skip_if_not("Hmisc" %in% loadedNamespaces())
  expect_output(print(matrix_display(diag(2))), "\\begin{array}", fixed = TRUE)
})

# Brackets after font commands ----

# The LaTeX of a flextable, as in a PDF document made with xelatex
print_latex <- function(ft) {
  old <- knitr::opts_knit$get(c("rmarkdown.pandoc.to", "rmarkdown.pandoc.args"))
  on.exit(knitr::opts_knit$set(old))
  knitr::opts_knit$set(
    rmarkdown.pandoc.to = "latex",
    rmarkdown.pandoc.args = c("--pdf-engine", "xelatex")
  )
  knitr::knit_print(ft)
}
unprotected <- "\\\\fontspec\\{[^{}]*\\}\\s*\\["

test_that("brackets are protected from the font command before them", {
  expect_equal(
    protect_latex_brackets("{\\fontspec{Times New Roman} [0.12,}"),
    "{\\fontspec{Times New Roman} {}[0.12,}"
  )
  # Other text, and other brackets, are unchanged
  other <- c("{\\fontspec{Arial} 0.12 [a]}", "\\cmidrule[0.5pt]{1-2}", "{\\fontspec{Arial} \\textit{[}}")
  expect_equal(protect_latex_brackets(other), other)
})

test_that("tables with intervals print LaTeX without unprotected brackets", {
  skip_on_cran()
  ft <- lm(mpg ~ wt, data = mtcars) |>
    apa_parameters(predictor_parameters = c("Parameter", "Coefficient", "CI")) |>
    apa_flextable()
  out <- print_latex(ft)
  expect_match(out, "{}[", fixed = TRUE)
  expect_no_match(out, unprotected)
  # The LaTeX packages the table needs are kept
  expect_s3_class(out, "knit_asis")
  expect_gt(length(attr(out, "knit_meta")), 0)

  # Tables made by hand, and text added after apa_flextable()
  d <- data.frame(Term = "a", Interval = "[0.12, 0.48]")
  expect_no_match(print_latex(apa_style(flextable::flextable(d))), unprotected)
  changed <- flextable::compose(apa_flextable(d), i = 1, j = 1, value = flextable::as_paragraph("[b]"))
  expect_no_match(print_latex(changed), unprotected)

  # Tables whose notes cite references
  cited <- apa_flextable(d, note = paste("[1]", cite("holmSimpleSequentiallyRejective1979")))
  expect_no_match(print_latex(cited), unprotected)
})

test_that("backslashes in cells are written in LaTeX", {
  expect_equal(end_latex_backslashes("\\textbackslashalpha \\textbackslash{} \\textbackslash 1"), "\\textbackslash{}alpha \\textbackslash{} \\textbackslash 1")
  # Fixed in flextable 0.10.6. Remove the workaround when apa7 requires that
  # version (TEST-7)
  skip_on_cran()
  skip_if(utils::packageVersion("flextable") >= "0.10.6", "flextable writes backslashes correctly")
  old <- knitr::opts_knit$get(c("out.format", "rmarkdown.pandoc.to"))
  withr::defer(knitr::opts_knit$set(old))
  knitr::opts_knit$set(out.format = "latex", rmarkdown.pandoc.to = "latex")
  out <- suppressWarnings(as.character(knitr::knit_print(flextable::flextable(data.frame(x = "\\alpha")))))
  expect_match(out, "\\textbackslashalpha", fixed = TRUE)
})

test_that("code in cells has the document's code font in LaTeX", {
  expect_equal(
    name_latex_code_font("{\\fontspec{monospace} mean} {\\fontspec{Arial} a}"),
    "{\\ttfamily{} mean} {\\fontspec{Arial} a}"
  )
})

test_that("flextable still leaves brackets unprotected after \\fontspec (knit_print.apaflextable())", {
  # Checked with flextable 0.10.5. When this fails, remove the workaround
  # (TEST-7)
  skip_on_cran()
  expect_match(print_latex(flextable::flextable(data.frame(a = "[1, 2]"))), unprotected)
})

test_that("carets in cells do not start a new line in LaTeX", {
  # (flextable 0.10.5)
  expect_equal(apa7:::end_latex_backslashes("a \\\\\\textasciicircum b"), "a \\textasciicircum b")
  expect_equal(apa7:::end_latex_backslashes("a \\textasciicircum b"), "a \\textasciicircum b")
})

test_that("tables without captions do not use a number in LaTeX", {
  ft <- apa_flextable(data.frame(x = c("a", "b"), y = c(1.5, 2.5)), note = "A note.")
  out <- print_latex(ft)
  expect_match(out, "\\\\begingroup.*\\\\begin\\{longtable.*\\\\end\\{longtable\\}\n\\\\endgroup.*\\\\setcounter\\{table\\}")
  # LaTeX numbers those with captions
  expect_no_match(print_latex(flextable::set_caption(ft, "A caption")), "apasevennumber", fixed = TRUE)
  local_mocked_bindings(is_apaquarto_document = function() TRUE, .package = "apa7")
  expect_no_match(print_latex(ft), "apasevennumber", fixed = TRUE)
})
