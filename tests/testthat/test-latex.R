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
  expect_equal(unclass(out), "\\left( \n1 & 0\\\\\n0 & 1\n\\right)")
})

test_that("matrix_display() prints when Hmisc, with its own latex class, is loaded", {
  # mediation loads Hmisc, which has a print method for class "latex"
  skip_if_not_installed("mediation")
  requireNamespace("mediation", quietly = TRUE)
  skip_if_not("Hmisc" %in% loadedNamespaces())
  expect_output(print(matrix_display(diag(2))), "\\begin{array}", fixed = TRUE)
})
