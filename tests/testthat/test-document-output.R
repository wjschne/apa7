# What tables look like in Word, Typst, and LaTeX documents, and in journals

# Runs code as in a document rendered to a format
in_document <- function(to, code) {
  old <- knitr::opts_knit$get("rmarkdown.pandoc.to")
  on.exit(knitr::opts_knit$set(rmarkdown.pandoc.to = old))
  knitr::opts_knit$set(rmarkdown.pandoc.to = to)
  code
}

# Rows kept on ----
# the page of the next row

kept <- function(ft, part = "body") {
  unname(apply(ft[[part]]$styles$pars$keep_with_next$data, 1, all))
}

test_that("a table that fits on a page is kept whole in Word", {
  ft <- apa_flextable(head(mtcars[, 1:3], 4))
  expect_equal(kept(ft, "header"), TRUE)
  # The last row has nothing to stay with
  expect_equal(kept(ft), c(TRUE, TRUE, TRUE, FALSE))
  # but a note
  with_note <- apa_flextable(head(mtcars[, 1:3], 4), note = "A note.")
  expect_equal(kept(with_note), rep(TRUE, 4))
  old <- knitr::opts_current$get("apa-note")
  withr::defer(knitr::opts_current$set("apa-note" = old))
  knitr::opts_current$set("apa-note" = "A note.")
  expect_equal(kept(apa_flextable(head(mtcars[, 1:3], 4))), rep(TRUE, 4))
})

test_that("a table taller than a page keeps its headings with their rows in Word", {
  d <- data.frame(Group = rep(c("A", "B"), each = 15), x = 1:30, y = 1:30)
  ft <- apa_flextable(d, row_title_column = Group)
  # (Headings are in rows 1 and 17)
  expect_equal(which(kept(ft)), c(1, 17, 31))
  # More rows fit with single spacing
  expect_equal(sum(kept(apa_flextable(d, line_spacing = 1))), 29)
  expect_no_error(apa_flextable(d[0, ]))
})

# Typst ----

test_that("superscripts and subscripts are made smaller only once in Typst", {
  small <- '#super[#text(style: "italic", size: 7.2pt, fill: rgb("000000"))[2]]'
  full <- '#super[#text(style: "italic", size: 12pt, fill: rgb("000000"))[2]]'
  expect_equal(fix_typst_scripts(small, 12), full)
  expect_equal(fix_typst_scripts(sub("super", "sub", small), 12), sub("super", "sub", full))
  # Sizes that are right, and other text, are unchanged
  other <- c(full, "#text(size: 7.2pt)[2]")
  expect_equal(fix_typst_scripts(other, c(12, 10)), other)

  skip_on_cran()
  ft <- data.frame(x = "*R*^2^~a~", y = 1) |> apa_flextable()
  out <- paste(in_document("typst", knitr::knit_print(ft)), collapse = "\n")
  expect_match(out, "#super\\[#text\\([^)]*size: 12pt")
  expect_match(out, "#sub\\[#text\\([^)]*size: 12pt")
  expect_no_match(out, "7.2pt", fixed = TRUE)
})

test_that("padding stays with its number in Typst", {
  expect_equal(join_typst_padding("[\u2007\u200a8.54, \u200a15.29]"), "[\u2007\u200a\u20608.54, \u200a\u206015.29]")
  expect_equal(join_typst_padding("8.54\u200a"), "8.54\u200a")
})

# LaTeX ----

test_that("notes write R-hat as math in LaTeX", {
  note <- "All *R\u0302* \u2264 1.01."
  expect_equal(latex_hats(note), note)
  expect_equal(in_document("latex", latex_hats(note)), "All $\\hat{R}$ \u2264 1.01.")
})

# Journal mode ----

test_that("tables have the size of the text in apaquarto's journal mode", {
  skip_if_not_installed("jsonlite")
  withr::defer(apa7_defaults(reset = TRUE))
  render <- function(mode) {
    info <- withr::local_tempfile(fileext = ".json")
    jsonlite::write_json(list(format = list(metadata = list(documentmode = mode))), info, auto_unbox = TRUE)
    withr::local_envvar(QUARTO_EXECUTE_INFO = info)
    withr::local_options(knitr.in.progress = TRUE)
    flextable_font_sizes(apa_flextable(head(mtcars[, 1:3]), note = "A note."))
  }
  expect_equal(render("jou"), 10)
  expect_equal(render("man"), 12)
  apa7_defaults(font_size = 11)
  expect_equal(render("jou"), 11)
})

# Short expressions ----

test_that("short expressions in cells stay on one line", {
  d <- data.frame(Variable = c("Model 1", "Mean inter-item *r*", "Scale mean (*k* = 5)", "Two words"), y = 1:4)
  names(d)[2] <- "high (*n* = 23)"
  ft <- apa_flextable(d)
  expect_equal(
    cell_texts(ft, "body", "Variable"),
    c("Model\u00a01", "Mean inter-item\u00a0r", "Scale mean (k\u00a0=\u00a05)", "Two words")
  )
  expect_equal(cell_texts(ft, "header", names(d)[2]), "high (n\u00a0=\u00a023)")
})
