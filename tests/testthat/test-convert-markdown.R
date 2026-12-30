library(apa7)
library(testthat)

skip_if_not(rmarkdown::pandoc_available("2.0.6"))

# Start with nothing converted, and count what ftExtra is asked to convert
local_conversions <- function(env = parent.frame()) {
  settings <- apa7:::the
  old <- settings$markdown_cache
  withr::defer(settings$markdown_cache <- old, envir = env)
  settings$markdown_cache <- list()
  counts <- new.env()
  counts$n <- 0
  convert <- ftExtra::as_paragraph_md
  local_mocked_bindings(
    as_paragraph_md = function(...) {
      counts$n <- counts$n + 1
      convert(...)
    },
    .package = "ftExtra",
    .env = env
  )
  counts
}

# The flextable that ftExtra makes, one part at a time
ftextra_table <- function(ft) {
  for (part in c("header", "body")) {
    ft <- ftExtra::colformat_md(ft, j = dplyr::everything(), part = part)
  }
  ft
}

test_that("cells are converted as ftExtra::colformat_md() converts them", {
  skip_on_cran()
  local_conversions()
  d <- data.frame(
    x = c("a", "b **c** d", "it's -- \"q\"", "&numsp;1.20^a^"),
    y = c("*t*~1~", "", NA, "$x + 1$"),
    z = c("\u20031.5", "5 < 6", "\\*", "&beta;")
  )
  names(d)[2] <- "*M*"
  # The second has no bold or italics in the body, although the first has
  # The third has a link and code, which change the formats of other cells
  tables <- list(
    d,
    data.frame(a = c("x", "a"), b = c("1^a^", "")),
    data.frame(a = c("x", "[a](https://cran.r-project.org)"), b = c("`1`", "*b*"))
  )
  for (data in tables) {
    ft <- flextable::flextable(data)
    converted <- ft
    for (part in c("header", "body")) {
      converted <- apa7:::format_markdown_cells(converted, names(data), part)
    }
    # (Except for the spaces that glue_cells() makes non-breaking)
    glued <- ft
    for (part in c("header", "body")) {
      glued <- apa7:::glue_cells(glued, names(data), part)
    }
    expect_identical(converted, ftextra_table(glued))
    # And from the cache
    again <- ft
    for (part in c("header", "body")) {
      again <- apa7:::format_markdown_cells(again, names(data), part)
    }
    expect_identical(again, converted)
  }
})

test_that("a table is converted once, and not again", {
  skip_on_cran()
  counts <- local_conversions()
  tbl <- apa_parameters(lm(mpg ~ wt + hp, data = mtcars))
  first <- apa_flextable(tbl, note = TRUE)
  expect_equal(counts$n, 1)
  expect_identical(apa_flextable(tbl, note = TRUE), first)
  expect_equal(counts$n, 1)
  # Another table converts only what is new
  apa_flextable(tbl, note = "Another note.")
  expect_equal(counts$n, 2)
  # What was converted for another document is not used
  settings <- apa7:::the
  settings$markdown_context <- "another document"
  apa_flextable(tbl, note = TRUE)
  expect_equal(counts$n, 3)
})

test_that("text that affects other cells is left to ftExtra", {
  expect_equal(
    apa7:::needs_context(c("[@cohen1988]", "a^[A note.]", "a[^1]", "![](a.png)", "1.2^a^", "[.1, .2]")),
    c(TRUE, TRUE, TRUE, TRUE, FALSE, FALSE)
  )
  expect_true(all(apa7:::needs_context(c(
    "[a](b)", "[a]{.underline}", "https://x.org", "`x`", "    x", "<b>x</b>", "$\\alpha$", "::: a"
  ))))
  # What apa7 writes
  expect_false(any(apa7:::needs_context(c(
    "*p*", "&lt;&nbsp;.001^\\*\\*\\*^", "< .001", "&Delta;*R*^2^", "[\u22120.10, 1.20]", "*t*~(23)~", " x", "a\nb"
  ))))
  skip_on_cran()
  local_conversions()
  d <- data.frame(x = c("a^[First.]", "b"), y = c("c", "d^[Second.]"))
  ft <- flextable::flextable(d)
  converted <- apa7:::format_markdown_cells(ft, c("x", "y"), "body")
  expect_equal(flextable::nrow_part(converted, "footer"), 2)
  text <- "See @cohen1988."
  expect_identical(apa7:::note_paragraph(text), ftExtra::as_paragraph_md(paste0("*Note*. ", text)))
  # Not kept, because they depend on the document
  expect_false(any(grepl("@|First", names(apa7:::the$markdown_cache))))
})
