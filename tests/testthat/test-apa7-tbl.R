# Tables made by other packages, with as_apa7_tbl()

d <- data.frame(Variable = c("Constant", "Age"), Population = c("10.00", "0.50"))

test_that("as_apa7_tbl() makes a tibble that is an apa7 table", {
  tbl <- as_apa7_tbl(d)
  expect_s3_class(tbl, c("apa7_tbl", "tbl_df"), exact = FALSE)
  expect_equal(as.data.frame(tbl), d)
  expect_error(apa_note(tbl), "no table note information")
  expect_error(as_apa7_tbl(1:3), "must be a data frame")
})

test_that("the note has the sentences that were given, by kind", {
  tbl <- as_apa7_tbl(d, note = c(
    "Values are those of the population.",
    n = "The model has 3 levels.",
    "*N* = 32.",
    abbreviations = "*SD* = standard deviation.",
    probability = "**p* < .05."
  ))
  note <- apa_note(tbl, collapse = NULL)
  expect_length(note, 5)
  expect_equal(note[1:2], c("Values are those of the population.", "The model has 3 levels."))
  expect_no_match(note, "kind:")
  expect_length(apa_note(tbl, collapse = NULL, exclude = "n"), 3)
  expect_equal(
    apa_note(tbl, exclude = c("n", "abbreviations", "probability")),
    "Values are those of the population."
  )
  expect_match(apa_note(tbl, exclude = "methods"), "^The model has 3 levels")
})

test_that("a note that a table has is kept unless there is a new one", {
  tbl <- apa_parameters(lm(mpg ~ wt, mtcars))
  expect_identical(as_apa7_tbl(tbl), tbl)
  expect_equal(apa_note(as_apa7_tbl(tbl, note = "New.")), "New.")
})

test_that("bad notes and columns are refused", {
  expect_error(as_apa7_tbl(d, note = c(size = "a")), "Not recognized: \"size\"")
  expect_error(as_apa7_tbl(d, note = 1), "character vector")
  expect_error(as_apa7_tbl(d, note = NA_character_), "missing values")
  expect_error(as_apa7_tbl(d, no_format_columns = "p"), "not columns")
})

test_that("the note is placed below the table, and finished columns are left alone", {
  skip_on_cran()
  skip_if_not(rmarkdown::pandoc_available())
  d <- data.frame(Variable = c("a", "b"), p = c("0.0400", "0.5000"))
  text <- \(part) gsub("\\s+", " ", paste(purrr::map_chr(part$content$data[, 1], \(x) paste(x$txt, collapse = "")), collapse = " "))
  values <- \(ft) purrr::map_chr(ft$body$content$data[, 2], \(x) paste(x$txt, collapse = ""))
  finished <- as_apa7_tbl(d, note = "Values are those of the population.", no_format_columns = "p")
  ft <- apa_flextable(finished, note = TRUE)
  expect_match(text(ft$footer), "Values are those of the population")
  expect_equal(values(ft), d$p)
})
