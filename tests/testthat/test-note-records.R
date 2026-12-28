test_that("note records accept only the fields of their kind of table", {
  record <- note_record("chisq", variable = "a", n_dropped = 2)
  expect_identical(record$n_dropped, 2)
  # A field without a value is NULL, not one with a longer name
  expect_null(record$percent)
  expect_error(record$n, "no field \"n\"")
  expect_error(record[["dropped"]], "no field")
  expect_error(record$dropped <- 1, "no field")
  expect_error(note_record("chisq", dropped = 1), "no field")
  expect_error(note_record("nothing"), "kind of table")
  record$percent <- TRUE
  expect_true(record$percent)
  record$percent <- NULL
  expect_null(record$percent)
  expect_s3_class(record, "apa7_note_record")
})

test_that("the fields that the method of a model gives are checked", {
  expect_error(parameters_note_record(list(sentences = "a"), headers = "b"), "no field \"sentences\"")
  expect_error(
    parameters_note_record(c(list(n = "a"), list(n = "b")), headers = "c"),
    "more than once"
  )
})

test_that("a record can become another kind that has all of its fields", {
  record <- note_record("parameters", headers = "a")
  record$table <- "modelbased"
  record$held <- "b"
  expect_identical(record$held, "b")
  expect_error(record$table <- "parameters", "held")
})

test_that("notes can still be made from records without a class", {
  tbl <- apa_parameters(lm(mpg ~ wt, mtcars))
  expected <- apa_note(tbl)
  attr(tbl, "apa_note") <- unclass(attr(tbl, "apa_note"))
  expect_identical(apa_note(tbl), expected)
})

test_that("tables have checked records", {
  skip_on_cran()
  tables <- list(
    apa_parameters(lm(mpg ~ wt, mtcars)),
    apa_parameters(list(lm(mpg ~ wt, mtcars), lm(mpg ~ wt + hp, mtcars))),
    apa_performance_comparison(lm(mpg ~ wt, mtcars), lm(mpg ~ wt + hp, mtcars)),
    apa_anova(aov(mpg ~ factor(cyl), mtcars)),
    apa_chisq(mtcars[c("cyl", "am")]),
    apa_cor(mtcars[1:3])
  )
  for (tbl in tables) expect_s3_class(attr(tbl, "apa_note"), "apa7_note_record")
})

test_that("something reads every field, so that no fact is lost", {
  skip_on_cran()
  package <- asNamespace("apa7")
  code <- unlist(lapply(ls(package, all.names = TRUE), \(name) {
    f <- get(name, envir = package)
    if (is.function(f)) deparse(f, width.cutoff = 500)
  }))
  # (Not where a field is changed)
  code <- gsub("[$][A-Za-z0-9_.]+ <- ", " <- ", code)
  fields <- unique(unlist(note_fields))
  is_read <- vapply(fields, \(f) {
    any(grepl(paste0("[$]", f, "($|[^A-Za-z0-9_.])|(\\[\\[|pick\\(|records, )\"", f, "\""), code))
  }, logical(1))
  expect_identical(fields[!is_read], character(0))
})

test_that("lists of models keep every field of their models' records", {
  one <- names(parameters_note_record(list(), headers = "a"))
  both <- names(merge_parameters_note_records(list(parameters_note_record(list(), headers = c(p = "a")))))
  # (Lists of models have no equivalence tests)
  expect_setequal(one, c(both, "equivalence"))
})
