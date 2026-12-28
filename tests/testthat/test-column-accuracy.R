library(apa7)
library(testthat)

number <- c(1.23456, 2)

format_one <- function(cf, column = "Q", ...) {
  d <- stats::setNames(data.frame(number), column)
  apa_format_columns(d, column_formats = cf, ...)[[1]]
}

test_that("a column format can have its own accuracy", {
  cf <- column_formats(custom_columns = list(Q = column_format("Q", accuracy = .0001)))
  expect_equal(format_one(cf), c("1.2346", "2.0000"))
  # Whatever the accuracy of the others
  cf@accuracy <- .1
  expect_equal(format_one(cf), c("1.2346", "2.0000"))
  expect_equal(format_one(cf, "SE"), c("1.2", "2.0"))
  expect_equal(format_one(cf, accuracy = .001), c("1.2346", "2.0000"))
  expect_equal(format_one(cf, "SE", accuracy = .001), c("1.235", "2.000"))
  # A formatter's default follows the other columns
  own <- column_format("Q", formatter = \(x, accuracy = .0001, ...) align_chr(x, accuracy = accuracy))
  expect_equal(format_one(column_formats(accuracy = .1, custom_columns = list(Q = own))), c("1.2", "2.0"))
})

test_that("a column keeps its accuracy when the settings or its formatter change", {
  cf <- column_formats()
  cf$SE@accuracy <- .0001
  old <- apa7_defaults(column_formats = cf)
  withr::defer(do.call(apa7_defaults, old))
  se <- \() apa_format_columns(data.frame(SE = number, t = number))
  expect_equal(se()[[1]], c("1.2346", "2.0000"))
  expect_equal(se()[[2]], c("1.23", "2.00"))
  withr::local_options(apa7.accuracy = .1)
  expect_equal(se()[[1]], c("1.2346", "2.0000"))
  expect_equal(se()[[2]], c("1.2", "2.0"))
  cf$SE@formatter <- \(x, accuracy = .1, ...) paste0("<", trimws(align_chr(x, accuracy = accuracy)), ">")
  expect_equal(format_one(cf, "SE"), c("<1.2346>", "<2.0000>"))
  # Without one, it follows the setting again
  cf$SE@accuracy <- NULL
  expect_null(cf$SE@accuracy)
  expect_equal(format_one(cf, "SE"), c("<1.2>", "<2.0>"))
})

test_that("tables use the accuracy of each column in all of its rows", {
  cf <- column_formats()
  cf$Coefficient@accuracy <- .0001
  cf$CI@accuracy <- .001
  tbl <- apa_parameters(lm(mpg ~ wt, mtcars), predictor_parameters = c("Coefficient", "SE", "CI"), column_formats = cf)
  expect_match(tbl[[2]], "[.]\\d{4}$")
  expect_match(tbl[[3]], "[.]\\d{2}$")
  expect_match(tbl[[4]], "[.]\\d{3},.*[.]\\d{3}\\]$")
  skip_on_cran()
  skip_if_not_installed("lme4")
  fit <- lme4::lmer(Reaction ~ Days + (Days | Subject), lme4::sleepstudy)
  # Random effects are in the same column
  b <- trimws(apa_parameters(fit, column_formats = cf)[[2]])
  expect_match(b[nzchar(b)], "[.]\\d{4}$")
  expect_gt(sum(nzchar(b)), 4)
})

test_that("an accuracy that cannot be used gives an error", {
  expect_error(column_format("Q", accuracy = -1), "single positive number")
  expect_error(column_format("Q", accuracy = c(.1, .01)), "single positive number")
  expect_error(column_format("Q", formatter = \(x) x, accuracy = .1), "argument")
  cf <- column_format("Q", formatter = \(x) x)
  expect_error(cf@accuracy <- .1, "argument")
})

test_that("a column format needs only a name", {
  plain <- column_format("Q")
  expect_equal(c(plain@header, plain@latex), c("Q", "Q"))
  cf <- column_formats(custom_columns = list(Q = column_format("Q", header = "Quality")))
  expect_equal(format_one(cf), c("1.23", "2.00"))
  d <- apa_format_columns(data.frame(Q = c("a", "b")), column_formats = cf)
  expect_equal(d, tibble::tibble(Quality = c("a", "b")))
})
