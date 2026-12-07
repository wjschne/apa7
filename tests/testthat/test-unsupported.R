# Classes that inherit an apa7 method that does not fit them give an error
# instead of a table with wrong labels. The errors depend only on the class,
# so objects with the class of a tobit model (AER) stand in for real ones,
# without that package.

test_that("conditional logistic regression models give an error", {
  skip_if_not_installed("survival")
  # clogit() calls coxph() without its namespace, so survival must be attached
  withr::local_package("survival")
  fit <- survival::clogit(
    case ~ spontaneous + induced + survival::strata(stratum),
    data = infert
  )
  expect_error(apa_parameters(fit), "Conditional logistic regression")
  expect_error(apa_performance(fit), "not supported yet")
  expect_error(apa_parameters(list(fit, fit)), "Conditional logistic regression")
  expect_error(apa_performance_comparison(fit, fit), "Conditional logistic regression")
})

test_that("tobit models give an error", {
  fit <- structure(list(), class = c("tobit", "survreg"))
  expect_error(apa_parameters(fit), "Tobit models")
  expect_error(apa_performance(fit), "not supported yet")
  expect_error(apa_performance_comparison(fit, fit), "Tobit models")
})

# Checked classes and models without a method (TAB-9) ----

test_that("every method's class is in the registry of checked classes", {
  ns <- readLines(system.file("NAMESPACE", package = "apa7"))
  if (length(ns) == 0) {
    ns <- readLines(testthat::test_path("..", "..", "NAMESPACE"))
  }
  for (generic in names(apa7:::checked_model_classes)) {
    methods <- sub(
      paste0("^S3method[(]", generic, ",(.+)[)]$"), "\\1",
      grep(paste0("^S3method[(]", generic, ","), ns, value = TRUE)
    )
    methods <- setdiff(methods, c("list", "default", "clogit", "tobit"))
    checked <- apa7:::checked_model_classes[[generic]]
    known <- union(names(checked), unlist(checked))
    expect_true(all(methods %in% known), label = paste(generic, toString(setdiff(methods, known))))
  }
})

test_that("models that inherit a method not checked for them get a warning", {
  rlang::local_options(rlib_warning_verbosity = "verbose")
  fit <- lm(mpg ~ wt, data = mtcars)
  class(fit) <- c("mylm", class(fit))
  expect_warning(apa_parameters(fit), "has not been checked for models of class <mylm>")
  expect_warning(apa_performance(fit), "get the table for <lm> models")
  # Checked classes get no warning
  expect_no_warning(apa_parameters(lm(mpg ~ wt, data = mtcars)))
})

test_that("objects without a table method get a clear error", {
  expect_error(
    apa_parameters(structure(list(), class = "notamodel")),
    "has no table for objects of class <notamodel>"
  )
  # Nonlinear least squares: parameters has a method, apa7 has none
  fit <- stats::nls(mpg ~ a * exp(b * wt), data = mtcars, start = list(a = 40, b = -0.3))
  expect_error(apa_parameters(fit), "easystats packages support this model")
  expect_error(apa_parameters(fit), "parameters::model_parameters", fixed = TRUE)
  # The basic table the error suggests works
  expect_s3_class(
    parameters::model_parameters(fit) |> apa_format_columns() |> apa_flextable(),
    "flextable"
  )
})

test_that("models without a fit-statistics table are not compared", {
  # Before, such models (e.g., instrumental-variable models, before apa7
  # had a table for them) got F tests from changes in R2
  m1 <- lm(mpg ~ wt, data = mtcars)
  m2 <- lm(mpg ~ wt + hp, data = mtcars)
  class(m1) <- class(m2) <- "notamodel"
  expect_error(
    apa_performance_comparison(m1, m2),
    "cannot compare models of class <notamodel>"
  )
  fit <- stats::nls(mpg ~ a * exp(b * wt), data = mtcars, start = list(a = 40, b = -0.3))
  expect_error(apa_performance_comparison(fit, fit), "cannot compare models of class <nls>")
  # Supported models are compared as before
  expect_s3_class(
    apa_performance_comparison(lm(mpg ~ wt, data = mtcars), lm(mpg ~ wt + hp, data = mtcars)),
    "tbl_df"
  )
})
