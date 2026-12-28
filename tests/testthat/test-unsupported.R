# Classes that inherit an apa7 method that does not fit them give an error
# instead of a table with wrong labels.

test_that("classes listed as unsupported give an error in lists and are listed", {
  skip_on_cran()
  # No class is unsupported now; a made-up one checks the mechanism
  local_mocked_bindings(unsupported_reasons = list(
    mylm = c("Models of class {.cls mylm} are not supported yet.", i = "Their labels would be wrong.")
  ))
  fit <- lm(mpg ~ wt, data = mtcars)
  class(fit) <- c("mylm", class(fit))
  expect_error(apa_performance_comparison(fit, fit), "not supported yet")
  expect_error(suppressWarnings(apa_parameters(list(fit, fit))), "class <mylm>")
  m <- apa_supported_models()
  expect_false(all(m$supported[m$class == "mylm"]))
  expect_match(m$note[m$class == "mylm"][1], "labels would be wrong")
  expect_no_match(m$note[m$class == "mylm"][1], "{", fixed = TRUE)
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
    methods <- setdiff(methods, c("list", "default"))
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
  skip_on_cran()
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
