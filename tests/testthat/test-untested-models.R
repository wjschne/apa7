m0 <- glm(am ~ wt, binomial, mtcars)
m1 <- glm(am ~ wt + hp, binomial, mtcars)
is_test <- \(tbl) grepl("^\\*(F|&chi;)\\*", trimws(tbl$Variable))
reason <- "does not simply add predictors"

test_that("a test that gives an error is left out with one warning", {
  skip_on_cran()
  local_mocked_bindings(chi2_change = \(...) stop("the matrix is singular"))
  warnings <- character(0)
  tbl <- withCallingHandlers(
    apa_parameters(list(m0, m1)),
    apa7_test_failed = \(w) {
      warnings <<- c(warnings, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  expect_length(warnings, 1)
  expect_match(warnings, "left out, because it gave an error", fixed = TRUE)
  expect_match(warnings, "the matrix is singular", fixed = TRUE)
  # The test of the first model is from what the model stores
  expect_identical(sum(is_test(tbl)), 1L)
  # The note does not give another reason
  expect_no_match(apa_note(tbl), reason, fixed = TRUE)
})

test_that("an error in the test of the first model gives a warning if nothing else gives the test", {
  local_mocked_bindings(stored_null_test = \(...) stop("no stored test"))
  expect_no_warning(first <- null_test(m0, "chisq"))
  expect_equal(first$statistic, m0$null.deviance - m0$deviance, tolerance = 1e-6)
  local_mocked_bindings(null_model = \(...) stop("no null model"))
  expect_warning(first <- null_test(m0, "chisq"), "no stored test", class = "apa7_test_failed")
  expect_true(is.na(first$statistic))
  # There is nothing to test in a model with only a constant
  expect_no_warning(null_test(glm(am ~ 1, binomial, mtcars), "chisq"))
})

test_that("braces in the message of an error are shown as they are", {
  expect_warning(out <- run_test(stop("bad {value}"), NA), "bad {value}", fixed = TRUE)
  expect_identical(out, NA)
})

test_that("notes say why a model has no test of the change in fit", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  data <- lme4::sleepstudy
  data$half <- rep(0:1, length.out = nrow(data))
  fits <- list(
    lme4::lmer(Reaction ~ Days + (1 | Subject), data),
    lme4::lmer(Reaction ~ half + (1 | Subject), data)
  )
  expect_no_warning(tbl <- apa_parameters(fits), class = "apa7_test_failed")
  expect_identical(sum(is_test(tbl)), 1L)
  expect_match(apa_note(tbl), paste("Model 2 has no test of the change in fit, because it", reason), fixed = TRUE)
  # Models that are tested have no such sentence
  expect_no_match(apa_note(apa_parameters(list(m0, m1))), reason, fixed = TRUE)
  # A first model with only a constant is not mentioned
  expect_no_match(apa_note(apa_parameters(list(glm(am ~ 1, binomial, mtcars), m0))), reason, fixed = TRUE)
})

test_that("one model that is not nested does not cost the others their tests", {
  skip_on_cran()
  skip_if_not_installed("geepack")
  data <- mtcars[order(mtcars$carb), ]
  fit <- \(f) geepack::geeglm(f, data = data, id = carb)
  tbl <- apa_parameters(list(fit(mpg ~ wt), fit(mpg ~ wt + hp), fit(mpg ~ qsec)))
  expect_identical(sum(is_test(tbl)), 2L)
  expect_match(apa_note(tbl), "Model 3 has no test", fixed = TRUE)
})

test_that("quantile regressions that are not nested, or are the same, have no warning", {
  skip_on_cran()
  skip_if_not_installed("quantreg")
  fit <- \(f) quantreg::rq(f, data = mtcars)
  expect_no_warning(tbl <- apa_parameters(list(fit(mpg ~ wt), fit(mpg ~ hp), fit(mpg ~ hp))))
  expect_match(apa_note(tbl), "Model 2 and Model 3 have no test of the change in fit, because they do not", fixed = TRUE)
})
