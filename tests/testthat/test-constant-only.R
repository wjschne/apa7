# Models with only a constant, or without predictors, alone and first in lists

plain <- function(x) gsub("\u00a0|&nbsp;", " ", as.character(x))
shown <- c("Parameter", "Coefficient", "SE", "CI", "t", "p")

test_that("ivreg models with only a constant have the table of lm()", {
  skip_on_cran()
  skip_if_not_installed("ivreg")
  fit <- suppressWarnings(ivreg::ivreg(mpg ~ 1, data = mtcars))
  reference <- lm(mpg ~ 1, data = mtcars)
  for (vcov in list(NULL, "HC3")) {
    x <- apa_parameters(fit, predictor_parameters = shown, vcov = vcov)
    y <- apa_parameters(reference, predictor_parameters = shown, vcov = vcov)
    expect_equal(as.data.frame(x), as.data.frame(y), ignore_attr = TRUE)
  }
  x <- apa_parameters(fit, predictor_parameters = shown, ci = 0.9)
  y <- apa_parameters(reference, predictor_parameters = shown, ci = 0.9)
  expect_equal(as.data.frame(x), as.data.frame(y), ignore_attr = TRUE)

  larger <- ivreg::ivreg(mpg ~ wt | hp, data = mtcars)
  expect_no_warning(x <- apa_parameters(list(fit, larger)))
  expect_equal(sum(x$Variable == "Constant"), 2)
  expect_equal(sum(grepl("^\\*F\\*", x$Variable)), 1)
  expect_s3_class(apa_parameters(list(fit, larger), models = "columns"), "apa7_tbl")
})

test_that("WeightIt models with only a constant have a table", {
  skip_if_not_installed("WeightIt")
  w <- WeightIt::weightit(am ~ hp, data = mtcars, method = "glm")
  fit <- WeightIt::lm_weightit(mpg ~ 1, data = mtcars, weightit = w)
  x <- apa_parameters(fit)
  expect_equal(x$Variable, "Constant")
  expect_equal(trimws(x[["*B*"]]), sprintf("%.2f", coef(fit)))
  expect_no_match(plain(apa_note(x)), "covariate")
  larger <- WeightIt::lm_weightit(mpg ~ am, data = mtcars, weightit = w)
  x <- apa_parameters(list(fit, larger))
  expect_equal(sum(x$Variable == "Constant"), 2)
  expect_equal(sum(grepl("chi", x$Variable)), 1)
})

test_that("Cox models without predictors say so", {
  skip_on_cran()
  skip_if_not_installed("survival")
  Surv <- survival::Surv
  d <- na.omit(survival::lung[, c("time", "status", "age")])
  fit <- survival::coxph(Surv(time, status) ~ 1, data = d)
  larger <- survival::coxph(Surv(time, status) ~ age, data = d)
  expect_no_warning(x <- apa_parameters(fit))
  expect_equal(x$Variable, "No predictors")
  expect_true(all(is.na(x[-1]) | x[-1] == ""))
  expect_match(plain(apa_note(x)), "*N* = 228, with 165 events", fixed = TRUE)
  expect_no_warning(apa_performance(fit))

  expect_no_warning(x <- apa_parameters(list(fit, larger)))
  expect_equal(sum(x$Variable == "No predictors"), 1)
  expect_equal(sum(x$Variable == "*R*^2^~Nagelkerke~"), 2)
  expect_equal(apa_text(x, "age"), apa_text(apa_parameters(larger), "age"))
  # Side by side, the row would be empty
  x <- apa_parameters(list(fit, larger), models = "columns")
  expect_false("No predictors" %in% x$Variable)
  expect_true("Model 1_*B*" %in% names(x))
  expect_s3_class(apa_flextable(x), "flextable")
})

test_that("weighted Cox models and matched models without predictors say so", {
  skip_if_not_installed("survival")
  Surv <- survival::Surv
  strata <- survival::strata
  coxph <- survival::coxph
  fit <- survival::clogit(case ~ strata(stratum), data = infert)
  expect_equal(apa_parameters(fit)$Variable, "No predictors")
  skip_if_not_installed("WeightIt")
  w <- WeightIt::weightit(am ~ hp, data = mtcars, method = "glm")
  fit <- WeightIt::coxph_weightit(Surv(qsec, vs) ~ 1, data = mtcars, weightit = w)
  larger <- WeightIt::coxph_weightit(Surv(qsec, vs) ~ am, data = mtcars, weightit = w)
  expect_equal(apa_parameters(fit)$Variable, "No predictors")
  x <- apa_parameters(list(fit, larger))
  expect_equal(sum(x$Variable == "No predictors"), 1)
})
