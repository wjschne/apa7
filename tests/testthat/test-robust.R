skip_if_not_installed("robustbase")
skip_if_not_installed("MASS")
skip_if_not_installed("carData")

# Removes figure-space padding, too
strip <- function(x) trimws(x, whitespace = "[\\h\\v]")

davis <- stats::na.omit(carData::Davis[, c("weight", "repwt", "sex")])
davis$Sex <- factor(davis$sex, levels = c("F", "M"), labels = c("Female", "Male"))
mm <- robustbase::lmrob(repwt ~ weight * Sex, data = davis)
mm_additive <- robustbase::lmrob(repwt ~ weight + Sex, data = davis)
huber <- MASS::rlm(repwt ~ weight * Sex, data = davis)

test_that("robust regression tables have no standardized coefficients", {
  tbl <- apa_parameters(mm)
  expect_s3_class(tbl, "apa7_tbl")
  expect_equal(colnames(tbl), c("Variable", "*B*", "*SE*", "*t*(179)", "*p*"))
  expect_equal(strip(tbl$`*B*`[2]), sprintf("%.2f", stats::coef(mm)[["weight"]]))
  expect_equal(colnames(apa_parameters(huber)), colnames(tbl))
})

test_that("the note names the estimator, the weights, and the down-weighted cases", {
  skip_on_cran()
  note <- apa_note(apa_parameters(mm))
  expect_match(note, "MM-estimation with bisquare weights (Yohai, 1987).", fixed = TRUE)
  expect_match(note, "Standard errors are robust estimates.", fixed = TRUE)
  expect_match(note, "*N*\u00A0=\u00A0183.", fixed = TRUE)
  low <- sum(mm$rweights < .1)
  expect_match(note, paste0("Cases with weights below .10 (*n*\u00A0=\u00A0", low, ")"), fixed = TRUE)

  expect_match(apa_note(apa_parameters(huber)), "M-estimation with Huber weights (Huber, 1964).", fixed = TRUE)
  bisquare <- MASS::rlm(repwt ~ weight * Sex, data = davis, psi = MASS::psi.bisquare)
  expect_match(apa_note(apa_parameters(bisquare)), "M-estimation with bisquare weights", fixed = TRUE)
  mm_rlm <- MASS::rlm(repwt ~ weight * Sex, data = davis, method = "MM")
  expect_match(apa_note(apa_parameters(mm_rlm)), "MM-estimation with bisquare weights (Yohai, 1987).", fixed = TRUE)
  expect_match(apa_note(apa_parameters(mm_rlm)), "asymptotic estimates", fixed = TRUE)
})

test_that("apa_performance() gives the robust R2 and the robust scale", {
  perf <- apa_performance(mm)
  expect_equal(colnames(perf), c("*R*^2^~robust~", "*s*~robust~"))
  expect_equal(perf$`*R*^2^~robust~`, sub("^0", "", sprintf("%.2f", summary(mm)$r.squared)))
  expect_equal(strip(perf$`*s*~robust~`), sprintf("%.2f", mm$scale))
  expect_equal(strip(apa_performance(huber)$`*s*~robust~`), sprintf("%.2f", huber$s))
})

test_that("lmrob models are compared with robust Wald tests, and rlm models without tests", {
  skip_on_cran()
  comparison <- apa_performance_comparison(mm_additive, mm)
  wald <- as.data.frame(stats::anova(mm, mm_additive))
  expect_equal(strip(comparison$`*&chi;*^2^`[2]), sprintf("%.2f", wald$Test.Stat[2]))
  expect_equal(strip(comparison$`*df*`[2]), "1")
  huber_additive <- MASS::rlm(repwt ~ weight + Sex, data = davis)
  expect_equal(colnames(apa_performance_comparison(huber_additive, huber)), c("Model", "*s*~robust~"))
  # In lists, the down-weighted cases of each model are in one sentence
  note <- apa_note(apa_parameters(list(mm_additive, mm)))
  expect_match(note, "in the models, in order)", fixed = TRUE)
  expect_equal(lengths(regmatches(note, gregexpr("Estimates are from", note, fixed = TRUE))), 1)
})

test_that("rlm models that did not converge give a warning", {
  set.seed(1)
  bad <- suppressWarnings(MASS::rlm(repwt ~ weight * Sex, data = davis, maxit = 1))
  expect_false(bad$converged)
  expect_warning(apa_parameters(bad), "did not converge")
})

# Robust GLMs (glmrob) ----

test_that("glmrob models get the glm table with a robust note", {
  skip_if_not_installed("robustbase")
  data(foodstamp, package = "robustbase", envir = environment())
  fit <- robustbase::glmrob(
    participation ~ tenancy + suppl.income + log(income + 1),
    family = binomial,
    data = foodstamp
  )
  tbl <- apa_parameters(fit)
  expect_equal(colnames(tbl), c("Variable", "*B*", "*SE*", "*OR*", "*z*", "*p*"))
  co <- summary(fit)$coefficients
  expect_equal(trimws(tbl$`*SE*`[2]), sprintf("%.2f", co["tenancy", "Std. Error"]))
  note <- apa_note(tbl)
  expect_match(note, "robust logistic regression using Mallows quasi-likelihood estimation (Cantoni & Ronchetti, 2001), with Huber weights for the residuals (tuning constant\u00A0=\u00A01.345).", fixed = TRUE)
  expect_match(note, "Standard errors are robust estimates. *N*\u00A0=\u00A0150.", fixed = TRUE)
  expect_no_match(note, "leverage", fixed = TRUE)
  expect_no_warning(apa_parameters(fit))
  # Weights for the predictors, and cases with weights near 0
  fit_x <- robustbase::glmrob(
    participation ~ tenancy + suppl.income + log(income + 1),
    family = binomial,
    data = foodstamp,
    weights.on.x = "hat"
  )
  note <- apa_note(apa_parameters(fit_x))
  expect_match(note, "and weights for the predictors from their leverage.", fixed = TRUE)
  expect_match(note, "Cases with weights below .10 (*n*\u00A0=\u00A01)", fixed = TRUE)
})

test_that("robust Poisson models show incidence rate ratios", {
  skip_if_not_installed("robustbase")
  data(epilepsy, package = "robustbase", envir = environment())
  fit <- robustbase::glmrob(Ysum ~ Age10 + Base4 * Trt, family = poisson, data = epilepsy)
  tbl <- apa_parameters(fit)
  expect_true("*IRR*" %in% colnames(tbl))
  expect_match(apa_note(tbl), "robust Poisson regression using Mallows", fixed = TRUE)
})

test_that("glmrob models have no fit statistics and are compared with robust Wald tests", {
  skip_on_cran()
  skip_if_not_installed("robustbase")
  data(foodstamp, package = "robustbase", envir = environment())
  f1 <- robustbase::glmrob(participation ~ tenancy + suppl.income, family = binomial, data = foodstamp)
  f2 <- robustbase::glmrob(
    participation ~ tenancy + suppl.income + log(income + 1),
    family = binomial,
    data = foodstamp
  )
  expect_error(apa_performance(f2), "no fit statistics")
  cmp <- apa_performance_comparison(f1, f2)
  expect_equal(colnames(cmp), c("Model", "*&chi;*^2^", "*df*", "*p*"))
  # The robust Wald test of the added term is its squared z
  z <- summary(f2)$coefficients["log(income + 1)", "z value"]
  expect_equal(cmp$`*&chi;*^2^`[2], sprintf("%.2f", z^2))
  expect_match(apa_note(cmp), "robust Wald test of the change in fit", fixed = TRUE)
  tbl <- apa_parameters(list(f1, f2))
  expect_true(any(grepl("chi", tbl$Variable, fixed = TRUE)))
  expect_false(any(grepl("R*^2", tbl$Variable, fixed = TRUE)))
  expect_match(apa_note(tbl), "robust Wald test of the change in fit from the previous model (for the first model, from a model with only a constant)", fixed = TRUE)
})

test_that("glmrob methods other than Mqle give an error", {
  skip_on_cran()
  skip_if_not_installed("robustbase")
  data(foodstamp, package = "robustbase", envir = environment())
  fit <- suppressMessages(robustbase::glmrob(
    participation ~ tenancy + suppl.income + log(income + 1),
    family = binomial,
    data = foodstamp,
    method = "BY"
  ))
  expect_error(apa_parameters(fit), "method = \"BY\"", fixed = TRUE)
  expect_error(apa_performance_comparison(fit, fit), "not supported yet")
})

test_that("notes of robust GLMs write out the names of links", {
  skip_on_cran()
  skip_if_not_installed("robustbase")
  set.seed(1)
  d_count <- data.frame(x = rnorm(200))
  d_count$y <- rpois(200, (1.5 + .2 * d_count$x)^2)
  fit <- robustbase::glmrob(y ~ x, family = poisson(link = "sqrt"), data = d_count, start = c(1.5, .2))
  expect_match(apa_note(apa_parameters(fit)), "Poisson regression with a square root link", fixed = TRUE)
})
