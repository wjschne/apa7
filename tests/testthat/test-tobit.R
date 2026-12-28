# Tobit models (AER::tobit) ----

tobit_data <- function() {
  data("Affairs", package = "AER", envir = environment())
  Affairs
}

strip <- function(x) {
  gsub("^\\h+|\\h+$", "", x, perl = TRUE)
}

note_text <- function(x) {
  gsub("\\h", " ", apa_note(x), perl = TRUE)
}

test_that("apa_parameters() makes tables of Tobit models censored below", {
  skip_on_cran()
  skip_if_not_installed("AER")
  d <- tobit_data()
  fit <- AER::tobit(affairs ~ age + yearsmarried + rating, data = d)
  result <- apa_parameters(fit)
  expect_s3_class(result, "apa7_tbl")
  expect_equal(colnames(result), c("Variable", "*B*", "*SE*", "*z*", "*p*"))
  expect_equal(result$Variable, c("Constant", "Age", "Yearsmarried", "Rating"))
  expect_equal(
    strip(result$`*B*`),
    sub("-", "−", sprintf("%.2f", coef(fit)), fixed = TRUE)
  )
  note <- note_text(result)
  expect_match(note, "Estimates are from a Tobit model (Tobin, 1958).", fixed = TRUE)
  expect_match(note, "effects on the latent, uncensored outcome", fixed = TRUE)
  expect_match(
    note,
    paste0("*N* = 601, of which ", sum(d$affairs <= 0), " were left-censored at 0."),
    fixed = TRUE
  )

  # Confidence intervals and labels
  result_ci <- apa_parameters(
    fit,
    predictor_parameters = c("Parameter", "Coefficient", "CI", "p"),
    labels = c(age = "Age (years)")
  )
  expect_true("95% CI" %in% colnames(result_ci))
  expect_equal(result_ci$Variable[2], "Age (years)")

  # Stars
  result_s <- apa_parameters(fit, starred = "Coefficient")
  expect_match(result_s$`*B*`[4], "\\*\\*\\*", fixed = TRUE)
  expect_match(note_text(result_s), "*p* ≤ .001", fixed = TRUE)
})

test_that("the note counts observations censored at each limit", {
  skip_if_not_installed("AER")
  d <- tobit_data()
  both <- AER::tobit(affairs ~ age + rating, right = 4, data = d)
  expect_match(
    note_text(apa_parameters(both)),
    paste0(
      "of which ", sum(d$affairs <= 0), " were left-censored at 0 and ",
      sum(d$affairs >= 4), " were right-censored at 4."
    ),
    fixed = TRUE
  )
  above <- AER::tobit(affairs ~ age + rating, left = -Inf, right = 4, data = d)
  expect_match(
    note_text(apa_parameters(above)),
    paste0("of which ", sum(d$affairs >= 4), " were right-censored at 4."),
    fixed = TRUE
  )

  # Limits that differ between observations, single censored cases, and none
  censored <- list(
    n = 10,
    left = list(n = 1L, limits = 0),
    right = list(n = 3L, limits = c(4, 5))
  )
  expect_equal(
    apa7:::tobit_censoring_text(censored),
    ", of which 1 was left-censored at 0 and 3 were right-censored at observation-specific limits"
  )
  none <- list(n = 0L, limits = numeric(0))
  expect_equal(
    apa7:::tobit_censoring_text(list(n = 10, left = none, right = none)),
    ", none of which were censored"
  )
})

test_that("the note names a non-normal distribution", {
  skip_if_not_installed("AER")
  fit <- AER::tobit(affairs ~ age + rating, dist = "logistic", data = tobit_data())
  expect_match(
    note_text(apa_parameters(fit)),
    "(Tobin, 1958) with a logistic distribution.",
    fixed = TRUE
  )
})

test_that("apa_performance() gives the fit of Tobit models", {
  skip_if_not_installed("AER")
  fit <- AER::tobit(affairs ~ age + yearsmarried + rating, data = tobit_data())
  result <- apa_performance(fit)
  expect_equal(
    colnames(result),
    c("*R*^2^~Nagelkerke~", "&sigma;~*e*~", "*AIC*")
  )
  expect_equal(strip(result$`&sigma;~*e*~`), sprintf("%.2f", fit$scale))
  expect_equal(
    colnames(apa_performance(fit, metrics = "all")),
    c("*R*^2^~Nagelkerke~", "&sigma;~*e*~", "*AIC*", "*AICc*", "*BIC*")
  )
})

test_that("lists of Tobit models are compared with likelihood ratio tests", {
  skip_on_cran()
  skip_if_not_installed("AER")
  d <- tobit_data()
  m1 <- AER::tobit(affairs ~ age + yearsmarried, data = d)
  m2 <- AER::tobit(affairs ~ age + yearsmarried + religiousness + rating, data = d)
  result <- apa_parameters(list(`Model 1` = m1, `Model 2` = m2))
  rows <- strip(result$Variable)
  expect_true(all(c("*R*^2^~Nagelkerke~", "*&chi;*^2^(2)", "*AIC*") %in% rows))
  expect_false(any(grepl("*C*", rows, fixed = TRUE)))
  chisq <- 2 * (m2$loglik[2] - m1$loglik[2])
  expect_match(
    result$`*B*`[rows == "*&chi;*^2^(2)"][2],
    sprintf("%.2f", chisq),
    fixed = TRUE
  )

  comparison <- apa_performance_comparison(m1, m2)
  expect_equal(strip(comparison$`*&chi;*^2^`[2]), sprintf("%.2f", chisq))
})

# censReg and VGAM Tobit models ----

test_that("apa_parameters() makes tables of censReg Tobit models", {
  skip_if_not_installed("censReg")
  skip_if_not_installed("AER")
  d <- tobit_data()
  fit <- suppressWarnings(
    censReg::censReg(affairs ~ age + yearsmarried + rating, right = 4, data = d)
  )
  result <- apa_parameters(fit)
  expect_equal(colnames(result), c("Variable", "*B*", "*SE*", "*z*", "*p*"))
  expect_equal(result$Variable, c("Constant", "Age", "Yearsmarried", "Rating"))
  # Normal-theory tests, as in censReg's summary
  est <- summary(fit)$estimate
  expect_equal(
    strip(result$`*z*`),
    sub("-", "−", sprintf("%.2f", est[1:4, "t value"]), fixed = TRUE)
  )
  expect_match(
    note_text(result),
    paste0(
      "*N* = 601, of which ", sum(d$affairs <= 0), " were left-censored at 0 and ",
      sum(d$affairs >= 4), " were right-censored at 4."
    ),
    fixed = TRUE
  )

  # The same fit as AER::tobit()
  aer <- AER::tobit(affairs ~ age + yearsmarried + rating, right = 4, data = d)
  expect_equal(
    as.data.frame(apa_performance(fit, metrics = "all")),
    as.data.frame(apa_performance(aer, metrics = "all")),
    ignore_attr = TRUE
  )

  # Lists give an error
  expect_error(apa_parameters(list(fit, fit)), "AER::tobit")
  expect_error(apa_performance_comparison(fit, fit), "AER::tobit")
})

test_that("panel censReg models give an error", {
  fit <- structure(
    list(estimate = c(x = 1, logSigmaMu = 0, logSigmaNu = 0)),
    class = c("censReg", "maxLik")
  )
  local_mocked_bindings(coef = function(object, ...) object$estimate, .package = "stats")
  expect_error(apa7:::stop_censreg_panel(fit), "Panel")
})

test_that("apa_parameters() makes tables of VGAM Tobit models", {
  skip_on_cran()
  skip_if_not_installed("VGAM")
  skip_if_not_installed("AER")
  d <- tobit_data()
  fit <- suppressWarnings(VGAM::vglm(
    affairs ~ age + yearsmarried + rating,
    VGAM::tobit(Lower = 0, Upper = 4),
    data = d
  ))
  result <- apa_parameters(fit)
  expect_equal(result$Variable, c("Constant", "Age", "Yearsmarried", "Rating"))
  b <- VGAM::coef(fit)[c("(Intercept):1", "age", "yearsmarried", "rating")]
  expect_equal(strip(result$`*B*`), sub("-", "−", sprintf("%.2f", b), fixed = TRUE))
  expect_match(
    note_text(result),
    paste0("of which ", sum(d$affairs <= 0), " were left-censored at 0 and ", sum(d$affairs >= 4)),
    fixed = TRUE
  )
  performance <- apa_performance(fit)
  expect_equal(
    strip(performance$`&sigma;~*e*~`),
    sprintf("%.2f", exp(VGAM::coef(fit)[["(Intercept):2"]]))
  )
  aer <- AER::tobit(affairs ~ age + yearsmarried + rating, right = 4, data = d)
  expect_equal(strip(performance$`*AIC*`), strip(apa_performance(aer)$`*AIC*`))
  expect_equal(
    strip(performance$`*R*^2^~Nagelkerke~`),
    strip(apa_performance(aer)$`*R*^2^~Nagelkerke~`)
  )

  # Other families and models of the standard deviation give an error
  poisson <- VGAM::vglm(affairs ~ age, VGAM::poissonff, data = d)
  expect_error(apa_parameters(poisson), "only with the")
  expect_error(apa_performance(poisson), "only with the")
  sd_model <- VGAM::vglm(affairs ~ age, VGAM::tobit(zero = NULL), data = d)
  expect_error(apa_parameters(sd_model), "standard deviation has predictors")
  expect_error(apa_parameters(list(fit, fit)), "AER::tobit")
})

test_that("Nagelkerke's R2 is left out when the null model cannot be refit", {
  skip_if_not_installed("censReg")
  fit <- censReg::censReg(affairs ~ age, data = tobit_data())
  fit$call$data <- quote(data_that_does_not_exist)
  expect_warning(result <- apa_performance(fit), "could not be refit")
  expect_false(any(grepl("Nagelkerke", colnames(result), fixed = TRUE)))
  expect_true("&sigma;~*e*~" %in% colnames(result))
  expect_true(is.na(apa7:::nagelkerke_r2(-10, NA_real_, 20)))
})
