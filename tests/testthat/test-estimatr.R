# Linear models with robust standard errors (estimatr::lm_robust) ----

robust_data <- function() {
  d <- mtcars
  d$school <- rep(1:8, 4)
  d
}

strip <- function(x) {
  gsub("^\\h+|\\h+$", "", x, perl = TRUE)
}

note_text <- function(x) {
  gsub("\\h", " ", apa_note(x), perl = TRUE)
}

minus <- function(x) {
  sub("-", "−", x, fixed = TRUE)
}

test_that("apa_parameters() shows lm_robust coefficients with HC2 standard errors", {
  skip_on_cran()
  skip_if_not_installed("estimatr")
  fit <- estimatr::lm_robust(mpg ~ wt + hp, data = robust_data())
  result <- apa_parameters(fit)
  expect_s3_class(result, "apa7_tbl")
  expect_equal(
    colnames(result),
    c("Variable", "*B*", "*SE*", "&beta;", "*t*(29)", "*p*")
  )
  expect_equal(strip(result$`*SE*`), sprintf("%.2f", fit$std.error))
  expect_equal(strip(result$`*t*(29)`), minus(sprintf("%.2f", fit$statistic)))
  # The constant's beta is blank (FMT-10)
  expect_equal(strip(result$`&beta;`[1]), "")
  expect_equal(
    note_text(result),
    "Standard errors are heteroskedasticity-consistent (HC2). *N* = 32. &beta; = standardized coefficient."
  )

  # vcov is set when fitting
  expect_warning(apa_parameters(fit, vcov = "HC3"), "ignored")

  # Classical standard errors have no sentence
  classical <- estimatr::lm_robust(mpg ~ wt, data = robust_data(), se_type = "classical")
  expect_false(grepl("Standard errors", note_text(apa_parameters(classical)), fixed = TRUE))
})

test_that("CR2 standard errors have Bell-McCaffrey df for each coefficient", {
  skip_if_not_installed("estimatr")
  fit <- estimatr::lm_robust(mpg ~ wt + hp, data = robust_data(), clusters = school)
  result <- apa_parameters(fit)
  expect_true(all(c("*t*", "*df*") %in% colnames(result)))
  expect_equal(strip(result$`*df*`), sprintf("%.2f", fit$df))
  # p-values from estimatr's df, not the residual df
  expect_equal(
    strip(result$`*p*`),
    strip(apa7:::the$column_formats$p@formatter(unname(fit$p.value)))
  )
  note <- note_text(result)
  expect_match(note, "cluster-robust (CR2), clustered by School (8 clusters).", fixed = TRUE)
  expect_match(note, "Bell–McCaffrey degrees of freedom (Pustejovsky & Tipton, 2018)", fixed = TRUE)

  # Intervals use each coefficient's df, at the level of ci
  result_ci <- apa_parameters(
    fit,
    predictor_parameters = c("Parameter", "Coefficient", "CI", "p"),
    ci = 0.90
  )
  expect_true("90% CI" %in% colnames(result_ci))
  low <- fit$coefficients - stats::qt(0.95, fit$df) * fit$std.error
  expect_match(result_ci$`90% CI`[2], minus(sprintf("%.2f", low[2])), fixed = TRUE)

  # Labels name the clustering variable
  result_l <- apa_parameters(fit, labels = c(school = "Classroom"))
  expect_match(note_text(result_l), "clustered by Classroom", fixed = TRUE)

  # Stata's CR1 standard errors
  stata <- estimatr::lm_robust(mpg ~ wt, data = robust_data(), clusters = school, se_type = "stata")
  result_s <- apa_parameters(stata)
  expect_true("*t*(7)" %in% colnames(result_s))
  expect_match(note_text(result_s), "(CR1, as in Stata)", fixed = TRUE)
  expect_false(grepl("Bell", note_text(result_s), fixed = TRUE))
})

test_that("the note names fixed effects and weights", {
  skip_if_not_installed("estimatr")
  fit <- estimatr::lm_robust(
    mpg ~ wt + hp,
    data = robust_data(),
    fixed_effects = ~cyl,
    weights = qsec
  )
  result <- apa_parameters(fit)
  expect_equal(result$Variable, c("Wt", "Hp"))
  note <- note_text(result)
  expect_match(note, "The model includes fixed effects of Cyl.", fixed = TRUE)
  expect_match(note, "Estimates are weighted by Qsec.", fixed = TRUE)
})

test_that("apa_performance() gives the fit of lm_robust models", {
  skip_if_not_installed("estimatr")
  fit <- estimatr::lm_robust(mpg ~ wt + hp, data = robust_data())
  result <- apa_performance(fit)
  expect_equal(colnames(result), c("*R*^2^", "&sigma;~*e*~"))
  expect_equal(strip(result$`&sigma;~*e*~`), sprintf("%.2f", sqrt(fit$res_var)))
  all <- apa_performance(fit, metrics = "all")
  expect_true(all(c("adj*R*^2^", "*AIC*", "*BIC*") %in% colnames(all)))
})

test_that("lists of lm_robust models test the change with robust Wald F tests", {
  skip_on_cran()
  skip_if_not_installed("estimatr")
  d <- robust_data()
  m1 <- estimatr::lm_robust(mpg ~ wt, data = d, clusters = school)
  m2 <- estimatr::lm_robust(mpg ~ wt + hp + qsec, data = d, clusters = school)
  result <- apa_parameters(list(`Model 1` = m1, `Model 2` = m2))
  rows <- strip(result$Variable)
  expect_true(all(c("*R*^2^", "&Delta;*R*^2^", "*F*(1, 7)", "*F*(2, 7)") %in% rows))

  # The first model: the robust F stored by estimatr
  expect_match(
    result$`*B*`[rows == "*F*(1, 7)"],
    sprintf("%.2f", m1$fstatistic[["value"]]),
    fixed = TRUE
  )
  # The change: a Wald F of the added coefficients, with G - 1 df
  b <- stats::coef(m2)[c("hp", "qsec")]
  v <- stats::vcov(m2)[c("hp", "qsec"), c("hp", "qsec")]
  f <- drop(t(b) %*% solve(v, b)) / 2
  expect_match(result$`*B*`[rows == "*F*(2, 7)"], sprintf("%.2f", f), fixed = TRUE)
  expect_match(note_text(result), "*F* = Wald test of the change", fixed = TRUE)

  comparison <- apa_performance_comparison(m1, m2)
  expect_equal(strip(comparison$`*F*`[2]), sprintf("%.2f", f))
  expect_equal(strip(comparison$`&Delta;*R*^2^`[2]), sub("^0", "", sprintf("%.2f", m2$r.squared - m1$r.squared)))

  # Unclustered models use the residual df
  h1 <- estimatr::lm_robust(mpg ~ wt, data = d)
  h2 <- estimatr::lm_robust(mpg ~ wt + hp, data = d)
  rows_h <- strip(apa_parameters(list(h1, h2))$Variable)
  expect_true("*F*(1, 29)" %in% rows_h)

  # With the same absorbed fixed effects, the first model is tested against a
  # model with only the fixed effects, and the note says so
  a1 <- estimatr::lm_robust(mpg ~ wt, data = d, fixed_effects = ~cyl)
  a2 <- estimatr::lm_robust(mpg ~ wt + hp, data = d, fixed_effects = ~cyl)
  note_fe <- apa_note(apa_parameters(list(a1, a2)))
  expect_match(note_fe, "from a model with only the fixed effects", fixed = TRUE)
  expect_no_match(note_fe, "from a model with only a constant", fixed = TRUE)

  # Models with different fixed effects are not tested
  f1 <- estimatr::lm_robust(mpg ~ wt, data = d, fixed_effects = ~cyl)
  f2 <- estimatr::lm_robust(mpg ~ wt + hp, data = d, fixed_effects = ~gear)
  tests <- apa7:::coef_wald_tests(list(f1, f2))
  expect_true(is.na(tests$F[2]))
})
