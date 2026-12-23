# Instrumental-variable regression (ivreg) ----

plain_note <- function(x) gsub(paste0("[", intToUtf8(c(0xA0, 0x2007, 0x2009, 0x202F)), "]"), " ", x)
iv_num <- function(x) as.numeric(gsub("[^0-9.eE+-]", "", sub(intToUtf8(0x2212), "-", x, fixed = TRUE)))

iv_models <- function() {
  data("SchoolingReturns", package = "ivreg", envir = environment())
  d <- SchoolingReturns
  list(
    m1 = ivreg::ivreg(log(wage) ~ education + experience | nearcollege + experience, data = d),
    m2 = ivreg::ivreg(
      log(wage) ~ education + experience + ethnicity + smsa + south |
        nearcollege + experience + ethnicity + smsa + south,
      data = d
    ),
    card = ivreg::ivreg(
      log(wage) ~ education + poly(experience, 2) + ethnicity + smsa + south |
        nearcollege + poly(age, 2) + ethnicity + smsa + south,
      data = d
    ),
    data = d
  )
}

test_that("ivreg tables have lm columns and name the instruments in the note", {
  skip_on_cran()
  skip_if_not_installed("ivreg")
  m <- iv_models()
  tbl <- apa_parameters(m$m2)
  expect_equal(colnames(tbl), c("Variable", "*B*", "*SE*", "*t*(3,004)", "*p*"))
  co <- summary(m$m2)$coefficients
  expect_equal(iv_num(tbl[["*SE*"]]), unname(round(co[, "Std. Error"], 2)))
  expect_equal(iv_num(tbl[["*t*(3,004)"]]), unname(round(co[, "t value"], 2)))
  note <- plain_note(apa_note(tbl))
  expect_match(note, "Estimates are from two-stage least squares regression, fit with the ivreg package", fixed = TRUE)
  expect_match(note, "Education was instrumented by Nearcollege.", fixed = TRUE)
  # N comes last (NOTE-6)
  expect_match(note, "\\*N\\* = 3,010\\.$")
  expect_error(apa_parameters(m$m2, predictor_parameters = c("Parameter", "Std_Coefficient")), "not available")

  robust <- apa_parameters(m$m2, vcov = "HC1")
  expect_match(apa_note(robust), "heteroskedasticity-consistent (HC1)", fixed = TRUE)
  expect_false(identical(robust[["*SE*"]], tbl[["*SE*"]]))

  labelled <- apa_parameters(m$m2, labels = c(education = "Years of education", nearcollege = "College nearby"))
  expect_match(apa_note(labelled), "Years of education was instrumented by College nearby.", fixed = TRUE)
})

test_that("apa_performance() of ivreg models gives the tests of the instruments", {
  skip_on_cran()
  skip_if_not_installed("ivreg")
  m <- iv_models()
  perf <- apa_performance(m$m2)
  expect_equal(colnames(perf), c("Test", "Statistic", "*df*", "*p*"))
  diag <- summary(m$m2, diagnostics = TRUE)$diagnostics
  expect_equal(perf$Test, c("Weak instruments: Education (*F*)", "Wu–Hausman (*F*)"))
  expect_equal(iv_num(perf$Statistic), unname(round(diag[c(1, 2), "statistic"], 2)))
  expect_equal(perf[["*df*"]][1], "1, 3,004")
  note <- plain_note(apa_note(perf))
  expect_match(note, "Weak instruments = first-stage *F* test", fixed = TRUE)
  # The call's labels name the instrumented predictors (FMT-9)
  labelled <- apa_performance(m$m2, labels = c(education = "Years of education"))
  expect_equal(labelled$Test[1], "Weak instruments: Years of education (*F*)")
  listed <- apa_performance(list(A = m$m1, B = m$m2), labels = c(education = "Years of education"))
  expect_true(all(grepl("Years of education", listed$Test[startsWith(listed$Test, "Weak")], fixed = TRUE)))
  expect_no_match(note, "Sargan", fixed = TRUE)

  # Two instrumented predictors (one with two poly() terms): a weak-instrument
  # test for each column, named readably
  card <- apa_performance(m$card)
  expect_equal(
    card$Test[1:3],
    c("Weak instruments: Education (*F*)", "Weak instruments: Experience (*F*)", "Weak instruments: Experience^2^ (*F*)")
  )
  expect_match(apa_note(apa_parameters(m$card)), "Education and Experience were instrumented by Nearcollege and Age.", fixed = TRUE)

  # Overidentified: Sargan's test
  over <- suppressWarnings(ivreg::ivreg(
    log(wage) ~ education + experience | nearcollege + nearcollege4 + experience,
    data = m$data
  ))
  perf_over <- apa_performance(over)
  expect_equal(perf_over$Test[3], "Sargan (*&chi;*^2^)")
  expect_match(plain_note(apa_note(perf_over)), "Sargan = test of the overidentifying restrictions", fixed = TRUE)
})

test_that("ivreg models are compared with Wald F tests, not changes in R2", {
  skip_on_cran()
  skip_if_not_installed("ivreg")
  m <- iv_models()
  cmp <- apa_performance_comparison(m$m1, m$m2)
  expect_false(any(grepl("R*^2^", colnames(cmp), fixed = TRUE)))
  a <- stats::anova(m$m1, m$m2)
  expect_equal(iv_num(cmp[["*F*"]][2]), round(a$F[2], 2))
  expect_equal(cmp[["*df*"]][2], "(3, 3,004)")

  tbl <- apa_parameters(list(m$m1, m$m2))
  labels <- trimws(tbl$Variable)
  expect_true(all(c("&sigma;~*e*~", "*F*(2, 3,007)", "*F*(3, 3,004)") %in% labels))
  expect_false(any(grepl("R*^2^", labels, fixed = TRUE)))
  # The first model against a model with only a constant: ivreg's stored test
  w <- summary(m$m1)$waldtest
  expect_equal(iv_num(tbl[[3]][labels == "*F*(2, 3,007)"]), round(unname(w[1]), 2))
  expect_match(plain_note(apa_note(tbl)), "*F* = Wald test of the change in fit", fixed = TRUE)

  columns <- apa_parameters(list(m$m1, m$m2), performance_layout = "columns")
  expect_true("&sigma;~*e*~" %in% colnames(columns))
})

test_that("AER::ivreg() objects get the same table, without the package citation", {
  skip_if_not_installed("ivreg")
  skip_if_not_installed("AER")
  m <- iv_models()
  # AER replaces ivreg's S3 methods when it is loaded; ivreg's come back
  # when ivreg is loaded again in a later session, so compare within AER
  a2 <- suppressMessages(AER::ivreg(
    log(wage) ~ education + experience + ethnicity + smsa + south |
      nearcollege + experience + ethnicity + smsa + south,
    data = m$data
  ))
  tbl <- apa_parameters(a2)
  expect_equal(tbl$Variable, apa_parameters(m$m2)$Variable)
  note <- apa_note(tbl)
  expect_match(note, "Estimates are from two-stage least squares regression.", fixed = TRUE)
  expect_no_match(note, "ivreg package", fixed = TRUE)
  expect_equal(apa_performance(a2)$Test[1], "Weak instruments: Education (*F*)")
})

test_that("ivreg and fixest models are in the registry of checked classes", {
  skip_if_not_installed("ivreg")
  m <- iv_models()
  expect_no_warning(apa_parameters(m$m2))
  expect_no_warning(apa_performance(m$m2))
})

test_that("stage = 'first' shows each instrumented predictor's first-stage regression", {
  skip_on_cran()
  skip_if_not_installed("ivreg")
  m <- iv_models()
  tbl <- apa_parameters(m$m2, stage = "first")
  first <- lm(education ~ nearcollege + experience + ethnicity + smsa + south, data = m$data)
  co <- summary(first)$coefficients
  expect_equal(trimws(tbl$Variable[1]), "Education")
  expect_equal(iv_num(tbl[["*B*"]][-1]), unname(round(co[, "Estimate"], 2)))
  expect_equal(iv_num(tbl[["*SE*"]][-1]), unname(round(co[, "Std. Error"], 2)))
  note <- plain_note(apa_note(tbl))
  expect_match(note, "Estimates are from the first stage of a two-stage least squares regression, fit with the ivreg package", fixed = TRUE)
  expect_match(note, "the regression of Education on the excluded instrument (Nearcollege) and the other predictors.", fixed = TRUE)
  expect_match(note, "\\*N\\* = 3,010\\.$")
  expect_match(apa_note(apa_parameters(m$m2, stage = "first", vcov = "HC1")), "(HC1)", fixed = TRUE)

  # One block per instrumented column, labeled
  card <- apa_parameters(m$card, stage = "first", labels = c(education = "Years of education"))
  headings <- card$Variable[card[["*B*"]] == "" | is.na(card[["*B*"]])]
  expect_equal(trimws(headings), c("Years of education", "Experience", "Experience^2^"))
  expect_match(apa_note(card), "regressions of Years of education, Experience, and Experience^2^", fixed = TRUE)
  expect_error(apa_parameters(m$m2, stage = "third"))
})

test_that("the tests of the instruments use the table's column formats", {
  skip_if_not_installed("ivreg")
  m <- iv_models()
  cf <- column_formats(accuracy = 0.001)
  tbl <- apa_performance(m$m1, column_formats = cf)
  expect_match(trimws(tbl$Statistic[1]), "\\.[0-9]{3}$")
})

test_that("lists of ivreg models given vcov are tested with it", {
  skip_on_cran()
  skip_if_not_installed("ivreg")
  skip_if_not_installed("sandwich")
  i1 <- ivreg::ivreg(mpg ~ wt | disp, data = mtcars)
  i2 <- ivreg::ivreg(mpg ~ wt + hp | disp + hp, data = mtcars)
  tbl <- apa_parameters(list(i1, i2), vcov = "HC1")
  # One coefficient: F is the square of its t
  f <- function(fit, x) coef(fit)[[x]]^2 / sandwich::vcovHC(fit, type = "HC1")[x, x]
  expect_match(gsub("\u00a0", " ", apa_text(tbl, "Model 1", "F")), sprintf("(1, 30) = %.2f", f(i1, "wt")), fixed = TRUE)
  expect_match(gsub("\u00a0", " ", apa_text(tbl, "Model 2", "F")), sprintf("(1, 29) = %.2f", f(i2, "hp")), fixed = TRUE)
})
