# Survey-weighted GLMs (survey package) ----

plain_note <- function(x) gsub(paste0("[", intToUtf8(c(0xA0, 0x2007, 0x2009, 0x202F)), "]"), " ", x)
svy_num <- function(x) as.numeric(gsub("[^0-9.eE+-]", "", sub(intToUtf8(0x2212), "-", x, fixed = TRUE)))

svy_designs <- function() {
  apistrat <- apiclus2 <- NULL
  utils::data(api, package = "survey", envir = environment())
  list(
    strat = survey::svydesign(id = ~1, strata = ~stype, weights = ~pw, data = apistrat, fpc = ~fpc),
    clus2 = survey::svydesign(id = ~ dnum + snum, weights = ~pw, data = apiclus2, fpc = ~ fpc1 + fpc2)
  )
}

test_that("survey-weighted linear models have design-based t tests and a design note", {
  skip_if_not_installed("survey")
  d <- svy_designs()
  fit <- survey::svyglm(api00 ~ ell + meals + mobility, design = d$strat)
  tbl <- apa_parameters(fit)
  expect_equal(colnames(tbl), c("Variable", "*B*", "*SE*", "*t*(194)", "*p*"))
  expect_equal(tbl$Variable, c("Constant", "Ell", "Meals", "Mobility"))
  co <- summary(fit)$coefficients
  expect_equal(svy_num(tbl[["*SE*"]]), unname(round(co[, "Std. Error"], 2)))
  expect_equal(svy_num(tbl[["*t*(194)"]]), unname(round(co[, "t value"], 2)))

  note <- plain_note(apa_note(tbl))
  expect_match(note, "Estimates are from a survey-weighted linear regression, fit with the survey package (Lumley, 2004).", fixed = TRUE)
  expect_match(note, "The survey design had 3 strata, independently sampled units, sampling weights, and a finite population correction.", fixed = TRUE)
  expect_match(note, "Taylor series linearization", fixed = TRUE)
  expect_match(note, "*N* = 200 (sum of weights = 6,194).", fixed = TRUE)
  expect_error(apa_parameters(fit, predictor_parameters = c("Parameter", "Std_Coefficient")), "not available")
})

test_that("survey-weighted logistic models show odds ratios and the clusters", {
  skip_if_not_installed("survey")
  d <- svy_designs()
  fit <- survey::svyglm(I(sch.wide == "Yes") ~ ell + meals, design = d$clus2, family = stats::quasibinomial())
  tbl <- apa_parameters(fit)
  expect_true("*OR*" %in% colnames(tbl))
  expect_true("*t*(37)" %in% colnames(tbl))
  note <- plain_note(apa_note(tbl))
  expect_match(note, "quasibinomial family and a logit link", fixed = TRUE)
  expect_match(note, "40 primary sampling units (clusters) in 2 stages", fixed = TRUE)
  expect_match(note, "*OR* = odds ratio", fixed = TRUE)

  perf <- apa_performance(fit)
  expect_true(any(grepl("Nagelkerke", colnames(perf), fixed = TRUE)))
  expect_equal(svy_num(perf[[grep("Nagelkerke", colnames(perf))]]), round(unname(survey::psrsq(fit, method = "Nagelkerke")), 2))
})

test_that("replicate-weight designs name the replicates", {
  skip_if_not_installed("survey")
  d <- svy_designs()
  rep_design <- survey::as.svrepdesign(d$strat, type = "JKn")
  fit <- survey::svyglm(api00 ~ ell + meals, design = rep_design)
  note <- plain_note(apa_note(apa_parameters(fit)))
  expect_match(note, "Standard errors are from 200 stratified jackknife (JKn) replicate weights", fixed = TRUE)
  expect_no_match(note, "The survey design had", fixed = TRUE)
})

test_that("survey-weighted models are compared with design-based Wald tests", {
  skip_if_not_installed("survey")
  d <- svy_designs()
  m1 <- survey::svyglm(api00 ~ ell, design = d$strat)
  m2 <- survey::svyglm(api00 ~ ell + meals + mobility, design = d$strat)
  perf <- apa_performance(m2)
  expect_equal(colnames(perf), c("*R*^2^", "*AIC*"))
  expect_equal(svy_num(perf[["*R*^2^"]]), round(1 - m2$deviance / m2$null.deviance, 2))

  cmp <- apa_performance_comparison(list(ELL = m1, `ELL, meals, and mobility` = m2))
  expect_equal(cmp$Model, c("ELL", "ELL, meals, and mobility"))
  expect_true(all(c("*F*", "*p*") %in% colnames(cmp)))
  test <- survey::regTermTest(m2, ~ meals + mobility, method = "Wald")
  f_col <- cmp[["*F*"]]
  expect_true(is.na(f_col[1]) || trimws(f_col[1]) == "")
  expect_equal(svy_num(f_col[2]), round(as.numeric(test$Ftest), 2))
  expect_true(any(grepl("(2, 194)", unlist(cmp), fixed = TRUE)))
})

test_that("survey-weighted models are in the registry of checked classes", {
  skip_if_not_installed("survey")
  d <- svy_designs()
  rep_design <- survey::as.svrepdesign(d$strat, type = "JKn")
  fit <- survey::svyglm(api00 ~ ell, design = rep_design)
  expect_s3_class(fit, "svrepglm")
  expect_no_warning(apa_parameters(fit))
  expect_no_warning(apa_performance(fit))
})

test_that("lists of survey-weighted models have design-based Wald tests in their rows", {
  skip_if_not_installed("survey")
  d <- svy_designs()
  m1 <- survey::svyglm(api00 ~ ell, design = d$strat)
  m2 <- survey::svyglm(api00 ~ ell + meals + mobility, design = d$strat)
  tbl <- apa_parameters(list(m1, m2))
  labels <- trimws(tbl$Variable)
  expect_true(all(c("*F*(1, 196)", "*F*(2, 194)", "*AIC*") %in% labels))
  test <- survey::regTermTest(m2, ~ meals + mobility, method = "Wald")
  f_value <- tbl[[3]][labels == "*F*(2, 194)"]
  expect_equal(svy_num(f_value), round(as.numeric(test$Ftest), 2))
  expect_match(plain_note(apa_note(tbl)), "*F* = design-based Wald test of the change in fit", fixed = TRUE)
})

test_that("apa_anova() gives design-based Wald F tests of each term of survey-weighted models", {
  skip_if_not_installed("survey")
  skip_if_not_installed("car")
  d <- svy_designs()
  fit <- survey::svyglm(api00 ~ ell + meals + stype, design = d$strat)
  tbl <- apa_anova(fit, labels = c(stype = "School type"))
  expect_equal(colnames(tbl), c("Effect", "*df*~effect~", "*df*~error~", "*F*", "*p*"))
  expect_equal(tbl$Effect, c("Ell", "Meals", "School type"))
  # Type II tests of terms without interactions are regTermTest()'s tests
  rt <- survey::regTermTest(fit, ~stype, method = "Wald")
  expect_equal(svy_num(tbl[["*F*"]][3]), round(as.numeric(rt$Ftest), 2))
  expect_equal(svy_num(tbl[["*df*~effect~"]][3]), as.numeric(rt$df))
  expect_equal(svy_num(tbl[["*df*~error~"]][3]), as.numeric(rt$ddf))
  note <- plain_note(apa_note(tbl))
  expect_match(note, "*F* tests are design-based Wald tests of each term (Type II) of a survey-weighted linear regression", fixed = TRUE)
  expect_match(note, "The survey design had 3 strata", fixed = TRUE)
  expect_match(note, "Taylor series linearization", fixed = TRUE)
  expect_match(note, "*N* = 200 (sum of weights = 6,194).", fixed = TRUE)
  expect_match(apa_note(apa_anova(fit, type = 3)), "(Type III)", fixed = TRUE)
  expect_error(apa_anova(fit, effect_size = "eta"), "not available")
  expect_error(apa_anova(fit, type = 1), "Type II or Type III")
  expect_no_warning(apa_anova(fit))

  rep_design <- survey::as.svrepdesign(d$strat, type = "JKn")
  fr <- survey::svyglm(api00 ~ ell * stype, design = rep_design)
  tr <- apa_anova(fr)
  expect_equal(trimws(tr$Effect[3]), "Ell \u00D7 Stype")
  expect_match(apa_note(tr), "covariances of the coefficients from 200 stratified jackknife (JKn) replicate weights", fixed = TRUE)
})
