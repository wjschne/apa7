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
  skip_on_cran()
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
  skip_on_cran()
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
  skip_on_cran()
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
  skip_on_cran()
  skip_if_not_installed("survey")
  d <- svy_designs()
  m1 <- survey::svyglm(api00 ~ ell, design = d$strat)
  m2 <- survey::svyglm(api00 ~ ell + meals + mobility, design = d$strat)
  tbl <- apa_parameters(list(m1, m2))
  labels <- trimws(tbl$Variable)
  expect_true(all(c("*F*(1, 196)", "*F*(2, 194)", "&Delta;*R*^2^") %in% labels))
  # A test of the change, so no AIC (TAB-7)
  expect_false("*AIC*" %in% labels)
  test <- survey::regTermTest(m2, ~ meals + mobility, method = "Wald")
  f_value <- tbl[[3]][labels == "*F*(2, 194)"]
  expect_equal(svy_num(f_value), round(as.numeric(test$Ftest), 2))
  expect_match(plain_note(apa_note(tbl)), "*F* = design-based Wald test of the change in fit", fixed = TRUE)
})

test_that("apa_anova() gives design-based Wald F tests of each term of survey-weighted models", {
  skip_on_cran()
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

svy_olr_models <- function() {
  d <- svy_designs()
  design <- stats::update(d$strat, mealcat = cut(meals, c(0, 25, 50, 75, 100), include.lowest = TRUE))
  list(
    m1 = survey::svyolr(mealcat ~ avg.ed, design = design),
    m2 = survey::svyolr(mealcat ~ avg.ed + mobility, design = design),
    design = design
  )
}

test_that("survey-weighted ordinal models have design-based t tests, odds ratios, and thresholds", {
  skip_on_cran()
  skip_if_not_installed("survey")
  m <- svy_olr_models()
  tbl <- apa_parameters(m$m2)
  expect_equal(colnames(tbl), c("Variable", "*B*", "*SE*", "*OR*", "*t*(195)", "*p*"))
  co <- summary(m$m2)$coefficients
  expect_equal(svy_num(tbl[["*B*"]]), unname(round(co[, "Value"], 2)))
  # survey's own t values (parameters computes them incorrectly for svyolr)
  expect_equal(svy_num(tbl[["*t*(195)"]][1:2]), unname(round(co[1:2, "t value"], 2)))
  expect_equal(svy_num(tbl[["*p*"]][2]), round(2 * stats::pt(-abs(co[2, "t value"]), 195), 2))
  # Thresholds: estimate and SE only
  expect_true(all(tbl[["*OR*"]][3:5] == "" | is.na(tbl[["*OR*"]][3:5])))
  expect_true(all(trimws(tbl[["*p*"]][3:5]) == "" | is.na(tbl[["*p*"]][3:5])))
  note <- plain_note(apa_note(tbl))
  expect_match(note, "Estimates are from a survey-weighted ordinal (proportional odds) logistic regression, fit with the survey package (Lumley, 2004). Thresholds (cutpoints) are on the logit scale", fixed = TRUE)
  expect_match(note, "*N* = 200 (sum of weights = 6,194).", fixed = TRUE)
  expect_match(note, "*OR* = cumulative odds ratio", fixed = TRUE)
  expect_equal(nrow(apa_parameters(m$m2, thresholds = FALSE)), 2)
  labelled <- apa_parameters(m$m2, labels = c(avg.ed = "Parents' education"))
  expect_equal(labelled$Variable[1:2], c("Parents' education", "Mobility"))
  probit <- survey::svyolr(mealcat ~ avg.ed, design = m$design, method = "probit")
  expect_match(apa_note(apa_parameters(probit)), "ordinal regression with a probit link", fixed = TRUE)
  expect_false("*OR*" %in% colnames(apa_parameters(probit)))
  expect_no_warning(apa_parameters(m$m2))
})

test_that("survey-weighted ordinal models have McFadden's R2, term tests, and Wald comparisons", {
  skip_on_cran()
  skip_if_not_installed("survey")
  skip_if_not_installed("car")
  m <- svy_olr_models()
  perf <- apa_performance(m$m2)
  expect_equal(colnames(perf), "*R*^2^~McFadden~")
  null_fit <- survey::svyolr(mealcat ~ 1, design = m$design)
  expect_equal(svy_num(perf[[1]]), round(1 - m$m2$deviance / null_fit$deviance, 2))

  cmp <- apa_performance_comparison(m$m1, m$m2)
  expect_false("*AIC*" %in% colnames(cmp))
  rt <- survey::regTermTest(m$m2, ~mobility, method = "Wald")
  expect_equal(svy_num(cmp[["*F*"]][2]), round(as.numeric(rt$Ftest), 2))

  tbl <- apa_parameters(list(m$m1, m$m2))
  labels <- trimws(tbl$Variable)
  expect_true(all(c("*R*^2^~McFadden~", "*F*(1, 196)", "*F*(1, 195)") %in% labels))
  expect_false(any(grepl("Delta", labels, fixed = TRUE)))

  ta <- apa_anova(m$m2)
  expect_equal(svy_num(ta[["*F*"]][2]), round(as.numeric(rt$Ftest), 2))
  expect_match(apa_note(ta), "Wald tests of each term (Type II) of a survey-weighted ordinal", fixed = TRUE)
})

# Survey-weighted Cox models ----

svy_pbc <- function() {
  d <- survival::pbc
  d$randomized <- !is.na(d$trt) & d$trt > 0
  d$prob <- stats::fitted(stats::glm(randomized ~ age * edema, data = d, family = stats::binomial))
  survey::svydesign(id = ~1, prob = ~prob, strata = ~edema, data = subset(d, randomized))
}

test_that("survey-weighted Cox models have hazard ratios and a design note", {
  skip_on_cran()
  skip_if_not_installed("survey")
  skip_if_not_installed("survival")
  design <- svy_pbc()
  fit <- survey::svycoxph(survival::Surv(time, status > 0) ~ bili + protime + albumin, design = design)
  expect_no_warning(tbl <- apa_parameters(fit))
  expect_equal(colnames(tbl), c("Variable", "*B*", "*SE*", "*HR*", "*z*", "*p*"))
  # summary() of a svycoxph model prints its design
  utils::capture.output(co <- summary(fit)$coefficients)
  expect_equal(svy_num(tbl[["*SE*"]]), unname(round(co[, "robust se"], 2)))
  expect_equal(svy_num(tbl[["*HR*"]]), unname(round(co[, "exp(coef)"], 2)))
  expect_equal(svy_num(tbl[["*z*"]]), unname(round(co[, "z"], 2)))
  note <- plain_note(apa_note(tbl))
  expect_match(note, "Estimates are from a survey-weighted Cox proportional hazards model (Cox, 1972), fit with the survey package", fixed = TRUE)
  expect_match(note, "The survey design had 3 strata, independently sampled units, and sampling weights.", fixed = TRUE)
  expect_match(note, "Standard errors are design-based (Taylor series linearization) estimates.", fixed = TRUE)
  expect_match(
    note,
    paste0("*N* = ", fit$n, " (sum of weights = ", format(round(sum(stats::weights(design))), big.mark = ","), "), with ", fit$nevent, " events."),
    fixed = TRUE
  )
  expect_error(apa_parameters(fit, predictor_parameters = c("Parameter", "Std_Coefficient")), "not available")

  # Replicate weights
  rep_fit <- survey::svycoxph(
    survival::Surv(time, status > 0) ~ bili + protime,
    design = survey::as.svrepdesign(design, type = "JKn")
  )
  expect_no_warning(rep_tbl <- apa_parameters(rep_fit))
  expect_match(plain_note(apa_note(rep_tbl)), "replicate weights.", fixed = TRUE)

  # The weighted concordance; no likelihood-based statistics
  perf <- apa_performance(fit)
  expect_equal(colnames(perf), "*C*")
  expect_equal(svy_num(perf[["*C*"]]), round(unname(fit$concordance[["concordance"]]), 2))
})

test_that("lists of survey-weighted Cox models have design-based Wald tests", {
  skip_on_cran()
  skip_if_not_installed("survey")
  skip_if_not_installed("survival")
  design <- svy_pbc()
  m1 <- survey::svycoxph(survival::Surv(time, status > 0) ~ bili + protime, design = design)
  m2 <- survey::svycoxph(survival::Surv(time, status > 0) ~ bili + protime + albumin, design = design)
  first <- survey::regTermTest(m1, ~ bili + protime, method = "Wald")
  second <- survey::regTermTest(m2, ~albumin, method = "Wald")

  tbl <- apa_parameters(list(m1, m2))
  f_rows <- tbl[startsWith(tbl$Variable, "*F*("), ]
  expect_equal(f_rows$Variable, c(
    paste0("*F*(", first$df, ", ", first$ddf, ")"),
    paste0("*F*(", second$df, ", ", second$ddf, ")")
  ))
  expect_equal(svy_num(sub("\\^.*$", "", f_rows[["*B*"]])), round(c(first$Ftest, second$Ftest), 2))
  expect_true("*C*" %in% tbl$Variable)
  expect_match(plain_note(apa_note(tbl)), "*F* = design-based Wald test of the change in fit", fixed = TRUE)

  comparison <- apa_performance_comparison(m1, m2)
  expect_equal(colnames(comparison), c("Model", "*C*", "*F*", "*df*", "*p*"))
  expect_equal(svy_num(comparison$`*F*`[2]), round(as.numeric(second$Ftest), 2))

  columns <- apa_parameters(list(m1, m2), performance_layout = "columns")
  expect_true("*C*" %in% colnames(columns))
})

test_that("lists of non-Gaussian survey-weighted GLMs show a pseudo-R2 without its change", {
  skip_on_cran()
  skip_if_not_installed("survey")
  d <- svy_designs()
  m1 <- survey::svyglm(sch.wide ~ ell, design = d$strat, family = quasibinomial())
  m2 <- survey::svyglm(sch.wide ~ ell + meals, design = d$strat, family = quasibinomial())
  expect_equal(
    list_row_defaults(list(m1, m2)),
    list(fit = "R2", test = "svy", extra = character(0))
  )
  labels <- trimws(apa_parameters(list(m1, m2))$Variable)
  expect_false(any(grepl("Delta", labels)))
  expect_true("*F*(1, 195)" %in% labels)
  cmp <- apa_performance_comparison(list(m1, m2))
  expect_false(any(grepl("Delta|AIC", colnames(cmp))))
  # Gaussian models show the change in R2 in comparisons, and "all" adds AIC
  g <- list(
    survey::svyglm(api00 ~ ell, design = d$strat),
    survey::svyglm(api00 ~ ell + meals, design = d$strat)
  )
  expect_true("&Delta;*R*^2^" %in% colnames(apa_performance_comparison(g)))
  expect_true("*AIC*" %in% colnames(apa_performance_comparison(g, metrics = "all")))
})

test_that("survey-weighted ordinal models take ci", {
  skip_if_not_installed("survey")
  d <- svy_designs()
  d$strat <- update(d$strat, mealcat = cut(meals, c(0, 25, 50, 100), include.lowest = TRUE))
  fit <- survey::svyolr(mealcat ~ avg.ed + mobility, design = d$strat)
  tbl <- apa_parameters(fit, predictor_parameters = c("Parameter", "Coefficient", "CI"), ci = 0.9)
  expect_true("90% CI" %in% colnames(tbl))
})

test_that("survey-weighted models have no likelihood in lists with other models", {
  skip_if_not_installed("survey")
  d <- svy_designs()
  fit <- survey::svyglm(api00 ~ ell + meals, design = d$clus2)
  other <- glm(api00 ~ ell, data = d$clus2$variables)
  tbl <- suppressWarnings(apa_performance_comparison(list(other, fit), metrics = "all"))
  blank <- \(x) is.na(x) | trimws(x) == ""
  for (column in c("*AICc*", "*BIC*")) {
    expect_equal(blank(tbl[[column]]), c(FALSE, TRUE))
  }
  expect_false(any(grepl("adj", colnames(tbl))) && !blank(tbl[["adj*R*^2^"]][2]))
  # The AIC is the design-based one, as in the model's own table
  expect_equal(trimws(tbl[["*AIC*"]][2]), trimws(apa_performance(fit)[["*AIC*"]]))
  # Survey-weighted Cox models do not have an AIC either
  d <- survival::pbc[!is.na(survival::pbc$trt), ]
  weighted <- survey::svycoxph(survival::Surv(time, status > 0) ~ age, design = survey::svydesign(id = ~1, weights = ~1, data = d))
  tbl <- suppressWarnings(apa_performance_comparison(
    list(survival::coxph(survival::Surv(time, status > 0) ~ age, data = d), weighted),
    metrics = "all"
  ))
  expect_equal(blank(tbl[["*AIC*"]]), c(FALSE, TRUE))
})
