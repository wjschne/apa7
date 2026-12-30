# Models weighted for covariate balance (WeightIt)

skip_if_no_weightit <- function() {
  skip_on_cran()
  skip_if_not_installed("WeightIt")
  skip_if_not_installed("cobalt")
}

weightit_data <- function() {
  data("lalonde", package = "cobalt", envir = environment())
  d <- lalonde
  d$employed <- as.integer(d$re78 > 0)
  d$earnings <- cut(d$re78, c(-1, 1, 6000, 1e6), labels = c("none", "low", "high"))
  d$ordered <- factor(d$earnings, ordered = TRUE)
  d$weeks <- d$re78 / 100 + 1
  d$`years school` <- d$educ
  d
}

# Values of a table compared with those of summary()
expect_summary_values <- function(fit, rows = NULL) {
  s <- stats::coef(summary(fit))
  tbl <- apa_parameters(fit, column_formats = NULL)
  shown <- tbl[tbl$`*SE*` != "" & !is.na(tbl$`*SE*`), ]
  expect_equal(nrow(shown), nrow(s))
  number <- function(x) as.numeric(gsub("[^0-9.-]", "", gsub("\u2212", "-", x)))
  expect_equal(number(shown$`*B*`), unname(round(s[, 1], 2)), tolerance = 1e-6)
  expect_equal(number(shown$`*SE*`), unname(round(s[, 2], 2)), tolerance = 1e-6)
}

test_that("coefficients of WeightIt models are those of summary() and confint()", {
  skip_if_no_weightit()
  d <- weightit_data()
  w <- WeightIt::weightit(treat ~ age + educ, data = d, estimand = "ATT")
  fits <- list(
    WeightIt::lm_weightit(re78 ~ treat * married + age, data = d, weightit = w),
    WeightIt::lm_weightit(re78 ~ treat + age, data = d, weightit = w, cluster = ~race),
    WeightIt::lm_weightit(re78 ~ treat + age, data = d, weightit = w, vcov = "HC0"),
    WeightIt::glm_weightit(employed ~ treat + age, data = d, weightit = w, family = binomial),
    WeightIt::ordinal_weightit(ordered ~ treat + age, data = d, weightit = w),
    WeightIt::multinom_weightit(earnings ~ treat + age, data = d, weightit = w)
  )
  for (fit in fits) {
    s <- stats::coef(summary(fit))
    v <- weightit_coefficients(fit, "CI", ci = .9)
    expect_equal(v$Coefficient, unname(s[, 1]))
    expect_equal(v$SE, unname(s[, 2]))
    expect_equal(v$z, unname(s[, 3]))
    expect_equal(v$p, unname(s[, 4]))
    expect_equal(unname(cbind(v$CI_low, v$CI_high)), unname(stats::confint(fit, level = .9)), ignore_attr = TRUE)
    expect_summary_values(fit)
  }
  # Linear models have z tests, too, without degrees of freedom
  tbl <- apa_parameters(fits[[1]])
  expect_equal(colnames(tbl), c("Variable", "*B*", "*SE*", "*z*", "*p*"))
  expect_true("*OR*" %in% colnames(apa_parameters(fits[[4]])))
})

test_that("Cox models weighted with WeightIt have hazard ratios", {
  skip_if_no_weightit()
  skip_if_not_installed("survival")
  d <- weightit_data()
  w <- WeightIt::weightit(treat ~ age + educ, data = d)
  fit <- WeightIt::coxph_weightit(survival::Surv(weeks, employed) ~ treat + age, data = d, weightit = w)
  s <- stats::coef(summary(fit))
  v <- weightit_coefficients(fit, "CI")
  expect_equal(v$SE, unname(s[, "Std. Error"]))
  expect_equal(v$p, unname(s[, "Pr(>|z|)"]))
  tbl <- apa_parameters(fit)
  expect_true("*HR*" %in% colnames(tbl))
  expect_match(apa_note(tbl, citations = "none"), "Cox proportional hazards model", fixed = TRUE)
  expect_match(apa_note(tbl, citations = "none"), "with 471 events", fixed = TRUE)
  expect_match(apa_text(tbl, "Treat"), "*z*", fixed = TRUE)
})

test_that("ordinal and multinomial WeightIt models have the layout of unweighted ones", {
  skip_if_no_weightit()
  d <- weightit_data()
  w <- WeightIt::weightit(treat ~ age, data = d)
  ord <- apa_parameters(WeightIt::ordinal_weightit(ordered ~ treat + age, data = d, weightit = w))
  expect_equal(ord$Variable, c("Treat", "Age", "None | low", "Low | high"))
  # Thresholds are not tested
  expect_true(all(is.na(ord$`*z*`[3:4]) | trimws(ord$`*z*`[3:4]) == ""))
  expect_match(apa_note(ord), "on the logit scale and are not tested", fixed = TRUE)
  expect_equal(
    apa_parameters(
      WeightIt::ordinal_weightit(ordered ~ treat + age, data = d, weightit = w),
      thresholds = FALSE
    )$Variable,
    c("Treat", "Age")
  )
  fit <- WeightIt::multinom_weightit(earnings ~ treat + age, data = d, weightit = w)
  mult <- apa_parameters(fit)
  expect_equal(trimws(gsub("[^A-Za-z. ]", "", mult$Variable[c(1, 5)])), c("low vs. none", "high vs. none"))
  expect_match(apa_note(mult), "with the reference category (none)", fixed = TRUE)
  b <- stats::coef(fit)[["high~treat"]]
  expect_match(apa_text(mult, c("high", "Treat")), sprintf("*OR*\u00A0=\u00A0%.2f", exp(b)), fixed = TRUE)
})

test_that("covariates = FALSE keeps the constant and the terms with the treatment", {
  skip_if_no_weightit()
  d <- weightit_data()
  w <- WeightIt::weightit(treat ~ age, data = d)
  fit <- WeightIt::lm_weightit(re78 ~ treat * married + `years school` + race, data = d, weightit = w)
  tbl <- apa_parameters(fit, covariates = FALSE)
  expect_equal(tbl$Variable, c("Constant", "Treat", "Treat \u00d7 Married"))
  expect_match(apa_note(tbl), "Coefficients of covariates are not shown.", fixed = TRUE)
  expect_match(apa_note(apa_parameters(fit)), "should not be interpreted as causal effects", fixed = TRUE)
  # Treatments with several groups, or in a transformation
  w3 <- WeightIt::weightit(race ~ age, data = d, estimand = "ATT", focal = "black")
  m <- WeightIt::multinom_weightit(earnings ~ race + age, data = d, weightit = w3)
  kept <- weightit_coefficients(m, "SE", covariates = FALSE)$Name
  expect_equal(kept, rep(c("(Intercept)", "racehispan", "racewhite"), 2))
  wc <- WeightIt::weightit(educ ~ age, data = d, method = "ebal")
  mc <- WeightIt::lm_weightit(re78 ~ poly(educ, 2) + age, data = d, weightit = wc)
  expect_equal(nrow(apa_parameters(mc, covariates = FALSE)), 3)
  # Without covariates in the model, the note does not mention them
  expect_no_match(
    apa_note(apa_parameters(WeightIt::lm_weightit(re78 ~ treat, data = d, weightit = w))),
    "covariates"
  )
  # The treatment is unknown when weights are given as numbers
  d$weight <- w$weights
  mw <- WeightIt::lm_weightit(re78 ~ treat + age, data = d, weights = weight)
  expect_error(apa_parameters(mw, covariates = FALSE), "which variable is the treatment")
  note <- apa_note(apa_parameters(mw))
  expect_match(note, "Cases were weighted. ", fixed = TRUE)
  expect_match(note, "treat the weights as fixed", fixed = TRUE)
  expect_no_match(note, "covariates")
  # Weights from elsewhere have an estimand, but no method
  wa <- WeightIt::as.weightit(w$weights, treat = d$treat, estimand = "ATE")
  ma <- WeightIt::lm_weightit(re78 ~ treat, data = d, weightit = wa)
  expect_match(
    apa_note(apa_parameters(ma)),
    "Cases were weighted to estimate the average treatment effect (ATE).",
    fixed = TRUE
  )
  # Models without weights
  expect_no_match(apa_note(apa_parameters(WeightIt::lm_weightit(re78 ~ treat, data = d))), "weight")
})

test_that("notes of WeightIt models name the weights, estimand, and standard errors", {
  skip_if_no_weightit()
  d <- weightit_data()
  w <- WeightIt::weightit(treat ~ age, data = d, method = "ebal", estimand = "ATT")
  note <- function(...) {
    apa_note(apa_parameters(WeightIt::lm_weightit(re78 ~ treat, data = d, weightit = w, ...)), citations = "none")
  }
  expect_match(note(), "Cases were weighted with entropy balancing", fixed = TRUE)
  expect_match(note(), "average treatment effect in the treated (ATT)", fixed = TRUE)
  expect_match(note(), "asymptotic and account for the estimation of the weights", fixed = TRUE)
  expect_match(note(vcov = "HC0"), "heteroskedasticity-consistent (HC0) and treat the weights as fixed", fixed = TRUE)
  expect_match(note(vcov = "HC0", cluster = ~race), "clustered by Race (3 clusters)", fixed = TRUE)
  set.seed(1)
  expect_match(note(vcov = "BS", R = 20), "Standard errors are bootstrapped.", fixed = TRUE)
  expect_no_match(suppressWarnings(note(vcov = "none")), "Standard errors")
  # Every method and estimand of WeightIt has a name in words
  methods <- names(get(".weightit_methods", envir = asNamespace("WeightIt")))
  text <- vapply(methods, weightit_method_text, character(1))
  expect_false(any(grepl("the method \"", text, fixed = TRUE)))
  estimands <- c("ATE", "ATT", "ATC", "ATO", "ATM", "ATOS")
  words <- vapply(estimands, \(e) weightit_estimand(list(estimand = e)), character(1))
  expect_true(all(startsWith(words, "average treatment effect")))
  # The parts of a note can be left out
  tbl <- apa_parameters(WeightIt::lm_weightit(re78 ~ treat, data = d, weightit = w))
  expect_no_match(apa_note(tbl, exclude = "methods"), "weighted")
  expect_no_match(apa_note(tbl, exclude = "n"), "*N*", fixed = TRUE)
})

test_that("lists of WeightIt models have the Wald tests of anova()", {
  skip_if_no_weightit()
  d <- weightit_data()
  w <- WeightIt::weightit(treat ~ age, data = d)
  m1 <- WeightIt::lm_weightit(re78 ~ treat, data = d, weightit = w)
  m2 <- WeightIt::lm_weightit(re78 ~ treat + age + educ, data = d, weightit = w)
  a <- as.data.frame(stats::anova(m2, m1))
  tests <- change_tests(list(m1, m2), "weightit")
  expect_equal(tests$statistic[2], a$Chisq[2])
  expect_equal(tests$df1[2], a$Df[2])
  expect_equal(tests$p[2], a[["Pr(>Chisq)"]][2])
  # The first model has one coefficient, so its test is that of its z
  z <- stats::coef(summary(m1))["treat", ]
  expect_equal(tests$statistic[1], z[["z value"]]^2)
  expect_equal(tests$p[1], z[["Pr(>|z|)"]])
  tbl <- apa_parameters(list(m1, m2))
  expect_equal(sum(grepl("chi", tbl$Variable)), 2)
  expect_no_match(paste(tbl$Variable, collapse = ""), "*R*", fixed = TRUE)
  expect_match(apa_text(tbl, "Model 2"), sprintf("%.2f", a$Chisq[2]), fixed = TRUE)
  cmp <- apa_performance_comparison(m1, m2)
  expect_equal(cmp$`*&chi;*^2^`[2], sprintf("%.2f", a$Chisq[2]))
  expect_match(apa_note(cmp), "Wald test of the change in fit", fixed = TRUE)
})

test_that("WeightIt models with different weights are not tested, as the note says", {
  skip_if_no_weightit()
  d <- weightit_data()
  w1 <- WeightIt::weightit(treat ~ age, data = d)
  w2 <- WeightIt::weightit(treat ~ age, data = d, method = "ebal")
  m1 <- WeightIt::lm_weightit(re78 ~ treat, data = d, weightit = w1)
  m2 <- WeightIt::lm_weightit(re78 ~ treat + age, data = d, weightit = w2)
  tbl <- apa_parameters(list(m1, m2))
  expect_equal(sum(grepl("chi", tbl$Variable)), 1)
  note <- apa_note(tbl, citations = "none")
  expect_match(note, "weights differ from those of the previous model are not tested", fixed = TRUE)
  expect_match(note, "For Model 1, cases were weighted with propensity scores", fixed = TRUE)
  expect_match(note, "For Model 2, cases were weighted with entropy balancing", fixed = TRUE)
  expect_match(apa_note(apa_performance_comparison(m1, m2)), "are not tested", fixed = TRUE)
})

test_that("options that WeightIt models do not have give errors", {
  skip_if_no_weightit()
  d <- weightit_data()
  w <- WeightIt::weightit(treat ~ age, data = d)
  fit <- WeightIt::lm_weightit(re78 ~ treat, data = d, weightit = w)
  expect_error(apa_parameters(fit, vcov = "HC3"), "cannot be changed")
  expect_error(apa_parameters(list(fit, fit), vcov = "HC3"), "cannot be changed")
  expect_error(
    apa_parameters(fit, predictor_parameters = c("Parameter", "Std_Coefficient")),
    "not available"
  )
  expect_error(apa_performance(fit), "no fit statistics")
})

test_that("redundant predictors of WeightIt models have empty rows and are not tested", {
  skip_if_no_weightit()
  d <- weightit_data()
  d$months <- d$age * 12
  w <- WeightIt::weightit(treat ~ age, data = d)
  fit <- WeightIt::lm_weightit(re78 ~ treat + age + months, data = d, weightit = w)
  expect_equal(weightit_null_test(fit)$df1, 2)
  expect_equal(nrow(apa_parameters(fit)), 4)
})

test_that("labels name the variables of WeightIt models", {
  skip_if_no_weightit()
  d <- weightit_data()
  w <- WeightIt::weightit(treat ~ age, data = d)
  fit <- WeightIt::lm_weightit(re78 ~ treat * age, data = d, weightit = w)
  tbl <- apa_parameters(fit, labels = c(treat = "Job training"), covariates = FALSE)
  expect_equal(tbl$Variable, c("Constant", "Job training", "Job training \u00d7 Age"))
})

test_that("a smaller model after a larger one is tested", {
  skip_on_cran()
  skip_if_not_installed("cobalt")
  data("lalonde", package = "cobalt", envir = environment())
  w <- WeightIt::weightit(treat ~ age + educ, lalonde, method = "glm", estimand = "ATT")
  small <- WeightIt::lm_weightit(re78 ~ treat, lalonde, weightit = w)
  large <- WeightIt::lm_weightit(re78 ~ treat + age, lalonde, weightit = w)
  expect_equal(weightit_wald_tests(list(large, small))[2, ], weightit_wald_tests(list(small, large))[2, ])
  expect_false(is.na(weightit_wald_tests(list(large, small))$Chi2[2]))
  # Nothing is printed about statistics that these models do not have
  expect_silent(apa_parameters(list(lm(re78 ~ treat, lalonde), small)))
})
