skip_if_not_installed("survival")
skip_if_not_installed("carData")

rossi <- carData::Rossi
cox1 <- survival::coxph(survival::Surv(week, arrest) ~ fin + age + prio, data = rossi)
cox2 <- survival::coxph(survival::Surv(week, arrest) ~ fin + age + prio + wexp + mar, data = rossi)

test_that("apa_parameters() shows hazard ratios for Cox models", {
  skip_on_cran()
  tbl <- apa_parameters(cox1)
  expect_s3_class(tbl, "apa7_tbl")
  expect_equal(colnames(tbl), c("Variable", "*B*", "*SE*", "*HR*", "*z*", "*p*"))
  expect_equal(nrow(tbl), 3)
  hr <- exp(stats::coef(cox1))[["age"]]
  expect_equal(trimws(tbl$`*HR*`[2]), sprintf("%.2f", hr))
  expect_false("*HR*" %in% colnames(apa_parameters(cox1, exponentiate = FALSE)))
})

test_that("the note names the Cox model, the cases, and the events", {
  note <- apa_note(apa_parameters(cox1))
  expect_match(note, "Cox proportional hazards model (Cox, 1972)", fixed = TRUE)
  expect_match(note, "*N*\u00A0=\u00A0432, with 114 events.", fixed = TRUE)
  expect_match(note, "*HR*\u00A0=\u00A0hazard ratio", fixed = TRUE)
})

test_that("apa_performance() gives Nagelkerke's R2, the concordance, and AIC", {
  perf <- apa_performance(cox1)
  expect_equal(colnames(perf), c("*R*^2^~Nagelkerke~", "*C*", "*AIC*"))
  expect_equal(
    perf$`*C*`,
    sub("^0", "", sprintf("%.2f", cox1$concordance[["concordance"]]))
  )
})

test_that("nested Cox models are compared with likelihood ratio tests", {
  skip_on_cran()
  comparison <- apa_performance_comparison(cox1, cox2)
  expect_true(all(c("*&chi;*^2^", "*df*", "*p*") %in% colnames(comparison)))
  lrt <- stats::anova(cox1, cox2)
  expect_equal(trimws(comparison$`*&chi;*^2^`[2]), sprintf("%.2f", lrt$Chisq[2]))
  expect_equal(trimws(comparison$`*df*`[2]), "2")
  # Side by side in apa_parameters()
  both <- apa_parameters(list(cox1, cox2))
  expect_true("*HR*" %in% colnames(both))
})

test_that("Cox comparisons don't compute residual metrics, which survey's deviance() makes NaN", {
  skip_on_cran()
  skip_if_not_installed("survey")
  # survey's deviance() method for coxph is negative, so sigma() warns
  loadNamespace("survey")
  expect_no_warning(apa_performance_comparison(cox1, cox2))
  expect_true("*AIC*" %in% colnames(apa_performance_comparison(cox1, cox2, metrics = c("R2", "AIC"))))
})

test_that("variable names with spaces keep their names", {
  d <- rossi
  d$`Financial Aid` <- factor(d$fin, levels = c("no", "yes"), labels = c("No", "Yes"))
  d$`Prior Convictions` <- d$prio
  fit <- survival::coxph(survival::Surv(week, arrest) ~ `Financial Aid` + `Prior Convictions`, data = d)
  expect_equal(apa_parameters(fit)$Variable, c("Financial Aid\u2013Yes", "Prior Convictions"))
})

# Parametric survival models ----

weibull <- survival::survreg(survival::Surv(week, arrest) ~ fin + age + prio, data = rossi)
strip <- function(x) trimws(x, whitespace = "[\\h\\v]")

test_that("apa_parameters() shows time ratios for parametric survival models", {
  skip_on_cran()
  tbl <- apa_parameters(weibull)
  expect_equal(colnames(tbl), c("Variable", "*B*", "*SE*", "*TR*", "*z*", "*p*"))
  expect_equal(strip(tbl$Variable[5]), "Log(scale)")
  expect_equal(strip(tbl$`*TR*`[3]), sprintf("%.2f", exp(stats::coef(weibull)[["age"]])))
  # Neither the constant nor the scale is a time ratio
  expect_equal(strip(tbl$`*TR*`[c(1, 5)]), c("", ""))
  # The scale is tested only for Weibull models
  expect_false(strip(tbl$`*z*`[5]) == "")
  lognormal <- survival::survreg(survival::Surv(week, arrest) ~ fin + age, data = rossi, dist = "lognormal")
  expect_equal(strip(apa_parameters(lognormal)$`*z*`[4]), "")
  # The exponential distribution has no scale parameter
  exponential <- survival::survreg(survival::Surv(week, arrest) ~ fin + age, data = rossi, dist = "exponential")
  expect_false("Log(scale)" %in% strip(apa_parameters(exponential)$Variable))
})

test_that("the note names the distribution, the cases, and the events", {
  skip_on_cran()
  note <- apa_note(apa_parameters(weibull))
  expect_match(note, "accelerated failure time model (Wei, 1992) with a Weibull distribution.", fixed = TRUE)
  expect_match(note, "*N*\u00A0=\u00A0432, with 114 events.", fixed = TRUE)
  expect_match(note, "*TR*\u00A0=\u00A0time ratio", fixed = TRUE)
  expect_match(note, "test of the exponential model", fixed = TRUE)
  exponential <- survival::survreg(survival::Surv(week, arrest) ~ fin, data = rossi, dist = "exponential")
  expect_match(apa_note(apa_parameters(exponential)), "with an exponential distribution.", fixed = TRUE)
})

test_that("parametric survival models get fit statistics and likelihood ratio tests", {
  perf <- apa_performance(weibull)
  expect_equal(colnames(perf), c("*R*^2^~Nagelkerke~", "*C*", "*AIC*"))
  expect_equal(perf$`*C*`, sub("^0", "", sprintf("%.2f", survival::concordance(weibull)$concordance)))
  smaller <- survival::survreg(survival::Surv(week, arrest) ~ fin, data = rossi)
  comparison <- apa_performance_comparison(smaller, weibull)
  # (survival's anova() fails when logistf is loaded, because formula.tools,
  # which logistf imports, changes as.character() of formulas)
  chi2 <- 2 * (weibull$loglik[2] - smaller$loglik[2])
  expect_equal(strip(comparison$`*&chi;*^2^`[2]), sprintf("%.2f", chi2))
})

test_that("log-normal survreg models are compared by their log-likelihoods", {
  skip_on_cran()
  skip_if_not_installed("survival")
  d <- survival::lung[!is.na(survival::lung$ph.ecog), ]
  m1 <- survival::survreg(survival::Surv(time, status) ~ age, data = d, dist = "lognormal")
  m2 <- survival::survreg(
    survival::Surv(time, status) ~ age + sex + ph.ecog,
    data = d,
    dist = "lognormal"
  )
  chisq <- sprintf("%.2f", 2 * (m2$loglik[2] - m1$loglik[2]))
  comparison <- apa_performance_comparison(m1, m2)
  expect_equal(gsub("^\\h+|\\h+$", "", comparison$`*&chi;*^2^`[2], perl = TRUE), chisq)
  result <- apa_parameters(list(m1, m2))
  expect_match(result$`*B*`[grepl("chi", result$Variable)][2], chisq, fixed = TRUE)
})

# Comparison notes of survival models ----

test_that("comparison notes give the cases and events, not nobs()", {
  skip_on_cran()
  # nobs() of a Cox model is its number of events
  note <- apa_note(apa_performance_comparison(cox1, cox2))
  expect_match(note, "*N*\u00A0=\u00A0432, with 114 events.", fixed = TRUE)
  note <- apa_note(apa_parameters(list(cox1, cox2)))
  expect_match(note, "from a model with no predictors", fixed = TRUE)
  expect_no_match(note, "only a constant", fixed = TRUE)
})

# Conditional logistic regression ----

# clogit() calls coxph() without its namespace, so survival must be attached
withr::with_package("survival", {
  clogit1 <- survival::clogit(case ~ spontaneous + survival::strata(stratum), data = infert)
  clogit2 <- survival::clogit(case ~ spontaneous + induced + survival::strata(stratum), data = infert)
  clogit_efron <- survival::clogit(
    case ~ spontaneous + survival::strata(stratum),
    data = infert,
    method = "efron"
  )
})

test_that("conditional logistic regressions show odds ratios", {
  tbl <- apa_parameters(clogit2)
  expect_equal(colnames(tbl), c("Variable", "*B*", "*SE*", "*OR*", "*z*", "*p*"))
  expect_equal(trimws(tbl$`*OR*`[1]), sprintf("%.2f", exp(stats::coef(clogit2))[["spontaneous"]]))
  expect_false("*HR*" %in% colnames(tbl))
  expect_false("*OR*" %in% colnames(apa_parameters(clogit2, exponentiate = FALSE)))
})

test_that("the clogit note names the matched sets, observations, and cases", {
  skip_on_cran()
  note <- apa_note(apa_parameters(clogit2))
  expect_match(note, "conditional logistic regression of cases and controls matched within levels of Stratum (83 matched sets).", fixed = TRUE)
  expect_match(note, "*N*\u00A0=\u00A0248, with 83 cases.", fixed = TRUE)
  expect_match(note, "*OR*\u00A0=\u00A0odds ratio", fixed = TRUE)
  expect_no_match(note, "hazard", fixed = TRUE)
  expect_no_match(note, "Efron", fixed = TRUE)
  expect_match(apa_note(apa_parameters(clogit_efron)), "approximated with Efron's method", fixed = TRUE)
  expect_match(
    apa_note(apa_parameters(clogit2, labels = c(stratum = "Matched set"))),
    "within levels of Matched set",
    fixed = TRUE
  )
})

test_that("clogit models get fit statistics and likelihood ratio comparisons", {
  skip_on_cran()
  perf <- apa_performance(clogit2)
  expect_equal(colnames(perf), c("*R*^2^~Nagelkerke~", "*C*", "*AIC*"))
  cmp <- apa_performance_comparison(clogit1, clogit2)
  lrt <- stats::anova(clogit1, clogit2)
  expect_equal(cmp$`*&chi;*^2^`[2], sprintf("%.2f", lrt$Chisq[2]))
  expect_match(apa_note(cmp), "*N*\u00A0=\u00A0248, with 83 cases.", fixed = TRUE)
  tbl <- apa_parameters(list(clogit1, clogit2))
  expect_match(apa_note(tbl), "*OR*\u00A0=\u00A0odds ratio", fixed = TRUE)
})

# Penalized Cox models ----

lung <- survival::lung
frailty_fit <- withr::with_package(
  "survival",
  survival::coxph(survival::Surv(time, status) ~ age + sex + frailty(inst, distribution = "gaussian"), data = lung)
)
ridge_fit <- withr::with_package(
  "survival",
  survival::coxph(survival::Surv(time, status) ~ ridge(age, ph.ecog, theta = 1) + sex, data = lung)
)

test_that("frailty models show their coefficients, and the note describes the frailty", {
  tbl <- apa_parameters(frailty_fit)
  expect_equal(tbl$Variable, c("Age", "Sex"))
  co <- summary(frailty_fit)$coefficients
  expect_equal(trimws(tbl$`*SE*`[2]), sprintf("%.2f", co["sex", "se(coef)"]))
  note <- apa_note(tbl)
  expect_match(note, "penalized Cox proportional hazards model (Cox, 1972).", fixed = TRUE)
  expect_match(note, "normal frailty (random effect) for Inst (variance", fixed = TRUE)
  test <- co[grepl("^frailty", rownames(co)), ]
  expect_match(note, sprintf("Wald *&chi;*^2^(%.2f)\u00A0=\u00A0%.2f", test[["DF"]], test[["Chisq"]]), fixed = TRUE)
  expect_match(note, "*N*\u00A0=\u00A0227, with 164 events.", fixed = TRUE)
})

test_that("frailty variances near 0 are given as less than 0.01", {
  gamma_fit <- withr::with_package(
    "survival",
    survival::coxph(survival::Surv(time, status) ~ age + sex + frailty(inst), data = lung)
  )
  note <- apa_note(apa_parameters(gamma_fit))
  expect_match(note, "gamma frailty (random effect) for Inst (variance\u00A0<\u00A00.01;", fixed = TRUE)
  expect_equal(small_number(0.123), "0.12")
  expect_equal(equals_small(0), " = 0.00")
})

test_that("ridge terms are named by their variables, and the note gives the penalty", {
  tbl <- apa_parameters(ridge_fit)
  expect_equal(tbl$Variable, c("Age", "Ph ecog", "Sex"))
  expect_match(apa_note(tbl), "shrunk by a ridge penalty (*&theta;*\u00A0=\u00A01).", fixed = TRUE)
  expect_equal(colnames(apa_performance(ridge_fit)), c("*R*^2^~Nagelkerke~", "*C*", "*AIC*"))
})

test_that("Cox models with pspline() terms give an error", {
  fit <- withr::with_package(
    "survival",
    survival::coxph(survival::Surv(time, status) ~ pspline(age) + sex, data = lung)
  )
  expect_error(apa_parameters(fit), "pspline")
})

# rms parametric survival models ----

test_that("psm models get the table of survreg models", {
  skip_on_cran()
  skip_if_not_installed("rms")
  fit_psm <- rms::psm(survival::Surv(time, status) ~ age + sex, data = lung, dist = "weibull")
  fit_survreg <- survival::survreg(survival::Surv(time, status) ~ age + sex, data = lung, dist = "weibull")
  expect_equal(apa_parameters(fit_psm), apa_parameters(fit_survreg), ignore_attr = TRUE)
  expect_equal(apa_note(apa_parameters(fit_psm)), apa_note(apa_parameters(fit_survreg)))
  expect_equal(apa_performance(fit_psm), apa_performance(fit_survreg), ignore_attr = TRUE)
  expect_no_warning(apa_parameters(fit_psm))
})

test_that("left- and interval-censored models have no concordance index", {
  skip_on_cran()
  skip_if_not_installed("survival")
  Surv <- survival::Surv
  left1 <- survival::survreg(Surv(durable, durable > 0, type = "left") ~ age, survival::tobin, dist = "gaussian")
  left2 <- survival::survreg(Surv(durable, durable > 0, type = "left") ~ age + quant, survival::tobin, dist = "gaussian")
  interval <- survival::survreg(Surv(time, time + 5, type = "interval2") ~ age, survival::lung)
  right <- survival::survreg(Surv(time, status) ~ age, survival::lung)
  expect_equal(survival_concordance(right), survival::concordance(right)$concordance[[1]])
  for (fit in list(left1, interval)) {
    expect_true(is.na(survival_concordance(fit)))
    tbl <- apa_performance(fit)
    expect_false("*C*" %in% colnames(tbl))
    expect_true("*AIC*" %in% colnames(tbl))
  }
  rows <- apa_parameters(list(left1, left2))
  expect_false("*C*" %in% rows$Variable)
  expect_no_match(apa_note(rows), "concordance", fixed = TRUE)
  expect_false("*C*" %in% colnames(apa_performance_comparison(left1, left2, metrics = c("Concordance", "AIC"))))

  # A list with a Tobit model shows the index of the other model
  skip_if_not_installed("AER")
  tobit <- AER::tobit(durable ~ age, data = survival::tobin)
  mixed <- apa_parameters(list(right, tobit))
  expect_equal(sum(mixed$Variable == "*C*"), 1)
  expect_match(apa_note(mixed), "concordance index", fixed = TRUE)
})
