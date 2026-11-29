skip_if_not_installed("survival")
skip_if_not_installed("carData")

rossi <- carData::Rossi
cox1 <- survival::coxph(survival::Surv(week, arrest) ~ fin + age + prio, data = rossi)
cox2 <- survival::coxph(survival::Surv(week, arrest) ~ fin + age + prio + wexp + mar, data = rossi)

test_that("apa_parameters() shows hazard ratios for Cox models", {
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
  expect_match(note, "*N* = 432, with 114 events.", fixed = TRUE)
  expect_match(note, "*HR* = hazard ratio", fixed = TRUE)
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
  comparison <- apa_performance_comparison(cox1, cox2)
  expect_true(all(c("*&chi;*^2^", "*df*", "*p*") %in% colnames(comparison)))
  lrt <- stats::anova(cox1, cox2)
  expect_equal(trimws(comparison$`*&chi;*^2^`[2]), sprintf("%.2f", lrt$Chisq[2]))
  expect_equal(trimws(comparison$`*df*`[2]), "2")
  # Side by side in apa_parameters()
  both <- apa_parameters(list(cox1, cox2))
  expect_true("*HR*" %in% colnames(both))
})

test_that("variable names with spaces keep their names", {
  d <- rossi
  d$`Financial Aid` <- factor(d$fin, levels = c("no", "yes"), labels = c("No", "Yes"))
  d$`Prior Convictions` <- d$prio
  fit <- survival::coxph(survival::Surv(week, arrest) ~ `Financial Aid` + `Prior Convictions`, data = d)
  expect_equal(apa_parameters(fit)$Variable, c("Financial Aid\u2013Yes", "Prior Convictions"))
})
