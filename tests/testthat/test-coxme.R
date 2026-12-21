skip_if_not_installed("coxme")
skip_if_not_installed("survival")

lung_d <- survival::lung
lung_d$sex <- factor(lung_d$sex, labels = c("Male", "Female"))
# coxme finds Surv() only when survival is attached
fit_coxme <- function(expr) withr::with_package("survival", expr)
# Labels without the em-space indents of the sections
unindent <- function(x) trimws(gsub("[\u2003\u2007\u200A\u00A0]", "", x))

test_that("coxme tables show hazard ratios and random-effect SDs", {
  skip_on_cran()
  m <- fit_coxme(coxme::coxme(survival::Surv(time, status) ~ age + sex + (1 | inst), data = lung_d))
  tbl <- apa_parameters(m)
  expect_equal(colnames(tbl), c("Variable", "*B*", "*SE*", "*HR*", "*z*", "*p*"))
  expect_equal(
    unindent(tbl$Variable),
    c("Fixed effects", "Age", "Sex–Female", "Random effects (*SD*)", "Inst", "Constant")
  )
  expect_equal(trimws(tbl$`*HR*`[3]), sprintf("%.2f", exp(coxme::fixef(m)[["sexFemale"]])))
  sd_inst <- sqrt(coxme::VarCorr(m)$inst[[1]])
  expect_equal(unindent(tbl$`*B*`[6]), sprintf("%.2f", sd_inst))
  # Cox models have no residual
  expect_false(any(grepl("Residual", tbl$Variable, fixed = TRUE)))
  note <- apa_note(tbl)
  expect_match(note, "Estimates are from a mixed-effects Cox proportional hazards model (Cox, 1972; Therneau, 2024)", fixed = TRUE)
  expect_match(note, "*N*\u00A0=\u00A0227, with 164 events (Inst: 18 clusters).", fixed = TRUE)
  expect_match(note, "*SD*\u00A0=\u00A0standard deviation", fixed = TRUE)
})

test_that("coxme random slopes, nested clusters, and options", {
  skip_on_cran()
  m2 <- fit_coxme(coxme::coxme(survival::Surv(time, status) ~ age + (1 + age | inst), data = lung_d))
  tbl <- apa_parameters(m2, random_scale = "variance", effect_headings = FALSE, exponentiate = FALSE)
  expect_false("*HR*" %in% colnames(tbl))
  expect_true(all(c("Inst: *Var* (Constant)", "Inst: *Var* (Age)", "Inst: *Cov* (Constant, Age)") %in% unindent(tbl$Variable)))
  m3 <- fit_coxme(coxme::coxme(survival::Surv(time, status) ~ age + (1 | inst / sex), data = lung_d))
  tbl <- apa_parameters(m3, random = FALSE)
  expect_equal(unindent(tbl$Variable), "Age")
  expect_match(apa_note(tbl), "(Sex in Inst: 36 clusters; Inst: 18 clusters)", fixed = TRUE)
  expect_true("Sex in Inst" %in% unindent(apa_parameters(m3)$Variable))
})

test_that("coxme fit statistics and comparisons use the integrated likelihood", {
  skip_on_cran()
  m0 <- fit_coxme(coxme::coxme(survival::Surv(time, status) ~ age + (1 | inst), data = lung_d))
  m1 <- fit_coxme(coxme::coxme(survival::Surv(time, status) ~ age + sex + (1 | inst), data = lung_d))
  ll <- m1$loglik[["Integrated"]]
  tbl <- apa_performance(m1)
  expect_equal(colnames(tbl), c("*AIC*", "*BIC*"))
  expect_equal(tbl$`*AIC*`, format(round(-2 * ll + 2 * 3, 2), big.mark = ",", nsmall = 2))
  expect_equal(tbl$`*BIC*`, format(round(-2 * ll + log(164) * 3, 2), big.mark = ",", nsmall = 2))

  cmp <- apa_performance_comparison(m0, m1)
  expect_equal(colnames(cmp), c("Model", "*AIC*", "*BIC*", "*&chi;*^2^", "*df*", "*p*"))
  a <- anova(m0, m1)
  expect_equal(trimws(cmp$`*&chi;*^2^`[2]), sprintf("%.2f", a$Chisq[2]))
  expect_equal(cmp$`*p*`[2], ".002")
  expect_match(apa_note(cmp), "*N*\u00A0=\u00A0227, with 164 events (Inst: 18 clusters).", fixed = TRUE)

  # Lists: the first model is tested against a model with only the random
  # effects
  tbl <- apa_parameters(list(m0, m1))
  m_null <- fit_coxme(coxme::coxme(survival::Surv(time, status) ~ (1 | inst), data = lung_d))
  chisq <- 2 * (m0$loglik[["Integrated"]] - m_null$loglik[["Integrated"]])
  rows <- unindent(tbl$Variable) == "*&chi;*^2^(1)"
  expect_equal(sum(rows), 2)
  expect_match(tbl$`*B*`[rows][1], sprintf("%.2f", chisq), fixed = TRUE)
  expect_match(apa_note(tbl), "(for the first model, from a model with only the random effects)", fixed = TRUE)
})

test_that("coxme models fit inside a function can be compared", {
  skip_on_cran()
  fits <- local({
    d <- lung_d[!is.na(lung_d$ph.ecog), ]
    list(
      fit_coxme(coxme::coxme(survival::Surv(time, status) ~ age + (1 | inst), data = d)),
      fit_coxme(coxme::coxme(survival::Surv(time, status) ~ age + ph.ecog + (1 | inst), data = d))
    )
  })
  tbl <- apa_parameters(fits)
  expect_equal(sum(startsWith(unindent(tbl$Variable), "*&chi;*^2^")), 2)
})
