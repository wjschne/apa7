library(apa7)
library(testthat)

tmb_data <- function() {
  e <- new.env()
  utils::data("Salamanders", package = "glmmTMB", envir = e)
  e$Salamanders
}

test_that("apa_parameters.glmmTMB matches glmer-style tables for one-part models", {
  skip_on_cran()
  skip_if_not_installed("glmmTMB")
  fit <- glmmTMB::glmmTMB(
    count ~ mined + (1 | site),
    family = glmmTMB::nbinom2,
    data = tmb_data()
  )
  result <- apa_parameters(fit)
  expect_equal(
    colnames(result),
    c("Variable", "*B*", "*SE*", "*IRR*", "*z*", "*p*")
  )
  expect_equal(
    result$Variable,
    c(
      "Fixed effects", "\u2003Constant", "\u2003Mined–No",
      "Random effects (*SD*)", "\u2003Site", "\u2003\u2003Constant"
    )
  )
  b <- glmmTMB::fixef(fit)$cond
  expect_equal(as_num(result$`*B*`[2:3]), unname(round(b, 2)))
  expect_equal(as_num(result$`*IRR*`[2:3]), unname(round(exp(b), 2)))
  # The unmodeled dispersion parameter is not shown
  expect_false(any(grepl("Dispersion", result$Variable)))
  expect_match(apa_note(result), "*IRR*\u00A0=\u00A0incidence rate ratio", fixed = TRUE)
})

test_that("zero-inflation and dispersion parts get headings and notes", {
  skip_on_cran()
  skip_if_not_installed("glmmTMB")
  fit_zi <- glmmTMB::glmmTMB(
    count ~ mined + (1 | site),
    ziformula = ~ mined,
    family = poisson,
    data = tmb_data()
  )
  result <- apa_parameters(fit_zi)
  expect_equal(result$Variable[c(1, 8)], c("Conditional model", "Zero-inflation model"))
  # Fixed and random effects are nested in each part, even in the
  # zero-inflation model, which has no random effects
  expect_equal(
    result$Variable[c(2, 5, 9)],
    paste0("\u2003", c("Fixed effects", "Random effects (*SD*)", "Fixed effects"))
  )
  # Clusters are one level deeper, and their terms one more
  expect_equal(result$Variable[6:7], c("\u2003\u2003Site", "\u2003\u2003\u2003Constant"))
  expect_true(all(startsWith(result$Variable[c(3:4, 10:11)], "\u2003\u2003")))
  # Only the conditional model is exponentiated
  expect_true(all(trimws(result$`*IRR*`[10:11]) == ""))
  zi <- glmmTMB::fixef(fit_zi)$zi
  expect_equal(as_num(result$`*B*`[10:11]), unname(round(zi, 2)))
  expect_match(apa_note(result), "Zero-inflation coefficients are log odds", fixed = TRUE)

  fit_disp <- glmmTMB::glmmTMB(
    count ~ mined + (1 | site),
    dispformula = ~ mined,
    family = glmmTMB::nbinom2,
    data = tmb_data()
  )
  result_disp <- apa_parameters(fit_disp)
  expect_true("Dispersion model" %in% result_disp$Variable)
  expect_match(apa_note(result_disp), "Dispersion coefficients are on the log scale.", fixed = TRUE)
})

test_that("Gaussian glmmTMB models show random effects and no exponentiated column", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  skip_if_not_installed("glmmTMB")
  fit <- glmmTMB::glmmTMB(Reaction ~ Days + (Days | Subject), data = lme4::sleepstudy)
  result <- apa_parameters(fit)
  expect_false("*IRR*" %in% colnames(result))
  expect_true(all(
    c("\u2003\u2003*r* (Constant, Days)", "\u2003Residual") %in% result$Variable
  ))
})

test_that("apa_performance and model comparisons accept glmmTMB models", {
  skip_on_cran()
  skip_if_not_installed("glmmTMB")
  fit1 <- glmmTMB::glmmTMB(count ~ mined + (1 | site), family = glmmTMB::nbinom2, data = tmb_data())
  fit2 <- stats::update(fit1, . ~ . + spp)
  expect_equal(
    colnames(apa_performance(fit1)),
    c("*R*^2^~marginal~", "*R*^2^~conditional~", "ICC")
  )
  cmp <- apa_performance_comparison(fit1, fit2)
  expect_true(all(c("*&chi;*^2^", "*R*^2^~conditional~") %in% colnames(cmp)))
  tbl <- apa_parameters(list(fit1, fit2), performance_layout = "columns")
  expect_true("*R*^2^~conditional~" %in% colnames(tbl))
})

test_that("apa_flextable keeps mixed-model labels and part headings as made", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  skip_if_not_installed("glmmTMB")
  fit_zi <- glmmTMB::glmmTMB(
    count ~ mined + (1 | site),
    ziformula = ~ mined,
    family = poisson,
    data = tmb_data()
  )
  tbl <- apa_parameters(fit_zi)
  expect_equal(apa_flextable(tbl)$body$dataset[[1]], tbl$Variable)

  fit_lmer <- lme4::lmer(Reaction ~ Days + (Days | Subject), data = lme4::sleepstudy)
  labels <- apa_flextable(apa_parameters(fit_lmer))$body$dataset[[1]]
  expect_true("\u2003\u2003*r* (Constant, Days)" %in% labels)
  expect_true(all(c("Fixed effects", "Random effects (*SD*)", "\u2003Subject") %in% labels))
  # Also in lists of models
  fit_lmer0 <- lme4::lmer(Reaction ~ 1 + (1 | Subject), data = lme4::sleepstudy)
  labels_list <- apa_flextable(apa_parameters(list(fit_lmer0, fit_lmer)))$body$dataset[[2]]
  expect_true("\u2003Subject" %in% labels_list)
})

test_that("glmmTMB models without random effects have no random-effect rows", {
  skip_on_cran()
  skip_if_not_installed("glmmTMB")
  skip_if_not_installed("betareg")
  data("ReadingSkills", package = "betareg")
  fit <- glmmTMB::glmmTMB(
    accuracy ~ iq,
    dispformula = ~ iq,
    family = glmmTMB::beta_family(),
    data = ReadingSkills
  )
  tbl <- apa_parameters(fit)
  expect_equal(tbl$Variable[c(1, 4)], c("Conditional model", "Dispersion model"))
  expect_false(any(grepl("Random effects", tbl$Variable, fixed = TRUE)))
})

test_that("the ICC of beta mixed models is that of the log-odds", {
  skip_on_cran()
  skip_if_not_installed("glmmTMB")
  skip_if_not_installed("lme4")
  # insight before 1.8.0 gave .74
  withr::local_seed(2)
  d <- data.frame(g = gl(200, 20))
  mu <- plogis(rnorm(200, 0, 0.5)[d$g])
  d$y <- pmin(pmax(rbeta(4000, mu * 8, (1 - mu) * 8), 1e-6), 1 - 1e-6)
  tbl <- apa_performance(glmmTMB::glmmTMB(y ~ 1 + (1 | g), data = d, family = glmmTMB::beta_family()), metrics = "ICC")
  v <- as.data.frame(lme4::VarCorr(lme4::lmer(qlogis(y) ~ 1 + (1 | g), data = d)))$vcov
  expect_equal(as.numeric(tbl$ICC), v[1] / sum(v), tolerance = 0.15)
})
