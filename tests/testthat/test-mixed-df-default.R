# Degrees of freedom of linear mixed models of large data sets

test_that("Satterthwaite is the default with many rows", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  skip_if_not_installed("lmerTest")
  skip_if_not_installed("pbkrtest")
  fit <- lme4::lmer(Reaction ~ Days + (Days | Subject), data = lme4::sleepstudy)
  expect_match(apa_note(apa_parameters(fit)), "Kenward\u2013Roger approximations", fixed = TRUE)

  local_mocked_bindings(kenward_max_rows = 100)
  rlang::reset_message_verbosity("apa7_satterthwaite_default")
  expect_message(tbl <- apa_parameters(fit), "ci_method = \"kenward\"", fixed = TRUE)
  # Once per session
  expect_no_message(expect_match(apa_note(apa_parameters(fit)), "Satterthwaite approximations", fixed = TRUE))
  expect_equal(tbl, apa_parameters(fit, ci_method = "satterthwaite"))
  # What is asked for is used, without a message
  rlang::reset_message_verbosity("apa7_satterthwaite_default")
  expect_no_message(asked <- apa_parameters(fit, ci_method = "kenward"))
  expect_match(apa_note(asked), "Kenward", fixed = TRUE)

  expect_message(f <- apa_anova(fit), "ddf = \"Kenward-Roger\"", fixed = TRUE)
  expect_match(apa_note(f), "Satterthwaite", fixed = TRUE)
  rlang::reset_message_verbosity("apa7_satterthwaite_default")
  expect_no_message(asked <- apa_anova(fit, ddf = "Kenward-Roger"))
  expect_match(apa_note(asked), "Kenward", fixed = TRUE)
})

test_that("comparisons of mixed models define the marginal R2", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  m0 <- lme4::lmer(Reaction ~ 1 + (1 | Subject), data = lme4::sleepstudy)
  m1 <- lme4::lmer(Reaction ~ Days + (1 | Subject), data = lme4::sleepstudy)
  expect_match(
    apa_note(apa_performance_comparison(m0, m1)),
    "; \\*R\\*\\^2\\^~marginal~\u00a0=\u00a0variance explained by fixed effects|\\. \\*R\\*\\^2\\^~marginal~\u00a0=\u00a0variance explained by fixed effects"
  )
})
