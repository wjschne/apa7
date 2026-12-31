# Bugs in easystats packages that apa7 works around (TEST-7)
#
# Each test checks that a bug still exists. When one fails, the bug has been
# fixed upstream: remove the workaround that the test names, delete the
# test, and update the list of workarounds in dev/priorities.md. The tests
# are skipped on CRAN, so that a fix released upstream cannot make apa7 fail
# there; they run in R-CMD-check.yaml on GitHub and, against the development
# versions of easystats, in easystats-dev.yaml.
#
# A bug that is fixed only in a development version still needs its
# workaround, because the CRAN version has the bug. Its test is skipped for
# development versions (skip_if_dev_version()), so that it fails when the fix
# reaches CRAN.

test_that("parameters::n_factors() still fails with a correlation matrix (apa_n_factors() accepts only data)", {
  skip_on_cran()
  skip_if_not_installed("nFactors")
  # Checked with parameters 0.30.0 and 0.32.0. The call that parameters' own
  # error message asks for (the number of observations first, and the
  # matrix in correlation_matrix) fails inside n_factors(). Workaround:
  # apa_n_factors() takes only data frames and n_factors() output.
  r <- stats::cor(mtcars[, c("mpg", "disp", "hp", "drat", "wt", "qsec")])
  expect_error(
    suppressWarnings(suppressMessages(parameters::n_factors(nrow(mtcars), correlation_matrix = r)))
  )
})

test_that("modelbased's omnibus test still has the wrong df (joint and omnibus tests on hold)", {
  skip_on_cran()
  skip_if_not_installed("modelbased")
  skip_if_not_installed("emmeans")
  # Checked with modelbased 0.19.0 and 0.20.0. A three-level factor has 2 df,
  # but estimate_contrasts(comparison = "omnibus") tests 3, as if the
  # pairwise differences were independent. Workaround: apa_contrasts() and
  # apa_means() offer no omnibus or joint tests (dev/priorities.md).
  d <- mtcars
  d$cyl <- factor(d$cyl)
  fit <- lm(mpg ~ cyl, data = d)
  omnibus <- as.data.frame(suppressMessages(
    modelbased::estimate_contrasts(fit, contrast = "cyl", comparison = "omnibus")
  ))
  expect_equal(stats::anova(fit)["cyl", "Df"], 2)
  expect_false(isTRUE(all.equal(omnibus$df1[1], 2)))
})

test_that("effectsize's generalized eta squared intervals can still exclude the estimate (their CIs are hidden)", {
  skip_on_cran()
  skip_if_not_installed("afex")
  # Fixed in effectsize 1.0.3.4 (easystats/effectsize#746)
  skip_if_dev_version("effectsize")
  # Checked with effectsize 1.0.3. Two-sided intervals of generalized eta
  # squared in a mixed design are [0, 0] for effects whose estimate is above
  # 0. Workaround: drop_generalized_ci() (R/anova.R) leaves out the CI, with
  # a warning, when apa_anova(generalized = TRUE) is asked for it.
  fit <- suppressMessages(afex::aov_ez(
    "id",
    "value",
    afex::obk.long,
    between = "treatment",
    within = c("phase", "hour")
  ))
  es <- as.data.frame(effectsize::eta_squared(
    fit,
    generalized = TRUE,
    ci = .95,
    alternative = "two.sided"
  ))
  excludes <- es$Eta2_generalized < es$CI_low | es$Eta2_generalized > es$CI_high
  expect_true(any(excludes))
})

test_that("insight's data of coxme models with nested clusters still warn", {
  skip_on_cran()
  skip_if_not_installed("coxme")
  # Checked with insight 1.8.0. insight::get_data() evaluates the whole
  # formula with model.frame(), so (1 | inst/sex) divides two factors.
  # Workaround: muffle_coxme_nesting_warning() (R/coxme.R) muffles the
  # warning around parameters::model_parameters().
  fit <- local({
    d <- survival::lung
    d$sex <- factor(d$sex)
    withr::with_package(
      "survival",
      coxme::coxme(survival::Surv(time, status) ~ age + (1 | inst / sex), data = d)
    )
  })
  warnings <- character(0)
  withCallingHandlers(
    parameters::model_parameters(fit, effects = "fixed"),
    warning = function(w) {
      warnings <<- c(warnings, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  expect_true(any(grepl("not meaningful for factors", warnings, fixed = TRUE)))
})

test_that("performance still tests REML models without refitting them", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  # Checked with performance 0.20.0. test_likelihoodratio(estimator = "ML")
  # evaluates the likelihood at the REML estimates, so the statistic differs
  # from anova(), which refits the models by maximum likelihood.
  # Workaround: mixed_lr_tests() (R/list_rows.R) refits them.
  m1 <- lme4::lmer(distance ~ age + (1 | Subject), data = nlme::Orthodont)
  m2 <- lme4::lmer(distance ~ age * Sex + (1 | Subject), data = nlme::Orthodont)
  chi2 <- performance::test_likelihoodratio(m1, m2, estimator = "ML")$Chi2[2]
  expected <- suppressMessages(anova(m1, m2))$Chisq[2]
  expect_gt(abs(chi2 - expected), .001)
})

test_that("parameters still takes p of GLMs with t statistics from the normal distribution", {
  skip_on_cran()
  # Fixed in parameters 0.32.0.1 (easystats/parameters#1384)
  skip_if_dev_version("parameters")
  # Checked with parameters 0.32.0. Workaround: glm_parameters_table()
  # (R/parameters.R) takes p from ci_method = "residual". Before removing it,
  # require the version of parameters with the fix in DESCRIPTION.
  fit <- glm(mpg ~ wt, Gamma, data = mtcars[1:10, ])
  p <- parameters::model_parameters(fit)$p
  expect_equal(p, unname(2 * pnorm(-abs(summary(fit)$coefficients[, 3]))))
})

test_that("insight still gets the likelihood of outcomes computed in the formula wrong", {
  skip_on_cran()
  # Checked with insight 1.8.0. Workarounds: correct_criteria()
  # (R/list_rows.R) and likelihood_ratio_tests() (R/nesting.R).
  d <- data.frame(k = c(2, 3, 5, 4, 6, 7), x = 1:6)
  wrong <- function(fit) {
    !isTRUE(all.equal(
      as.numeric(suppressWarnings(insight::get_loglikelihood(fit))),
      as.numeric(logLik(fit))
    ))
  }
  # cbind() is fixed in insight 1.8.0.7 (easystats/insight#1439), but not the
  # other outcomes
  if (!is_dev_version("insight")) {
    expect_true(wrong(glm(cbind(k, 8 - k) ~ x, binomial, d)))
  }
  d$status <- c(1, 2, 1, 1, 2, 2)
  expect_true(wrong(glm(status == 2 ~ x, binomial, d)))
  expect_true(wrong(glm(I(k + 1) ~ x, poisson, d)))
})

test_that("parameters still fails for the priors of rstanarm negative binomial models", {
  skip_on_cran()
  skip_if_not_installed("rstanarm")
  withr::local_package("rstanarm")
  fit <- suppressMessages(suppressWarnings(
    stan_glm.nb(carb ~ wt, data = mtcars, chains = 1, iter = 300, refresh = 0, seed = 1)
  ))
  # If this fails, the bug is fixed: bayes_needs_own_priors() can leave out
  # these models
  expect_error(suppressWarnings(parameters::model_parameters(fit)))
})

test_that("effectsize's intervals of non-partial eta squared still count other effects as error", {
  skip_on_cran()
  # Checked with effectsize 1.0.3 (easystats/effectsize#770). Workaround:
  # drop_nonpartial_ci() (R/anova.R) leaves out the CI, with a warning, when
  # apa_anova(partial = FALSE) is asked for it. effectsize 1.0.3.4 raises a
  # lower bound of 0 when F is significant (easystats/effectsize#771), but the
  # upper bound still comes from an F whose error includes the other effects.
  fit <- aov(len ~ supp * factor(dose), data = ToothGrowth)
  es <- as.data.frame(effectsize::eta_squared(fit, partial = FALSE, alternative = "two.sided", verbose = FALSE))
  supp <- es[es$Parameter == "supp", ]
  df_error <- stats::df.residual(fit)
  reduced_f <- supp$Eta2 / ((1 - supp$Eta2) / df_error)
  expect_lt(reduced_f, anova(fit)["supp", "F value"] / 4)
  reduced <- effectsize::F_to_eta2(reduced_f, 1, df_error, ci = .95, alternative = "two.sided")
  expect_equal(supp$CI_high, reduced$CI_high, tolerance = 1e-4)
})

test_that("parameters still ignores a formula in vcov", {
  skip_on_cran()
  # Workaround: cluster_vcov() (R/vcov.R)
  fit <- lm(mpg ~ wt, data = mtcars)
  expect_equal(
    parameters::model_parameters(fit, vcov = ~carb)$SE,
    parameters::model_parameters(fit)$SE
  )
})

test_that("easystats still misreads factor levels with colons", {
  skip_on_cran()
  # Workarounds: format_model_terms() and basic_standardized() (R/quantreg.R)
  d <- transform(mtcars, g = factor(ifelse(vs == 1, "No: other", "Condom")))
  fit <- lm(mpg ~ g + hp, data = d)
  expect_match(parameters::format_parameters(fit)[[2]], "\u00d7", fixed = TRUE)
  expect_error(parameters::standardise_parameters(fit, method = "basic"))
})

test_that("performance still leaves random effects out of R2 when their variances are small", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  # Workaround: correct_mixed_r2() (R/list_rows.R)
  sleep <- transform(lme4::sleepstudy, Reaction = Reaction / 1000)
  fit <- lme4::lmer(Reaction ~ Days + (Days | Subject), sleep)
  expect_false(lme4::isSingular(fit))
  utils::capture.output(r2 <- suppressMessages(suppressWarnings(performance::r2(fit))))
  expect_true(is.na(r2$R2_conditional))
  expect_equal(as.numeric(r2$R2_marginal), .58, tolerance = .01)
})

test_that("effectsize's intervals of omega squared still come from a reduced F", {
  skip_on_cran()
  # Workarounds: f_es_ci() and unbiased_es_ci() (R/anova.R)
  for (f in list(effectsize::F_to_omega2, effectsize::F_to_epsilon2)) {
    expect_equal(f(.5, 1, 76, alternative = "two.sided")$CI_high, 0)
  }
})

test_that("performance's Tjur R2 still ignores weights", {
  skip_on_cran()
  # Workaround: correct_criteria() (R/list_rows.R)
  weighted <- glm(am ~ hp, binomial, mtcars, weights = rep(c(1, 5), 16))
  y <- mtcars$am
  expect_equal(performance::r2_tjur(weighted)[[1]], tjur_r2(y, fitted(weighted)), tolerance = 1e-6)
})

test_that("parameters' equivalence test still has the wrong p-value (equivalence_p())", {
  skip_on_cran()
  # Checked with parameters 0.32.0. The p-value is the sum of those of the
  # two one-sided tests, with the sign of the estimate reversed, so it is
  # near 1 for an estimate well inside asymmetric bounds. Workaround:
  # equivalence_p() computes it.
  set.seed(1)
  d <- data.frame(x = rnorm(200))
  d$y <- 1.5 * d$x + rnorm(200)
  fit <- stats::lm(y ~ x, data = d)
  p <- suppressMessages(as.data.frame(parameters::equivalence_test(fit, range = c(0, 3))))$p[2]
  s <- summary(fit)$coefficients["x", ]
  expect_lt(equivalence_p(s[[1]], s[[2]], c(0, 3), 198), .001)
  expect_gt(p, .9)
})

test_that("performance's scoring rules of hurdle models still give a warning (apa7 does not ask for them)", {
  skip_on_cran()
  skip_if_not_installed("pscl")
  # Checked with performance 0.20.0. model_performance(metrics = "all") takes
  # the logarithm of negative values in performance_score(). Workaround:
  # metrics_to_compute() (R/performance.R) names the metrics for hurdle models.
  data("bioChemists", package = "pscl", envir = environment())
  fit <- pscl::hurdle(art ~ fem + ment, data = bioChemists)
  expect_warning(performance::model_performance(fit, metrics = "all"), "NaNs produced")
})

test_that("parameters still leaves out correlations of the random slopes of lme() models (lme_correlations())", {
  skip_on_cran()
  skip_if_not_installed("nlme")
  # Checked with parameters 0.32.0 (easystats/parameters#1389). Workaround:
  # lme_correlations() (R/mixed_models.R) takes them from the model.
  fit <- nlme::lme(pixel ~ day, nlme::Pixel, random = ~ day + I(day^2) | Dog, control = nlme::lmeControl(opt = "optim", returnObject = TRUE)) |>
    suppressWarnings()
  random <- parameters::model_parameters(fit, effects = "random", ci = NULL)
  expect_equal(sum(startsWith(random$Parameter, "Cor (")), 2)
  expect_equal(sum(startsWith(lme_correlations(as.data.frame(random), fit)$Parameter, "Cor (")), 3)
})
