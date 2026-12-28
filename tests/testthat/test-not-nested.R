is_test <- \(tbl) grepl("^\\*(F|&chi;)\\*", trimws(tbl$Variable))
model_of <- \(tbl) cumsum(!is.na(tbl$Model) & tbl$Model != "")
tested <- \(tbl) sort(unique(model_of(tbl)[is_test(tbl)]))
number <- \(x) as.numeric(gsub("[^0-9.]", "", x))
reason <- "does not simply add predictors"

test_that("linear and logistic models that are not nested are shown without that test", {
  skip_on_cran()
  w <- lm(mpg ~ wt, mtcars)
  wh <- lm(mpg ~ wt + hp, mtcars)
  q <- lm(mpg ~ qsec, mtcars)
  qd <- lm(mpg ~ qsec + drat, mtcars)
  tbl <- apa_parameters(list(w, wh, q, qd))
  expect_identical(tested(tbl), c(1L, 2L, 4L))
  expect_match(apa_note(tbl), paste("Model 3 has no test of the change in fit, because it", reason), fixed = TRUE)
  # Each stretch of nested models is tested as it is on its own
  compared <- apa_performance_comparison(w, wh, q, qd, metrics = c("F", "df", "p"))
  expect_equal(number(compared$`*F*`[2]), round(anova(w, wh)$F[2], 2))
  expect_equal(number(compared$`*F*`[4]), round(anova(q, qd)$F[2], 2))
  expect_identical(gsub("[^0-9,]", "", compared$`*df*`[4]), "1,29")
  expect_match(apa_note(compared), "Model 3 has no test", fixed = TRUE)

  g <- \(f) glm(f, binomial, mtcars)
  tbl <- apa_parameters(list(g(am ~ wt), g(am ~ hp), g(am ~ hp + qsec)))
  expect_identical(tested(tbl), c(1L, 3L))
  expect_s3_class(apa_performance_comparison(g(am ~ wt), g(am ~ hp)), "apa7_tbl")
  # Side by side, and with the statistics in columns
  expect_s3_class(apa_parameters(list(w, q), models = "columns"), "apa7_tbl")
  expect_s3_class(apa_parameters(list(w, q), performance_layout = "columns"), "apa7_tbl")
})

test_that("a smaller model after a larger one is tested against it", {
  w <- lm(mpg ~ wt, mtcars)
  wh <- lm(mpg ~ wt + hp, mtcars)
  compared <- apa_performance_comparison(w, wh, w, metrics = c("F", "p"))
  expect_equal(number(compared$`*F*`[2]), number(compared$`*F*`[3]))
})

test_that("other models that performance refuses are shown", {
  skip_on_cran()
  data <- transform(mtcars, gear = factor(gear))
  expect_not_nested <- function(fit) {
    fits <- lapply(list(gear ~ wt, gear ~ hp), fit)
    tbl <- apa_parameters(fits)
    expect_identical(tested(tbl), 1L)
    expect_match(apa_note(tbl), reason, fixed = TRUE)
  }
  skip_if_not_installed("MASS")
  expect_not_nested(\(f) MASS::polr(f, data, Hess = TRUE))
  skip_if_not_installed("survival")
  expect_not_nested(\(f) survival::coxph(update(f, survival::Surv(mpg, am) ~ .), data))
  skip_if_not_installed("robustbase")
  expect_not_nested(\(f) robustbase::lmrob(update(f, mpg ~ .), data))
})

test_that("mixed models that are not nested are not tested", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  fit <- \(f, ...) suppressMessages(lme4::lmer(f, mtcars, ...))
  a <- fit(mpg ~ wt + hp + (1 | carb))
  b <- fit(mpg ~ qsec + (1 | carb))
  tbl <- apa_parameters(list(a, b))
  expect_identical(tested(tbl), 1L)
  expect_match(apa_note(tbl), reason, fixed = TRUE)
  compared <- apa_performance_comparison(a, b, metrics = c("AIC", "Chi2", "p"))
  expect_identical(trimws(compared$`*&chi;*^2^`[2]), "")
  # The same for models fit by maximum likelihood
  expect_identical(tested(apa_parameters(list(fit(mpg ~ wt + hp + (1 | carb), REML = FALSE), fit(mpg ~ qsec + (1 | carb), REML = FALSE)))), 1L)
  # More fixed effects, but fewer random effects
  s <- lme4::sleepstudy
  s$half <- rep(0:1, length.out = nrow(s))
  slopes <- lme4::lmer(Reaction ~ Days + (Days | Subject), s)
  intercepts <- lme4::lmer(Reaction ~ Days + half + (1 | Subject), s)
  expect_identical(nested_with_previous(list(slopes, intercepts)), c(TRUE, FALSE))
})

test_that("nested mixed models keep their tests, however their predictors are written", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  skip_if_not_installed("nlme")
  s <- lme4::sleepstudy
  line <- lme4::lmer(Reaction ~ Days + (1 | Subject), s)
  curve <- lme4::lmer(Reaction ~ poly(Days, 2) + (1 | Subject), s)
  slopes <- lme4::lmer(Reaction ~ Days + (Days | Subject), s)
  expect_true(all(nested_with_previous(list(line, curve))))
  expect_true(all(nested_with_previous(list(line, slopes, line))))
  expect_true(all(nested_with_previous(list(slopes, lme4::lmer(Reaction ~ Days + (Days || Subject), s)))))
  o <- nlme::Orthodont
  l1 <- nlme::lme(distance ~ age, random = ~ 1 | Subject, data = o)
  l2 <- nlme::lme(distance ~ age * Sex, random = ~ age | Subject, data = o)
  expect_true(all(nested_with_previous(list(l1, l2))))
  g1 <- nlme::gls(distance ~ age, data = o)
  g2 <- nlme::gls(distance ~ Sex, data = o)
  g3 <- nlme::gls(distance ~ Sex * age, data = o)
  expect_identical(nested_with_previous(list(g1, g3, g2)), c(TRUE, TRUE, TRUE))
  g4 <- nlme::gls(distance ~ Sex + I(age^2), data = o)
  expect_identical(nested_with_previous(list(g1, g4)), c(TRUE, FALSE))
  # Nested grouping variables
  p <- lme4::Pastes
  p1 <- lme4::lmer(strength ~ 1 + (1 | batch), p)
  p2 <- lme4::lmer(strength ~ 1 + (1 | batch/cask), p)
  expect_true(all(nested_with_previous(list(p1, p2))))
})

test_that("redundant predictors are left out of the table", {
  skip_on_cran()
  d <- transform(mtcars, wt2 = 2 * wt, cyl = factor(cyl))
  expect_message(tbl <- apa_parameters(lm(mpg ~ wt + wt2 + hp + cyl, d), labels = c(wt = "Weight")), "wt2")
  expect_identical(tbl$Variable, c("Constant", "Weight", "Hp", "Cyl\u20136", "Cyl\u20138"))
  expected <- apa_parameters(lm(mpg ~ wt + hp + cyl, d), labels = c(wt = "Weight"))
  expect_identical(tbl[[2]], expected[[2]])
  suppressMessages({
    logistic <- apa_parameters(glm(am ~ wt + wt2 + hp, binomial, d))
    lists <- apa_parameters(list(lm(mpg ~ wt, d), lm(mpg ~ wt + wt2 + hp, d)))
  })
  expect_identical(logistic$Variable, c("Constant", "Wt", "Hp"))
  expect_identical(tested(lists), 1:2)
  expect_equal(
    number(lists[["*B*"]][which(is_test(lists))[2]]),
    round(anova(lm(mpg ~ wt, d), lm(mpg ~ wt + hp, d))$F[2], 2)
  )
})

test_that("beta regressions can start with only a constant", {
  skip_if_not_installed("betareg")
  d <- transform(mtcars, y = mpg / 40)
  b0 <- betareg::betareg(y ~ 1, d)
  expect_s3_class(apa_performance(b0), "apa7_tbl")
  tbl <- apa_parameters(list(b0, betareg::betareg(y ~ wt, d)))
  expect_identical(tested(tbl), 2L)
})

test_that("meta-analyses that are not nested have no test, and a warning", {
  skip_on_cran()
  skip_if_not_installed("metafor")
  skip_if_not_installed("metadat")
  d <- metafor::escalc("RR", ai = tpos, bi = tneg, ci = cpos, di = cneg, data = metadat::dat.bcg)
  fit <- \(m) metafor::rma(yi, vi, mods = m, data = d)
  expect_warning(tbl <- apa_parameters(list(fit(~ ablat + year), fit(~ I(ablat^2)))), "not appear to be nested")
  expect_match(apa_note(tbl), reason, fixed = TRUE)
})

test_that("ordinal, Tobit, and instrumental-variable models can have redundant predictors", {
  skip_on_cran()
  d <- transform(mtcars, wt2 = 2 * wt, gear = factor(gear))
  expect_same <- function(fit, ...) {
    suppressWarnings(suppressMessages({
      with_redundant <- apa_parameters(fit(~ wt + wt2 + hp), ...)
      without <- apa_parameters(fit(~ wt + hp), ...)
      lists <- apa_parameters(list(fit(~wt), fit(~ wt + wt2 + hp)), ...)
    }))
    expect_equal(with_redundant, without, ignore_attr = TRUE)
    expect_identical(tested(lists), 1:2)
  }
  skip_if_not_installed("ordinal")
  expect_same(\(f) do.call(ordinal::clm, list(update(f, gear ~ .), data = d)))
  skip_if_not_installed("AER")
  expect_same(\(f) do.call(AER::tobit, list(update(f, mpg ~ .), right = 30, data = d)))
  skip_if_not_installed("ivreg")
  expect_same(\(f) do.call(ivreg::ivreg, list(update(f, mpg ~ .), instruments = f, data = d)))
})

test_that("pooled models that are not nested are not tested", {
  skip_on_cran()
  skip_if_not_installed("mice")
  imputed <- mice::mice(mice::nhanes, m = 6, maxit = 2, printFlag = FALSE, seed = 1)
  a <- with(imputed, lm(chl ~ bmi))
  b <- with(imputed, lm(chl ~ hyp))
  expect_no_warning(tbl <- apa_parameters(list(a, b)))
  expect_identical(tested(tbl), 1L)
  expect_match(apa_note(tbl), reason, fixed = TRUE)
})

test_that("mixed-effects Cox models that are not nested are not tested", {
  skip_on_cran()
  skip_if_not_installed("coxme")
  Surv <- survival::Surv
  a <- coxme::coxme(Surv(time, status) ~ age + I(age^2) + (1 | inst), survival::lung)
  b <- coxme::coxme(Surv(time, status) ~ sex + (1 | inst), survival::lung)
  expect_true(is.na(coxme_lr_tests(list(a, b))$p[2]))
  both <- coxme::coxme(Surv(time, status) ~ sex + age + (1 | inst), survival::lung)
  expect_false(is.na(coxme_lr_tests(list(b, both))$p[2]))
})
