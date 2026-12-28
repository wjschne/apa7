number <- \(x) as.numeric(gsub("[^0-9.]", "", x))

test_that("models are nested by what their predictors can produce", {
  line <- lm(mpg ~ wt, mtcars)
  curve <- lm(mpg ~ poly(wt, 2), mtcars)
  other <- lm(mpg ~ qsec, mtcars)
  expect_identical(compare_nesting(list(line, curve))$grows, c(TRUE, TRUE))
  expect_identical(compare_nesting(list(line, curve))$shrinks, c(TRUE, FALSE))
  expect_identical(nested_with_previous(list(line, other, curve)), c(TRUE, FALSE, FALSE))
  # The order of the variables of an interaction does not matter
  ab <- lm(mpg ~ wt:hp, mtcars)
  ba <- lm(mpg ~ hp:wt + qsec, mtcars)
  expect_true(compare_nesting(list(ab, ba))$grows[2])
  # Redundant predictors add nothing
  suppressMessages({
    redundant <- lm(mpg ~ wt + I(2 * wt), mtcars)
    expect_true(all(unlist(compare_nesting(list(line, redundant))[2, ])))
  })
})

test_that("a line and a curve are tested in lists of linear and logistic models", {
  skip_on_cran()
  line <- lm(mpg ~ wt, mtcars)
  curve <- lm(mpg ~ poly(wt, 2), mtcars)
  compared <- apa_performance_comparison(line, curve, metrics = c("F", "p"))
  expect_equal(number(compared$`*F*`[2]), round(anova(line, curve)$F[2], 2))
  g1 <- glm(am ~ qsec, binomial, mtcars)
  g2 <- glm(am ~ poly(qsec, 2), binomial, mtcars)
  compared <- apa_performance_comparison(g1, g2, metrics = c("Chi2", "p"))
  expect_equal(number(compared$`*&chi;*^2^`[2]), round(anova(g1, g2)$Deviance[2], 2))
})

test_that("F tests use the largest model that has the predictors of both", {
  a <- lm(mpg ~ wt, mtcars)
  ab <- lm(mpg ~ wt + hp, mtcars)
  bcd <- lm(mpg ~ hp + qsec + drat, mtcars)
  b <- lm(mpg ~ hp, mtcars)
  models <- list(a, ab, b, bcd)
  expect_identical(nested_stretches(models), list(c(1, 2), c(2, 3), c(3, 4)))
  tests <- mean_square_change(models)
  expect_equal(tests$F[2], anova(a, ab)$F[2])
  expect_equal(tests$F[3], anova(b, ab)$F[2])
  expect_equal(tests$F[4], anova(b, bcd)$F[2])
  # All of one stretch, as in anova()
  abc <- lm(mpg ~ wt + hp + qsec, mtcars)
  expect_equal(mean_square_change(list(a, ab, abc))$F, anova(a, ab, abc)$F)
})

test_that("multivariate regressions that are not nested are not tested", {
  fits <- list(
    lm(cbind(mpg, drat) ~ wt + hp, mtcars),
    lm(cbind(mpg, drat) ~ qsec, mtcars)
  )
  expect_true(is.na(pairwise_tests(fits, "mlm")$p[2]))
  compared <- apa_performance_comparison(fits)
  expect_true(trimws(compared$`*p*`[2]) %in% c("", NA))
  expect_match(apa_note(compared), "does not simply add predictors", fixed = TRUE)
})

test_that("the other parts of a model are compared, too", {
  skip_on_cran()
  skip_if_not_installed("pscl")
  data("bioChemists", package = "pscl", envir = environment())
  a <- pscl::zeroinfl(art ~ ment | phd, bioChemists)
  curve <- pscl::zeroinfl(art ~ poly(ment, 2) | phd, bioChemists)
  another_part <- pscl::zeroinfl(art ~ poly(ment, 2) | fem, bioChemists)
  expect_identical(nested_with_previous(list(a, curve)), c(TRUE, TRUE))
  expect_identical(nested_with_previous(list(a, another_part)), c(TRUE, FALSE))
})

test_that("a line and a curve are tested in Cox models", {
  skip_if_not_installed("survival")
  Surv <- survival::Surv
  lung <- survival::lung
  line <- survival::coxph(Surv(time, status) ~ age, lung)
  curve <- survival::coxph(Surv(time, status) ~ splines::ns(age, 3), lung)
  expect_true(compare_nesting(list(line, curve))$grows[2])
  expect_equal(
    pairwise_tests(list(line, curve), "chisq")$statistic[2],
    as.numeric(2 * (logLik(curve) - logLik(line)))
  )
})

test_that("parts of a model whose constants change their names are nested", {
  skip_on_cran()
  grows <- \(...) compare_nesting(list(...))$grows[2]
  skip_if_not_installed("betareg")
  d <- transform(mtcars, y = mpg / 40)
  expect_true(grows(betareg::betareg(y ~ wt, d), betareg::betareg(y ~ wt | hp, d)))
  expect_false(grows(betareg::betareg(y ~ wt | qsec, d), betareg::betareg(y ~ wt | hp, d)))
  skip_if_not_installed("ordinal")
  wine <- ordinal::wine
  one <- ordinal::clm(rating ~ temp, data = wine)
  expect_true(grows(one, ordinal::clm(rating ~ temp, nominal = ~contact, data = wine)))
  expect_true(grows(one, ordinal::clm(rating ~ temp, scale = ~contact, data = wine)))
  skip_if_not_installed("glmmTMB")
  expect_true(grows(glmmTMB::glmmTMB(mpg ~ wt, d), glmmTMB::glmmTMB(mpg ~ wt, dispformula = ~am, data = d)))
})
