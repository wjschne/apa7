plain <- function(x) trimws(gsub("[\u00a0\u2007]", " ", as.character(x)))
d <- transform(mtcars, clinic = rep(1:8, 4), gears = factor(gear))
se_shown <- function(tbl, rows = seq_len(nrow(tbl))) plain(tbl[["*SE*"]][rows])
rounded <- function(x) formatC(x, format = "f", digits = 2)

test_that("a formula in vcov clusters the standard errors", {
  skip_on_cran()
  skip_if_not_installed("sandwich")
  fit <- lm(mpg ~ wt + am, data = d)
  clustered <- sandwich::vcovCL(fit, ~clinic)
  tbl <- apa_parameters(fit, vcov = ~clinic, starred = "Coefficient")
  expect_equal(se_shown(tbl), rounded(sqrt(diag(clustered))), ignore_attr = TRUE)
  expect_false(identical(se_shown(tbl), se_shown(apa_parameters(fit))))
  expect_match(plain(apa_note(tbl)), "Standard errors are cluster-robust, clustered by Clinic.", fixed = TRUE)
  # Other arguments reach the method
  expect_match(tbl[["*B*"]][1], "*", fixed = TRUE)
  labelled <- apa_parameters(fit, vcov = ~clinic, labels = c(clinic = "Hospital"))
  expect_match(plain(apa_note(labelled)), "clustered by Hospital.", fixed = TRUE)
  # From a function that passes its dots
  wrapper <- function(x, ...) apa_parameters(x, ...)
  expect_equal(se_shown(wrapper(fit, vcov = ~clinic)), se_shown(tbl))
  # vcov_args are kept
  hc0 <- apa_parameters(fit, vcov = ~clinic, vcov_args = list(type = "HC0"))
  expect_equal(se_shown(hc0), rounded(sqrt(diag(sandwich::vcovCL(fit, ~clinic, type = "HC0")))), ignore_attr = TRUE)
})

test_that("a formula in vcov works for other models that sandwich can cluster", {
  skip_on_cran()
  skip_if_not_installed("sandwich")
  skip_if_not_installed("MASS")
  skip_if_not_installed("pscl")
  fits <- list(
    glm = glm(am ~ wt, binomial, d),
    polr = MASS::polr(gears ~ hp, d, Hess = TRUE),
    zeroinfl = pscl::zeroinfl(carb0 ~ wt, data = transform(d, carb0 = pmax(carb - 2, 0)))
  )
  for (kind in names(fits)) {
    fit <- fits[[kind]]
    tbl <- suppressMessages(apa_parameters(fit, vcov = ~clinic))
    expected <- rounded(sqrt(diag(sandwich::vcovCL(fit, ~clinic))))
    shown <- se_shown(tbl)
    expect_setequal(shown[!is.na(shown) & shown != ""], expected)
    expect_match(plain(apa_note(tbl)), "clustered by Clinic", fixed = TRUE, label = kind)
  }
})

test_that("tests of lists use the clusters", {
  skip_on_cran()
  skip_if_not_installed("sandwich")
  m1 <- lm(mpg ~ wt, data = d)
  m2 <- lm(mpg ~ wt + hp, data = d)
  # One added coefficient: F is the square of its clustered t
  expected <- coef(m2)[["hp"]]^2 / sandwich::vcovCL(m2, ~clinic)["hp", "hp"]
  tbl <- apa_parameters(list(m1, m2), vcov = ~clinic)
  test <- tbl[["*B*"]][grepl("*F*(1, 29)", tbl$Variable, fixed = TRUE)]
  expect_match(test, rounded(expected), fixed = TRUE)
  comparison <- apa_performance_comparison(m1, m2, vcov = ~clinic)
  expect_equal(plain(comparison[["*F*"]][2]), rounded(expected))
  expect_match(plain(apa_note(comparison)), "of the tests are cluster-robust, clustered by Clinic.", fixed = TRUE)
})

test_that("models that cannot use vcov say so", {
  skip_if_not_installed("nlme")
  skip_if_not_installed("mgcv")
  gls <- nlme::gls(mpg ~ wt, data = d)
  expect_error(apa_parameters(gls, vcov = ~clinic), "cannot be clustered with a formula")
  expect_error(apa_parameters(list(gls, gls), vcov = ~clinic), "<gls>")
  gam <- mgcv::gam(mpg ~ wt, data = d)
  expect_warning(tbl <- apa_parameters(gam, vcov = "HC3"), "is ignored for <gam>")
  expect_equal(se_shown(tbl), se_shown(apa_parameters(gam)))
})

test_that("only vcov_args is not read as vcov", {
  tbl <- apa_parameters(lm(mpg ~ wt, data = d), vcov_args = list(type = "HC3"))
  expect_no_match(apa_note(tbl), "Standard errors")
})

test_that("a list in vcov is an error", {
  fit <- lm(mpg ~ wt * hp, d)
  expect_error(apa_parameters(fit, vcov = list("HC3")), "cannot be a list")
  expect_error(apa_parameters(list(fit, fit), vcov = list("HC3", "HC1")), "cannot be a list")
  skip_if_not_installed("marginaleffects")
  expect_error(apa_slopes(fit, trend = wt, vcov = list("HC3")), "cannot be a list")
})

test_that("notes of means, contrasts, and slopes say which standard errors were asked for", {
  skip_on_cran()
  skip_if_not_installed("sandwich")
  skip_if_not_installed("marginaleffects")
  fit <- lm(mpg ~ gears + wt, d)
  hc3 <- "Standard errors are heteroskedasticity-consistent (HC3)."
  expect_match(apa_note(apa_means(fit, by = gears, vcov = "HC3")), hc3, fixed = TRUE)
  expect_match(apa_note(apa_contrasts(fit, contrast = gears, vcov = "robust")), hc3, fixed = TRUE)
  expect_match(apa_note(apa_slopes(fit, trend = wt, vcov = ~clinic)), "cluster-robust (clustered by Clinic).", fixed = TRUE)
  expect_match(apa_note(apa_slopes(fit, trend = wt, vcov = sandwich::vcovHC(fit))), "user-supplied covariance matrix", fixed = TRUE)
  expect_no_match(apa_note(apa_slopes(fit, trend = wt)), "Standard errors")
  # Output of modelbased, and several outcomes
  expect_match(apa_note(apa_slopes(modelbased::estimate_slopes(fit, trend = "wt", vcov = "HC3"))), hc3, fixed = TRUE)
  several <- apa_note(apa_contrasts(list(fit, update(fit, qsec ~ .)), contrast = gears, vcov = "HC3"))
  expect_equal(lengths(gregexpr(hc3, several, fixed = TRUE)), 1)
})

test_that("Johnson-Neyman intervals use the covariance matrix of the table", {
  skip_on_cran()
  skip_if_not_installed("sandwich")
  skip_if_not_installed("marginaleffects")
  fit <- lm(mpg ~ wt * hp, d)
  V <- sandwich::vcovHC(fit, type = "HC3")
  root <- apa7:::johnson_neyman(fit, "wt", "hp", vcov = V)$boundaries
  own <- apa7:::johnson_neyman(fit, "wt", "hp")$boundaries
  expect_gt(abs(root - own), 1)
  # At the boundary, |t| is the critical value
  a <- c(0, 1, 0, root)
  expect_equal(abs(sum(a * coef(fit))) / sqrt(drop(t(a) %*% V %*% a)), qt(.975, 28))
  text <- sprintf("from 52 to %.2f", root)
  expect_match(apa_note(apa_slopes(fit, trend = wt, by = hp, vcov = "HC3")), text, fixed = TRUE)
  expect_match(apa_note(apa_slopes(fit, trend = wt, by = hp, vcov = V)), text, fixed = TRUE)
  output <- modelbased::estimate_slopes(fit, trend = "wt", by = "hp", vcov = "HC3")
  expect_match(apa_note(apa_slopes(output)), text, fixed = TRUE)
  # The matrix behind the output is not known, so there are no intervals
  output <- modelbased::estimate_slopes(fit, trend = "wt", by = "hp", vcov = V)
  expect_no_match(apa_note(apa_slopes(output)), "Neyman")
  expect_error(apa_slopes(output, johnson_neyman = TRUE), "could not be computed")
  # The numbers have no spaces for alignment
  expect_no_match(apa_note(apa_slopes(fit, trend = wt, by = hp)), "[\u2007-\u200a]")
})
