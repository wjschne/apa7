library(apa7)
library(testthat)

skip_if_not_installed("modelbased")
skip_if_not_installed("marginaleffects")

test_that("Johnson-Neyman boundaries are where the slope's t equals its critical value", {
  fit <- lm(mpg ~ wt * hp, data = mtcars)
  jn <- apa7:::johnson_neyman(fit, "wt", "hp")
  expect_length(jn$boundaries, 1)
  b <- coef(fit)
  V <- vcov(fit)
  m <- jn$boundaries
  slope <- b[["wt"]] + b[["wt:hp"]] * m
  se <- sqrt(V["wt", "wt"] + 2 * m * V["wt", "wt:hp"] + m^2 * V["wt:hp", "wt:hp"])
  expect_equal(abs(slope / se), qt(0.975, df.residual(fit)))
  expect_equal(jn$segments$significant, c(TRUE, FALSE))
  expect_equal(jn$range, range(mtcars$hp))

  # The modelbased grid puts the boundary between two of its values
  grid <- as.data.frame(suppressMessages(summary(
    modelbased::estimate_slopes(fit, trend = "wt", by = "hp", length = 200)
  )))
  expect_gt(m, grid$End[1])
  expect_lt(m, grid$Start[2])
})

test_that("apa_slopes() notes give the Johnson-Neyman intervals", {
  skip_on_cran()
  fit <- lm(mpg ~ wt * hp, data = mtcars)
  note <- apa_note(apa_slopes(fit, trend = wt, by = hp))
  boundary <- sprintf("%.2f", apa7:::johnson_neyman(fit, "wt", "hp")$boundaries)
  expect_match(
    note,
    paste0(
      "Johnson\u2013Neyman intervals (Johnson & Neyman, 1936): the slope of Wt is significant (*p*\u00A0\u2264\u00A0.05) when Hp is from 52 to ",
      boundary, " (observed range: 52 to 335)."
    ),
    fixed = TRUE
  )
  expect_match(
    apa_note(apa_slopes(fit, trend = wt, by = hp), citations = "keys"),
    "Johnson\u2013Neyman intervals [@johnsonTestsCertainLinear1936]",
    fixed = TRUE
  )
  expect_no_match(apa_note(apa_slopes(fit, trend = wt, by = hp, johnson_neyman = FALSE)), "Neyman", fixed = TRUE)

  # Significant everywhere, or nowhere, in the observed range
  everywhere <- apa7:::johnson_neyman_sentence(list(
    segments = tibble::tibble(from = 1, to = 5, significant = TRUE, direction = "negative"),
    range = c(1, 5), alpha = 0.05, trend = "X", moderator = "M"
  ))
  expect_match(everywhere, "is significant (*p* \u2264 .05) across the observed range of M (1 to 5)", fixed = TRUE)
  nowhere <- apa7:::johnson_neyman_sentence(list(
    segments = tibble::tibble(from = 1, to = 5, significant = FALSE, direction = "negative"),
    range = c(1, 5), alpha = 0.05, trend = "X", moderator = "M"
  ))
  expect_match(nowhere, "is not significant (*p* \u2264 .05) anywhere in the observed range of M", fixed = TRUE)
})

test_that("Johnson-Neyman intervals are skipped or refused when they do not apply", {
  skip_on_cran()
  binary <- lm(mpg ~ wt * am, data = mtcars)
  expect_no_match(apa_note(apa_slopes(binary, trend = wt, by = am)), "Neyman", fixed = TRUE)
  expect_error(apa_slopes(binary, trend = wt, by = am, johnson_neyman = TRUE), "continuous moderator")

  three_way <- lm(mpg ~ wt * hp * am, data = mtcars)
  expect_error(apa_slopes(three_way, trend = wt, by = hp, johnson_neyman = TRUE), "depend only on")

  # Ordinal models have several thresholds, not one linear predictor
  set.seed(3)
  d_ord <- data.frame(x = rnorm(300), m = runif(300, 0, 10))
  latent <- d_ord$x * d_ord$m / 5 + rnorm(300)
  d_ord$y <- cut(latent, stats::quantile(latent, 0:3 / 3), include.lowest = TRUE)
  ordinal_fit <- MASS::polr(y ~ x * m, data = d_ord, Hess = TRUE)
  expect_null(apa7:::johnson_neyman(ordinal_fit, "x", "m"))
  expect_error(apa7:::johnson_neyman(ordinal_fit, "x", "m", required = TRUE), "one linear predictor")

  fit <- lm(mpg ~ wt * hp, data = mtcars)
  expect_error(apa_slopes(fit, trend = wt, johnson_neyman = TRUE), "one numeric moderator")
  expect_error(apa_slopes(fit, trend = wt, by = hp, johnson_neyman = "yes"), "johnson_neyman")
})

test_that("Johnson-Neyman regions of link-function models are on the link scale", {
  skip_on_cran()
  set.seed(2)
  d <- data.frame(x = rnorm(400), m = runif(400, 0, 10))
  d$y <- rbinom(400, 1, stats::plogis(-0.5 + 0.1 * d$x + 0.15 * d$x * d$m))
  fit <- glm(y ~ x * m, data = d, family = binomial)
  jn <- apa7:::johnson_neyman(fit, "x", "m")
  # The boundaries solve (b1 + b3 m)^2 = z^2 Var(b1 + b3 m) on the logit scale
  b <- stats::coef(fit)
  V <- stats::vcov(fit)
  z <- stats::qnorm(.975)
  qa <- b[["x:m"]]^2 - z^2 * V["x:m", "x:m"]
  qb <- 2 * (b[["x"]] * b[["x:m"]] - z^2 * V["x", "x:m"])
  qc <- b[["x"]]^2 - z^2 * V["x", "x"]
  expect_equal(jn$roots, sort((-qb + c(-1, 1) * sqrt(qb^2 - 4 * qa * qc)) / (2 * qa)))
  expect_equal(jn$df, Inf)
  expect_equal(jn$link, "logit")
  skip_if_not_installed("modelbased")
  note <- apa_note(apa_slopes(fit, trend = x, by = m))
  expect_match(note, "the slope of X (on the logit scale) is significant", fixed = TRUE)

  # Poisson models: the log scale; GLMs with an estimated dispersion: t
  d$count <- stats::rpois(400, exp(0.2 + 0.05 * d$x + 0.04 * d$x * d$m))
  poisson_fit <- glm(count ~ x * m, data = d, family = poisson)
  expect_match(apa_note(apa_slopes(poisson_fit, trend = x, by = m)), "(on the log scale)", fixed = TRUE)
  gamma_fit <- glm(count + 1 ~ x * m, data = d, family = Gamma(link = "log"))
  expect_equal(apa7:::johnson_neyman(gamma_fit, "x", "m")$df, stats::df.residual(gamma_fit))

  # Linear models do not mention a scale
  linear_note <- apa_note(apa_slopes(lm(mpg ~ wt * hp, data = mtcars), trend = wt, by = hp))
  expect_no_match(linear_note, "scale)", fixed = TRUE)
})
