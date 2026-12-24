skip_if_not_installed("rms")

d_rms <- mtcars
d_rms$cyl <- factor(d_rms$cyl)
d_rms$gear_o <- ordered(d_rms$gear)

# Linear models (ols) ----

test_that("ols models get the table of the same lm model, with rms in the note", {
  skip_on_cran()
  fit <- rms::ols(mpg ~ wt + cyl, data = d_rms)
  tbl <- apa_parameters(fit)
  expect_equal(tbl, apa_parameters(lm(mpg ~ wt + cyl, data = d_rms)), ignore_attr = TRUE)
  expect_equal(tbl$Variable, c("Constant", "Wt", "Cyl\u20136", "Cyl\u20138"))
  expect_equal(tbl$`&beta;`[1], "")
  note <- apa_note(tbl)
  expect_match(note, "The model was fit with the rms package (Harrell, 2026). *N*\u00A0=\u00A032.", fixed = TRUE)
  expect_no_match(note, "thresholds", fixed = TRUE)
  expect_equal(apa_performance(fit), apa_performance(lm(mpg ~ wt + cyl, data = d_rms)), ignore_attr = TRUE)
  expect_no_warning(apa_parameters(fit))
})

test_that("rms refits keep the weights and subset, with data made inside a function", {
  make_fit <- function() {
    local_data <- d_rms
    rms::ols(mpg ~ wt, data = local_data, weights = qsec, subset = cyl != "4")
  }
  expected <- lm(mpg ~ wt, data = d_rms, weights = qsec, subset = cyl != "4")
  expect_equal(apa_parameters(make_fit()), apa_parameters(expected), ignore_attr = TRUE)
})

test_that("lists of ols models are compared like lm models", {
  skip_on_cran()
  f1 <- rms::ols(mpg ~ wt, data = d_rms)
  f2 <- rms::ols(mpg ~ wt + cyl, data = d_rms)
  l1 <- lm(mpg ~ wt, data = d_rms)
  l2 <- lm(mpg ~ wt + cyl, data = d_rms)
  tbl <- apa_parameters(list(f1, f2))
  expect_equal(tbl, apa_parameters(list(l1, l2)), ignore_attr = TRUE)
  expect_match(apa_note(tbl), "The models were fit with the rms package", fixed = TRUE)
  expect_equal(
    apa_performance_comparison(f1, f2),
    apa_performance_comparison(l1, l2),
    ignore_attr = TRUE
  )
})

# Logistic models (lrm) ----

test_that("binary lrm models get the table of the same binomial glm", {
  fit <- rms::lrm(am ~ wt + hp, data = d_rms)
  tbl <- apa_parameters(fit)
  expect_equal(tbl, apa_parameters(glm(am ~ wt + hp, family = binomial, data = d_rms)), ignore_attr = TRUE)
  expect_true("*OR*" %in% colnames(tbl))
  expect_equal(trimws(tbl$`*B*`[2]), sub("-", "\u2212", sprintf("%.2f", stats::coef(fit)[["wt"]])))
})

test_that("ordinal lrm models get clm tables, with thresholds of the opposite sign", {
  fit <- rms::lrm(gear_o ~ wt + hp, data = d_rms)
  tbl <- apa_parameters(fit)
  expect_equal(tbl, apa_parameters(ordinal::clm(gear_o ~ wt + hp, data = d_rms)), ignore_attr = TRUE)
  expect_equal(tbl$Variable, c("Wt", "Hp", "3 | 4", "4 | 5"))
  expect_equal(trimws(tbl$`*B*`[3]), sub("-", "\u2212", sprintf("%.2f", -stats::coef(fit)[["y>=4"]])))
  note <- apa_note(tbl)
  expect_match(note, "The thresholds are the negatives of the intercepts that rms reports", fixed = TRUE)
  expect_match(note, "*OR*\u00A0=\u00A0cumulative odds ratio", fixed = TRUE)
  expect_equal(colnames(apa_performance(fit)), c("*R*^2^~Nagelkerke~", "*AIC*"))
})

# Ordinal models (orm) ----

test_that("orm families get the matching clm links", {
  fit <- rms::orm(gear_o ~ wt + hp, data = d_rms, family = "probit")
  expect_equal(
    apa_parameters(fit),
    apa_parameters(ordinal::clm(gear_o ~ wt + hp, data = d_rms, link = "probit")),
    ignore_attr = TRUE
  )
  # rms models P(Y >= y), so its log-log family is clm's complementary log-log
  fit <- rms::orm(gear_o ~ wt + hp, data = d_rms, family = "loglog")
  refit <- rms_refit(fit)
  expect_equal(refit$link, "cloglog")
  expect_equal(unname(stats::coef(refit)[c("wt", "hp")]), unname(stats::coef(fit)[c("wt", "hp")]), tolerance = 1e-4)
  expect_match(apa_note(apa_parameters(fit)), "The log-log family of rms", fixed = TRUE)
  expect_equal(rms_refit(rms::orm(gear_o ~ wt + hp, data = d_rms, family = "cloglog"))$link, "loglog")
})

test_that("orm models of numeric outcomes are refit with the outcome as ordered", {
  fit <- rms::orm(gear ~ wt + hp, data = d_rms)
  tbl <- apa_parameters(fit)
  expect_equal(tbl$Variable, c("Wt", "Hp", "3 | 4", "4 | 5"))
  expect_equal(tbl$`*B*`[1:2], apa_parameters(rms::orm(gear_o ~ wt + hp, data = d_rms))$`*B*`[1:2])
})

# Models that are not supported ----

test_that("penalized models and rms terms give errors", {
  expect_error(apa_parameters(rms::lrm(am ~ wt + hp, data = d_rms, penalty = 1)), "Penalized")
  expect_error(
    apa_parameters(rms::lrm(am ~ rms::rcs(hp, 3) + wt, data = d_rms)),
    "terms that rms builds itself"
  )
  expect_error(apa_performance(rms::lrm(am ~ rms::rcs(hp, 3) + wt, data = d_rms)), "rcspline")
})

test_that("models whose data are gone give a clear error", {
  make_fit <- function() {
    gone <- d_rms
    fit <- rms::ols(mpg ~ wt, data = gone)
    rm(gone)
    fit
  }
  expect_error(apa_parameters(make_fit()), "could not be refit")
})

test_that("comparisons of rms models have the fit statistics of their refits", {
  skip_on_cran()
  metrics <- c("R2", "deltaR2", "AIC", "BIC", "Chi2", "df", "p")
  orms <- apa_performance_comparison(
    rms::orm(gear_o ~ wt, data = d_rms), rms::orm(gear_o ~ wt + hp, data = d_rms),
    metrics = metrics
  )
  clms <- apa_performance_comparison(
    ordinal::clm(gear_o ~ wt, data = d_rms), ordinal::clm(gear_o ~ wt + hp, data = d_rms),
    metrics = metrics
  )
  expect_equal(orms, clms, ignore_attr = TRUE)
  # rms's own R2 is not Tjur's
  lrms <- apa_performance_comparison(
    list(rms::lrm(am ~ wt, data = d_rms), rms::lrm(am ~ wt + hp, data = d_rms)),
    metrics = metrics
  )
  glms <- apa_performance_comparison(
    glm(am ~ wt, family = binomial, data = d_rms), glm(am ~ wt + hp, family = binomial, data = d_rms),
    metrics = metrics
  )
  expect_equal(lrms, glms, ignore_attr = TRUE)
  expect_identical(apa_text(orms, "Model 2"), apa_text(clms, "Model 2"))
})

test_that("covariance matrices of rms models have the names and signs of the refit", {
  skip_on_cran()
  d <- transform(mtcars, cyl = factor(cyl), gear = factor(gear, ordered = TRUE))
  shown <- \(tbl) as.numeric(trimws(gsub("[\u2007\u00a0]", " ", tbl[["*SE*"]])))
  fit <- rms::ols(mpg ~ cyl * hp + wt, data = d, x = TRUE, y = TRUE)
  robust <- vcov(rms::robcov(fit))
  expect_equal(shown(apa_parameters(fit, vcov = robust)), unname(round(sqrt(diag(robust)), 2)))

  ordinal <- rms::orm(gear ~ hp, data = d, x = TRUE, y = TRUE)
  every <- as.matrix(vcov(ordinal, intercepts = "all")) * 4
  # (Slopes come before thresholds in the table)
  expect_equal(shown(apa_parameters(ordinal, vcov = every)), unname(round(sqrt(diag(every)), 2))[c(3, 1, 2)])
  converted <- rms_refit_vcov(ordinal, rms_refit(ordinal), every)
  expect_equal(converted[1, 3], -every[1, 3])
  expect_equal(converted[1, 2], every[1, 2])
  expect_error(apa_parameters(ordinal, vcov = every[-1, -1]), "does not match the coefficients")
})
