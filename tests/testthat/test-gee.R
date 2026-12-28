skip_if_not_installed("gee")
skip_if_not_installed("geepack")

strip <- function(x) trimws(x, whitespace = "[\\h\\v]")
num <- function(x) as.numeric(sub("\u2212", "-", sub("\\^.*$", "", strip(x))))

ohio_data <- function() {
  e <- new.env()
  utils::data("ohio", package = "geepack", envir = e)
  e$ohio
}
# The QIC refits a model from its call, so the data must be an object that
# the call can find
ohio <- ohio_data()

# gee prints its initial estimates
gee_fit <- function(formula = resp ~ age + smoke, corstr = "exchangeable", ...) {
  utils::capture.output(
    fit <- suppressMessages(gee::gee(
      formula,
      id = id,
      data = ohio,
      family = binomial,
      corstr = corstr,
      silent = TRUE,
      ...
    ))
  )
  fit
}

test_that("gee tables show robust SEs, odds ratios, z tests, and alpha", {
  skip_on_cran()
  fit <- gee_fit()
  tbl <- apa_parameters(fit)
  expect_s3_class(tbl, "apa7_tbl")
  expect_equal(colnames(tbl), c("Variable", "*B*", "*SE*", "*OR*", "*z*", "*p*"))
  expect_equal(strip(tbl$Variable), c("Constant", "Age", "Smoke", "Working correlation (*&alpha;*)"))
  co <- summary(fit)$coefficients
  expect_equal(num(tbl$`*SE*`[1:3]), round(co[, "Robust S.E."], 2), ignore_attr = TRUE)
  expect_equal(num(tbl$`*z*`[1:3]), round(co[, "Robust z"], 2), ignore_attr = TRUE)
  # The correlation row has an estimate but no SE or test
  expect_equal(num(tbl$`*B*`[4]), round(fit$working.correlation[1, 2], 2))
  expect_equal(tbl$`*SE*`[4], "")
  expect_equal(tbl$`*z*`[4], "")
})

test_that("se = \"naive\" gives gee's model-based standard errors", {
  fit <- gee_fit()
  tbl <- apa_parameters(fit, se = "naive")
  co <- summary(fit)$coefficients
  expect_equal(num(tbl$`*SE*`[1:3]), round(co[, "Naive S.E."], 2), ignore_attr = TRUE)
  expect_match(apa_note(tbl), "Standard errors are model-based (naive) estimates.", fixed = TRUE)
  expect_error(apa_parameters(fit, se = "jack"))
})

test_that("the gee note names the link, correlation, SEs, and clusters", {
  skip_on_cran()
  note <- apa_note(apa_parameters(gee_fit()))
  expect_match(note, "generalized estimating equations (Liang & Zeger, 1986) with a logit link and an exchangeable working correlation, fit with the gee package (Carey, 2026).", fixed = TRUE)
  expect_match(note, "Standard errors are robust (sandwich) estimates.", fixed = TRUE)
  expect_match(note, "*N*\u00A0=\u00A02,148 observations in 537 clusters (4 per cluster).", fixed = TRUE)
  # Without the correlation row, alpha is in the note
  note <- apa_note(apa_parameters(gee_fit(), correlation_rows = FALSE))
  expect_match(note, "exchangeable working correlation (*&alpha;*\u00A0=\u00A0.35)", fixed = TRUE)
  expect_match(apa_note(apa_parameters(gee_fit(resp ~ age, corstr = "independence"))), "an independence working correlation", fixed = TRUE)
  expect_match(apa_note(apa_parameters(gee_fit(resp ~ age, corstr = "AR-M", Mv = 1))), "a first-order autoregressive (AR(1)) working correlation", fixed = TRUE)
})

test_that("gee working correlations with several parameters are shown on request", {
  skip_on_cran()
  fit <- gee_fit(resp ~ age, corstr = "unstructured")
  expect_false(any(grepl("Working correlation", apa_parameters(fit)$Variable)))
  labels <- strip(apa_parameters(fit, correlation_rows = TRUE)$Variable)
  expect_equal(sum(grepl("Working correlation", labels)), 6)
  expect_true("Working correlation (*&alpha;*~1,2~)" %in% labels)
  fit <- gee_fit(resp ~ age, corstr = "AR-M", Mv = 2)
  labels <- strip(apa_parameters(fit, correlation_rows = TRUE)$Variable)
  expect_true(all(c("Working correlation, lag 1 (*&alpha;*)", "Working correlation, lag 2 (*&alpha;*)") %in% labels))
  expect_match(apa_note(apa_parameters(fit)), "an autoregressive (AR(2)) working correlation", fixed = TRUE)
  # Independence has no correlation parameters
  fit <- gee_fit(resp ~ age, corstr = "independence")
  expect_equal(strip(apa_parameters(fit)$Variable), c("Constant", "Age"))
})

test_that("gee performance is the QIC that geepack computes", {
  fit <- gee_fit()
  tbl <- apa_performance(fit, "all")
  expect_equal(colnames(tbl), c("*QIC*", "*QIC*~u~", "*CIC*"))
  p <- apa7:::gee_gee_performance(fit)
  g <- geepack::geeglm(resp ~ age + smoke, id = id, data = ohio, family = binomial, corstr = "exchangeable")
  q <- geepack::QIC(g)
  # The two packages converge to slightly different estimates
  expect_equal(p$QIC, q[["QIC"]], tolerance = 1e-4)
  expect_equal(p$QICu, q[["QICu"]], tolerance = 1e-4)
  expect_equal(p$CIC, q[["CIC"]], tolerance = 1e-2)
})

test_that("lists of gee models get QIC and Wald tests, not likelihood ratio tests", {
  skip_on_cran()
  f1 <- gee_fit(resp ~ age)
  f2 <- gee_fit()
  tbl <- apa_parameters(list(f1, f2))
  labels <- strip(tbl$Variable)
  expect_equal(sum(labels == "*QIC*"), 2)
  expect_equal(sum(labels == "*&chi;*^2^(1)"), 2)
  expect_false(any(grepl("AIC|R\\*\\^2", labels)))
  values <- num(tbl$`*B*`[labels == "*&chi;*^2^(1)"])
  v <- f2$robust.variance
  expect_equal(values[2], round(coef(f2)[["smoke"]]^2 / v["smoke", "smoke"], 2))
  v <- f1$robust.variance
  expect_equal(values[1], round(coef(f1)[["age"]]^2 / v["age", "age"], 2))
  expect_match(apa_note(tbl), "*&chi;*^2^\u00A0=\u00A0Wald test of the change in fit from the previous model", fixed = TRUE)
  expect_false(apa7:::has_fixed_dispersion(f1))
  # Naive standard errors in the tests too
  tbl <- apa_parameters(list(f1, f2), se = "naive")
  values <- num(tbl$`*B*`[strip(tbl$Variable) == "*&chi;*^2^(1)"])
  v <- f2$naive.variance
  expect_equal(values[2], round(coef(f2)[["smoke"]]^2 / v["smoke", "smoke"], 2))
})

test_that("gee models are compared by QIC and Wald tests", {
  f1 <- gee_fit(resp ~ age)
  f2 <- gee_fit()
  tbl <- apa_performance_comparison(f1, f2)
  expect_equal(colnames(tbl), c("Model", "*QIC*", "*&chi;*^2^", "*df*", "*p*"))
  v <- f2$robust.variance
  expect_equal(num(tbl$`*&chi;*^2^`[2]), round(coef(f2)[["smoke"]]^2 / v["smoke", "smoke"], 2))
})

test_that("ci sets the level of gee confidence intervals", {
  fit <- gee_fit()
  tbl <- apa_parameters(fit, predictor_parameters = c("Parameter", "Coefficient", "CI"), exponentiate = FALSE, ci = .90)
  ci_col <- grep("CI", colnames(tbl), value = TRUE)
  expect_match(ci_col, "90%")
  co <- summary(fit)$coefficients
  low <- co[2, "Estimate"] - stats::qnorm(.95) * co[2, "Robust S.E."]
  expect_match(strip(tbl[[ci_col]][2]), sprintf("%.2f", abs(low)), fixed = TRUE)
})

test_that("gee models no longer get the glm table", {
  fit <- gee_fit()
  expect_no_warning(apa_parameters(fit))
  expect_equal(apa7:::list_row_defaults(list(fit, fit))$test, "gee")
})
