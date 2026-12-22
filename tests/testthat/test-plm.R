skip_if_not_installed("plm")

strip <- function(x) trimws(x, whitespace = "[\\h\\v]")
num <- function(x) as.numeric(sub("\u2212", "-", sub("\\^.*$", "", strip(x))))

grunfeld <- function() {
  e <- new.env()
  utils::data("Grunfeld", package = "plm", envir = e)
  e$Grunfeld
}
Grunfeld <- grunfeld()

panel_fit <- function(formula = inv ~ value + capital, data = Grunfeld, ...) {
  plm::plm(formula, data = data, index = c("firm", "year"), ...)
}

lab <- c(value = "Market value", capital = "Capital stock", firm = "Firm", year = "Year")

test_that("within tables have plm's coefficients, t tests, and no constant", {
  fit <- panel_fit(model = "within")
  tbl <- apa_parameters(fit, labels = lab)
  expect_s3_class(tbl, "apa7_tbl")
  expect_equal(colnames(tbl), c("Variable", "*B*", "*SE*", "*t*(188)", "*p*"))
  expect_equal(strip(tbl$Variable), c("Market value", "Capital stock"))
  co <- summary(fit)$coefficients
  expect_equal(num(tbl$`*SE*`), round(co[, 2], 2), ignore_attr = TRUE)
  expect_equal(num(tbl$`*t*(188)`), round(co[, 3], 2), ignore_attr = TRUE)
})

test_that("random-effects tables have a constant and z tests", {
  fit <- panel_fit(model = "random")
  tbl <- apa_parameters(fit)
  expect_equal(colnames(tbl), c("Variable", "*B*", "*SE*", "*z*", "*p*"))
  expect_equal(strip(tbl$Variable)[1], "Constant")
  expect_equal(num(tbl$`*z*`), round(summary(fit)$coefficients[, 3], 2), ignore_attr = TRUE)
})

test_that("vcov gives robust standard errors in the table and the note", {
  skip_on_cran()
  fit <- panel_fit(model = "within")
  v <- plm::vcovHC(fit, type = "HC1")
  tbl <- apa_parameters(fit, vcov = "HC1", labels = lab)
  expect_equal(num(tbl$`*SE*`), round(sqrt(diag(v)), 2), ignore_attr = TRUE)
  expect_match(
    apa_note(tbl),
    "Standard errors are cluster-robust (HC1), clustered by Firm (10 clusters).",
    fixed = TRUE
  )
  # A function, its arguments, and clustering by period
  tbl <- apa_parameters(fit, vcov = plm::vcovHC, vcov_args = list(cluster = "time"), labels = lab)
  expect_match(apa_note(tbl), "cluster-robust (HC0), clustered by Year (20 clusters)", fixed = TRUE)
  # Heteroskedasticity-consistent, not clustered
  tbl <- apa_parameters(fit, vcov = "HC3", vcov_args = list(method = "white1"))
  expect_match(apa_note(tbl), "Standard errors are heteroskedasticity-consistent (HC3).", fixed = TRUE)
  expect_match(apa_note(apa_parameters(fit, vcov = "vcovSCC")), "Driscoll\u2013Kraay", fixed = TRUE)
  expect_match(apa_note(apa_parameters(fit, vcov = "vcovNW")), "Newey\u2013West", fixed = TRUE)
  expect_match(apa_note(apa_parameters(fit, vcov = "vcovBK")), "panel-corrected (Beck\u2013Katz)", fixed = TRUE)
  expect_match(apa_note(apa_parameters(fit, vcov = "vcovDC")), "double-clustered by Firm and Year", fixed = TRUE)
  expect_match(apa_note(apa_parameters(fit, vcov = v)), "user-supplied covariance matrix", fixed = TRUE)
  # plm's ordinary standard errors get no sentence
  expect_no_match(apa_note(apa_parameters(fit)), "Standard errors")
  expect_error(apa_parameters(fit, vcov = "bogus"), "must be")
})

test_that("ci sets the level of the intervals", {
  fit <- panel_fit(model = "within")
  tbl <- apa_parameters(fit, predictor_parameters = c("Parameter", "Coefficient", "CI"), ci = .90)
  ci_col <- grep("CI", colnames(tbl), value = TRUE)
  expect_match(ci_col, "90%")
  co <- summary(fit)$coefficients
  low <- co[1, 1] - stats::qt(.95, stats::df.residual(fit)) * co[1, 2]
  expect_match(strip(tbl[[ci_col]][1]), sprintf("%.2f", low), fixed = TRUE)
})

test_that("plm notes name the estimator, effects, and panel", {
  skip_on_cran()
  note <- apa_note(apa_parameters(panel_fit(model = "within"), labels = lab))
  expect_match(
    note,
    "Estimates are from a fixed-effects (within) panel regression with fixed effects for Firm (10 levels), fit with the plm package (Croissant & Millo, 2008).",
    fixed = TRUE
  )
  expect_match(note, "*N*\u00A0=\u00A0200 observations in a balanced panel (Firm: 10 levels; Year: 20 levels).", fixed = TRUE)
  note <- apa_note(apa_parameters(panel_fit(effect = "twoways"), labels = lab))
  expect_match(note, "fixed effects for Firm (10 levels) and Year (20 levels)", fixed = TRUE)
  note <- apa_note(apa_parameters(panel_fit(effect = "time"), labels = lab))
  expect_match(note, "fixed effects for Year (20 levels),", fixed = TRUE)
  note <- apa_note(apa_parameters(panel_fit(model = "random"), labels = lab))
  expect_match(note, "random effects for Firm (10 levels), estimated by the Swamy\u2013Arora method (*&theta;*\u00A0=\u00A0.86)", fixed = TRUE)
  note <- apa_note(apa_parameters(panel_fit(model = "random", random.method = "amemiya")))
  expect_match(note, "Amemiya method", fixed = TRUE)
  note <- apa_note(apa_parameters(panel_fit(model = "random", random.method = "walhus")))
  expect_match(note, "Wallace\u2013Hussain method", fixed = TRUE)
  note <- apa_note(apa_parameters(panel_fit(model = "random", random.method = "nerlove")))
  expect_match(note, "Nerlove method", fixed = TRUE)
  expect_match(apa_note(apa_parameters(panel_fit(model = "pooling"))), "a pooled ordinary least squares regression of panel data", fixed = TRUE)
  expect_match(apa_note(apa_parameters(panel_fit(model = "fd"))), "a first-difference panel regression", fixed = TRUE)
  note <- apa_note(apa_parameters(panel_fit(model = "between"), labels = lab))
  expect_match(note, "a between panel regression of the means of each level of Firm", fixed = TRUE)
  # Unbalanced panels
  note <- apa_note(apa_parameters(panel_fit(data = Grunfeld[-c(3, 50), ], model = "within")))
  expect_match(note, "198 observations in an unbalanced panel", fixed = TRUE)
})

test_that("standardized coefficients and instruments give errors", {
  fit <- panel_fit(model = "within")
  expect_error(
    apa_parameters(fit, predictor_parameters = c("Parameter", "Std_Coefficient")),
    "not available"
  )
  iv <- panel_fit(inv ~ value + capital | value + lag(capital), model = "within")
  expect_error(apa_parameters(iv), "instruments are not supported")
  expect_error(apa_performance(iv), "instruments are not supported")
})

test_that("plm performance has R2, the within R2 of within models, and sigma", {
  fit <- panel_fit(model = "within")
  tbl <- apa_performance(fit)
  expect_equal(colnames(tbl), c("*R*^2^", "*R*^2^~within~", "&sigma;~*e*~"))
  # The within R2 is plm's R2; the R2 includes the fixed effects
  expect_equal(num(tbl$`*R*^2^~within~`), round(summary(fit)$r.squared[["rsq"]], 2))
  lsdv <- lm(inv ~ value + capital + factor(firm), data = Grunfeld)
  expect_equal(num(tbl$`*R*^2^`), round(summary(lsdv)$r.squared, 2))
  expect_equal(num(tbl$`&sigma;~*e*~`), round(summary(lsdv)$sigma, 2))
  expect_equal(ncol(apa_performance(fit, metrics = "all")), 5)
  tbl <- apa_performance(panel_fit(model = "random"))
  expect_equal(colnames(tbl), c("*R*^2^", "&sigma;~*e*~"))
})

test_that("lists of plm models are tested with Wald F tests from vcov", {
  skip_on_cran()
  f1 <- panel_fit(inv ~ value, model = "within")
  f2 <- panel_fit(model = "within")
  tbl <- apa_parameters(list(f1, f2), vcov = "HC1", labels = lab)
  labels <- strip(tbl$Variable)
  expect_equal(sum(labels == "*R*^2^~within~"), 2)
  # Clustered by firm: 10 clusters minus 1
  expect_equal(sum(labels == "*F*(1, 9)"), 2)
  values <- num(tbl$`*B*`[labels == "*F*(1, 9)"])
  v2 <- plm::vcovHC(f2, type = "HC1")
  expect_equal(values[2], round(coef(f2)[["capital"]]^2 / v2["capital", "capital"], 2))
  v1 <- plm::vcovHC(f1, type = "HC1")
  expect_equal(values[1], round(coef(f1)[["value"]]^2 / v1["value", "value"], 2))
  expect_match(apa_note(tbl), "for the first model, from a model with only the fixed effects", fixed = TRUE)
  # Ordinary standard errors: the residual df
  tbl <- apa_parameters(list(f1, f2))
  expect_true("*F*(1, 188)" %in% strip(tbl$Variable))
  # Different estimators are not tested against each other
  tests <- apa7:::coef_wald_tests(list(panel_fit(inv ~ value, model = "random"), f2))
  expect_true(is.na(tests$F[2]))
})

test_that("plm models are compared by R2 and Wald F tests", {
  f1 <- panel_fit(inv ~ value, model = "within")
  f2 <- panel_fit(model = "within")
  tbl <- apa_performance_comparison(f1, f2)
  expect_equal(colnames(tbl), c("Model", "*R*^2^", "*R*^2^~within~", "&sigma;~*e*~", "*F*", "*df*", "*p*"))
  co <- summary(f2)$coefficients
  expect_equal(num(tbl$`*F*`[2]), round(co["capital", 3]^2, 2))
})
