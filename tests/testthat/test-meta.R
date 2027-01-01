library(apa7)
library(testthat)

skip_if_not_installed("metafor")
skip_if_not_installed("metadat")

unpad <- function(x) gsub("[\u2002-\u200a ]", "", x)

bcg <- function() {
  metafor::escalc(
    measure = "RR",
    ai = tpos, bi = tneg, ci = cpos, di = cneg,
    data = metadat::dat.bcg,
    slab = paste(author, year)
  )
}

test_that("models without moderators get a row for each study and the pooled estimate", {
  skip_on_cran()
  d <- bcg()
  fit <- metafor::rma(yi, vi, data = d)
  result <- apa_parameters(fit)
  expect_s3_class(result, "apa7_tbl")
  expect_equal(colnames(result), c("Study", "*RR*", "95% CI", "Weight (%)"))
  expect_equal(nrow(result), 14)
  expect_equal(result$Study[1], "Aronson 1948")
  expect_equal(result$Study[14], "Pooled estimate (random effects)")
  expect_equal(attr(result, "rule_above"), "Pooled estimate (random effects)")

  # Exponentiated estimates and weights
  expect_equal(unpad(result$`*RR*`[1]), sprintf("%.2f", exp(d$yi[1])))
  expect_equal(unpad(result$`*RR*`[14]), sprintf("%.2f", exp(as.vector(fit$b))))
  expect_equal(unpad(result$`Weight (%)`[1]), sprintf("%.1f", weights(fit)[1]))
  expect_equal(result$`Weight (%)`[14], "")

  note <- apa_note(result)
  expect_match(note, "Effect sizes are risk ratios, analyzed on the log scale and exponentiated for the table.", fixed = TRUE)
  expect_match(note, "The 13 studies were pooled with a random-effects model, with *&tau;*^2^ estimated by restricted maximum likelihood.", fixed = TRUE)
  expect_match(note, "Test of the pooled estimate: *z*\u00A0=\u00A0\u22123.97, *p*\u00A0<\u00A0.001; 95% PI [", fixed = TRUE)
  expect_match(note, "Heterogeneity: *Q*(12)\u00A0=\u00A0152.23, *p*\u00A0<\u00A0.001", fixed = TRUE)
  expect_match(note, "PI\u00A0=\u00A0prediction interval", fixed = TRUE)

  ft <- apa_flextable(result)
  expect_equal(ft$body$dataset[[1]], result$Study)
})

test_that("transform, weights, and studies options", {
  skip_on_cran()
  d <- bcg()
  fit <- metafor::rma(yi, vi, data = d)
  raw <- apa_parameters(fit, transform = FALSE, weights = FALSE)
  expect_equal(colnames(raw), c("Study", "ln(*RR*)", "95% CI"))
  expect_match(apa_note(raw), "Effect sizes are risk ratios on the log scale.", fixed = TRUE)
  expect_no_match(apa_note(raw), "Weights", fixed = TRUE)

  pooled <- apa_parameters(fit, studies = FALSE)
  expect_equal(colnames(pooled), c("Variable", "*RR*", "95% CI", "*z*", "*p*"))
  expect_equal(pooled$Variable, "Pooled estimate (random effects)")

  # Equal-effects models have no prediction interval or tau2
  fe <- apa_parameters(metafor::rma(yi, vi, data = d, method = "EE"))
  expect_equal(fe$Study[14], "Pooled estimate (equal effects)")
  expect_no_match(apa_note(fe), "PI", fixed = TRUE)
  expect_match(apa_note(fe), "pooled with an equal-effects model.", fixed = TRUE)

  # Knapp-Hartung adjustment gives t tests
  kh <- apa_parameters(metafor::rma(yi, vi, data = d, test = "knha", method = "DL"))
  expect_match(apa_note(kh), "Knapp\u2013Hartung adjustment", fixed = TRUE)
  expect_match(apa_note(kh), "*t*(12)\u00A0=\u00A0", fixed = TRUE)
  expect_match(apa_note(kh), "DerSimonian\u2013Laird", fixed = TRUE)

  expect_error(
    apa_parameters(metafor::rma(yi, vi, mods = ~ablat, data = d), studies = TRUE),
    "without moderators"
  )
})

test_that("correlations are converted back from Fisher's z", {
  d <- metafor::escalc(
    measure = "ZCOR", ri = ri, ni = ni,
    data = metadat::dat.molloy2014,
    slab = paste(authors, year)
  )
  fit <- metafor::rma(yi, vi, data = d)
  result <- apa_parameters(fit)
  expect_equal(colnames(result)[2], "*r*")
  expect_equal(unpad(result$`*r*`[1]), sub("^0", "", sprintf("%.2f", tanh(d$yi[1]))))
  expect_match(apa_note(result), "analyzed on the Fisher's *z* scale and converted back", fixed = TRUE)
})

test_that("meta-regressions get a coefficient table", {
  d <- bcg()
  fit <- metafor::rma(yi, vi, mods = ~ ablat + year, data = d)
  result <- apa_parameters(fit)
  expect_equal(result$Variable, c("Constant", "Ablat", "Year"))
  expect_equal(colnames(result), c("Variable", "*B*", "*SE*", "95% CI", "*RR*", "*z*", "*p*"))
  expect_equal(unpad(result$`*RR*`[2]), sprintf("%.2f", exp(coef(fit)[["ablat"]])))
  note <- apa_note(result)
  expect_match(note, "The meta-regression of 13 studies used a mixed-effects model", fixed = TRUE)
  expect_match(note, "*RR*\u00A0=\u00A0risk ratio", fixed = TRUE)
})

test_that("apa_performance gives heterogeneity statistics", {
  d <- bcg()
  fit <- metafor::rma(yi, vi, data = d)
  perf <- apa_performance(fit)
  expect_equal(colnames(perf), c("*k*", "*Q*(12)", "*p*", "*&tau;*^2^", "*I*^2^ (%)"))
  expect_equal(unpad(perf$`*Q*(12)`), sprintf("%.2f", fit$QE))
  expect_equal(unpad(perf$`*I*^2^ (%)`), sprintf("%.1f", fit$I2))
  expect_match(apa_note(perf), "*I*^2^\u00A0=\u00A0percentage of total variability due to heterogeneity", fixed = TRUE)

  all <- apa_performance(fit, metrics = "all")
  expect_true(all(c("95% CI for *&tau;*^2^", "95% CI for *I*^2^", "*H*^2^") %in% colnames(all)))

  fit2 <- metafor::rma(yi, vi, mods = ~ ablat + year, data = d)
  perf2 <- apa_performance(fit2)
  expect_equal(
    colnames(perf2),
    c("*k*", "*Q*~E~(10)", "*p*~E~", "*&tau;*^2^", "*I*^2^ (%)", "*Q*~M~(2)", "*p*~M~", "*R*^2^ (%)")
  )

  fe <- apa_performance(metafor::rma(yi, vi, data = d, method = "EE"))
  expect_equal(colnames(fe), c("*k*", "*Q*(12)", "*p*"))

  expect_error(apa_performance(fit, metrics = "zz"), "Unknown metric")
})

test_that("multilevel meta-analyses (rma.mv) get effect-size rows and variance components", {
  skip_on_cran()
  d <- metadat::dat.konstantopoulos2011
  fit <- metafor::rma.mv(
    yi, vi,
    random = ~ 1 | district / school,
    data = d,
    slab = paste0("District ", district, ", School ", school)
  )
  result <- apa_parameters(fit)
  expect_equal(nrow(result), 57)
  expect_equal(colnames(result), c("Study", "*g*", "95% CI", "Weight (%)"))
  expect_equal(result$Study[57], "Pooled estimate (random effects)")
  expect_equal(unpad(result$`*g*`[57]), sprintf("%.2f", as.vector(fit$b)))
  expect_equal(unpad(result$`Weight (%)`[5]), sprintf("%.1f", weights(fit)[5]))

  # Multilevel I2 (Cheung, 2014; formula from the metafor FAQ)
  W <- solve(fit$V)
  X <- model.matrix(fit)
  P <- W - W %*% X %*% solve(t(X) %*% W %*% X) %*% t(X) %*% W
  I2 <- 100 * sum(fit$sigma2) / (sum(fit$sigma2) + (fit$k - fit$p) / sum(diag(P)))

  note <- apa_note(result)
  expect_match(
    note,
    "The 56 effect sizes were pooled with a multilevel random-effects model with random intercepts for district (11 levels) and school in district (56 levels), with variance components estimated by restricted maximum likelihood.",
    fixed = TRUE
  )
  expect_match(note, "*&sigma;*^2^~District~\u00A0=\u00A00.07, *&sigma;*^2^~School\u00a0in\u00a0District~\u00A0=\u00A00.03", fixed = TRUE)
  expect_match(note, paste0("*I*^2^\u00A0=\u00A0", sprintf("%.1f", I2), "%"), fixed = TRUE)

  perf <- apa_performance(fit)
  expect_equal(
    colnames(perf),
    c("*k*", "*Q*(55)", "*p*", "*&sigma;*^2^~District~", "*&sigma;*^2^~School\u00a0in\u00a0District~", "*I*^2^ (%)")
  )
  expect_equal(unpad(perf$`*I*^2^ (%)`), sprintf("%.1f", I2))
  perf_note <- apa_note(perf)
  expect_match(perf_note, "*k*\u00A0=\u00A0number of effect sizes", fixed = TRUE)
  expect_match(perf_note, "multilevel *I*^2^ (Cheung, 2014)", fixed = TRUE)

  all <- apa_performance(fit, metrics = "all")
  expect_true(all(c(
    "95% CI for *&sigma;*^2^~District~",
    "*&sigma;*~School\u00a0in\u00a0District~",
    "*I*^2^~District~ (%)"
  ) %in% colnames(all)))
  ci <- confint(fit)
  expect_equal(
    unpad(all$`95% CI for *&sigma;*^2^~District~`),
    paste0("[", sprintf("%.2f", ci[[1]]$random[1, "ci.lb"]), ",", sprintf("%.2f", ci[[1]]$random[1, "ci.ub"]), "]")
  )

  # Meta-regression
  fit2 <- metafor::rma.mv(yi, vi, mods = ~ year, random = ~ 1 | district / school, data = d)
  reg <- apa_parameters(fit2)
  expect_equal(reg$Variable, c("Constant", "Year"))
  expect_match(apa_note(reg), "The meta-regression of 56 effect sizes used a multilevel mixed-effects model", fixed = TRUE)
  expect_equal(
    colnames(apa_performance(fit2)),
    c("*k*", "*Q*~E~(54)", "*p*~E~", "*&sigma;*^2^~District~", "*&sigma;*^2^~School\u00a0in\u00a0District~", "*I*^2^ (%)", "*Q*~M~(1)", "*p*~M~")
  )

  # Univariate metrics are not available for multilevel models
  expect_false("*&tau;*^2^" %in% colnames(apa_performance(fit, metrics = c("k", "tau2"))))
})

test_that("unsupported metafor models give a clear error", {
  d <- metadat::dat.konstantopoulos2011
  fit <- metafor::rma.mv(yi, vi, random = ~ factor(school) | district, data = d)
  expect_error(apa_parameters(fit), "not yet supported")
  expect_error(apa_performance(fit), "not yet supported")
})

# Comparisons of nested models ----

meta_cells <- function(x) gsub("[^0-9.<\u2212]", "", x)

test_that("comparisons of meta-analyses match metafor's likelihood ratio tests", {
  skip_on_cran()
  skip_if_not_installed("metafor")
  d <- metafor::escalc("RR", ai = tpos, bi = tneg, ci = cpos, di = cneg, data = metadat::dat.bcg)
  fit <- function(f, method) metafor::rma(yi, vi, mods = f, data = d, method = method)
  for (method in c("REML", "ML", "EE")) {
    m0 <- fit(~1, method)
    m1 <- fit(~ablat, method)
    expected <- anova(m1, m0, refit = TRUE)
    tbl <- apa_performance_comparison(m0, m1)
    expect_equal(as.numeric(meta_cells(tbl$`*&chi;*^2^`[2])), round(expected$LRT, 2), info = method)
    expect_equal(as.numeric(meta_cells(tbl$`*df*`[2])), 1, info = method)
    aic <- c(expected$fit.stats.r[["AIC"]], expected$fit.stats.f[["AIC"]])
    bic <- c(expected$fit.stats.r[["BIC"]], expected$fit.stats.f[["BIC"]])
    expect_equal(as.numeric(meta_cells(tbl$`*AIC*`)), round(aic, 2), info = method)
    expect_equal(as.numeric(meta_cells(tbl$`*BIC*`)), round(bic, 2), info = method)
    expect_equal(grepl("refit by maximum likelihood", apa_note(tbl)), method == "REML", info = method)
  }
  # An estimator without a likelihood is also refit
  expect_equal(
    apa_performance_comparison(fit(~1, "DL"), fit(~ablat, "DL"))$`*&chi;*^2^`,
    apa_performance_comparison(fit(~1, "ML"), fit(~ablat, "ML"))$`*&chi;*^2^`
  )
  # Heterogeneity is from the models as they were fit
  tbl <- apa_performance_comparison(fit(~1, "REML"), fit(~ablat, "REML"), metrics = "all")
  expect_equal(as.numeric(meta_cells(tbl$`*&tau;*^2^`)), c(.31, .08))
  expect_equal(meta_cells(tbl$`*R*^2^`)[2], ".76")
  expect_match(apa_note(tbl), "^\\*k\\*.=.13.studies\\.")
})

test_that("comparisons of multilevel meta-analyses match metafor, also in a function", {
  skip_if_not_installed("metafor")
  fits <- (function() {
    local_data <- metadat::dat.konstantopoulos2011
    list(
      metafor::rma.mv(yi, vi, random = ~ 1 | district, data = local_data),
      metafor::rma.mv(yi, vi, random = ~ 1 | district / school, data = local_data),
      metafor::rma.mv(yi, vi, mods = ~year, random = ~ 1 | district / school, data = local_data)
    )
  })()
  ml <- lapply(fits, meta_refit)
  tbl <- apa_performance_comparison(fits[2:3])
  expect_equal(as.numeric(meta_cells(tbl$`*&chi;*^2^`[2])), round(anova(ml[[3]], ml[[2]])$LRT, 2))
  expect_false(any(grepl("tau|R", colnames(tbl))))
  # The same moderators: restricted likelihoods, without refitting
  tbl <- apa_performance_comparison(fits[1:2])
  expect_equal(as.numeric(meta_cells(tbl$`*&chi;*^2^`[2])), round(anova(fits[[2]], fits[[1]])$LRT, 2))
  expect_false(grepl("refit", apa_note(tbl)))
})

test_that("meta-analyses that cannot be compared are shown without tests, with a warning", {
  skip_if_not_installed("metafor")
  d <- metafor::escalc("RR", ai = tpos, bi = tneg, ci = cpos, di = cneg, data = metadat::dat.bcg)
  m0 <- metafor::rma(yi, vi, data = d)
  m1 <- metafor::rma(yi, vi, mods = ~ablat, data = d)
  fewer <- metafor::rma(yi, vi, mods = ~ablat, data = d[-1, ])
  expect_warning(tbl <- apa_performance_comparison(m0, fewer), "same effect sizes")
  expect_false("*p*" %in% colnames(tbl))
  expect_match(apa_note(tbl), "13 studies (Model 1) and 12 studies (Model 2)", fixed = TRUE)
  scale <- metafor::rma(yi, vi, scale = ~ablat, data = d)
  expect_warning(apa_performance_comparison(m0, scale), "location-scale")
  other <- metafor::rma(yi, vi, mods = ~ year + alloc, data = d)
  expect_warning(apa_performance_comparison(m1, other), "nested")
})

test_that("lists of meta-analyses have likelihood ratio tests", {
  skip_on_cran()
  skip_if_not_installed("metafor")
  d <- metafor::escalc("RR", ai = tpos, bi = tneg, ci = cpos, di = cneg, data = metadat::dat.bcg)
  m0 <- metafor::rma(yi, vi, data = d)
  m1 <- metafor::rma(yi, vi, mods = ~ablat, data = d)
  chisq <- round(anova(m1, m0, refit = TRUE)$LRT, 2)
  with_null <- apa_parameters(list(m0, m1))
  rows <- grepl("chi", with_null$Variable)
  expect_equal(sum(rows), 1)
  expect_match(with_null$`*B*`[rows], format(chisq), fixed = TRUE)
  # The constant is on the scale of the coefficients
  expect_match(with_null$`*B*`[2], "0.71", fixed = TRUE)
  # The first model is tested against a model without moderators
  m2 <- metafor::rma(yi, vi, mods = ~ ablat + year, data = d)
  tbl <- apa_parameters(list(m1, m2))
  expect_match(tbl$`*B*`[grepl("chi", tbl$Variable)][1], format(chisq), fixed = TRUE)
})

test_that("the test of the moderators is an F test when coefficients have t tests", {
  skip_on_cran()
  skip_if_not_installed("metafor")
  skip_if_not_installed("metadat")
  d <- metafor::escalc(measure = "RR", ai = tpos, bi = tneg, ci = cpos, di = cneg, data = metadat::dat.bcg)
  fits <- list(
    metafor::rma(yi, vi, mods = ~ ablat + alloc, data = d, test = "knha"),
    metafor::rma.mv(yi, vi, mods = ~ ablat + alloc, random = ~ 1 | trial, data = d, test = "t")
  )
  for (fit in fits) {
    tbl <- apa_performance(fit)
    expect_equal(trimws(tbl[["*F*~M~(3, 9)"]]), sprintf("%.2f", fit$QM))
    expect_false(any(grepl("*Q*~M~", colnames(tbl), fixed = TRUE)))
    expect_match(gsub("\u00a0", " ", apa_note(tbl)), "*F*~M~ = omnibus test of the moderators", fixed = TRUE)
    expect_no_match(apa_note(tbl), "*Q*~M~", fixed = TRUE)
    expect_match(gsub("\u00a0", " ", apa_text(tbl)), sprintf("*F*(3, 9) = %.2f, ", fit$QM), fixed = TRUE)
  }
  z <- apa_performance(metafor::rma(yi, vi, mods = ~ ablat + alloc, data = d))
  expect_true("*Q*~M~(3)" %in% colnames(z))
})

test_that("notes of lists of meta-analyses describe every model", {
  skip_on_cran()
  skip_if_not_installed("metafor")
  d <- bcg()
  all <- metafor::rma(yi, vi, data = d)
  fewer <- metafor::rma(yi, vi, data = d[1:9, ])
  tbl <- suppressWarnings(apa_parameters(list(A = all, B = fewer)))
  note <- gsub("\u00a0", " ", apa_note(tbl))
  # Models without moderators are not meta-regressions
  expect_match(note, "The studies were pooled with a random-effects model", fixed = TRUE)
  expect_match(note, "*k* = 13 studies (A) and 9 studies (B).", fixed = TRUE)
  # The models have different studies, so there are no tests or stars
  expect_false(any(grepl("chi", tbl$Variable)))
  expect_no_match(note, "chi|\u2264")

  # Models with the same studies are described once, as before
  moderator <- metafor::rma(yi, vi, mods = ~ablat, data = d)
  note <- apa_note(apa_parameters(list(all, moderator)))
  expect_match(note, "The meta-regression of 13 studies used a mixed-effects model", fixed = TRUE)
  expect_match(note, "likelihood ratio test", fixed = TRUE)
  expect_no_match(note, "*k* =", fixed = TRUE)

  # Another model is named
  equal <- metafor::rma(yi, vi, data = d, method = "EE")
  note <- apa_note(apa_parameters(list(all, equal), performance_parameters = NULL))
  expect_match(note, "For Model 1, the 13 studies were pooled with a random-effects model", fixed = TRUE)
  expect_match(note, "For Model 2, the 13 studies were pooled with an equal-effects model", fixed = TRUE)
})

test_that("heterogeneity tests with different df share a column in lists of meta-analyses", {
  skip_on_cran()
  skip_if_not_installed("metafor")
  d <- bcg()
  all <- metafor::rma(yi, vi, data = d)
  fewer <- metafor::rma(yi, vi, data = d[1:9, ])
  tbl <- apa_performance(list(A = all, B = fewer))
  expect_equal(colnames(tbl), c("Model", "*k*", "*Q*", "*df*", "*p*", "*&tau;*^2^", "*I*^2^ (%)"))
  expect_equal(unpad(tbl$`*Q*`), sprintf("%.2f", c(all$QE, fewer$QE)))
  expect_equal(unpad(tbl$`*df*`), c("12", "8"))
  # The same df stay in the header
  other <- metafor::rma(yi, vi, data = d, method = "DL")
  tbl <- apa_performance(list(all, other))
  expect_true("*Q*(12)" %in% colnames(tbl))
  expect_match(apa_note(tbl), "For Model 2, *&tau;*^2^ was estimated by the DerSimonian", fixed = TRUE)
  # Tests of models with and without moderators, each defined in the note
  m1 <- metafor::rma(yi, vi, mods = ~ablat, data = d)
  m2 <- metafor::rma(yi, vi, mods = ~ ablat + year, data = d)
  tbl <- apa_performance(list(all, m1, m2))
  expect_equal(
    colnames(tbl),
    c(
      "Model", "*k*", "*Q*(12)", "*p*", "*Q*~E~", "*df*~E~", "*p*~E~", "*&tau;*^2^", "*I*^2^ (%)",
      "*Q*~M~", "*df*~M~", "*p*~M~", "*R*^2^ (%)"
    )
  )
  expect_match(gsub("\u00a0", " ", apa_note(tbl)), "*Q* = test of heterogeneity", fixed = TRUE)
  expect_match(gsub("\u00a0", " ", apa_note(tbl)), "*Q*~E~ = test of residual heterogeneity", fixed = TRUE)
})

test_that("a confidence level that is not the model's is an error", {
  skip_on_cran()
  d <- bcg()
  fit <- metafor::rma(yi, vi, mods = ~ablat, data = d)
  expect_error(apa_parameters(fit, ci = .90), "This model has 95% intervals")
  expect_error(apa_parameters(fit, ci = .90), "level = 90", fixed = TRUE)
  expect_error(apa_parameters(metafor::rma(yi, vi, data = d), ci = .90), "95% intervals")
  expect_equal(apa_parameters(fit, ci = .95), apa_parameters(fit))
  ninety <- metafor::rma(yi, vi, mods = ~ablat, data = d, level = 90)
  expect_true("90% CI" %in% colnames(apa_parameters(ninety, ci = .90)))
  # The default level of other tables leaves these as they were fit
  old <- apa7_defaults(ci = .90)
  withr::defer(do.call(apa7_defaults, old))
  expect_true("95% CI" %in% colnames(apa_parameters(fit)))
})
