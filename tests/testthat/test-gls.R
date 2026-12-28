# Generalized least squares (nlme::gls) ----

skip_if_not_installed("nlme")

gls_fit <- function(...) {
  nlme::gls(
    distance ~ age * Sex,
    data = nlme::Orthodont,
    correlation = nlme::corCompSymm(form = ~ 1 | Subject),
    weights = nlme::varIdent(form = ~ 1 | Sex),
    ...
  )
}

strip <- function(x) gsub("^[\\h\\v]+|[\\h\\v]+$", "", x, perl = TRUE)

test_that("gls tables have t tests with nlme's df and residual-structure rows, as lme tables do", {
  fit <- gls_fit()
  tbl <- apa_parameters(fit)
  expect_equal(colnames(tbl), c("Variable", "*B*", "*SE*", "*t*(104)", "*p*"))
  expect_equal(
    strip(tbl$Variable),
    c(
      "Fixed effects", "Constant", "Age", "Sex–Female", "Age × Sex–Female",
      "Residual structure", "Residual *SD*", "Residual correlation (*ρ*)",
      "Residual *SD* ratio: Female"
    )
  )
  num <- function(x) as.numeric(sub("−", "-", gsub("[\\h\\v]", "", x, perl = TRUE)))
  expect_equal(num(tbl[["*B*"]][2:5]), round(unname(stats::coef(fit)), 2))
  expect_equal(num(tbl[["*B*"]][7]), round(stats::sigma(fit), 2))
  rho <- unname(stats::coef(fit$modelStruct$corStruct, unconstrained = FALSE))
  expect_equal(strip(tbl[["*B*"]][8]), sub("^0", "", sprintf("%.2f", rho)))
  expect_equal(strip(tbl[["*B*"]][9]), "0.58")
})

test_that("the note describes the estimation, correlations, variances, and groups", {
  fit <- gls_fit()
  note <- gsub("[\\h]", " ", apa_note(apa_parameters(fit, labels = c(Subject = "Child"))), perl = TRUE)
  expect_match(note, "^Estimates are from generalized least squares, fit by restricted maximum likelihood \\(REML\\)")
  expect_match(note, "Residuals within Child have a compound-symmetric correlation structure.", fixed = TRUE)
  expect_match(note, "Each level of Sex has its own residual *SD*.", fixed = TRUE)
  expect_match(note, "*N* = 108 observations (Child: 27 clusters).", fixed = TRUE)

  ar1 <- nlme::gls(
    distance ~ age,
    data = nlme::Orthodont,
    correlation = nlme::corAR1(form = ~ 1 | Subject),
    weights = nlme::varPower(form = ~ age),
    method = "ML"
  )
  ar1_tbl <- apa_parameters(ar1)
  expect_true("Residual autocorrelation (*φ*)" %in% strip(ar1_tbl$Variable))
  ar1_note <- gsub("[\\h]", " ", apa_note(ar1_tbl), perl = TRUE)
  expect_match(ar1_note, "maximum likelihood (ML)", fixed = TRUE)
  expect_match(ar1_note, "first-order autoregressive (AR(1)) correlation structure", fixed = TRUE)
  expect_match(ar1_note, "proportional to a power (*δ*) of Age", fixed = TRUE)
})

test_that("lists and comparisons of gls models use likelihood ratio tests of ML refits", {
  skip_on_cran()
  f0 <- nlme::gls(distance ~ age, data = nlme::Orthodont, correlation = nlme::corCompSymm(form = ~ 1 | Subject))
  f1 <- stats::update(f0, . ~ . + Sex)
  ml <- stats::anova(stats::update(f0, method = "ML"), stats::update(f1, method = "ML"))
  expected <- sprintf("%.2f", ml$L.Ratio[2])

  tbl <- apa_parameters(list(f0, f1))
  test_rows <- grep("chi", tbl$Variable, fixed = TRUE)
  expect_length(test_rows, 2)
  expect_match(tbl[[3]][test_rows[2]], expected, fixed = TRUE)
  # Each model shows its own residual correlation
  expect_length(grep("Residual correlation", tbl$Variable, fixed = TRUE), 2)
  note <- apa_note(tbl)
  expect_match(note, "Likelihood ratio tests and information criteria are from the models refit by maximum likelihood.", fixed = TRUE)
  # The structures are described once
  expect_equal(lengths(regmatches(note, gregexpr("compound-symmetric", note, fixed = TRUE))), 1)

  comparison <- apa_performance_comparison(f0, f1)
  expect_true(all(c("*AIC*", "*BIC*", "*&chi;*^2^") %in% colnames(comparison)))
  expect_match(comparison[["*&chi;*^2^"]][2], expected, fixed = TRUE)
})

test_that("apa_performance() gives AIC, BIC, and the residual SD of gls models", {
  tbl <- apa_performance(gls_fit())
  expect_equal(colnames(tbl)[1:2], c("*AIC*", "*BIC*"))
  expect_equal(ncol(tbl), 3)
})

test_that("lists of gls models are compared by AIC in the columns layout", {
  m1 <- nlme::gls(follicles ~ 1, nlme::Ovary)
  m2 <- nlme::gls(follicles ~ sin(2 * pi * Time), nlme::Ovary)
  tbl <- apa_parameters(list(m1, m2), performance_layout = "columns")
  expect_true("*AIC*" %in% colnames(tbl))
  expect_false(any(grepl("R\\*\\^2", colnames(tbl))))
})

# Models whose data are not in the workspace ----

# (`data` is also the name of a function, which nlme would find instead)
fit_elsewhere <- function(data) {
  list(
    nlme::gls(distance ~ age, data),
    nlme::gls(distance ~ age * Sex, data)
  )
}

# The data are gone when the function ends
fit_and_forget <- function(data) {
  jaws <- data
  fits <- list(
    nlme::gls(distance ~ age, jaws),
    nlme::gls(distance ~ age * Sex, jaws)
  )
  rm(jaws)
  fits
}

test_that("gls models fit in a function have the usual tables", {
  skip_on_cran()
  jaws <- as.data.frame(nlme::Orthodont)
  usual <- list(
    nlme::gls(distance ~ age, jaws),
    nlme::gls(distance ~ age * Sex, jaws)
  )
  fits <- fit_elsewhere(jaws)
  expect_no_warning(tbl <- apa_parameters(fits))
  expect_equal(as.data.frame(tbl), as.data.frame(apa_parameters(usual)))
  expect_equal(
    as.data.frame(apa_performance_comparison(fits[[1]], fits[[2]])),
    as.data.frame(apa_performance_comparison(usual[[1]], usual[[2]]))
  )
  # The test against a model with only a constant needs the data, too
  expect_no_warning(fit_statistics <- apa_performance(fits[[2]]))
  expect_equal(fit_statistics, apa_performance(usual[[2]]))
})

test_that("gls models whose data are gone have a table, and a clear message about tests", {
  skip_on_cran()
  jaws <- as.data.frame(nlme::Orthodont)
  fits <- fit_and_forget(jaws)
  usual <- nlme::gls(distance ~ age * Sex, jaws)
  # The levels of factors are named with the contrasts that the model keeps
  rm(jaws)
  tbl <- apa_parameters(fits[[2]])
  jaws <- as.data.frame(nlme::Orthodont)
  expect_equal(as.data.frame(tbl), as.data.frame(apa_parameters(usual)))
  rm(jaws)
  expect_error(apa_performance_comparison(fits), "data of the model (`jaws`) could not be found", fixed = TRUE)
  expect_warning(apa_performance(fits[[2]]), "data of the model (`jaws`)", fixed = TRUE)
})

test_that("the data of refits have the subset and missing values of the model", {
  jaws <- as.data.frame(nlme::Orthodont)
  jaws$distance[3] <- NA
  fit_subset <- function(some_data) {
    nlme::gls(distance ~ age, some_data, subset = age > 8, na.action = stats::na.omit)
  }
  fit <- fit_subset(jaws)
  expect_equal(nrow(nlme_data(fit)), stats::nobs(fit))
})
