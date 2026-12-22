# Causal mediation analysis (mediation::mediate) ----

skip_if_not_installed("mediation")

med_fits <- function(boot = FALSE, outcome = c("linear", "logistic")) {
  outcome <- match.arg(outcome)
  env <- new.env()
  utils::data("jobs", package = "mediation", envir = env)
  jobs <- env$jobs
  fit_m <- lm(job_seek ~ treat + econ_hard + sex + age, data = jobs)
  fit_y <- if (outcome == "linear") {
    lm(depress2 ~ treat + job_seek + econ_hard + sex + age, data = jobs)
  } else {
    glm(work1 ~ treat + job_seek + econ_hard, data = jobs, family = binomial)
  }
  set.seed(1)
  suppressMessages(mediation::mediate(
    fit_m, fit_y,
    treat = "treat", mediator = "job_seek",
    sims = 50, boot = boot
  ))
}

test_that("mediation tables show the indirect, direct, and total effects with their intervals", {
  med <- med_fits()
  tbl <- apa_parameters(med)
  expect_equal(colnames(tbl), c("Variable", "Effect", "95% CI", "*p*"))
  expect_equal(tbl$Variable, c("Indirect effect", "Direct effect", "Total effect", "Proportion mediated"))
  strip <- function(x) as.numeric(gsub("[^0-9.-]", "", sub("−", "-", x)))
  expect_equal(strip(tbl$Effect[1]), round(med$d0, 2))
  expect_equal(strip(tbl$Effect[3]), round(med$tau.coef, 2))
})

test_that("the note names the variables, the contrast, the intervals, and N", {
  med <- med_fits()
  note <- gsub("[\\h]", " ", apa_note(apa_parameters(
    med,
    labels = c(treat = "Intervention", job_seek = "Job-search self-efficacy", depress2 = "Depression")
  )), perl = TRUE)
  expect_match(
    note,
    "of the effect of Intervention on Depression through Job-search self-efficacy, comparing Intervention = 1 with 0.",
    fixed = TRUE
  )
  expect_match(note, "(Imai et al., 2010; Tingley et al., 2014)", fixed = TRUE)
  expect_match(note, "quasi-Bayesian intervals (50 simulations)", fixed = TRUE)
  expect_match(note, "average causal mediation effect (ACME)", fixed = TRUE)
  expect_match(note, "*N* = 899.", fixed = TRUE)
})

test_that("effects that differ by condition are averaged, or shown for each condition", {
  skip_on_cran()
  med <- med_fits(boot = TRUE, outcome = "logistic")
  tbl <- apa_parameters(med)
  expect_equal(tbl$Variable[1:2], c("Indirect effect", "Direct effect"))
  note <- apa_note(tbl)
  expect_match(note, "averaged over them", fixed = TRUE)
  expect_match(note, "percentile bootstrap intervals (50 resamples)", fixed = TRUE)
  separate <- apa_parameters(med, conditions = "separate")
  expect_equal(nrow(separate), 7)
  expect_true("Indirect effect (treatment)" %in% separate$Variable)
  expect_error(apa_parameters(med, conditions = "both"), "conditions")
})

# Sensitivity analysis (mediation::medsens) ----

test_that("sensitivity tables give the values at which each effect would be 0", {
  skip_on_cran()
  med <- med_fits()
  set.seed(1)
  sens <- mediation::medsens(med, rho.by = 0.1, effect.type = "both", sims = 50)
  tbl <- apa_parameters(sens)
  expect_equal(
    colnames(tbl),
    c("Effect", "*&rho;*", "Residual *R*^2^ product", "Total *R*^2^ product")
  )
  expect_equal(tbl$Effect, c("Indirect effect (ACME)", "Direct effect (ADE)"))
  num <- function(x) as.numeric(sub("−", "-", gsub("[\\h\\v]", "", x, perl = TRUE)))
  expect_equal(num(tbl[["*&rho;*"]]), c(sens$err.cr.d, sens$err.cr.z))
  expect_equal(num(tbl[["Residual *R*^2^ product"]]), round(c(sens$R2star.d.thresh, sens$R2star.z.thresh), 2))
  # Bounded values have no leading zero (FMT-3)
  expect_false(any(grepl("0.", tbl[["Total *R*^2^ product"]], fixed = TRUE)))
  note <- apa_note(tbl)
  expect_match(note, "(Imai et al., 2010)", fixed = TRUE)
  expect_match(note, "in steps of .1.", fixed = TRUE)
})

test_that("sensitivity tables of one effect have one row, and missing values are explained", {
  skip_on_cran()
  med <- med_fits()
  set.seed(1)
  sens <- mediation::medsens(med, rho.by = 0.1, effect.type = "indirect", sims = 50)
  tbl <- apa_parameters(sens)
  expect_equal(tbl$Effect, "Indirect effect (ACME)")
  # An effect that never reaches 0 on the grid gets an empty cell and a note
  sens$err.cr.d <- numeric(0)
  sens$R2star.d.thresh <- numeric(0)
  sens$R2tilde.d.thresh <- numeric(0)
  empty <- apa_parameters(sens)
  expect_equal(trimws(empty[["*&rho;*"]]), "")
  expect_match(apa_note(empty), "does not reach 0 anywhere on the grid", fixed = TRUE)
})

test_that("sensitivity tables take their headers and definitions from column formats", {
  skip_on_cran()
  med <- med_fits()
  set.seed(1)
  sens <- suppressMessages(mediation::medsens(med, rho.by = 0.1, sims = 20))
  cf <- column_formats()
  cf$rho_sensitivity@header <- "*r*~res~"
  cf$rho_sensitivity@abbreviation <- c("*r*~res~" = "residual correlation")
  tbl <- apa_parameters(sens, column_formats = cf)
  expect_true("*r*~res~" %in% colnames(tbl))
  expect_match(gsub("\\h", " ", apa_note(tbl), perl = TRUE), "*r*~res~ = residual correlation", fixed = TRUE)
})

test_that("the note names bias-corrected and accelerated bootstrap intervals", {
  skip_on_cran()
  med <- med_fits(boot = TRUE)
  med$boot.ci.type <- "bca"
  expect_match(
    apa_note(apa_parameters(med)),
    "bias-corrected and accelerated bootstrap intervals (50 resamples)",
    fixed = TRUE
  )
})

test_that("the note gives the covariate values of moderated mediation", {
  skip_if_not_installed("mediation")
  d <- transform(mtcars, vs = factor(vs, labels = c("V", "straight")))
  m <- lm(wt ~ am * hp + vs, data = d)
  y <- lm(mpg ~ am * hp + wt + vs, data = d)
  set.seed(1)
  fit <- mediation::mediate(m, y, treat = "am", mediator = "wt", sims = 20, covariates = list(hp = 120, vs = "straight"))
  expect_match(gsub("\u00A0", " ", apa_note(apa_parameters(fit))), "Effects are for cases with Hp = 120 and Vs = straight.", fixed = TRUE)
})
