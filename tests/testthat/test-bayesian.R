# Bayesian regression models (rstanarm and brms) ----

# Fitting takes several seconds, so the models are fit once, and not on CRAN
bayes_cache <- new.env()
stan_fit <- function(name = "linear") {
  if (is.null(bayes_cache[[name]])) {
    bayes_cache[[name]] <- suppressMessages(suppressWarnings(switch(
      name,
      linear = rstanarm::stan_glm(mpg ~ wt + hp, data = mtcars, chains = 2, iter = 1000, refresh = 0, seed = 1),
      small = rstanarm::stan_glm(mpg ~ wt, data = mtcars, chains = 2, iter = 1000, refresh = 0, seed = 1),
      logistic = rstanarm::stan_glm(am ~ wt, data = mtcars, family = stats::binomial, chains = 2, iter = 1000, refresh = 0, seed = 1)
    )))
  }
  bayes_cache[[name]]
}

test_that("Bayesian tables show posterior medians, credible intervals, and pd", {
  skip_on_cran()
  skip_if_not_installed("rstanarm")
  fit <- stan_fit()
  tbl <- apa_parameters(fit)
  expect_equal(colnames(tbl), c("Variable", "*Mdn*", "95% CrI", "*pd*"))
  expect_equal(tbl$Variable, c("Constant", "Wt", "Hp"))
  mp <- parameters::model_parameters(fit, centrality = "median", ci_method = "eti", test = "pd")
  num <- function(x) as.numeric(sub("−", "-", gsub("[\\h\\v]", "", x, perl = TRUE)))
  expect_equal(num(tbl[["*Mdn*"]]), round(mp$Median, 2))
  # pd has three decimals and no leading zero
  expect_match(tbl[["*pd*"]][3], "^[\\h\\v]*\\.\\d{3}$", perl = TRUE)
  more <- apa_parameters(
    fit,
    predictor_parameters = c("Parameter", "Median", "CI", "pd", "ROPE_Percentage", "Rhat", "ESS_tail")
  )
  expect_true(all(c("% in ROPE", "*R̂*", "*ESS*~tail~") %in% colnames(more)))
})

test_that("the Bayesian note gives the model, sampling, priors, convergence, and N", {
  skip_on_cran()
  skip_if_not_installed("rstanarm")
  fit <- stan_fit()
  note <- gsub("[\\h]", " ", apa_note(apa_parameters(fit, labels = c(wt = "Weight"))), perl = TRUE)
  expect_match(note, "posterior medians from a Bayesian linear regression fit with rstanarm (Goodrich et al., 2025)", fixed = TRUE)
  expect_match(note, "with 2 chains of 1,000 iterations (500 of them warmup)", fixed = TRUE)
  expect_match(note, "Priors: Constant ~ Normal(", fixed = TRUE)
  expect_match(note, "Weight ~ Normal(0.00, ", fixed = TRUE)
  expect_match(note, "(Makowski et al., 2019)", fixed = TRUE)
  expect_match(note, "All *R̂* ≤ 1.01 and all tail effective sample sizes ≥ 400.", fixed = TRUE)
  expect_match(note, "*N* = 32.", fixed = TRUE)
  expect_match(note, "CrI = credible interval", fixed = TRUE)

  logistic_note <- apa_note(apa_parameters(stan_fit("logistic")))
  expect_match(logistic_note, "Bayesian logistic regression", fixed = TRUE)
  expect_match(logistic_note, "Coefficients are on the logit scale.", fixed = TRUE)
})

test_that("chains that did not converge are flagged in the note, with a warning", {
  d_b <- tibble::tibble(Parameter = c("(Intercept)", "wt"), Rhat = c(1.00, 1.05), ESS_tail = c(800, 120))
  expect_warning(sentence <- apa7:::bayes_convergence_sentence(d_b), "may not have converged")
  expect_match(sentence, "The chains may not have converged for Wt", fixed = TRUE)
})

test_that("Bayesian fit statistics and lists of models are compared without tests", {
  skip_on_cran()
  skip_if_not_installed("rstanarm")
  perf <- apa_performance(stan_fit())
  expect_equal(colnames(perf), c("*R*^2^", "ELPD", "LOOIC"))
  comparison <- apa_performance_comparison(stan_fit("small"), stan_fit())
  expect_equal(colnames(comparison), c("Model", "*R*^2^", "ELPD", "LOOIC"))
  listed <- apa_parameters(list(stan_fit("small"), stan_fit()))
  expect_true(all(c("ELPD", "LOOIC") %in% listed$Variable))
  expect_false(any(grepl("chi|\\*F\\*", listed$Variable)))
})

test_that("brms models get the same table", {
  skip_on_cran()
  skip_if_not_installed("brms")
  # The cmdstanr backend when CmdStan is installed, since rstan cannot compile
  # models on some setups (e.g., when StanHeaders is newer than rstan).
  # cmdstanr is not on CRAN, so it is looked up by name rather than declared.
  cmdstanr_pkg <- "cmdstanr"
  has_cmdstan <- requireNamespace(cmdstanr_pkg, quietly = TRUE) &&
    !is.null(tryCatch(
      getExportedValue(cmdstanr_pkg, "cmdstan_version")(error_on_NA = FALSE),
      error = function(e) NULL
    ))
  backend <- if (has_cmdstan) "cmdstanr" else "rstan"
  fit <- tryCatch(
    suppressMessages(suppressWarnings(brms::brm(
      mpg ~ wt + hp, data = mtcars, chains = 2, iter = 1000, refresh = 0, seed = 1, silent = 2,
      backend = backend
    ))),
    error = function(e) NULL
  )
  skip_if(is.null(fit), paste("brms could not compile a model with the", backend, "backend"))
  tbl <- apa_parameters(fit)
  expect_equal(colnames(tbl), c("Variable", "*Mdn*", "95% CrI", "*pd*"))
  expect_match(apa_note(tbl), "fit with brms (Bürkner, 2017)", fixed = TRUE)
})
