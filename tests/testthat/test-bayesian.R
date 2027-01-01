# Bayesian regression models (rstanarm and brms) ----

# Fitting takes several seconds, so the models are fit once, and not on CRAN
bayes_cache <- new.env()
stan_fit <- function(name = "linear") {
  if (is.null(bayes_cache[[name]])) {
    bayes_cache[[name]] <- suppressMessages(suppressWarnings(switch(
      name,
      linear = rstanarm::stan_glm(mpg ~ wt + hp, data = mtcars, chains = 2, iter = 1000, refresh = 0, seed = 1),
      small = rstanarm::stan_glm(mpg ~ wt, data = mtcars, chains = 2, iter = 1000, refresh = 0, seed = 1),
      logistic = rstanarm::stan_glm(am ~ wt, data = mtcars, family = stats::binomial, chains = 2, iter = 1000, refresh = 0, seed = 1),
      # stan_lmer() calls stan_glmer() without the namespace
      mixed = withr::with_package("rstanarm", rstanarm::stan_lmer(
        Reaction ~ Days + (Days | Subject), data = lme4::sleepstudy, chains = 2, iter = 1000, refresh = 0, seed = 1
      )),
      intercepts = withr::with_package("rstanarm", rstanarm::stan_lmer(
        Reaction ~ Days + (1 | Subject), data = lme4::sleepstudy, chains = 2, iter = 1000, refresh = 0, seed = 1
      ))
    )))
  }
  bayes_cache[[name]]
}

# Numbers in table cells, with minus signs and padding
cell_num <- function(x) as.numeric(gsub("[^0-9.eE+-]", "", sub(intToUtf8(0x2212), "-", x, fixed = TRUE)))
# Labels without the indent (em spaces) of headings
cell_label <- function(x) trimws(gsub(intToUtf8(0x2003), "", x, fixed = TRUE))
# Empty cells
cell_blank <- function(x) is.na(x) | trimws(x) == ""
# Notes with ordinary spaces in place of non-breaking and figure spaces
plain <- function(x) gsub(paste0("[", intToUtf8(c(0xA0, 0x2007, 0x2009, 0x202F)), "]"), " ", x)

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
  # pd has three decimals and no leading zero; it is 1.000 when every draw
  # has the same sign, which depends on the platform's random draws
  expect_match(tbl[["*pd*"]][3], "^[\\h\\v]*(\\.\\d{3}|1\\.000)$", perl = TRUE)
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

  logistic_note <- apa_note(apa_parameters(stan_fit("logistic"), exponentiate = FALSE))
  expect_match(logistic_note, "Bayesian logistic regression", fixed = TRUE)
  expect_match(logistic_note, "Coefficients are on the logit scale.", fixed = TRUE)
})

test_that("coefficients of logit and log links are exponentiated", {
  skip_on_cran()
  skip_if_not_installed("rstanarm")
  fit <- stan_fit("logistic")
  tbl <- apa_parameters(fit, predictor_parameters = c("Parameter", "Median", "CI", "Exp_Coefficient", "Exp_CI", "pd"))
  expect_equal(colnames(tbl), c("Variable", "*Mdn*", "95% CrI", "*OR*", "95% CrI for *OR*", "*pd*"))
  mp <- parameters::model_parameters(fit, centrality = "median", ci_method = "eti", test = "pd")
  expect_equal(cell_num(tbl[["*OR*"]][2]), round(exp(mp$Median[2]), 2))
  note <- plain(apa_note(tbl))
  expect_match(note, "their exponentiated values are posterior medians too", fixed = TRUE)
  expect_match(note, "*OR* = odds ratio", fixed = TRUE)
  expect_true("*OR*" %in% colnames(apa_parameters(fit)))
  expect_false("*OR*" %in% colnames(apa_parameters(fit, exponentiate = FALSE)))
  # Linear models are not exponentiated
  expect_false(any(grepl("Exp", colnames(apa_parameters(stan_fit())))))
})

test_that("Bayesian mixed models show random-effect SDs and correlations", {
  skip_on_cran()
  skip_if_not_installed("rstanarm")
  fit <- stan_fit("mixed")
  tbl <- apa_parameters(fit)
  expect_equal(
    cell_label(tbl$Variable),
    c("Fixed effects", "Constant", "Days", "Random effects (*SD*)", "Subject", "Constant", "Days", "*r* (Constant, Days)", "Residual")
  )
  # The SD of the slopes is the median of the square root of their variance
  draws <- as.data.frame(fit)
  sd_days <- stats::median(sqrt(draws[["Sigma[Subject:Days,Days]"]]))
  expect_equal(cell_num(tbl[["*Mdn*"]][7]), round(sd_days, 2))
  # Correlations have no leading zero, in their intervals either
  expect_match(tbl[["*Mdn*"]][8], "^[^0-9]*[.][0-9]{2}$")
  expect_false(grepl("0.", tbl[["95% CrI"]][8], fixed = TRUE))
  note <- plain(apa_note(tbl))
  expect_match(note, "*N* = 180 observations (Subject: 18 clusters).", fixed = TRUE)
  expect_match(note, "*SD* = standard deviation", fixed = TRUE)
  expect_false(grepl("Only the fixed effects", note, fixed = TRUE))

  fixed_only <- apa_parameters(fit, random = FALSE)
  expect_equal(fixed_only$Variable, c("Constant", "Days"))
  expect_match(apa_note(fixed_only), "Only the fixed effects are shown.", fixed = TRUE)

  # Variances and covariances have intervals
  variances <- apa_parameters(fit, random_scale = "variance", effect_headings = FALSE)
  covariance <- grep("*Cov*", variances$Variable, fixed = TRUE)
  expect_length(covariance, 1)
  expect_true(!cell_blank(variances[["95% CrI"]][covariance]))
  expect_false(cell_blank(variances[["95% CrI"]][grep("Subject: *Var* (Days)", variances$Variable, fixed = TRUE)]))
})

test_that("random-effect rows carry interval limits on the requested scale", {
  d_r <- tibble::tibble(
    Parameter = c("SD (Intercept)", "SD (x)", "Cor (Intercept~x)", "SD (Observations)"),
    Group = c("g", "g", "g", "Residual"),
    Coefficient = c(2, 3, 0.5, 1),
    CI_low = c(1, 2, -0.2, 0.5),
    CI_high = c(4, 5, 0.8, 2)
  )
  rows <- random_effect_rows(d_r, identity, 0.01, scale = "variance", symbols_in_labels = TRUE)
  expect_equal(rows$CI_low, c(1, 4, NA, 0.25))
  expect_equal(rows$CI_high, c(16, 25, NA, 4))
  # A subheading for the cluster, without limits
  rows_sd <- random_effect_rows(d_r, identity, 0.01)
  expect_equal(rows_sd$CI_low, c(NA, 1, 2, -0.2, 0.5))
  # Without limits (e.g., lme4 models), there are no interval columns
  expect_false("CI_low" %in% colnames(random_effect_rows(d_r[, 1:3], identity, 0.01)))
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
  comparison <- suppressWarnings(apa_performance_comparison(stan_fit("small"), stan_fit()))
  expect_equal(colnames(comparison), c("Model", "*R*^2^", "ELPD", "&Delta;ELPD", "*SE*~&Delta;ELPD~"))
  # Differences from the best model, whose own difference is 0 without an SE
  compared <- as.data.frame(loo::loo_compare(list(loo::loo(stan_fit("small")), loo::loo(stan_fit()))))
  expect_equal(sort(cell_num(comparison[["&Delta;ELPD"]])), sort(round(compared$elpd_diff, 2)))
  best <- which(cell_num(comparison[["&Delta;ELPD"]]) == 0)
  expect_true(cell_blank(comparison[["*SE*~&Delta;ELPD~"]][best]))
  listed <- apa_parameters(list(stan_fit("small"), stan_fit()))
  expect_true(all(c("ELPD", "LOOIC") %in% listed$Variable))
  expect_false(any(grepl("chi|\\*F\\*", listed$Variable)))
  # In columns, the same statistics, without changes in R2 or stars
  columns <- suppressWarnings(apa_parameters(list(stan_fit("small"), stan_fit()), performance_layout = "columns"))
  expect_true(all(c("*R*^2^", "ELPD", "LOOIC") %in% colnames(columns)))
  expect_false(any(grepl("Delta", colnames(columns))))
})

test_that("columns whose names contain another column's name get their own format", {
  formatted <- apa_format_columns(tibble::tibble(ELPD_diff = -1.5, ELPD_diff_SE = 0.5))
  expect_equal(colnames(formatted), c("&Delta;ELPD", "*SE*~&Delta;ELPD~"))
})

test_that("Bayesian mixed models are compared by differences in ELPD", {
  skip_on_cran()
  skip_if_not_installed("rstanarm")
  comparison <- suppressWarnings(apa_performance_comparison(
    list(Intercepts = stan_fit("intercepts"), Slopes = stan_fit("mixed"))
  ))
  expect_equal(comparison$Model, c("Intercepts", "Slopes"))
  expect_true(all(c("&Delta;ELPD", "*SE*~&Delta;ELPD~") %in% colnames(comparison)))
})

test_that("stars and bold give an error, because Bayesian tables have no p-values", {
  expect_error(stop_without_p_values("Median", NA, "Bayesian models"), "starred")
  expect_error(stop_without_p_values(NA, c("Median", "pd"), "Bayesian models"), "bolded")
  expect_null(stop_without_p_values(NA, NA, "Bayesian models"))
  expect_null(stop_without_p_values(NULL, NULL, "Bayesian models"))
})

test_that("covariances of random effects are the medians of their own draws", {
  skip_on_cran()
  skip_if_not_installed("rstanarm")
  fit <- stan_fit("mixed")
  tbl <- suppressWarnings(apa_parameters(fit, random_scale = "variance"))
  k <- grep("*Cov*", tbl$Variable, fixed = TRUE)
  draws <- as.data.frame(fit)[["Sigma[Subject:Days,(Intercept)]"]]
  expect_equal(cell_num(tbl[["*Mdn*"]][k]), round(stats::median(draws), 2))
  limits <- cell_num(strsplit(tbl[["95% CrI"]][k], ",")[[1]])
  expect_equal(limits, unname(round(stats::quantile(draws, c(.025, .975)), 2)))
})

test_that("only coefficients are shown for models with other parameters", {
  skip_on_cran()
  skip_if_not_installed("rstanarm")
  quiet <- \(x) suppressMessages(suppressWarnings(x))
  d <- transform(mtcars, gear = factor(gear, ordered = TRUE), cyl = factor(cyl))
  # (Some rstanarm functions call others without the namespace)
  withr::local_package("rstanarm")
  fit <- \(f, ...) quiet(f(..., data = d, chains = 2, iter = 1000, refresh = 0, seed = 1))

  nb <- fit(rstanarm::stan_glm.nb, carb ~ wt)
  tbl <- quiet(apa_parameters(nb))
  expect_equal(cell_label(tbl$Variable), c("Constant", "Wt"))
  expect_true("*IRR*" %in% colnames(tbl))
  note <- plain(apa_note(tbl))
  expect_match(note, "Bayesian negative binomial regression", fixed = TRUE)
  expect_match(note, "Priors: Constant ~ Normal(0.00, 2.50); Wt ~ Normal(0.00, 2.56).", fixed = TRUE)

  ordinal <- fit(rstanarm::stan_polr, gear ~ wt, prior = rstanarm::R2(.3, "mean"))
  tbl <- quiet(apa_parameters(ordinal))
  expect_equal(cell_label(tbl$Variable), c("Wt", "3 | 4", "4 | 5"))
  expect_equal(cell_blank(tbl[["*OR*"]]), c(FALSE, TRUE, TRUE))
  expect_equal(cell_blank(tbl[["*pd*"]]), c(FALSE, TRUE, TRUE))
  note <- plain(apa_note(tbl))
  expect_match(note, "Bayesian ordinal logistic regression", fixed = TRUE)
  expect_match(note, "a beta prior on *R*^2^ with a mean of .30.", fixed = TRUE)
  expect_match(note, "*OR* = cumulative odds ratio", fixed = TRUE)

  aov <- fit(rstanarm::stan_aov, mpg ~ cyl, prior = rstanarm::R2(.5, "mean"))
  expect_length(quiet(apa_parameters(aov))$Variable, 3)

  probit <- fit(rstanarm::stan_glm, am ~ wt, family = stats::binomial("probit"))
  expect_match(apa_note(quiet(apa_parameters(probit))), "Bayesian probit regression", fixed = TRUE)
})

test_that("notes of lists of Bayesian models say which model has which priors", {
  skip_on_cran()
  skip_if_not_installed("rstanarm")
  models <- list(Small = stan_fit("small"), Full = stan_fit("linear"))
  note <- plain(suppressWarnings(apa_note(apa_parameters(models))))
  expect_match(note, "Priors of Small: Constant ~ [^.]*[.].* Priors of Full: Constant ~ ")
  same <- plain(suppressWarnings(apa_note(apa_parameters(list(stan_fit("small"), stan_fit("small"))))))
  expect_match(same, "Priors: Constant", fixed = TRUE)
})

test_that("apa_text() reports Bayesian coefficients without tests", {
  skip_on_cran()
  skip_if_not_installed("rstanarm")
  fit <- stan_fit()
  tbl <- apa_parameters(fit)
  cell <- \(column, i) gsub("[\\h]", "", tbl[[column]][i], perl = TRUE)
  expect_equal(
    gsub("[\\h]", "", apa_text(tbl, "wt"), perl = TRUE),
    paste0("*Mdn*=", cell("*Mdn*", 2), ",95%CrI", cell("95% CrI", 2), ",*pd*=", cell("*pd*", 2))
  )
  expect_equal(apa_text(tbl, "Constant"), apa_text(tbl, "(Intercept)"))
  expect_match(plain(apa_text(tbl, "wt", statistics = "CI")), "^95% CrI for \\*Mdn\\* \\[")
  expect_error(apa_text(tbl, "wt", statistics = "p"), "no statistic named")

  # Another level, and exponentiated medians
  logistic <- suppressWarnings(apa_parameters(
    stan_fit("logistic"),
    ci = .9, predictor_parameters = c("Parameter", "Median", "Exp_Coefficient", "Exp_CI", "pd")
  ))
  expect_match(plain(apa_text(logistic, "wt")), ", 90% CrI [", fixed = TRUE)
  expect_match(
    plain(apa_text(logistic, "wt", statistics = c("Exp_Coefficient", "Exp_CI"))),
    "^\\*OR\\* = [^,]+, 90% CrI \\["
  )
})

test_that("apa_text() gives the credible intervals of Bayesian random effects", {
  skip_on_cran()
  skip_if_not_installed("rstanarm")
  fit <- stan_fit("mixed")
  draws <- as.data.frame(fit)
  num <- \(x) as.numeric(gsub("[^0-9.-]", "", gsub("\u2212", "-", x)))
  sd_days <- sqrt(draws[["Sigma[Subject:Days,Days]"]])
  tbl <- suppressWarnings(apa_parameters(fit))
  text <- apa_text(tbl, c("Subject", "Days"))
  expect_match(plain(text), "^\\*SD\\* = [0-9.]+, 95% CrI \\[[0-9.]+, [0-9.]+\\]$")
  expect_equal(num(sub(",.*$", "", text)), round(stats::median(sd_days), 2))
  limits <- num(strsplit(sub("^.*\\[", "", text), ",")[[1]])
  expect_equal(limits, unname(round(stats::quantile(sd_days, c(.025, .975)), 2)))
  # Correlations have no leading zeros
  expect_match(plain(apa_text(tbl, c("Subject", "(Intercept)~Days"))), "^\\*r\\* = [^0-9]?\\.\\d+, 95% CrI \\[[^0-9]?\\.")
  expect_match(plain(apa_text(tbl, "Days")), "^\\*Mdn\\* = ")
  # The covariance has the interval of its own draws
  variances <- suppressWarnings(apa_parameters(fit, random_scale = "variance"))
  covariance <- apa_text(variances, c("Subject", "(Intercept)~Days"))
  expect_match(plain(covariance), "^\\*Cov\\* = ")
  limits <- num(strsplit(sub("^.*\\[", "", covariance), ",")[[1]])
  expect_equal(limits, unname(round(stats::quantile(draws[["Sigma[Subject:Days,(Intercept)]"]], c(.025, .975)), 2)))
})

test_that("apa_text() reports the fit of Bayesian models and their differences in ELPD", {
  skip_on_cran()
  skip_if_not_installed("rstanarm")
  small <- stan_fit("small")
  fit <- stan_fit()
  perf <- suppressWarnings(apa_performance(fit))
  expect_equal(plain(apa_text(perf)), paste("*R*^2^ =", trimws(perf[["*R*^2^"]])))
  expect_match(plain(apa_text(perf, statistics = c("ELPD", "LOOIC"))), "^ELPD = .*, LOOIC = ")

  comparison <- suppressWarnings(apa_performance_comparison(small, fit))
  best <- which(cell_num(comparison[["&Delta;ELPD"]]) == 0)
  # The only difference needs no row
  expect_equal(apa_text(comparison), apa_text(comparison, paste("Model", 3 - best)))
  expect_match(plain(apa_text(comparison)), "^&Delta;ELPD = .*, \\*SE\\* = [0-9.]+$")
  expect_equal(plain(apa_text(comparison, paste("Model", best))), "&Delta;ELPD = 0.00")

  models <- list(small, fit)
  tbl <- suppressWarnings(apa_parameters(models))
  expect_equal(apa_text(tbl, "Model 2"), apa_text(perf))
  expect_equal(apa_text(tbl, "Model 1"), apa_text(suppressWarnings(apa_performance(small))))
  expect_equal(apa_text(tbl, c("Model 2", "wt")), apa_text(suppressWarnings(apa_parameters(fit)), "wt"))
  expect_equal(apa_text(suppressWarnings(apa_parameters(list(fit))), "Model 1"), apa_text(perf))

  # The difference from the best model is shown for the first model too
  tbl <- suppressWarnings(apa_parameters(models, performance_parameters = c("ELPD_diff", "ELPD_diff_SE")))
  expect_equal(sum(cell_label(tbl$Variable) == "&Delta;ELPD"), 2)
  expect_equal(apa_text(tbl, "Model 1"), apa_text(comparison, "Model 1"))
})

test_that("Bayesian notes define only what the table shows", {
  skip_on_cran()
  skip_if_not_installed("rstanarm")
  note_of <- \(...) plain(suppressWarnings(apa_note(apa_parameters(stan_fit("linear"), predictor_parameters = c(...)))))
  expect_no_match(note_of("Parameter", "Median", "CI"), "*pd*", fixed = TRUE)
  expect_match(note_of("Parameter", "Median", "CI"), "Credible intervals are equal-tailed.", fixed = TRUE)
  expect_no_match(note_of("Parameter", "Median", "pd"), "Credible interval", fixed = TRUE)
  expect_match(note_of("Parameter", "Median", "pd"), "*pd* is the probability", fixed = TRUE)
  # rstanarm gives the prior of the intercept for centered predictors
  expect_match(note_of("Parameter", "Median"), "The prior of Constant is for centered predictors.", fixed = TRUE)
})

test_that("arguments that Bayesian tables cannot use give a warning", {
  skip_on_cran()
  skip_if_not_installed("rstanarm")
  fit <- stan_fit("linear")
  usual <- suppressWarnings(apa_parameters(fit))
  messages <- testthat::capture_warnings(tbl <- apa_parameters(fit, vcov = "HC3", centrality = "mean"))
  expect_true(any(grepl("`vcov` is ignored for <stanreg> models", messages, fixed = TRUE)))
  expect_true(any(grepl("`centrality` is ignored for Bayesian models", messages, fixed = TRUE)))
  expect_equal(tbl, usual, ignore_attr = TRUE)
})

test_that("models whose posterior was not sampled say so", {
  skip_on_cran()
  skip_if_not_installed("rstanarm")
  one <- \(...) suppressMessages(suppressWarnings(rstanarm::stan_glm(mpg ~ wt, data = mtcars, refresh = 0, seed = 1, ...)))
  fit <- one(algorithm = "meanfield")
  note <- plain(apa_note(apa_parameters(fit)))
  expect_match(note, "with a mean-field variational approximation of the posterior distribution.", fixed = TRUE)
  expect_no_match(note, "chain", fixed = TRUE)
  expect_error(apa_performance(fit), "have no fit statistics")
  expect_error(apa_parameters(one(algorithm = "optimizing")), "no tables of models fit with")
  # Lists have the statistics of the models that were sampled, and the note
  # says which model is which
  note <- plain(suppressWarnings(apa_note(apa_parameters(list(A = stan_fit("small"), B = fit)))))
  expect_match(note, "A: Estimates are posterior medians .* B: Estimates are posterior medians")
  note <- plain(suppressWarnings(apa_note(apa_parameters(one(prior_PD = TRUE, chains = 1, iter = 500)))))
  expect_match(note, "with 1 chain of 500 iterations", fixed = TRUE)
  expect_match(note, "from the priors alone, without the data.", fixed = TRUE)
})

test_that("notes say when smooth terms are not shown", {
  skip_on_cran()
  skip_if_not_installed("rstanarm")
  fit <- list(formula = mpg ~ s(wt) + s(hp, k = 4) + am)
  expect_equal(bayes_special_terms_sentences(fit), "The smooth terms of Wt and Hp are not shown.")
})

test_that("models with flat priors for several coefficients work", {
  skip_on_cran()
  skip_if_not_installed("rstanarm")
  fit <- suppressWarnings(rstanarm::stan_glm(
    mpg ~ wt + hp, data = mtcars, prior = NULL, chains = 1, iter = 300, refresh = 0, seed = 1
  ))
  result <- suppressWarnings(apa_parameters(fit))
  expect_equal(result$Variable[1:3], c("Constant", "Wt", "Hp"))
  expect_match(plain(apa_note(result)), "Wt ~ flat; Hp ~ flat.", fixed = TRUE)
})
