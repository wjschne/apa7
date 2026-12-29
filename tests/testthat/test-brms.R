# Bayesian regression models fit with brms ----

# (Compiling a model takes about a minute, so these tests have their own file)

# Numbers in table cells, with minus signs and padding
cell_num <- function(x) as.numeric(gsub("[^0-9.eE+-]", "", sub(intToUtf8(0x2212), "-", x, fixed = TRUE)))
# Labels without the indent (em spaces) of headings
cell_label <- function(x) trimws(gsub(intToUtf8(0x2003), "", x, fixed = TRUE))
# Empty cells
cell_blank <- function(x) is.na(x) | trimws(x) == ""
# Notes with ordinary spaces in place of non-breaking and figure spaces
plain <- function(x) gsub(paste0("[", intToUtf8(c(0xA0, 0x2007, 0x2009, 0x202F)), "]"), " ", x)

# A brms model, or a skipped test if none can be compiled
brm_fit <- function(formula, data, ..., iter = 1000) {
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
      formula, data = data, chains = 2, iter = iter, refresh = 0, seed = 1, silent = 2,
      backend = backend, ...
    ))),
    error = function(e) NULL
  )
  skip_if(is.null(fit), paste("brms could not compile a model with the", backend, "backend"))
  fit
}

test_that("brms models get the same table", {
  skip_on_cran()
  skip_if_not_installed("brms")
  d <- transform(mtcars, cyl = factor(cyl), am = factor(am, labels = c("automatic", "manual")))
  fit <- brm_fit(mpg ~ wt + am + (1 | cyl), data = d, iter = 2000)
  # Three clusters give a poorly estimated SD, so convergence warnings are
  # possible
  tbl <- suppressWarnings(apa_parameters(fit))
  expect_equal(colnames(tbl), c("Variable", "*Mdn*", "95% CrI", "*pd*"))
  label <- cell_label(tbl$Variable)
  # Coefficients named as for rstanarm (not "b_Intercept"), and factor
  # levels as for frequentist models
  expect_equal(label[2:3], c("Constant", "Wt"))
  expect_equal(label[4], cell_label(apa_parameters(lm(mpg ~ wt + am, data = d))$Variable[3]))
  expect_false(any(grepl("^B ", label)))
  expect_true(all(c("Random effects (*SD*)", "Cyl", "Residual") %in% label))
  note <- plain(suppressWarnings(apa_note(apa_parameters(fit))))
  expect_match(note, "fit with brms (Bürkner, 2017)", fixed = TRUE)
  expect_match(note, "*N* = 32 observations (Cyl: 3 clusters).", fixed = TRUE)
  # brms priors (which parameters does not give), with flat priors for the
  # coefficients by default
  expect_match(note, "Priors: Constant ~ Student *t*(3, ", fixed = TRUE)
  expect_match(note, "Wt ~ flat", fixed = TRUE)
  # Coefficients are named as in the formula, not as in brms ("b_wt")
  expect_match(plain(apa_text(tbl, "wt")), "^\\*Mdn\\* = .*, 95% CrI \\[.*\\], \\*pd\\* = ")
  expect_equal(apa_text(tbl, "(Intercept)"), apa_text(tbl, "Constant"))
  expect_match(plain(apa_text(tbl, c("cyl", "(Intercept)"))), "^\\*SD\\* = .*, 95% CrI \\[")
  expect_match(plain(suppressWarnings(apa_text(apa_performance(fit)))), "^\\*R\\*\\^2\\^ = \\.\\d+$")
})

test_that("brms ordinal models show each threshold once, named by its levels", {
  skip_on_cran()
  skip_if_not_installed("brms")
  d <- transform(
    mtcars,
    gear = factor(gear, labels = c("three", "four", "five"), ordered = TRUE),
    am = factor(am, labels = c("automatic", "manual"))
  )
  fit <- brm_fit(brms::bf(gear ~ wt * vs) + brms::lf(disc ~ 0 + am, cmc = FALSE), d, family = brms::cumulative())
  tbl <- suppressWarnings(apa_parameters(fit))
  label <- cell_label(tbl$Variable)
  expect_equal(label[4:5], c("Three | four", "Four | five"))
  expect_length(label, 5)
  expect_equal(label[3], cell_label(apa_parameters(lm(mpg ~ wt * vs, data = d))$Variable[4]))
  expect_equal(which(cell_blank(tbl[["*OR*"]])), 4:5)
  note <- plain(apa_note(tbl))
  # Thresholds have no pd
  expect_match(plain(apa_text(tbl, "three|four")), "^\\*Mdn\\* = [^=]*\\]$")
  expect_match(note, "predictors of the discrimination, whose coefficients are not shown.", fixed = TRUE)
  expect_match(note, "Three | four ~ Student *t*(3, 0.00, 2.50); Four | five ~", fixed = TRUE)
})

test_that("brms models with several outcomes have an R2 for each", {
  skip_on_cran()
  skip_if_not_installed("brms")
  fit <- brm_fit(brms::bf(brms::mvbind(mpg, qsec) ~ wt) + brms::set_rescor(FALSE), mtcars)
  tbl <- apa_performance(fit)
  expect_equal(colnames(tbl), c("*R*^2^ (Mpg)", "*R*^2^ (Qsec)", "ELPD", "LOOIC"))
  r2 <- apply(brms::bayes_R2(fit, summary = FALSE), 2, stats::median)
  expect_equal(cell_num(unlist(tbl[1:2])), unname(round(r2, 2)))
  # If this fails, the bug is fixed (dev/priorities.md), and
  # bayes_multivariate_fit() may not be needed. Fixed in performance 0.20.0.45
  # (easystats/performance#1114).
  if (!is_dev_version("performance")) {
    expect_error(suppressMessages(suppressWarnings(performance::model_performance(fit))))
  }
  comparison <- suppressWarnings(apa_performance_comparison(fit, fit))
  expect_true("ELPD" %in% colnames(comparison))
  expect_match(plain(apa_text(tbl)), "^\\*R\\*\\^2\\^ \\(Mpg\\) = \\.\\d+, \\*R\\*\\^2\\^ \\(Qsec\\) = ")
  expect_match(plain(apa_text(tbl, statistics = "LOOIC")), "^LOOIC = ")
  expect_match(suppressWarnings(apa_note(apa_parameters(fit))), "Bayesian multivariate regression", fixed = TRUE)
})

test_that("names of brms coefficients are those of the data", {
  d <- data.frame(
    g = factor(c("A & B", "No: other", "10%")),
    x = 1:3,
    `body mass` = 1:3,
    n = c(4, 6, 8),
    check.names = FALSE
  )
  fit <- structure(
    list(
      formula = list(formula = y ~ g * x + `body mass` + I(x^2) + factor(n) + mo(x) + s(x, k = 3), pforms = list()),
      data = d
    ),
    class = "brmsfit"
  )
  expect_equal(
    bayes_parameter_names(fit, c(
      "b_Intercept", "b_gNo:other", "b_g10%:x", "b_x:gNo:other", "b_bodymass", "b_IxE2", "b_factorn6", "bsp_mox", "bs_sx_1"
    )),
    c(
      "(Intercept)", "g [No: other]", "g [10%] \u00D7 x", "x \u00D7 g [No: other]", "body mass", "I(x^2)", "n [6]",
      "x (monotonic)", "x (linear)"
    )
  )
  expect_equal(bayes_special_terms_sentences(fit), c(
    "Only the linear part of the smooth term of X is shown.",
    "The coefficient of the monotonic effect of X is the average difference between adjacent levels."
  ))
})

test_that("brms priors are read as they were given", {
  prior <- read_brms_prior("student_t(3, 0.1, 2.5)")
  expect_equal(unlist(prior[-1], use.names = FALSE), c(0.1, 2.5, 3))
  priors <- dplyr::bind_rows(lapply(c("student_t(3, 0.1, 2.5)", "normal(0, 1)", "horseshoe(1)", NA), read_brms_prior))
  priors$Parameter <- c("(Intercept)", "x", "z", "w")
  expect_equal(
    plain(bayes_prior_sentence(priors)),
    "Priors: Constant ~ Student *t*(3, 0.10, 2.50); X ~ Normal(0.00, 1.00); Z ~ Horseshoe(1); W ~ flat."
  )
})

test_that("coefficients of brms models with several outcomes have their outcome and priors", {
  skip_on_cran()
  skip_if_not_installed("brms")
  fit <- brm_fit(
    brms::bf(brms::mvbind(mpg, qsec) ~ wt) + brms::set_rescor(FALSE),
    mtcars,
    prior = brms::set_prior("normal(0, 5)", class = "b", resp = "qsec")
  )
  tbl <- suppressWarnings(apa_parameters(fit))
  expect_equal(tbl$Variable, c("Mpg: Constant", "Mpg: Wt", "Qsec: Constant", "Qsec: Wt"))
  expect_no_error(suppressWarnings(apa_parameters(fit, exponentiate = TRUE)))
  note <- plain(apa_note(tbl))
  expect_match(note, "Mpg: Constant ~ Student *t*(3, ", fixed = TRUE)
  expect_match(note, "Mpg: Wt ~ flat; Qsec: Constant ~ Student *t*(3, ", fixed = TRUE)
  expect_match(note, "Qsec: Wt ~ Normal(0.00, 5.00).", fixed = TRUE)
})
