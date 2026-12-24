skip_if_not_installed("robustlmm")
skip_if_not_installed("lme4")
# The fits and their degrees of freedom take several seconds (TEST-6)
skip_on_cran()

sleep <- lme4::sleepstudy
sleep$z <- rep(c(-1, 0, 1, 0.5, -0.5), 36)
rlmer <- robustlmm::rlmer
r0 <- rlmer(Reaction ~ 1 + (1 | Subject), sleep)
r1 <- rlmer(Reaction ~ Days + (1 | Subject), sleep)
r2 <- rlmer(Reaction ~ Days + z + I(z^2) + (1 | Subject), sleep)
rs <- rlmer(Reaction ~ Days + (Days || Subject), sleep)
chi2_label <- "*&chi;*^2^"
# Without non-breaking and figure spaces
plain <- function(x) trimws(gsub("[\u00a0\u2000-\u200b]", " ", as.character(x)))
note_of <- function(tbl, ...) plain(apa_note(tbl, ...))

# Coefficients ----

test_that("robust mixed models have robustlmm's Satterthwaite tests", {
  for (fit in list(r1, r2, rs)) {
    b <- stats::coef(suppressWarnings(summary(fit, df = "satterthwaite")))
    d <- rlmer_coefficients(fit)
    expect_equal(d$Coefficient, unname(b[, "Estimate"]))
    expect_equal(d$SE, unname(b[, "Std. Error"]))
    expect_equal(d$df_error, unname(b[, "df"]), tolerance = 1e-5)
    expect_equal(d$t, unname(b[, "t value"]))
    expect_equal(d$p, unname(b[, "Pr(>|t|)"]), tolerance = 1e-5)
    ci <- suppressWarnings(confint(fit, df = "satterthwaite", level = .9))
    d <- rlmer_coefficients(fit, ci = .9)
    expect_equal(cbind(d$CI_low, d$CI_high), unname(ci[d$Parameter, ]), ignore_attr = TRUE, tolerance = 1e-5)
  }
  tbl <- apa_parameters(r1)
  expect_s3_class(tbl, "apa7_tbl")
  expect_named(tbl, c("Variable", "*B*", "*SE*", "*t*", "*df*", "*p*"))
  expect_equal(plain(tbl$Variable), c(
    "Fixed effects", "Constant", "Days", "Random effects (*SD*)", "Subject", "Constant", "Residual"
  ))
  expect_equal(plain(tbl[["*B*"]][3]), "10.63")
})

test_that("the tests do not depend on the size of the data set", {
  # robustlmm leaves out p-values above this limit
  withr::local_options(robustlmm.summary.df.max = 0)
  fit <- rlmer(Reaction ~ z + (1 | Subject), sleep)
  expect_false("df" %in% colnames(stats::coef(suppressMessages(summary(fit)))))
  expect_true(all(c("t", "df_error", "p") %in% names(rlmer_coefficients(fit))))
})

test_that("a message says that the tests will take long, unless they are done", {
  fit <- r1
  expect_no_message(inform_slow_rlmer(fit))
  fit@cnms <- list(Subject = c("(Intercept)", "Days"))
  expect_true(rlmer_df_is_cached(fit))
  expect_no_message(inform_slow_rlmer(fit))
  local_mocked_bindings(rlmer_df_is_cached = function(fit) FALSE)
  expect_message(inform_slow_rlmer(fit), "can take many minutes")
  fit@method <- "DASvar"
  expect_no_message(inform_slow_rlmer(fit))
})

test_that("random effects are those of the robust model", {
  v <- lme4::VarCorr(rs)
  tbl <- apa_parameters(rs, random_scale = "variance", effect_headings = FALSE)
  expect_equal(plain(tail(tbl[["*B*"]], 1)), plain(formatC(stats::sigma(rs)^2, format = "f", digits = 2)))
  expect_equal(nrow(apa_parameters(r1, random = FALSE)), 2)
})

test_that("ci_method chooses the tests", {
  tbl <- apa_parameters(r1, ci_method = "wald")
  expect_named(tbl, c("Variable", "*B*", "*SE*", "*z*", "*p*"))
  expect_no_match(note_of(tbl), "Degrees of freedom")
  d <- rlmer_coefficients(set_rlmer_ci_method(r1, "wald"))
  expect_equal(d$CI_high - d$Coefficient, stats::qnorm(.975) * d$SE)
  expect_error(apa_parameters(r1, ci_method = "kenward"), "do not exist for robust mixed models")
  expect_error(apa_parameters(r1, ci_method = "boot"), "ci_method")
})

test_that("crossed and correlated random effects are known to have no degrees of freedom", {
  # robustlmm finds out only after a long computation
  design <- function(cnms, ...) {
    methods::new("rlmerMod") |>
      methods::`slot<-`("cnms", value = cnms) |>
      methods::`slot<-`("flist", value = lapply(list(...), factor))
  }
  student <- rep(1:6, each = 2)
  school <- rep(1:2, each = 6)
  item <- rep(1:2, 6)
  slopes <- c("(Intercept)", "x")
  expect_true(rlmer_has_no_df(design(list(s = slopes, i = "(Intercept)"), s = student, i = item)))
  expect_false(rlmer_has_no_df(design(list(s = "(Intercept)", i = "(Intercept)"), s = student, i = item)))
  expect_false(rlmer_has_no_df(design(list(s = slopes, g = "(Intercept)"), s = student, g = school)))
  expect_false(rlmer_has_no_df(design(list(s = slopes), s = student)))
})

test_that("models without Satterthwaite degrees of freedom have z tests, with a warning", {
  local_mocked_bindings(rlmer_has_no_df = function(fit) TRUE)
  expect_warning(tbl <- apa_parameters(r1), "degrees of freedom are not available")
  expect_named(tbl, c("Variable", "*B*", "*SE*", "*z*", "*p*"))
  expect_match(note_of(tbl), "Coefficients have *z* tests, because Satterthwaite", fixed = TRUE)
  tests <- rlmer_wald_tests(list(r0, r1))
  expect_equal(tests$df, c(NA, Inf))
  expect_equal(rlmer_test_kind(list(r0, r1)), "rlmer_wald")
})

# Notes ----

test_that("the note names the estimator and the cases and clusters with low weights", {
  note <- note_of(apa_parameters(r1))
  expect_match(note, "robust linear mixed model with smoothed Huber weights (Koller, 2016).", fixed = TRUE)
  expect_match(note, "Degrees of freedom are Satterthwaite approximations", fixed = TRUE)
  expect_match(note, "*N* = 180 observations (Subject: 18 clusters).", fixed = TRUE)
  expect_no_match(note, "below .10", fixed = TRUE)
  expect_no_match(note_of(apa_parameters(r1), exclude = "citations"), "Koller")

  outliers <- sleep
  outliers$Reaction[c(15, 60)] <- 3000
  outliers$Reaction[outliers$Subject == "308"] <- outliers$Reaction[outliers$Subject == "308"] + 4000
  fit <- rlmer(Reaction ~ Days + (1 | Subject), outliers)
  expect_equal(rlmer_low_weights(fit), c(observations = 2, clusters = 1))
  note <- note_of(apa_parameters(fit, ci_method = "wald"))
  expect_match(note, "Cases with weights below .10 (*n* = 2) had almost no influence", fixed = TRUE)
  expect_match(note, "The random effects of clusters with weights below .10 (*n* = 1)", fixed = TRUE)
  # The outliers hardly change the slope
  expect_lt(abs(lme4::fixef(fit)[["Days"]] - lme4::fixef(r1)[["Days"]]), 1)
})

# Fit and comparisons ----

test_that("fit statistics come from the robust variances", {
  d <- rlmer_performance(r1)
  fixed <- stats::var(as.numeric(lme4::getME(r1, "X") %*% lme4::fixef(r1)))
  random <- as.numeric(lme4::VarCorr(r1)$Subject)
  residual <- stats::sigma(r1)^2
  expect_equal(d$R2_marginal, fixed / (fixed + random + residual), tolerance = 1e-6)
  expect_equal(d$R2_conditional, (fixed + random) / (fixed + random + residual), tolerance = 1e-6)
  expect_equal(d$ICC, random / (random + residual), tolerance = 1e-6)
  expect_equal(plain(apa_performance(r1)$ICC), ".58")
  expect_named(apa_performance(r1, "all"), c("*R*^2^~marginal~", "*R*^2^~conditional~", "ICC", "&sigma;~*e*~"))
})

test_that("lists have robust Wald tests of the added fixed effects", {
  tests <- rlmer_wald_tests(list(r1, r2), null = TRUE)
  a <- as.data.frame(suppressWarnings(anova(r1, r2, ddf = "satterthwaite")))
  expect_equal(tests$F[2], a[["F value"]][2])
  expect_equal(tests$df_diff, c(1, 2))
  expect_equal(tests$df[2], a$DenDF[2], tolerance = 1e-5)
  expect_equal(tests$p[2], a[["Pr(>F)"]][2], tolerance = 1e-5)
  # One added coefficient: the square of its t test
  d <- rlmer_coefficients(r1)
  expect_equal(tests$F[1], d$t[2]^2)
  expect_equal(tests$p[1], d$p[2])
  # In either order
  expect_equal(rlmer_wald_tests(list(r2, r1))[2, ], tests[2, ])

  tbl <- apa_parameters(list(A = r1, B = r2))
  expect_true(any(grepl("*F*(1, 28.72)", plain(tbl$Variable), fixed = TRUE)))
  expect_match(note_of(tbl), "*F* = robust Wald test of the change in fit from the previous model (for the first model, from a model with only a constant and the random effects)", fixed = TRUE)
  comparison <- apa_performance_comparison(r0, r1)
  expect_equal(plain(comparison[["*F*"]][2]), "217.04")
  expect_match(names(comparison), "conditional", all = FALSE)

  # Wald tests of z tables
  tbl <- apa_parameters(list(r1, r2), ci_method = "wald")
  expect_true(any(grepl(paste0(chi2_label, "(2)"), plain(tbl$Variable), fixed = TRUE)))
  a <- as.data.frame(anova(r1, r2))
  wald <- rlmer_wald_tests(lapply(list(r1, r2), set_rlmer_ci_method, "wald"))
  expect_equal(wald$F[2] * 2, a$Chisq[2])
  expect_equal(wald$p[2], a[["Pr(>Chisq)"]][2])
})

test_that("models that differ in more than their fixed effects are not tested", {
  untested <- "Models are tested only if they are nested"
  fewer <- rlmer(Reaction ~ 1 + (1 | Subject), sleep[-1, ])
  settings <- rlmer(Reaction ~ 1 + (1 | Subject), sleep, method = "DASvar")
  for (other in list(rs, fewer, settings)) {
    expect_null(rlmer_nested_pair(r1, other))
    expect_match(rlmer_untested_sentence(list(other, r1)), untested)
  }
  expect_null(rlmer_untested_sentence(list(r0, r1)))
  # The same name with other values is another variable
  changed <- sleep
  changed$Days <- rev(changed$Days)
  other <- rlmer(Reaction ~ Days + (1 | Subject), changed)
  expect_null(rlmer_nested_pair(r2, other))
  expect_match(note_of(apa_performance_comparison(rs, r1)), untested)
})

test_that("robust and ordinary mixed models are not tested against each other", {
  skip_if_not_installed("pbkrtest")
  l1 <- lme4::lmer(Reaction ~ Days + (1 | Subject), sleep)
  tbl <- apa_parameters(list(Ordinary = l1, Robust = r1))
  expect_false(any(grepl("^[*](F|&chi;)", plain(tbl$Variable))))
  expect_match(note_of(tbl), "the models are of different kinds", fixed = TRUE)
  comparison <- apa_performance_comparison(l1, r1)
  expect_equal(plain(comparison[[2]]), c(".28", ".35"))
  expect_match(names(comparison), "conditional", all = FALSE)
})

# Text, and errors ----

test_that("apa_text() reports robust mixed models", {
  tbl <- apa_parameters(r1)
  expect_match(plain(apa_text(tbl, "Days")), "*t*(28.72) = 14.73, *p* < .001", fixed = TRUE)
  expect_equal(plain(apa_text(tbl, "Residual")), "*SD* = 27.10")
  expect_match(plain(apa_text(apa_parameters(list(A = r1, B = r2)), "B")), "*F*(2, ", fixed = TRUE)
  expect_match(plain(apa_text(apa_performance(r1))), "marginal~ = .35", fixed = TRUE)
})

test_that("requests that robust mixed models have no answer to give clear errors", {
  expect_error(apa_parameters(r1, vcov = ~Subject), "not supported yet for robust mixed models")
  expect_error(apa_parameters(r1, vcov = diag(2)), "not supported yet for robust mixed models")
  expect_error(apa_anova(r1), "no table for robust mixed models")
  expect_warning(apa_performance_comparison(r0, r1, vcov = ~Subject), "ignored")
})

test_that("models that did not converge give a warning", {
  fit <- r1
  fit@optinfo$conv$opt <- 1
  expect_warning(apa_parameters(fit), "did not converge")
})
