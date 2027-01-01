# Mixed models pooled after multiple imputation (mice with lme4) ----

plain_mixed <- function(x) gsub(paste0("[", intToUtf8(c(0xA0, 0x2007, 0x2009, 0x202F)), "]"), " ", x)
mixed_num <- function(x) {
  x <- sub(intToUtf8(0x2212), "-", x, fixed = TRUE)
  as.numeric(gsub("[^0-9.eE+-]", "", x))
}

# Data sets that differ in a few values, as imputed data sets do
mixed_imputations <- function(formula, m = 4, fit = lme4::lmer, ...) {
  set.seed(1)
  d <- lme4::sleepstudy
  d$Half <- factor(ifelse(as.integer(d$Subject) %% 2 == 0, "b", "a"))
  d$Slow <- as.integer(d$Reaction > 300)
  set.seed(2)
  d$`Hours slept` <- stats::rnorm(nrow(d), 7)
  missing <- sample(nrow(d), 40)
  fits <- lapply(seq_len(m), \(i) {
    # (lmerTest finds the data from the formula)
    environment(formula) <- environment()
    d$Reaction[missing] <- d$Reaction[missing] + stats::rnorm(40, 0, 25)
    d$`Hours slept`[missing] <- stats::rnorm(40, 7)
    suppressMessages(suppressWarnings(fit(formula, data = d, ...)))
  })
  mice::as.mira(fits)
}

skip_if_no_mixed <- function() {
  skip_on_cran()
  skip_if_not_installed("mice")
  skip_if_not_installed("lme4")
  skip_if_not_installed("pbkrtest")
}

test_that("Kenward-Roger results are Rubin's rules with each data set's SE and df", {
  skip_if_no_mixed()
  fit <- mixed_imputations(Reaction ~ Days + Half + (Days | Subject))
  parts <- lapply(fit$analyses, \(m) parameters::model_parameters(m, effects = "fixed", ci_method = "kenward"))
  b <- sapply(parts, \(x) x$Coefficient)
  within <- rowMeans(sapply(parts, \(x) x$SE^2))
  between <- apply(b, 1, var)
  total <- within + 1.25 * between
  complete <- rowMeans(sapply(parts, \(x) x$df_error))
  lambda <- 1.25 * between / total
  df_old <- 3 / lambda^2
  df_observed <- (complete + 1) / (complete + 3) * complete * (1 - lambda)
  df <- 1 / (1 / df_old + 1 / df_observed)
  d <- pool_mixed_estimates(mixed_estimates(fit), ci = .90)
  expect_equal(d$Coefficient, rowMeans(b))
  expect_equal(d$SE, sqrt(total), tolerance = 1e-6)
  expect_equal(d$df_error, df, tolerance = 1e-6)
  expect_equal(d$p, 2 * pt(-abs(rowMeans(b) / sqrt(total)), df), tolerance = 1e-6)
  expect_equal(d$CI_low, rowMeans(b) - qt(.95, df) * sqrt(total), tolerance = 1e-6)

  tbl <- apa_parameters(fit)
  expect_equal(colnames(tbl), c("Variable", "*B*", "*SE*", "*t*", "*df*", "*p*"))
  expect_equal(mixed_num(tbl[["*df*"]][2:4]), round(df, 2))
  expect_equal(mixed_num(tbl[["*SE*"]][2:4]), round(sqrt(total), 2))
  expect_true("90% CI" %in% colnames(apa_parameters(fit, predictor_parameters = c("Parameter", "Coefficient", "CI"), ci = .90)))
})

test_that("ci_method = \"mice\" gives the results of mice::pool()", {
  skip_if_no_mixed()
  fit <- mixed_imputations(Reaction ~ Days + (Days | Subject))
  s <- summary(mice::pool(fit))
  fit_mice <- set_mice_ci_method(fit, "mice")
  d <- pool_mixed_estimates(mixed_estimates(fit_mice))
  expect_equal(d$Coefficient, s$estimate)
  expect_equal(d$SE, s$std.error)
  expect_equal(d$df_error, s$df)
  expect_equal(d$p, s$p.value)
  expect_equal(d$FMI, mice::pool(fit)$pooled$fmi)
  expect_match(apa_note(apa_parameters(fit, ci_method = "mice")), "number of observations, not the number of clusters")

  # Results of mixed_pooled_wald() for several terms are those of mice::D1(),
  # except for the denominator df
  skip_if_not_installed("mitml")
  two <- mixed_imputations(Reaction ~ Days + Half + (1 | Subject))
  one <- mixed_imputations(Reaction ~ 1 + (1 | Subject))
  two <- set_mice_ci_method(two, "mice")
  w <- mice_mixed_test(two, one)
  expect_equal(w$F, unname(mice::D1(two, one)$result[1, 1]))
  expect_equal(w$df_diff, 2)
})

test_that("ci_method is checked", {
  skip_if_no_mixed()
  fit <- mixed_imputations(Reaction ~ Days + (1 | Subject), m = 2)
  expect_error(apa_parameters(fit, ci_method = "wald"), "ci_method")
  linear <- mice::as.mira(list(lm(mpg ~ wt, mtcars), lm(mpg ~ wt, mtcars[-1, ])))
  expect_error(apa_parameters(linear, ci_method = "kenward"), "only for pooled")
  expect_error(apa_parameters(fit, predictor_parameters = c("Parameter", "Std_Coefficient")), "not available")
  skip_if_not_installed("lmerTest")
  note <- apa_note(apa_parameters(fit, ci_method = "satterthwaite"))
  expect_match(note, "degrees of freedom are Satterthwaite approximations")
})

test_that("without missing data, estimates are those of the ordinary table", {
  skip_if_no_mixed()
  m <- lme4::lmer(Reaction ~ Days + (Days | Subject), lme4::sleepstudy)
  pooled <- apa_parameters(mice::as.mira(rep(list(m), 3)))
  single <- apa_parameters(m)
  expect_equal(pooled$Variable, single$Variable)
  expect_equal(pooled[["*B*"]], single[["*B*"]])
  expect_equal(pooled[["*SE*"]], single[["*SE*"]])
  g <- lme4::glmer(cbind(incidence, size - incidence) ~ period + (1 | herd), lme4::cbpp, family = binomial)
  pooled <- apa_parameters(mice::as.mira(rep(list(g), 3)))
  single <- apa_parameters(g)
  for (column in c("Variable", "*B*", "*SE*", "*OR*", "*p*")) {
    expect_equal(pooled[[column]], single[[column]])
  }
})

test_that("random effects are those of average variances and covariances, as in mitml", {
  skip_if_no_mixed()
  skip_if_not_installed("mitml")
  fit <- mixed_imputations(Reaction ~ Days + (Days | Subject))
  mitml <- mitml::testEstimates(fit$analyses, extra.pars = TRUE)$extra.pars[, 1]
  expected <- unname(mitml[c("Intercept~~Intercept|Subject", "Days~~Days|Subject", "Intercept~~Days|Subject", "Residual~~Residual")])
  d <- pool_random_effects(fit$analyses)
  expect_equal(d$Coefficient[c(1, 2, 4)]^2, expected[c(1, 2, 4)], tolerance = 1e-6)
  expect_equal(prod(d$Coefficient[1:3]), expected[3], tolerance = 1e-6)
  # As variances and covariances
  tbl <- apa_parameters(fit, random_scale = "variance", effect_headings = FALSE)
  expect_equal(mixed_num(tbl[["*B*"]][3:6]), round(expected, 2), tolerance = 1e-3)
  expect_match(apa_note(tbl), "Random-effect variances and covariances are averages")
  expect_equal(nrow(apa_parameters(fit, random = FALSE)), 2)

  # Crossed and nested clusters
  penicillin <- mice::as.mira(lapply(1:2, \(i) lme4::lmer(diameter ~ 1 + (1 | plate) + (1 | sample), lme4::Penicillin[-i, ])))
  d <- pool_random_effects(penicillin$analyses)
  sds <- sapply(penicillin$analyses, \(m) as.data.frame(lme4::VarCorr(m))$vcov)
  expect_equal(d$Coefficient^2, rowMeans(sds), tolerance = 1e-6)
  pastes <- mice::as.mira(lapply(1:2, \(i) lme4::lmer(strength ~ 1 + (1 | batch / cask), lme4::Pastes[-i, ])))
  expect_true(any(grepl("Cask in Batch", apa_parameters(pastes)$Variable)))
})

test_that("logistic mixed models have odds ratios and large-sample tests", {
  skip_if_no_mixed()
  fit <- mixed_imputations(Slow ~ Days + `Hours slept` + (1 | Subject), fit = lme4::glmer, family = binomial)
  tbl <- apa_parameters(fit)
  expect_true("*OR*" %in% colnames(tbl))
  expect_equal(trimws(tbl$Variable[2:4], whitespace = "[\\h\\v]"), c("Constant", "Days", "Hours slept"))
  b <- sapply(fit$analyses, lme4::fixef)
  se <- sapply(fit$analyses, \(m) sqrt(diag(as.matrix(vcov(m)))))
  for (j in 1:3) {
    pooled <- mice::pool.scalar(b[j, ], se[j, ]^2)
    d <- pool_mixed_estimates(mixed_estimates(fit))[j, ]
    expect_equal(c(d$Coefficient, d$SE^2, d$df_error), c(pooled$qbar, pooled$t, pooled$df))
  }
  note <- plain_mixed(apa_note(tbl))
  expect_match(note, "generalized linear mixed model with a binomial family and a logit link", fixed = TRUE)
  expect_no_match(note, "small samples|Kenward")
  expect_false("*OR*" %in% colnames(apa_parameters(fit, exponentiate = FALSE)))
})

test_that("fit statistics are averages across the data sets", {
  skip_if_no_mixed()
  fit <- mixed_imputations(Reaction ~ Days + (1 | Subject))
  tbl <- apa_performance(fit)
  r2 <- sapply(fit$analyses, \(m) unlist(performance::r2(m))[c("R2_marginal.Marginal R2", "R2_conditional.Conditional R2")])
  icc <- mean(sapply(fit$analyses, \(m) performance::icc(m)$ICC_adjusted))
  expect_equal(mixed_num(tbl[["*R*^2^~marginal~"]]), round(mean(r2[1, ]), 2))
  expect_equal(mixed_num(tbl[["*R*^2^~conditional~"]]), round(mean(r2[2, ]), 2))
  expect_equal(mixed_num(tbl$ICC), round(icc, 2))
})

test_that("lists of pooled mixed models test the added fixed effects", {
  skip_if_no_mixed()
  fits <- list(
    mixed_imputations(Reaction ~ Days + (1 | Subject)),
    mixed_imputations(Reaction ~ Days + Half + `Hours slept` + (1 | Subject)),
    mixed_imputations(Reaction ~ Days + Half + `Hours slept` + (Days | Subject))
  )
  tbl <- apa_parameters(fits)
  tests <- grep("^\\*F\\*\\(", tbl[[2]], value = TRUE)
  first <- pool_mixed_estimates(mixed_estimates(fits[[1]]))
  added <- mixed_pooled_wald(mixed_estimates(fits[[2]]), c("Halfb", "`Hours slept`"))
  # (The third model has other random effects, so it has no test)
  expect_length(tests, 2)
  expect_equal(tests[1], sprintf("*F*(1, %.2f)", first$df_error[2]))
  expect_equal(tests[2], sprintf("*F*(2, %.2f)", added$df))
  note <- plain_mixed(apa_note(tbl))
  expect_match(note, "random effects differ from those of the previous model are not tested", fixed = TRUE)
  expect_match(note, "from a model with only a constant and the random effects", fixed = TRUE)
  expect_match(note, "averaged across the imputed data sets", fixed = TRUE)
  expect_equal(lengths(regmatches(note, gregexpr("Random-effect standard deviations", note, fixed = TRUE))), 1)

  comparison <- apa_performance_comparison(fits)
  expect_equal(mixed_num(comparison[["*F*"]][2]), round(added$F, 2))
  expect_true(is.na(comparison[["*F*"]][3]) || trimws(comparison[["*F*"]][3]) == "")
  expect_match(apa_note(comparison), "are not tested")
  expect_true("*R*^2^~conditional~" %in% colnames(comparison))
  columns <- apa_parameters(fits, performance_layout = "columns")
  expect_true("&Delta;*R*^2^~marginal~" %in% colnames(columns))

  # Text agrees with the table
  expect_match(apa_text(tbl, "Model 2"), sprintf("*F*(2, %s)", format(round(added$df, 2))), fixed = TRUE)
  expect_match(apa_text(tbl, "Model 1"), sprintf("*F*(1, %s)", format(round(first$df_error[2], 2))), fixed = TRUE)
  expect_no_match(apa_text(tbl, "Model 3"), "*F*", fixed = TRUE)

  # The tests of a list with only one structure say nothing about random effects
  expect_no_match(apa_note(apa_parameters(fits[1:2])), "are not tested")
  # The same coefficients in both: the square of the t test
  one <- mice_mixed_test(fits[[1]], mixed_imputations(Reaction ~ 1 + (1 | Subject)))
  expect_equal(one$F, first$t[2]^2)
  expect_equal(one$p, first$p[2])
  # Uncorrelated random effects are another structure
  expect_false(same_random_effects(fits[[3]], mixed_imputations(Reaction ~ Days + (Days || Subject))))
})

test_that("tests of several terms need enough imputations", {
  skip_if_no_mixed()
  small <- mixed_imputations(Reaction ~ 1 + (1 | Subject), m = 2)
  large <- mixed_imputations(Reaction ~ Days + Half + (1 | Subject), m = 2)
  expect_warning(comparison <- apa_performance_comparison(small, large), "2 imputations")
  expect_no_match(unlist(comparison), "NA|NaN")
  expect_error(apa_parameters(mice::as.mira(small$analyses[1])), "at least 2")
})

test_that("text, labels, and notes of one pooled mixed model", {
  skip_if_no_mixed()
  fit <- mixed_imputations(Reaction ~ Days + `Hours slept` + (Days | Subject))
  tbl <- apa_parameters(fit, labels = c(Days = "Days awake", Subject = "Person"))
  expect_true(any(grepl("Days awake", tbl$Variable)))
  expect_true(any(grepl("Person", tbl$Variable)))
  d <- pool_mixed_estimates(mixed_estimates(fit))
  expect_match(apa_text(tbl, "Days awake"), sprintf("*t*(%s)", format(round(d$df_error[2], 2))), fixed = TRUE)
  # Random effects, as in the table
  expect_match(apa_text(tbl, "Residual"), "^\\*SD\\*")
  note <- plain_mixed(apa_note(tbl))
  expect_match(note, "Estimates were pooled across 4 imputed data sets with Rubin's rules (Rubin, 1987)", fixed = TRUE)
  expect_match(note, "standard errors and degrees of freedom are Kenward", fixed = TRUE)
  expect_match(note, "standard deviations and correlations are from variances and covariances averaged", fixed = TRUE)
  expect_match(note, "*N* = 180 observations (Person: 18 clusters)", fixed = TRUE)
  expect_no_match(apa_note(tbl, exclude = "methods"), "Rubin")
  expect_no_match(apa_note(tbl, exclude = "n"), "180")
  starred <- apa_parameters(fit, starred = "Coefficient")
  expect_match(starred[["*B*"]][3], "*", fixed = TRUE)
})

test_that("singular fits give warnings, and their fit is averaged with the others", {
  skip_if_no_mixed()
  set.seed(3)
  d <- data.frame(g = rep(1:10, each = 8), x = rnorm(80))
  fit <- mice::as.mira(lapply(1:5, \(i) {
    d$y <- rnorm(80)
    suppressMessages(lme4::lmer(y ~ x + (1 | g), d))
  }))
  singular <- sum(sapply(fit$analyses, lme4::isSingular))
  expect_gt(singular, 0)
  expect_warning(apa_parameters(fit), paste0("Singular.*: ", singular), class = "apa7_mixed_analyses")
  expect_no_warning(tbl <- apa_performance(fit))
  d <- mice_mixed_performance(fit)
  # The ICC of the singular fits, whose only random effect has no variance, is 0
  icc <- sapply(fit$analyses, \(m) {
    v <- as.numeric(lme4::VarCorr(m)$g)
    v / (v + stats::sigma(m)^2)
  })
  expect_equal(d$ICC, mean(icc))
  expect_no_match(unlist(tbl), "NA|NaN")

  local_mocked_bindings(mixed_r2 = \(fit) list(R2_marginal = .1, R2_conditional = NA_real_, ICC = NA_real_))
  expect_warning(tbl <- apa_performance(fit), "could not be computed", class = "apa7_mixed_performance")
  expect_no_match(unlist(tbl), "NA|NaN")
})

test_that("data sets whose models have different coefficients give an error", {
  skip_if_no_mixed()
  fit <- mice::as.mira(list(
    lme4::lmer(Reaction ~ Days + (1 | Subject), lme4::sleepstudy),
    lme4::lmer(Reaction ~ 1 + (1 | Subject), lme4::sleepstudy)
  ))
  expect_error(apa_parameters(fit), "same coefficients")
})

test_that("tests of lists use the ci_method of the coefficients", {
  skip_if_no_mixed()
  fits <- list(
    mixed_imputations(Reaction ~ 1 + (1 | Subject)),
    mixed_imputations(Reaction ~ Days + (1 | Subject))
  )
  df <- summary(mice::pool(fits[[2]]))$df[2]
  for (layout in c("rows", "columns")) {
    tbl <- apa_parameters(fits, ci_method = "mice", performance_layout = layout, performance_parameters = c("R2", "F", "df"))
    expect_true(any(grepl(sprintf("%.2f", df), unlist(tbl), fixed = TRUE)))
  }
  tbl <- apa_parameters(fits, ci_method = "mice")
  expect_true(sprintf("*F*(1, %.2f)", df) %in% tbl[[2]])
  expect_error(apa_parameters(fits, ci_method = "wald"), "ci_method")
})

test_that("CODE-2: errors about pooled mixed models name apa_parameters()", {
  skip_if_no_mixed()
  fit <- mixed_imputations(Reaction ~ Days + (1 | Subject), m = 2)
  errors <- list(
    rlang::catch_cnd(apa_parameters(mice::as.mira(fit$analyses[1])), "error"),
    rlang::catch_cnd(apa_parameters(fit, ci_method = "wald"), "error"),
    rlang::catch_cnd(apa_parameters(list(fit, fit), ci_method = "wald"), "error")
  )
  for (e in errors) {
    expect_match(rlang::call_name(e$call), "^apa_parameters")
  }
})

test_that("models that name an interaction in another order are tested", {
  skip_on_cran()
  set.seed(3)
  d <- data.frame(x = rnorm(80), z = rnorm(80), f = rnorm(80), g = rep(1:10, 8))
  d$y <- d$x * d$z + rnorm(80) + rep(rnorm(10), 8)
  d$x[1:6] <- NA
  imp <- mice::mice(d, m = 3, printFlag = FALSE, seed = 1)
  m1 <- with(imp, lme4::lmer(y ~ x + z + x:z + (1 | g)))
  m2 <- with(imp, lme4::lmer(y ~ z + x + f + x:z + (1 | g)))
  same_order <- with(imp, lme4::lmer(y ~ x + z + f + x:z + (1 | g)))
  expect_equal(mice_mixed_test(m2, m1), mice_mixed_test(same_order, m1), tolerance = 1e-4)
  expect_false(is.na(mice_mixed_test(m2, m1)$F))
})

test_that("comparisons say that the marginal R2 is averaged across the data sets", {
  skip_on_cran()
  column_formats <- the$column_formats
  column_formats$R2@abbreviation <- marginal_r2_definition()
  expect_match(mice_mixed_r2_formats(column_formats)$R2@abbreviation, "averaged across the imputed data sets$")
  column_formats$R2@abbreviation <- "my definition"
  expect_equal(mice_mixed_r2_formats(column_formats)$R2@abbreviation, "my definition")
})

test_that("lists of pooled mixed and other models have the R2 of each", {
  skip_on_cran()
  skip_if_not_installed("mice")
  skip_if_not_installed("lme4")
  skip_if_not_installed("mitml")
  linear <- mixed_imputations(Reaction ~ Days, fit = stats::lm)
  mixed <- mixed_imputations(Reaction ~ Days + (1 | Subject))
  tbl <- apa_performance_comparison(list(linear, mixed))
  r2 <- c("*R*^2^", "*R*^2^~marginal~", "*R*^2^~conditional~")
  expect_equal(colnames(tbl), c("Model", r2))
  note <- plain_mixed(apa_note(tbl))
  expect_match(note, "*R*^2^ = proportion of variance explained, pooled across imputed data sets", fixed = TRUE)
  expect_match(note, "~marginal~ = variance explained by fixed effects, averaged across the imputed data sets", fixed = TRUE)
  expect_true(all(r2 %in% apa_parameters(list(linear, mixed))$Variable))
})
