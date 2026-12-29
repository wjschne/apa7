# Pooled models after multiple imputation (mice package) ----

plain_note <- function(x) gsub(paste0("[", intToUtf8(c(0xA0, 0x2007, 0x2009, 0x202F)), "]"), " ", x)
mice_num <- function(x) {
  x <- sub(intToUtf8(0x2212), "-", x, fixed = TRUE)
  as.numeric(gsub("[^0-9.eE+-]", "", x))
}

mice_imputations <- function() {
  mice::mice(mice::nhanes2, m = 5, seed = 1, printFlag = FALSE)
}

test_that("pooled linear models match mice's pooled estimates and df", {
  skip_if_not_installed("mice")
  imp <- mice_imputations()
  fit <- with(imp, lm(chl ~ age + bmi))
  tbl <- apa_parameters(fit)
  expect_equal(colnames(tbl), c("Variable", "*B*", "*SE*", "*t*", "*df*", "*p*"))
  expect_equal(tbl$Variable, c("Constant", "Age–40-59", "Age–60-99", "Bmi"))
  s <- summary(mice::pool(fit))
  expect_equal(mice_num(tbl[["*B*"]]), round(s$estimate, 2))
  expect_equal(mice_num(tbl[["*SE*"]]), round(s$std.error, 2))
  expect_equal(mice_num(tbl[["*df*"]]), round(s$df, 2))

  note <- plain_note(apa_note(tbl))
  expect_match(note, "Missing values were imputed with mice (van Buuren & Groothuis-Oudshoorn, 2011)", fixed = TRUE)
  expect_match(note, "pooled across 5 imputed data sets with Rubin's rules (Rubin, 1987)", fixed = TRUE)
  expect_match(note, "adjusted for small samples (Barnard & Rubin, 1999)", fixed = TRUE)
  expect_match(note, "*N* = 25.", fixed = TRUE)
  expect_no_match(note, "fraction of missing information", fixed = TRUE)
})

test_that("the fraction of missing information is an optional column", {
  skip_if_not_installed("mice")
  imp <- mice_imputations()
  fit <- with(imp, lm(chl ~ age + bmi))
  tbl <- apa_parameters(fit, predictor_parameters = c("Parameter", "Coefficient", "FMI"))
  expect_equal(colnames(tbl), c("Variable", "*B*", "*FMI*"))
  expect_equal(mice_num(tbl[["*FMI*"]]), round(mice::pool(fit)$pooled$fmi, 2))
  expect_match(plain_note(apa_note(tbl)), "*FMI* = fraction of missing information", fixed = TRUE)
})

test_that("pooled logistic models show odds ratios and name the link", {
  skip_if_not_installed("mice")
  imp <- mice_imputations()
  fit <- with(imp, glm(hyp ~ bmi + chl, family = binomial))
  tbl <- apa_parameters(fit)
  expect_true("*OR*" %in% colnames(tbl))
  s <- summary(mice::pool(fit))
  expect_equal(mice_num(tbl[["*OR*"]][-1]), round(exp(s$estimate[-1]), 2))
  note <- plain_note(apa_note(tbl))
  expect_match(note, "generalized linear model with a binomial family and a logit link", fixed = TRUE)
  expect_match(note, "*OR* = odds ratio", fixed = TRUE)
  expect_false("*OR*" %in% colnames(apa_parameters(fit, exponentiate = FALSE)))
  ci <- apa_parameters(fit, predictor_parameters = c("Parameter", "Exp_Coefficient", "Exp_CI"), ci = .90)
  expect_true("90% CI for *OR*" %in% colnames(ci))
})

test_that("pooled objects (mipo) give the same table", {
  skip_if_not_installed("mice")
  imp <- mice_imputations()
  fit <- with(imp, lm(chl ~ age + bmi))
  tbl <- apa_parameters(fit)
  tbl_pooled <- apa_parameters(mice::pool(fit))
  expect_equal(tbl_pooled[["*B*"]], tbl[["*B*"]])
  expect_equal(tbl_pooled[["*df*"]], tbl[["*df*"]])
  # (Factor levels are formatted only when parameters can find the pooled
  # model by evaluating the pool() call)
  expect_equal(length(tbl_pooled$Variable), length(tbl$Variable))
  note <- plain_note(apa_note(tbl_pooled))
  expect_match(note, "Estimates were pooled across 5 imputed data sets with Rubin's rules (Rubin, 1987) in mice", fixed = TRUE)
  expect_match(note, "*N* = 25.", fixed = TRUE)
})

test_that("unsupported analyses and standardized coefficients give errors", {
  skip_if_not_installed("mice")
  imp <- mice_imputations()
  fit <- with(imp, lm(chl ~ age + bmi))
  expect_error(apa_parameters(fit, predictor_parameters = c("Parameter", "Std_Coefficient")), "not available")
  fit_aov <- with(imp, aov(chl ~ age))
  expect_error(apa_parameters(fit_aov), "only for")
})

test_that("pooled R2 matches mice::pool.r.squared(), and glm analyses give an error", {
  skip_if_not_installed("mice")
  imp <- mice_imputations()
  fit <- with(imp, lm(chl ~ age + bmi))
  perf <- apa_performance(fit)
  expect_equal(ncol(perf), 2)
  expect_equal(mice_num(perf[[1]]), round(mice::pool.r.squared(fit)[1, "est"], 2), ignore_attr = TRUE)
  expect_equal(mice_num(perf[[2]]), round(mice::pool.r.squared(fit, adjusted = TRUE)[1, "est"], 2), ignore_attr = TRUE)
  fit_glm <- with(imp, glm(hyp ~ bmi, family = binomial))
  expect_error(apa_performance(fit_glm), "D1")
})

test_that("pooled models are compared with pooled Wald tests (D1)", {
  skip_on_cran()
  skip_if_not_installed("mice")
  skip_if_not_installed("mitml")
  imp <- mice_imputations()
  f0 <- with(imp, lm(chl ~ age))
  f1 <- with(imp, lm(chl ~ age + bmi))
  d1 <- mice::D1(f1, f0)$result
  cp <- apa_performance_comparison(f0, f1)
  expect_equal(colnames(cp), c("Model", "*R*^2^", "&Delta;*R*^2^", "*F*", "*df*", "*p*"))
  expect_equal(mice_num(cp[["*F*"]][2]), round(unname(d1[1, 1]), 2))
  # The test of one term is the square of its t test
  s <- summary(mice::pool(f1))[4, ]
  expect_equal(unname(d1[1, 1]), s$statistic^2)
  expect_match(cp[["*df*"]][2], sprintf("(1, %.2f)", s$df), fixed = TRUE)
  expect_equal(cp[["*p*"]][2], apa_p(s$p.value), ignore_attr = TRUE)

  # Lists in rows: model 1 is tested against a model with only a constant
  tbl <- apa_parameters(list(f0, f1))
  labels <- tbl[[2]]
  expect_true(any(grepl("^\\*F\\*\\(2, 12\\.29\\)$", labels)))
  expect_true(sprintf("*F*(1, %.2f)", s$df) %in% labels)
  note <- plain_note(apa_note(tbl))
  expect_match(note, "*F* = pooled Wald test (Li et al., 1991) of the change in fit", fixed = TRUE)
  expect_match(note, "pooled across imputed data sets (Harel, 2009)", fixed = TRUE)

  # glm analyses: tests without fit statistics
  g0 <- with(imp, glm(hyp ~ bmi, family = binomial))
  g1 <- with(imp, glm(hyp ~ bmi + chl, family = binomial))
  cp_glm <- apa_performance_comparison(g0, g1)
  expect_equal(colnames(cp_glm), c("Model", "*F*", "*df*", "*p*"))
  tbl_glm <- apa_parameters(list(g0, g1))
  s_glm <- summary(mice::pool(g1))[3, ]
  expect_true(paste0("*F*(1, ", formatC(s_glm$df, format = "f", digits = 2), ")") %in% tbl_glm[[2]])
  expect_false(any(grepl("R*^2^", tbl_glm[[2]], fixed = TRUE)))
})

test_that("terms with spaces are kept (parameters drops them from pooled models)", {
  skip_on_cran()
  skip_if_not_installed("mice")
  skip_if_not_installed("mitml")
  d <- mice::nhanes2
  names(d)[names(d) == "bmi"] <- "body mass"
  imp <- mice::mice(d, m = 5, seed = 1, printFlag = FALSE)
  fit <- with(imp, lm(chl ~ age + `body mass`))
  tbl <- apa_parameters(fit)
  expect_equal(tbl$Variable, c("Constant", "Age–40-59", "Age–60-99", "Body mass"))
  expect_equal(mice_num(tbl[["*B*"]])[4], round(summary(mice::pool(fit))$estimate[4], 2))
  expect_equal(nrow(apa_parameters(list(with(imp, lm(chl ~ age)), fit))), 14)
})

test_that("pooled tests without degrees of freedom are left out with a warning", {
  skip_on_cran()
  skip_if_not_installed("mice")
  set.seed(1)
  imputed <- mice::mice(mice::nhanes2, m = 3, printFlag = FALSE)
  fits <- list(with(imputed, lm(chl ~ bmi)), with(imputed, lm(chl ~ bmi + age)))
  warnings <- character(0)
  tbl <- withCallingHandlers(
    apa_parameters(fits),
    warning = function(w) {
      warnings <<- c(warnings, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  expect_length(warnings, 1)
  expect_match(warnings, "3 imputations")
  # The first model's one term has a test, and the two added terms have none
  tests <- grep("F\\*\\(", tbl[[2]], value = TRUE)
  expect_equal(tests, sprintf("*F*(1, %.2f)", summary(mice::pool(fits[[1]]))$df[2]))
  expect_no_match(tbl[[2]], "NA|NaN")

  expect_warning(comparison <- apa_performance_comparison(fits), "left out")
  expect_no_match(unlist(comparison), "NA|NaN")
})

test_that("the pooled test of one added term agrees with its t test", {
  skip_on_cran()
  skip_if_not_installed("mice")
  skip_if_not_installed("mitml")
  for (m in c(3, 5, 20)) {
    imputed <- mice::mice(mice::nhanes2, m = m, seed = 1, printFlag = FALSE)
    small <- with(imputed, lm(chl ~ age))
    large <- with(imputed, lm(chl ~ age + bmi))
    s <- summary(mice::pool(large))[4, ]
    w <- mice_d1(large, small)
    expect_equal(c(w$F, w$df_diff, w$df, w$p), c(s$statistic^2, 1, s$df, s$p.value))
  }
  # Several terms are tested by mice::D1()
  constant <- with(imputed, lm(chl ~ 1))
  w <- mice_d1(small, constant)
  expect_equal(
    c(w$F, w$df_diff, w$df, w$p),
    unname(mice::D1(small, constant)$result[1, 1:4])
  )
})

test_that("notes do not say that mice imputed the data of as.mira() objects", {
  skip_if_not_installed("mice")
  imp <- mice_imputations()
  fit <- with(imp, lm(chl ~ bmi))
  expect_match(apa_note(apa_parameters(fit)), "Missing values were imputed with mice")
  note <- apa_note(apa_parameters(mice::as.mira(fit$analyses)))
  expect_no_match(note, "imputed with mice")
  expect_match(plain_note(note), "Estimates were pooled across 5 imputed data sets", fixed = TRUE)
})

test_that("comparisons of pooled models give N, and lists of glm analyses have no R2 columns", {
  skip_on_cran()
  skip_if_not_installed("mice")
  imp <- mice::mice(mice::nhanes, m = 3, printFlag = FALSE, seed = 1)
  comparison <- apa_performance_comparison(with(imp, lm(chl ~ age)), with(imp, lm(chl ~ age + bmi)))
  expect_match(gsub("\u00a0", " ", apa_note(comparison)), "*N* = 25.", fixed = TRUE)
  # Analyses of different cases have no N in common
  different <- mice::as.mira(list(lm(mpg ~ wt, mtcars), lm(mpg ~ wt, mtcars[-1, ])))
  expect_null(model_n_sentence(different))

  g1 <- with(imp, glm(I(hyp == 2) ~ bmi, family = binomial))
  g2 <- with(imp, glm(I(hyp == 2) ~ bmi + chl, family = binomial))
  tbl <- suppressWarnings(apa_parameters(list(g1, g2), performance_layout = "columns"))
  expect_false(any(grepl("R*^2^", colnames(tbl), fixed = TRUE)))
})

test_that("arguments that pooled models cannot use give a warning", {
  skip_if_not_installed("mice")
  fit <- with(mice_imputations(), lm(bmi ~ age))
  usual <- apa_parameters(fit)
  expect_warning(tbl <- apa_parameters(fit, vcov = "HC3"), "`vcov` is ignored for <mira> models")
  expect_equal(tbl, usual, ignore_attr = TRUE)
  expect_warning(apa_parameters(mice::pool(fit), vcov = "HC3"), "`vcov` is ignored for <mipo> models")
  expect_warning(apa_parameters(fit, standardize = "refit"), "`standardize` is ignored for pooled models")
})

test_that("pooled models can be in a list with other models", {
  skip_on_cran()
  skip_if_not_installed("mice")
  fit <- with(mice_imputations(), lm(bmi ~ age))
  models <- list(Complete = lm(bmi ~ age, data = mice::nhanes2), Imputed = fit)
  tbl <- apa_parameters(models)
  r2 <- mice_num(tbl[["*B*"]][grepl("*R*^2^", tbl[[2]], fixed = TRUE)])
  expect_equal(r2, unname(round(c(summary(models[[1]])$r.squared, mice::pool.r.squared(fit)[1, "est"]), 2)))
  # The note says which model was pooled
  note <- plain_note(apa_note(tbl))
  expect_match(note, "Imputed: Missing values were imputed with mice", fixed = TRUE)
  expect_match(note, "the models are of different kinds", fixed = TRUE)
  expect_equal(nrow(apa_performance_comparison(models)), 2)

  logistic <- with(mice_imputations(), glm(hyp ~ bmi, family = binomial))
  note <- plain_note(apa_note(apa_parameters(list(A = fit, B = logistic))))
  expect_match(note, "B: Each imputed data set was analyzed with a generalized linear model", fixed = TRUE)
  expect_no_match(note, "(A|B|A and B): Missing values were imputed")
})

test_that("pooled models without a table have a clear error", {
  skip_if_not_installed("mice")
  one <- suppressWarnings(mice::mice(mice::nhanes2, m = 1, seed = 1, printFlag = FALSE))
  expect_error(apa_parameters(with(one, lm(bmi ~ age))), "at least 2 imputed data sets, not 1")
  fit <- with(mice_imputations(), lm(bmi ~ age))
  expect_error(apa_means(fit, by = "age"), "apa_means(emmeans::emmeans(fit, ~ group))", fixed = TRUE)
  expect_error(apa_contrasts(fit, contrast = "age"), "emmeans pools the estimates", fixed = TRUE)
  expect_error(apa_slopes(fit, trend = "age"), "marginaleffects pools the estimates", fixed = TRUE)
})

test_that("pooled objects name factor levels that have a colon", {
  skip_if_not_installed("mice")
  d <- mice::nhanes2
  levels(d$age) <- c("Low", "No: other", "10%")
  fit <- with(mice::mice(d, m = 2, seed = 1, printFlag = FALSE), lm(bmi ~ age))
  pooled <- mice::pool(fit)
  expect_equal(apa_parameters(pooled)$Variable, apa_parameters(fit)$Variable)
})
