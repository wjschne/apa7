# Warnings about arguments and columns that do not exist

fit <- lm(mpg ~ wt + hp, data = mtcars)

test_that("unknown arguments of apa_parameters() give a warning", {
  expect_warning(apa_parameters(fit, stars = TRUE), class = "apa7_unknown_argument")
  expect_warning(apa_parameters(fit, stars = TRUE), "no argument `stars`, so it was ignored")
  expect_warning(apa_parameters(fit, stars = TRUE), "Did you mean `starred`?", fixed = TRUE)
  expect_warning(
    apa_parameters(fit, predictor_labels = "a", digits = 3),
    "`predictor_labels` or `digits`, so they were ignored"
  )
  expect_warning(apa_parameters(fit, predictor_labels = "a"), "Did you mean `labels`?", fixed = TRUE)
  expect_warning(apa_parameters(fit, digits = 3), "apa7_defaults(accuracy = .001)", fixed = TRUE)
  expect_warning(apa_parameters(fit, note = TRUE), "apa_flextable(note = TRUE)", fixed = TRUE)
  # The table is the one without the argument
  expect_equal(suppressWarnings(apa_parameters(fit, stars = TRUE)), apa_parameters(fit))
})

test_that("one warning is given, whatever apa7 calls itself", {
  count <- function(code) {
    n <- 0
    withCallingHandlers(code, apa7_unknown_argument = \(w) {
      n <<- n + 1
      rlang::cnd_muffle(w)
    })
    n
  }
  expect_equal(count(apa_parameters(list(lm(mpg ~ wt, mtcars), fit), stars = TRUE)), 1)
  # In a pipe, the first function runs inside the second
  expect_equal(count(apa_parameters(fit, stars = TRUE) |> apa_note()), 1)
  expect_equal(
    count(apa_parameters(fit, stars = TRUE, predictor_headings = list(Car = "wt"))),
    1
  )
})

test_that("arguments that are passed on give no warning", {
  expect_no_warning(apa_parameters(fit, ci = .9, vcov = "HC3"))
  expect_no_warning(apa_parameters(fit, exponentiate = FALSE, p_adjust = "holm"))
  expect_no_warning(apa_htest(mtcars, mpg ~ am, alternative = "less"))
  skip_if_not_installed("correlation")
  expect_no_warning(apa_cor(mtcars[1:3], winsorize = .1))
  expect_no_warning(apa_cor(mtcars[1:3], partial = TRUE, alternative = "less"))
})

test_that("unknown arguments of other table functions give a warning", {
  expect_warning(apa_htest(mtcars, mpg ~ am, effectsize = "g"), "Did you mean `effect_size`?", fixed = TRUE)
  skip_if_not_installed("performance")
  expect_warning(apa_collinearity(fit, flags = 3), "Did you mean `flag`?", fixed = TRUE)
  skip_if_not_installed("correlation")
  expect_warning(apa_cor(mtcars[1:3], stars = TRUE), "`apa_cor()` has no argument `stars`", fixed = TRUE)
})

test_that("apa_contrasts() does not leave `adjust` unnoticed", {
  skip_on_cran()
  skip_if_not_installed("modelbased")
  skip_if_not_installed("marginaleffects")
  fit_breaks <- aov(breaks ~ tension, data = warpbreaks)
  # The p-values are not adjusted, so this must not pass silently
  expect_warning(
    apa_contrasts(fit_breaks, contrast = "tension", adjust = "tukey"),
    "Did you mean `p_adjust`?",
    fixed = TRUE
  )
  expect_warning(apa_means(fit_breaks, by = "tension", star = TRUE), "no argument `star`")
  expect_no_warning(apa_contrasts(fit_breaks, contrast = "tension", p_adjust = "tukey", ci = .9))
})

test_that("apa_anova() warns when a method would ignore an argument", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  skip_if_not_installed("lmerTest")
  fit_mixed <- lme4::lmer(Reaction ~ Days + (1 | Subject), data = lme4::sleepstudy)
  expect_warning(apa_anova(fit_mixed, stars = TRUE), "`apa_anova()` has no argument `stars`", fixed = TRUE)
})

test_that("apa_performance_comparison() names arguments it does not have", {
  smaller <- lm(mpg ~ wt, data = mtcars)
  expect_error(apa_performance_comparison(smaller, fit, metric = "R2"), "no argument `metric`")
  expect_error(apa_performance_comparison(smaller, fit, metric = "R2"), "Did you mean `metrics`?", fixed = TRUE)
})

test_that("unknown columns and fit statistics give a warning", {
  expect_warning(
    apa_parameters(fit, predictor_parameters = c("Parameter", "Coefficient", "SEE")),
    "There is no column named \"SEE\"",
    class = "apa7_unknown_column"
  )
  expect_warning(
    apa_parameters(fit, predictor_parameters = c("Parameter", "Coeficient")),
    "Did you mean \"Coefficient\"?",
    fixed = TRUE
  )
  expect_warning(apa_parameters(fit, starred = "pp"), "in `starred`")
  expect_warning(apa_anova(fit, anova_parameters = c("Parameter", "F", "pvalue")), "in `anova_parameters`")
  expect_warning(apa_performance(fit, metrics = c("R2", "AICcc")), "no fit statistic named \"AICcc\"")
  expect_warning(
    apa_performance_comparison(lm(mpg ~ wt, mtcars), fit, metrics = c("R2", "xx")),
    "no fit statistic named \"xx\""
  )
  expect_warning(
    apa_parameters(list(lm(mpg ~ wt, mtcars), fit), performance_parameters = c("R2", "xx")),
    "in `performance_parameters`"
  )
})

test_that("columns that only some models have give no warning", {
  # Linear models have no z
  expect_no_warning(apa_parameters(fit, predictor_parameters = c("Parameter", "Coefficient", "z", "p")))
  # A column with a format of the user's own
  my_formats <- column_formats()
  my_formats$mine <- column_format(name = "mine", header = "Mine")
  expect_no_warning(
    apa_parameters(fit, predictor_parameters = c("Parameter", "mine"), column_formats = my_formats)
  )
})

test_that("ci must be one number", {
  fit <- lm(mpg ~ wt, data = mtcars)
  expect_error(
    apa_parameters(fit, predictor_parameters = c("Parameter", "CI"), ci = c(.8, .95)),
    "`ci` must be a single number between 0 and 1"
  )
  expect_error(apa_parameters(fit, ci = 95), "`ci` must be a single number between 0 and 1")
})

test_that("arguments of other packages' methods are not checked", {
  # (A method outside the namespace of apa7, as in another package)
  method <- \(fit, ..., outcome = "none") outcome
  environment(method) <- new.env(parent = globalenv())
  registerS3method("apa_parameters", "outside_model", method, envir = asNamespace("apa7"))
  withr::defer(rm("apa_parameters.outside_model", envir = asNamespace("apa7")[[".__S3MethodsTable__."]]))
  x <- structure(list(), class = "outside_model")
  expect_no_warning(result <- apa_parameters(x, outcome = "Reading"))
  expect_equal(result, "Reading")
  # The class that has the method counts, not the first class
  class(x) <- c("other", "outside_model")
  expect_no_warning(apa_parameters(x, outcome = "Reading"))
  expect_warning(apa_parameters(fit, outcome = "Reading"), class = "apa7_unknown_argument")
})

test_that("digits gives a warning in tables of means, contrasts, and slopes", {
  skip_on_cran()
  skip_if_not_installed("modelbased")
  skip_if_not_installed("marginaleffects")
  groups <- lm(Sepal.Length ~ Petal.Width * Species, data = iris)
  hint <- "apa7_defaults(accuracy = .001)"
  expect_warning(apa_means(groups, by = "Species", digits = 4), hint, fixed = TRUE)
  expect_warning(apa_contrasts(groups, contrast = "Species", digits = 4), hint, fixed = TRUE)
  expect_warning(apa_slopes(groups, trend = "Petal.Width", by = "Species", digits = 4), hint, fixed = TRUE)
})

test_that("the headers of coefficients are not the names of their columns", {
  for (b in c("B", "b")) {
    expect_warning(apa_parameters(fit, predictor_parameters = c(b, "p")), "Did you mean \"Coefficient\"?", fixed = TRUE)
  }
  for (beta in c("beta", "Beta")) {
    expect_warning(apa_parameters(fit, predictor_parameters = c("Coefficient", beta)), "Did you mean \"Std_Coefficient\"?", fixed = TRUE)
  }
})

test_that("a table without any of the columns asked for gives a warning", {
  expect_warning(tbl <- apa_parameters(fit, predictor_parameters = "z"), class = "apa7_no_columns")
  expect_equal(colnames(tbl), "Variable")
  expect_no_warning(apa_parameters(fit, predictor_parameters = "Parameter"))
  expect_no_warning(apa_parameters(fit, predictor_parameters = c("Coefficient", "z")))
  # Fit statistics have no column to go in
  expect_error(apa_parameters(list(fit, fit), predictor_parameters = "z"), "none of the columns")
  expect_warning(
    apa_parameters(list(fit, fit), predictor_parameters = "z", performance_parameters = NA),
    class = "apa7_no_columns"
  )
})
