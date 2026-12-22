library(apa7)
library(testthat)

skip_if_not_installed("marginaleffects", "1.0.0")

# Padding spaces that align values
unpad <- function(x) gsub("[\u2002-\u200a ]", "", x)
# Non-breaking spaces around signs in notes
plain <- function(x) gsub("\u00A0", " ", x)
number <- function(x) as.numeric(gsub("\u2212", "-", unpad(x)))
minus <- "\u2212"
em <- "\u2003"

cars <- transform(
  mtcars,
  cyl = factor(cyl),
  gearbox = c("semi - auto", "manual")[am + 1],
  id = rep(1:8, 4)
)
lm_fit <- function() lm(mpg ~ wt * hp + cyl + gearbox, data = cars)
logit_fit <- function() glm(am ~ wt * vs, family = binomial, data = cars)

test_that("apa_slopes() shows average slopes", {
  slopes <- marginaleffects::avg_slopes(logit_fit())
  result <- apa_slopes(slopes)
  expect_s3_class(result, "apa7_tbl")
  expect_equal(colnames(result), c("Predictor", "Estimate", "*SE*", "95% CI", "*z*", "*p*"))
  expect_equal(result$Predictor, c(paste0("Vs (1 ", minus, " 0)"), "Wt"))
  expect_equal(number(result$Estimate), round(slopes$estimate, 2))
  expect_equal(number(result$`*SE*`), round(slopes$std.error, 2))
  expect_equal(number(result$`*z*`), round(slopes$statistic, 2))
  note <- plain(apa_note(result))
  expect_match(note, "rate of change in the predicted probability of Am per unit of the predictor", fixed = TRUE)
  expect_match(note, "averaged over the 32 observations in the sample.", fixed = TRUE)
  expect_no_match(note, "normal distribution")
})

test_that("slopes with the model's degrees of freedom match apa_slopes() with the model", {
  skip_on_cran()
  skip_if_not_installed("modelbased")
  fit <- lm(mpg ~ wt * hp, data = cars)
  slopes <- marginaleffects::avg_slopes(fit, variables = "wt", df = insight::get_df(fit))
  expect_equal(
    apa_slopes(slopes),
    apa_slopes(fit, trend = "wt", estimate = "average"),
    ignore_attr = TRUE
  )
  expect_no_match(plain(apa_note(apa_slopes(slopes))), "normal distribution")
  # z tests by default, unlike the model's own tests
  expect_match(
    plain(apa_note(apa_slopes(marginaleffects::avg_slopes(fit, variables = "wt")))),
    "Tests and confidence intervals are based on the normal distribution.",
    fixed = TRUE
  )
})

test_that("variables in by and datagrid() label rows and headings", {
  fit <- lm_fit()
  slopes <- marginaleffects::avg_slopes(fit, variables = "wt", by = c("gearbox", "cyl"))
  result <- apa_slopes(slopes)
  expect_equal(colnames(result)[1:2], c("Cyl", "Slope"))
  expect_equal(result$Cyl[c(1, 5)], c("Gearbox: manual", "Gearbox: semi - auto"))
  expect_equal(result$Cyl[2:4], paste0(em, c("4", "6", "8")))
  s <- as.data.frame(slopes)
  expect_equal(number(result$Slope[-c(1, 5)]), round(s$estimate[order(s$gearbox, s$cyl)], 2))

  grid <- marginaleffects::datagrid(model = fit, hp = c(100, 200))
  result <- apa_slopes(marginaleffects::slopes(fit, variables = "wt", newdata = grid))
  expect_equal(result$Hp, c("100", "200"))
  note <- plain(apa_note(result))
  expect_match(note, "Values are slopes of Wt", fixed = TRUE)
  expect_match(note, "at each value of Hp.", fixed = TRUE)
  expect_match(note, "Predictors held constant: Wt = 3.22, Cyl = 8, and Gearbox = semi - auto.", fixed = TRUE)
  expect_no_match(note, "average")
})

test_that("apa_contrasts() shows comparisons of levels, with Cohen's d", {
  fit <- lm_fit()
  comparisons <- marginaleffects::avg_comparisons(fit, variables = list(cyl = "pairwise"))
  result <- apa_contrasts(comparisons)
  expect_equal(result$Cyl, paste("6 - 4", "8 - 4", "8 - 6", sep = "|") |>
    strsplit("|", fixed = TRUE) |> unlist() |> gsub(pattern = "-", replacement = minus))
  expect_equal(number(result$Difference), round(comparisons$estimate, 2))
  expect_equal(number(result$`*d*`), round(comparisons$estimate / sigma(fit), 2))
  expect_match(plain(apa_note(result)), "not adjusted for multiple comparisons", fixed = TRUE)

  # Hyphens in the names of levels are not minus signs
  result <- apa_contrasts(marginaleffects::avg_comparisons(fit, variables = "gearbox"))
  expect_equal(result$Gearbox, paste0("semi - auto ", minus, " manual"))
  # Also when the cases do not have all of the levels
  one_level <- cars[cars$am == 1, ]
  result <- apa_contrasts(marginaleffects::avg_comparisons(fit, variables = "gearbox", newdata = one_level))
  expect_equal(result$Gearbox, paste0("semi - auto ", minus, " manual"))
  expect_match(plain(apa_note(result)), "averaged over the 13 selected cases.", fixed = TRUE)
})

test_that("changes in numeric variables are labeled and defined", {
  fit <- lm_fit()
  result <- apa_contrasts(marginaleffects::avg_comparisons(fit, variables = list(hp = "sd", wt = 2)))
  expect_equal(result$Predictor, c("Hp (+1*SD*)", "Wt (+2)"))
  # No d unless it is asked for
  expect_false("*d*" %in% colnames(result))
  note <- plain(apa_note(result))
  expect_match(note, "+2 = 2-unit increase in the predictor.", fixed = TRUE)
  expect_match(note, "+1*SD* = increase of 1 standard deviation in the predictor", fixed = TRUE)
  expect_no_match(note, "minus the second")

  comparisons <- marginaleffects::avg_comparisons(fit, variables = list(hp = "iqr"))
  result <- apa_contrasts(comparisons)
  expect_equal(result$Hp, paste0("*Q*~3~ ", minus, " *Q*~1~"))
  expect_false("*d*" %in% colnames(result))
  expect_match(plain(apa_note(result)), "first and third quartiles", fixed = TRUE)
  expect_true("*d*" %in% colnames(apa_contrasts(comparisons, effect_size = TRUE)))
})

test_that("crossed comparisons name each variable", {
  comparisons <- marginaleffects::avg_comparisons(lm_fit(), variables = c("cyl", "gearbox"), cross = TRUE)
  result <- apa_contrasts(comparisons)
  expect_equal(result$Contrast[1], paste0("Cyl (6 ", minus, " 4), Gearbox (semi - auto ", minus, " manual)"))
})

test_that("the note names robust standard errors, weights, and the scale", {
  fit <- lm_fit()
  note <- function(...) plain(apa_note(apa_slopes(marginaleffects::avg_slopes(fit, variables = "wt", ...))))
  expect_match(note(vcov = "HC3"), "heteroskedasticity-consistent (HC3)", fixed = TRUE)
  expect_match(note(vcov = ~id), "cluster-robust (clustered by Id)", fixed = TRUE)
  expect_match(note(vcov = vcov(fit)), "user-supplied covariance matrix", fixed = TRUE)
  expect_match(note(wts = "qsec"), "with weights", fixed = TRUE)
  expect_no_match(note(), "Standard errors|weights")
  link <- apa_note(apa_slopes(marginaleffects::avg_slopes(logit_fit(), type = "link")))
  expect_match(plain(link), "Estimates are on the logit scale.", fixed = TRUE)
  # Transformed outcomes are named
  logged <- lm(log(mpg) ~ hp, data = cars)
  expect_match(plain(apa_note(apa_slopes(marginaleffects::avg_slopes(logged)))), "Mpg (log)", fixed = TRUE)
})

test_that("the note describes the outcome of binomial models of counts", {
  counts <- glm(cbind(carb, 10 - carb) ~ wt, family = binomial, data = cars)
  note <- plain(apa_note(apa_slopes(marginaleffects::avg_slopes(counts))))
  expect_match(note, "the predicted probability of Carb per unit of Wt", fixed = TRUE)
})

test_that("labels and column options apply to marginaleffects output", {
  slopes <- marginaleffects::avg_slopes(logit_fit(), conf_level = .9)
  result <- apa_slopes(slopes, labels = c(wt = "Car weight", am = "manual transmission"))
  expect_equal(result$Predictor[2], "Car weight")
  expect_true("90% CI" %in% colnames(result))
  expect_match(plain(apa_note(result)), "predicted probability of manual transmission", fixed = TRUE)
  expect_warning(apa_slopes(slopes, by = "vs"), "ignored")
  # Estimates without standard errors
  no_se <- apa_slopes(marginaleffects::avg_slopes(logit_fit(), vcov = FALSE))
  expect_equal(colnames(no_se), c("Predictor", "Estimate"))
})

test_that("marginaleffects gives wrong standard errors for non-syntactic names, so they stop", {
  spaced <- stats::setNames(mtcars, sub("^wt$", "Car weight", names(mtcars)))
  se <- function(fit) suppressWarnings(as.data.frame(marginaleffects::avg_slopes(fit)))$std.error
  fit <- lm(mpg ~ `Car weight` * hp, data = spaced)
  # When this fails, marginaleffects is fixed, and the error can be removed
  expect_false(isTRUE(all.equal(sort(se(fit)), sort(se(lm(mpg ~ wt * hp, data = mtcars))), tolerance = .01)))
  slopes <- suppressWarnings(marginaleffects::avg_slopes(fit))
  expect_error(apa_slopes(slopes), "wrong standard errors")
})

test_that("unsupported marginaleffects output gives clear errors", {
  fit <- logit_fit()
  slopes <- marginaleffects::avg_slopes(fit)
  expect_error(apa_contrasts(slopes), "apa_slopes")
  expect_error(apa_slopes(marginaleffects::avg_comparisons(fit)), "apa_contrasts")
  expect_error(apa_parameters(slopes), "apa_slopes")
  expect_error(apa_slopes(slopes, johnson_neyman = TRUE), "Johnson-Neyman")
  expect_error(apa_slopes(marginaleffects::slopes(fit)), "each case")
  expect_error(apa_means(marginaleffects::avg_predictions(fit)), "not yet supported")
  expect_error(apa_contrasts(marginaleffects::avg_comparisons(fit, comparison = "ratio")), "not ratios")
  expect_error(apa_slopes(marginaleffects::avg_slopes(fit, slope = "eyex")), "elasticities")
  expect_error(apa_slopes(marginaleffects::avg_slopes(fit, hypothesis = 0.5)), "other than 0")
  expect_error(apa_slopes(marginaleffects::avg_slopes(fit, equivalence = c(-1, 1))), "quivalence")
  simulated <- marginaleffects::inferences(slopes, method = "simulation", R = 50)
  expect_error(apa_slopes(simulated), "inferences")
  survival <- survival::coxph(survival::Surv(time, status) ~ age, data = survival::lung)
  expect_error(apa_slopes(suppressWarnings(marginaleffects::avg_slopes(survival))), "survival")
  skip_if_not_installed("MASS")
  ordinal <- MASS::polr(factor(gear) ~ wt, data = cars, Hess = TRUE)
  expect_error(suppressWarnings(apa_slopes(marginaleffects::avg_slopes(ordinal))), "outcome category")
})
