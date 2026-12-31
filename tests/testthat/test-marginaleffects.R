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
  skip_on_cran()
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
  skip_on_cran()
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
  skip_on_cran()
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
  skip_on_cran()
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
  skip_on_cran()
  spaced <- stats::setNames(mtcars, sub("^wt$", "Car weight", names(mtcars)))
  se <- function(fit) suppressWarnings(as.data.frame(marginaleffects::avg_slopes(fit)))$std.error
  fit <- lm(mpg ~ `Car weight` * hp, data = spaced)
  # When this fails, marginaleffects is fixed, and the error can be removed
  expect_false(isTRUE(all.equal(sort(se(fit)), sort(se(lm(mpg ~ wt * hp, data = mtcars))), tolerance = .01)))
  slopes <- suppressWarnings(marginaleffects::avg_slopes(fit))
  expect_error(apa_slopes(slopes), "wrong standard errors")
  predictions <- suppressWarnings(marginaleffects::avg_predictions(fit, by = "cyl"))
  expect_error(apa_means(predictions), "wrong standard errors")
})

test_that("unsupported marginaleffects output gives clear errors", {
  skip_on_cran()
  fit <- logit_fit()
  slopes <- marginaleffects::avg_slopes(fit)
  expect_error(apa_contrasts(slopes), "apa_slopes")
  expect_error(apa_slopes(marginaleffects::avg_comparisons(fit)), "apa_contrasts")
  expect_error(apa_parameters(slopes), "apa_slopes")
  expect_error(apa_slopes(slopes, johnson_neyman = TRUE), "Johnson-Neyman")
  expect_error(apa_slopes(marginaleffects::slopes(fit)), "each case")
  predictions <- marginaleffects::avg_predictions(fit, by = "vs")
  expect_error(apa_slopes(predictions), "apa_means")
  expect_error(apa_means(marginaleffects::avg_predictions(fit, by = "vs", hypothesis = ~pairwise)), "apa_contrasts")
  expect_error(apa_means(marginaleffects::hypotheses(predictions, multcomp = "holm")), "against 0")
  expect_error(apa_contrasts(marginaleffects::hypotheses(fit, joint = TRUE)), "Joint tests")
  expect_error(apa_parameters(predictions), "apa_means")
  expect_error(apa_means(marginaleffects::predictions(fit)), "each case")
  expect_error(apa_contrasts(marginaleffects::avg_comparisons(fit, comparison = "lift")), "not elasticities")
  expect_error(apa_slopes(marginaleffects::avg_slopes(fit, slope = "eyex")), "elasticities")
  expect_error(apa_slopes(marginaleffects::avg_slopes(fit, hypothesis = 0.5)), "other than 0")
  expect_error(apa_slopes(marginaleffects::avg_slopes(fit, equivalence = c(-1, 1))), "quivalence")
  simulated <- marginaleffects::inferences(slopes, method = "simulation", R = 50)
  expect_error(apa_slopes(simulated), "inferences")
  survival <- survival::coxph(survival::Surv(time, status) ~ age, data = survival::lung)
  expect_error(apa_slopes(suppressWarnings(marginaleffects::avg_slopes(survival))), "survival")
  several <- lm(cbind(mpg, hp) ~ wt, data = mtcars)
  expect_error(apa_slopes(marginaleffects::avg_slopes(several)), "several outcomes")
})

# Predictions ----

test_that("apa_means() shows average predictions", {
  fit <- logit_fit()
  predictions <- marginaleffects::avg_predictions(fit, by = "vs")
  result <- apa_means(predictions)
  expect_equal(colnames(result), c("Vs", "Probability", "*SE*", "95% CI"))
  expect_equal(result$Vs, c("0", "1"))
  expect_equal(number(result$Probability), round(predictions$estimate, 2))
  note <- plain(apa_note(result))
  expect_match(note, "Values are average predicted probabilities of Am.", fixed = TRUE)
  expect_match(note, "the 32 observations in the sample, separately for each value of Vs.", fixed = TRUE)

  overall <- apa_means(marginaleffects::avg_predictions(lm_fit()))
  expect_equal(overall$Prediction, "Overall")
  expect_equal(number(overall$`*M*`), round(mean(cars$mpg), 2))
  expect_match(plain(apa_note(overall)), "*M* = predicted mean", fixed = TRUE)
})

test_that("counterfactual predictions count each case once", {
  result <- apa_means(marginaleffects::avg_predictions(logit_fit(), variables = "vs"))
  expect_match(
    plain(apa_note(result)),
    "Each case was given each value of Vs, and predictions were averaged over the 32 observations in the sample.",
    fixed = TRUE
  )
})

test_that("predictions at chosen values are back-transformed, without standard errors", {
  fit <- logit_fit()
  grid <- marginaleffects::datagrid(model = fit, wt = c(2, 3), vs = 0:1)
  predictions <- marginaleffects::predictions(fit, newdata = grid)
  result <- apa_means(predictions)
  expect_equal(colnames(result), c("Vs", "Probability", "95% CI"))
  expect_equal(result$Vs, c("Wt = 2", paste0(em, 0:1), "Wt = 3", paste0(em, 0:1)))
  expect_equal(number(result$Probability[-c(1, 4)]), round(predictions$estimate, 2))
  expect_match(plain(apa_note(result)), "back-transformed from the logit scale", fixed = TRUE)
})

test_that("predictions for one typical case are shown", {
  result <- apa_means(marginaleffects::predictions(lm_fit(), newdata = "mean"))
  expect_equal(result$Prediction, "Overall")
  expect_match(plain(apa_note(result)), "Predictors held constant: Wt = 3.22", fixed = TRUE)
})

test_that("rows that marginaleffects adds for missing levels are not counted", {
  four <- cars[cars$cyl == "4", ]
  result <- apa_means(marginaleffects::avg_predictions(lm_fit(), newdata = four))
  expect_match(plain(apa_note(result)), "averaged over the 11 selected cases.", fixed = TRUE)
})

# Tests of hypotheses ----

test_that("apa_contrasts() shows differences between predictions", {
  fit <- lm_fit()
  pairs <- marginaleffects::avg_predictions(fit, by = "cyl", hypothesis = ~pairwise)
  result <- apa_contrasts(pairs)
  expect_equal(colnames(result)[1:2], c("Cyl", "Difference"))
  expect_equal(result$Cyl, paste0(c(6, 8, 8), " ", minus, " ", c(4, 4, 6)))
  expect_equal(number(result$Difference), round(pairs$estimate, 2))
  expect_match(
    plain(apa_note(result)),
    "Values are differences (the first minus the second) between average predicted values of Mpg.",
    fixed = TRUE
  )
  # hypotheses() labels the rows (b2) - (b1), and so on
  tested <- marginaleffects::hypotheses(marginaleffects::avg_predictions(fit, by = "cyl"), ~pairwise)
  expect_equal(apa_contrasts(tested), result, ignore_attr = TRUE)
})

test_that("differences within groups and between combinations are labeled", {
  fit <- lm_fit()
  grouped <- marginaleffects::avg_predictions(fit, by = c("cyl", "vs"), hypothesis = ~ sequential | vs)
  result <- apa_contrasts(grouped)
  expect_equal(result$Cyl[1:2], c("Vs = 0", paste0(em, "6 ", minus, " 4")))
  predictions <- marginaleffects::avg_predictions(fit, by = c("cyl", "vs"))
  result <- apa_contrasts(marginaleffects::hypotheses(predictions, ~pairwise))
  expect_equal(result$Contrast[1], paste0("(4, 1) ", minus, " (4, 0)"))
  expect_equal(nrow(result), 10)
  expect_match(plain(apa_note(result)), "those of Cyl and Vs, in that order.", fixed = TRUE)
})

test_that("adjusted tests keep the labels of the estimates", {
  skip_on_cran()
  fit <- lm_fit()
  # hypotheses() alters the object it is given, so each test has its own
  compare <- function() {
    marginaleffects::avg_comparisons(fit, variables = list(cyl = "pairwise"), vcov = "HC3")
  }
  comparisons <- compare()
  holm <- marginaleffects::hypotheses(comparisons, multcomp = "holm")
  result <- apa_contrasts(holm)
  expect_equal(result$Cyl, apa_contrasts(comparisons)$Cyl)
  expect_equal(number(result$Difference), round(comparisons$estimate, 2))
  note <- plain(apa_note(result))
  expect_match(note, "adjusted for multiple comparisons with Holm's method", fixed = TRUE)
  expect_match(note, "Confidence intervals are simultaneous", fixed = TRUE)
  expect_match(note, "HC3", fixed = TRUE)
  expect_no_match(note, "not adjusted for multiple comparisons")
  expect_match(note, "Confidence intervals for *d* are not adjusted.", fixed = TRUE)

  bonferroni <- marginaleffects::hypotheses(compare(), multcomp = "bonferroni")
  expect_match(plain(apa_note(apa_contrasts(bonferroni))), "adjusted with the same method", fixed = TRUE)
  pairs <- marginaleffects::avg_predictions(fit, by = "cyl", hypothesis = ~pairwise)
  result <- apa_contrasts(marginaleffects::hypotheses(pairs, multcomp = "holm"))
  expect_equal(result$Cyl, apa_contrasts(pairs)$Cyl)
  slopes <- marginaleffects::avg_slopes(logit_fit())
  result <- apa_slopes(marginaleffects::hypotheses(slopes, multcomp = "holm"))
  # hypotheses() removes the class of the object it was given
  expect_equal(result$Predictor, apa_slopes(slopes)$Predictor)
  expect_error(apa_contrasts(slopes), "apa_slopes")
})

test_that("equations name the estimates that they count", {
  withr::local_options(marginaleffects_safe = FALSE)
  fit <- lm_fit()
  predictions <- marginaleffects::avg_predictions(fit, by = "cyl")
  result <- apa_contrasts(marginaleffects::hypotheses(predictions, c("b1 = b2", "b1 - 20 = 0")))
  expect_equal(result$Hypothesis, c("Cyl 4 = Cyl 6", paste0("Cyl 4 ", minus, " 20 = 0")))
  expect_match(plain(apa_note(result)), "left side of each equation minus the right side", fixed = TRUE)
  # Without the estimates, the equation is shown as written, with a warning
  counted <- marginaleffects::avg_predictions(fit, by = "cyl", hypothesis = "b1 = b2")
  expect_warning(result <- apa_contrasts(counted), "Name the hypotheses")
  expect_equal(result$Hypothesis, "b1 = b2")
  named <- marginaleffects::avg_predictions(fit, by = "cyl", hypothesis = c("Four vs. six" = "b1 = b2"))
  expect_no_warning(result <- apa_contrasts(named))
  expect_equal(result$Hypothesis, "Four vs. six")
})

test_that("tests of coefficients and of slopes are described", {
  skip_on_cran()
  result <- apa_contrasts(marginaleffects::hypotheses(lm_fit(), "wt = hp"))
  expect_equal(result$Hypothesis, "wt = hp")
  expect_match(plain(apa_note(result)), "computed from the model's coefficients", fixed = TRUE)
  coefficients <- marginaleffects::hypotheses(logit_fit(), multcomp = "holm")
  result <- apa_contrasts(coefficients)
  expect_equal(number(result$Estimate), round(unname(coef(logit_fit())), 2))
  expect_match(plain(apa_note(result)), "on the logit scale", fixed = TRUE)
  slopes <- marginaleffects::avg_slopes(logit_fit(), variables = "wt", by = "vs", hypothesis = ~pairwise)
  # Differences between slopes can exceed 1, so they keep leading zeros
  expect_match(apa_contrasts(slopes)$Difference, "0.", fixed = TRUE)
  expect_match(plain(apa_note(apa_contrasts(slopes))), "between average slopes of Wt", fixed = TRUE)
})

test_that("notes are right when arguments are variables", {
  skip_on_cran()
  # marginaleffects keeps the names of the variables, not their values
  fit <- lm_fit()
  variable <- "gearbox"
  result <- apa_means(marginaleffects::avg_predictions(fit, variables = variable))
  expect_match(
    plain(apa_note(result)),
    "Each case was given each value of Gearbox, and predictions were averaged over the 32 observations in the sample.",
    fixed = TRUE
  )
  slopes_with <- function(newdata = NULL) {
    marginaleffects::avg_slopes(fit, variables = "wt", newdata = newdata)
  }
  expect_match(plain(apa_note(apa_slopes(slopes_with()))), "the 32 observations in the sample", fixed = TRUE)
  expect_match(plain(apa_note(apa_slopes(slopes_with(cars)))), "the 32 observations in the sample", fixed = TRUE)
  expect_match(plain(apa_note(apa_slopes(slopes_with(cars[1:9, ])))), "the 9 selected cases", fixed = TRUE)
  typical <- "mean"
  result <- apa_slopes(marginaleffects::slopes(fit, variables = "wt", newdata = typical))
  expect_match(plain(apa_note(result)), "Predictors held constant", fixed = TRUE)
  compare_with <- function(transform = NULL) {
    marginaleffects::avg_comparisons(fit, variables = "gearbox", transform = transform)
  }
  expect_s3_class(apa_contrasts(compare_with()), "apa7_tbl")
  expect_error(apa_contrasts(compare_with("exp")), "transformed")

  adjust_with <- function(method) {
    pairs <- marginaleffects::avg_predictions(fit, by = "cyl", hypothesis = ~pairwise)
    marginaleffects::hypotheses(pairs, multcomp = method)
  }
  expect_warning(result <- apa_contrasts(adjust_with("holm")), "cannot name the adjustment")
  expect_match(plain(apa_note(result)), "*p*-values are adjusted for multiple comparisons.", fixed = TRUE)
  expect_no_warning(result <- apa_contrasts(adjust_with(FALSE)))
  expect_match(plain(apa_note(result)), "not adjusted for multiple comparisons", fixed = TRUE)
})

# Ratios ----

ratios <- function(fit, ..., comparison = "lnratioavg", transform = "exp") {
  # marginaleffects stores the transformation as it is written in the call
  eval(bquote(marginaleffects::avg_comparisons(fit, ..., comparison = comparison, transform = .(transform))))
}

test_that("apa_contrasts() shows risk ratios with tests of whether they differ from 1", {
  skip_on_cran()
  fit <- glm(vs ~ wt + am, family = binomial, data = mtcars)
  result <- apa_contrasts(ratios(fit, variables = "am"))
  expect_equal(colnames(result), c("Am", "*RR*", "95% CI", "*p*"))
  expect_equal(result$Am, "1 / 0")
  p <- vapply(0:1, \(value) mean(predict(fit, transform(mtcars, am = value), type = "response")), numeric(1))
  expect_equal(number(result$`*RR*`), round(p[2] / p[1], 2))
  note <- plain(apa_note(result))
  expect_match(note, "Values are ratios of average predicted probabilities of Vs (the first value divided by the second).", fixed = TRUE)
  expect_match(note, "the 32 observations in the sample, before the ratios were computed.", fixed = TRUE)
  expect_match(note, "back-transformed from the log scale, on which the tests were done.", fixed = TRUE)
  expect_match(note, "*RR* = risk ratio", fixed = TRUE)

  several <- apa_contrasts(ratios(fit))
  expect_setequal(several$Predictor, c("Am (1 / 0)", "Wt (+1)"))
  sds <- apa_contrasts(ratios(fit, variables = list(wt = "sd")))
  expect_equal(sds$Wt, "+1*SD*")
  quartiles <- apa_contrasts(ratios(fit, variables = list(wt = "iqr")))
  expect_equal(quartiles$Wt, "*Q*~3~ / *Q*~1~")
  # Not probabilities
  means <- apa_contrasts(ratios(lm(mpg ~ cyl, data = transform(mtcars, cyl = factor(cyl)))))
  expect_true("Ratio" %in% colnames(means))
  expect_false("*d*" %in% colnames(means))
})

test_that("a slash in the name of a level is not a division", {
  slash <- transform(mtcars, k = c("a / b", "c")[am + 1])
  expect_equal(apa_contrasts(ratios(lm(mpg ~ k, data = slash)))$K, "c / (a / b)")
})

test_that("apa_contrasts() shows odds ratios", {
  fit <- glm(vs ~ wt + am, family = binomial, data = mtcars)
  p <- vapply(0:1, \(value) mean(predict(fit, transform(mtcars, am = value), type = "response")), numeric(1))
  marginal <- apa_contrasts(ratios(fit, variables = "am", comparison = "lnoravg"))
  expect_equal(number(marginal$`*OR*`), round((p[2] / (1 - p[2])) / (p[1] / (1 - p[1])), 2))
  expect_match(plain(apa_note(marginal)), "computed from average predicted probabilities of Vs", fixed = TRUE)

  # On the link scale, they are those of the coefficients
  small <- glm(vs ~ qsec, family = binomial, data = mtcars)
  conditional <- apa_contrasts(marginaleffects::avg_comparisons(small, type = "link", transform = "exp"))
  expect_equal(number(conditional$`*OR*`), round(exp(coef(small)[["qsec"]]), 2))
  expect_match(plain(apa_note(conditional)), "computed from average differences in the logit", fixed = TRUE)
})

test_that("tests of whether ratios are 0 are not shown", {
  skip_on_cran()
  fit <- glm(vs ~ wt + am, family = binomial, data = mtcars)
  ratio <- \(...) marginaleffects::avg_comparisons(fit, variables = "am", comparison = "ratio", ...)
  # When this fails, marginaleffects tests ratios against 1
  expect_equal(marginaleffects::components(ratio(), "hypothesis_null"), 0)
  expect_warning(result <- apa_contrasts(ratio()), "compare the ratios with 0")
  expect_equal(colnames(result), c("Am", "*RR*", "*SE*", "95% CI"))
  expect_no_match(plain(apa_note(result)), "Tests")
  expect_no_warning(against_1 <- apa_contrasts(ratio(hypothesis = 1)))
  expect_true("*p*" %in% colnames(against_1))
  expect_match(plain(apa_note(against_1)), "Tests are of whether the ratios differ from 1.", fixed = TRUE)

  # Adjusted tests are also of whether they are 0
  adjusted <- marginaleffects::hypotheses(ratios(fit), multcomp = "holm")
  expect_error(apa_contrasts(adjusted), "with 0 rather than with 1")
  expect_error(apa_contrasts(ratios(fit, hypothesis = 1)), "logarithms")
})

test_that("only exponentiated log ratios are ratios", {
  fit <- glm(vs ~ wt + am, family = binomial, data = mtcars)
  shown <- apa_contrasts(ratios(fit))
  expect_equal(apa_contrasts(ratios(fit, transform = quote(\(x) exp(x))))$`*RR*`, shown$`*RR*`)
  expect_error(apa_contrasts(ratios(fit, transform = quote(\(x) 10^x))), "other transformed estimates")
  expect_error(apa_contrasts(ratios(fit, transform = NULL)), "transform = \"exp\"", fixed = TRUE)
  other <- \(x) 10^x
  unknown <- marginaleffects::avg_comparisons(fit, comparison = "lnratioavg", transform = other)
  expect_error(apa_contrasts(unknown), "Cannot tell how")
  # A function that has the name of another
  exp <- \(x) 1 + x^2
  misnamed <- marginaleffects::avg_comparisons(fit, comparison = "lnratioavg", transform = exp)
  expect_error(apa_contrasts(misnamed), "other transformed estimates")
})

test_that("apa_contrasts() shows ratios of predictions", {
  fit <- lm(mpg ~ factor(cyl), data = mtcars)
  predictions <- marginaleffects::avg_predictions(fit, by = "cyl")
  # formula.tools (which logistf loads) changes as.character() of formulas, and
  # marginaleffects then tests these ratios against 0, so apa7 leaves out the tests
  against_0 <- length(as.character(ratio ~ pairwise)) == 1
  ratios <- marginaleffects::hypotheses(predictions, ratio ~ pairwise)
  if (against_0) {
    expect_warning(result <- apa_contrasts(ratios), "compare the ratios with 0")
  } else {
    result <- apa_contrasts(ratios)
  }
  expect_equal(result$Cyl, c("6 / 4", "8 / 4", "8 / 6"))
  means <- tapply(mtcars$mpg, mtcars$cyl, mean)
  expect_equal(number(result$Ratio), round(unname(c(means[2] / means[1], means[3] / means[1], means[3] / means[2])), 2))
  note <- plain(apa_note(result))
  expect_match(note, "Values are ratios (the first divided by the second) of average predicted values of Mpg.", fixed = TRUE)
  adjusted <- marginaleffects::hypotheses(predictions, ratio ~ pairwise, multcomp = "holm")
  if (against_0) {
    expect_false("*p*" %in% colnames(result))
    expect_error(apa_contrasts(adjusted), "compare the ratios with 0")
  } else {
    expect_match(note, "differ from 1", fixed = TRUE)
    expect_match(plain(apa_note(apa_contrasts(adjusted))), "Holm", fixed = TRUE)
  }
})

# Outcome categories ----

categories_data <- function() {
  set.seed(1)
  n <- 300
  d <- data.frame(x = rnorm(n), g = factor(sample(c("a", "b"), n, TRUE)))
  d$rating <- cut(d$x + (d$g == "b") + rlogis(n), c(-Inf, -.5, 1.5, Inf), labels = c("low", "mid", "high"))
  d
}

test_that("estimates for each category of an ordinal outcome are labeled", {
  skip_on_cran()
  skip_if_not_installed("MASS")
  d <- categories_data()
  # update() needs the data by name
  fit <- eval(bquote(MASS::polr(rating ~ x + g, data = .(d), Hess = TRUE)))
  overall <- apa_means(marginaleffects::avg_predictions(fit))
  expect_equal(colnames(overall)[1:2], c("Rating", "Probability"))
  expect_equal(overall$Rating, c("low", "mid", "high"))
  p <- colMeans(predict(fit, d, type = "probs"))
  expect_equal(number(overall$Probability), unname(round(p, 2)))
  expect_match(plain(apa_note(overall)), "average predicted probabilities of each category of Rating.", fixed = TRUE)

  by_g <- apa_means(marginaleffects::avg_predictions(fit, by = "g"))
  expect_equal(by_g$G[c(1, 4, 7)], c("Rating: low", "Rating: mid", "Rating: high"))
  expect_match(plain(apa_note(by_g)), "separately for each value of G.", fixed = TRUE)

  one <- apa_slopes(marginaleffects::avg_slopes(fit, variables = "x"))
  expect_equal(one$Rating, c("low", "mid", "high"))
  expect_match(plain(apa_note(one)), "the predicted probability of each category of Rating per unit of X", fixed = TRUE)
  several <- apa_slopes(marginaleffects::avg_slopes(fit))
  expect_equal(nrow(several), 9)

  risk <- apa_contrasts(ratios(fit, variables = "g"))
  at <- \(value) colMeans(predict(fit, transform(d, g = factor(value, levels(d$g))), type = "probs"))
  expect_equal(number(risk$Ratio[c(2, 4, 6)]), unname(round(at("b") / at("a"), 2)))
})

test_that("categories of the outcome can be compared", {
  skip_on_cran()
  skip_if_not_installed("MASS")
  d <- categories_data()
  fit <- eval(bquote(MASS::polr(rating ~ x + g, data = .(d), Hess = TRUE)))
  within <- apa_contrasts(marginaleffects::avg_predictions(fit, hypothesis = ~pairwise))
  expect_equal(within$Rating, c("mid \u2212 low", "high \u2212 low", "high \u2212 mid"))
  tested <- apa_contrasts(marginaleffects::hypotheses(marginaleffects::avg_predictions(fit), ~pairwise))
  expect_equal(as.data.frame(tested), as.data.frame(within), ignore_attr = TRUE)

  by_g <- marginaleffects::avg_predictions(fit, by = "g")
  each <- apa_contrasts(marginaleffects::hypotheses(by_g, ~ pairwise | group))
  expect_equal(sub("^\u2003", "", each$G[2]), "b \u2212 a")
  all_pairs <- apa_contrasts(marginaleffects::hypotheses(by_g, ~pairwise))
  expect_equal(all_pairs$Contrast[1], "(low, b) \u2212 (low, a)")
  slopes <- apa_contrasts(marginaleffects::hypotheses(marginaleffects::avg_slopes(fit), ~ pairwise | group))
  expect_no_match(slopes$Contrast, "dY/dX", fixed = TRUE)
})

test_that("multinomial models have estimates for each category", {
  skip_if_not_installed("nnet")
  d <- categories_data()
  fit <- eval(bquote(nnet::multinom(rating ~ x + g, data = .(d), trace = FALSE)))
  result <- apa_contrasts(marginaleffects::avg_comparisons(fit, variables = "g"))
  expect_equal(result$G[c(1, 3, 5)], c("Rating: low", "Rating: mid", "Rating: high"))
  expect_equal(sum(number(result$Difference[c(2, 4, 6)])), 0, tolerance = .02)
  expect_error(apa_slopes(marginaleffects::avg_slopes(fit, type = "latent")), "latent")
})

test_that("tests of slopes are labeled by the variables", {
  slopes <- marginaleffects::avg_slopes(logit_fit(), hypothesis = ~pairwise)
  expect_no_match(apa_contrasts(slopes)$Contrast, "dY/dX| - ")
})

test_that("notes give the number of cases once, with a comma", {
  set.seed(1)
  d_large <- data.frame(x = rnorm(1200))
  d_large$y <- d_large$x + rnorm(1200)
  fit <- lm(y ~ x, data = d_large)
  averaged <- plain(apa_note(apa_slopes(marginaleffects::avg_slopes(fit))))
  expect_match(averaged, "averaged over the 1,200 observations", fixed = TRUE)
  expect_no_match(averaged, "*N*", fixed = TRUE)
  typical <- marginaleffects::predictions(fit, newdata = marginaleffects::datagrid(x = 0:1))
  expect_match(plain(apa_note(apa_means(typical))), "*N* = 1,200.", fixed = TRUE)
})

test_that("the note describes grids and approximate degrees of freedom", {
  skip_on_cran()
  fit <- lm(mpg ~ wt + factor(cyl), data = mtcars)
  grid <- marginaleffects::datagrid(cyl = c(4, 6, 8), model = fit)
  slopes <- marginaleffects::avg_slopes(fit, variables = "wt", newdata = grid)
  expect_match(plain(apa_note(apa_slopes(slopes))), "averaged over a grid of predictor values.", fixed = TRUE)

  skip_if_not_installed("lme4")
  skip_if_not_installed("lmerTest")
  skip_if_not_installed("pbkrtest")
  mixed <- lme4::lmer(Reaction ~ Days + (1 | Subject), data = lme4::sleepstudy)
  note <- function(vcov) {
    grid <- marginaleffects::datagrid(Days = 2, model = mixed)
    x <- suppressWarnings(marginaleffects::slopes(mixed, variables = "Days", newdata = grid, vcov = vcov))
    plain(apa_note(apa_slopes(x)))
  }
  expect_match(note("satterthwaite"), "from the Satterthwaite approximation. *N* = 180 observations (Subject: 18 clusters).", fixed = TRUE)
  expect_match(note("kenward-roger"), "from the Kenward\u2013Roger approximation.", fixed = TRUE)
})
