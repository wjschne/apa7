library(apa7)
library(testthat)

skip_if_not_installed("modelbased")
skip_if_not_installed("marginaleffects")

# Padding spaces that align values
unpad <- function(x) gsub("[\u2002-\u200a ]", "", x)
minus <- "\u2212"
em <- "\u2003"

iris_fit <- function() lm(Sepal.Width ~ Species * Sepal.Length, data = iris)

cars_data <- function() {
  d <- mtcars
  d$cyl <- factor(d$cyl)
  d$am <- factor(d$am, labels = c("Auto", "Manual"))
  d
}

test_that("apa_means() shows means, SE, and CI, and says what was held constant", {
  skip_on_cran()
  fit <- iris_fit()
  result <- apa_means(fit, by = "Species")
  expect_s3_class(result, "apa7_tbl")
  expect_equal(colnames(result), c("Species", "*M*", "*SE*", "95% CI"))
  expect_equal(result$Species, c("setosa", "versicolor", "virginica"))

  em_means <- modelbased::estimate_means(fit, by = "Species")
  expect_equal(unpad(result$`*M*`), sprintf("%.2f", em_means$Mean))
  expect_equal(
    unpad(result$`95% CI`[1]),
    sprintf("[%.2f,%.2f]", em_means$CI_low[1], em_means$CI_high[1])
  )
  # modelbased output gives the same table
  expect_equal(apa_means(em_means), result, ignore_attr = TRUE)

  note <- apa_note(result)
  expect_match(note, "Values are estimated marginal means of Sepal width.", fixed = TRUE)
  expect_match(
    note,
    sprintf("Sepal length is held at its mean (%.2f).", mean(iris$Sepal.Length)),
    fixed = TRUE
  )
  expect_match(note, "*M*\u00A0=\u00A0estimated marginal mean", fixed = TRUE)
  expect_equal(apa_flextable(result)$body$dataset[[1]], result$Species)
})

test_that("apa_contrasts() labels differences and names the p-value adjustment", {
  skip_on_cran()
  fit <- iris_fit()
  result <- apa_contrasts(fit, contrast = "Species", p_adjust = "holm")
  expect_equal(
    colnames(result),
    c("Species", "Difference", "*SE*", "95% CI", "*d*", "95% CI for *d*", "*t*(144)", "*p*")
  )
  expect_equal(result$Species[1], paste0("versicolor ", minus, " setosa"))

  ec <- modelbased::estimate_contrasts(fit, contrast = "Species", p_adjust = "holm")
  expect_equal(unpad(result$`*p*`), unpad(the$column_formats$p@formatter(ec$p)))

  note <- apa_note(result)
  expect_match(note, "(the first level minus the second)", fixed = TRUE)
  expect_match(note, "adjusted for multiple comparisons with Holm's method (Holm, 1979).", fixed = TRUE)

  unadjusted <- apa_contrasts(fit, contrast = "Species")
  expect_match(apa_note(unadjusted), "not adjusted for multiple comparisons", fixed = TRUE)
})

test_that("other variables in by become heading rows", {
  skip_on_cran()
  d <- cars_data()
  fit <- lm(mpg ~ cyl * am + wt, data = d)

  means <- apa_means(fit, by = c("am", "cyl"))
  expect_equal(
    means$Cyl,
    c("Am: Auto", paste0(em, c("4", "6", "8")), "Am: Manual", paste0(em, c("4", "6", "8")))
  )
  expect_equal(means$`*M*`[1], "")

  contrasts <- apa_contrasts(fit, contrast = "cyl", by = "am", p_adjust = "tukey")
  expect_equal(contrasts$Cyl[c(1, 5)], c("Am: Auto", "Am: Manual"))
  expect_equal(contrasts$Cyl[2], paste0(em, "6 ", minus, " 4"))
  expect_match(apa_note(contrasts, citations = "text"), "Tukey's method (Kramer, 1956; Tukey, 1953/1994)", fixed = TRUE)
  expect_match(apa_note(contrasts), "Wt is held at its mean", fixed = TRUE)
})

test_that("apa_slopes() shows simple slopes at moderator values, or one average slope", {
  skip_on_cran()
  fit <- iris_fit()
  result <- apa_slopes(fit, trend = "Sepal.Length", by = "Species")
  expect_equal(colnames(result)[1:2], c("Species", "Slope"))
  es <- modelbased::estimate_slopes(fit, trend = "Sepal.Length", by = "Species")
  expect_equal(unpad(result$Slope), sprintf("%.2f", es$Slope))
  expect_match(
    apa_note(result),
    "Values are simple slopes of Sepal length (the expected change in Sepal width for a one-unit increase in Sepal length) at each value of Species.",
    fixed = TRUE
  )

  # Numeric moderator values are row labels
  numeric_mod <- apa_slopes(lm(mpg ~ wt * hp, mtcars), trend = "wt", by = "hp=c(100,150,200)")
  expect_equal(numeric_mod$Hp, c("100", "150", "200"))

  average <- apa_slopes(lm(mpg ~ wt + hp, mtcars), trend = "wt")
  expect_equal(average$Predictor, "Wt")
  expect_match(apa_note(average), "The estimate is the average slope of Wt", fixed = TRUE)
})

test_that("logistic models give probabilities without leading zeros and z tests", {
  skip_on_cran()
  d <- cars_data()
  fit <- glm(am ~ cyl + wt, data = d, family = binomial)

  means <- apa_means(fit, by = "cyl")
  expect_equal(colnames(means)[2], "Probability")
  expect_false(any(grepl("^0\\.", unpad(means$Probability))))
  note <- apa_note(means)
  expect_match(note, "Values are estimated probabilities of Am.", fixed = TRUE)
  expect_match(note, "Estimates are on the response scale (back-transformed from the logit scale).", fixed = TRUE)

  # The scale sentence says whether predictions were averaged before or after
  # back-transforming
  avg_response <- suppressMessages(apa_means(fit, by = "cyl", estimate = "average", predict = "response"))
  expect_match(
    apa_note(avg_response),
    "Estimates are on the response scale (each prediction was back-transformed from the logit scale before averaging).",
    fixed = TRUE
  )
  avg_link <- suppressMessages(apa_means(fit, by = "cyl", estimate = "average", predict = "inverse_link"))
  expect_match(
    apa_note(avg_link),
    "Estimates are on the response scale (predictions were averaged on the logit scale and then back-transformed).",
    fixed = TRUE
  )

  contrasts <- apa_contrasts(fit, contrast = "cyl")
  expect_true("*z*" %in% colnames(contrasts))
  expect_match(apa_note(contrasts), "differences between estimated probabilities of Am", fixed = TRUE)
})

test_that("grouping factors of mixed models are not called predictors held constant", {
  skip_if_not_installed("lme4")
  fit <- lme4::lmer(Reaction ~ Days + (1 | Subject), data = lme4::sleepstudy)
  result <- apa_means(fit, by = "Days=c(0,5,9)")
  expect_equal(result$Days, c("0", "5", "9"))
  note <- gsub("\u00A0", " ", apa_note(result))
  expect_no_match(note, "held at|averaged over")
  expect_match(note, "*N* = 180 observations (Subject: 18 clusters).", fixed = TRUE)
})

test_that("inputs are checked", {
  fit <- iris_fit()
  ec <- modelbased::estimate_contrasts(fit, contrast = "Species")
  expect_error(apa_means(ec), "apa_contrasts")
  expect_error(apa_slopes(iris), "plain data frame")
  expect_warning(apa_contrasts(ec, p_adjust = "holm"), "ignored")
})

test_that("shortcut moderator values are named, and numeric by defaults to [sd]", {
  skip_on_cran()
  fit <- lm(mpg ~ wt * hp, data = mtcars)
  m <- mean(mtcars$hp)
  s <- stats::sd(mtcars$hp)
  expected <- c(
    sprintf("%s1*SD* (%.2f)", minus, m - s),
    sprintf("*M* (%.2f)", m),
    sprintf("+1*SD* (%.2f)", m + s)
  )
  expect_equal(apa_slopes(fit, trend = "wt", by = "hp=[sd]")$Hp, expected)
  # A numeric moderator without values is set to its mean and 1 SD around it
  expect_equal(apa_slopes(fit, trend = "wt", by = "hp")$Hp, expected)
  # Also from modelbased output
  es <- modelbased::estimate_slopes(fit, trend = "wt", by = "hp=[sd]")
  expect_equal(apa_slopes(es)$Hp, expected)

  five <- apa_slopes(fit, trend = "wt", by = "hp=[fivenum]")
  expect_equal(
    five$Hp,
    c("Min (52)", "*Q*~1~ (96)", "*Mdn* (123)", "*Q*~3~ (180)", "Max (335)")
  )
  expect_match(apa_note(five), "*Q*~1~\u00A0=\u00A0first quartile (lower hinge)", fixed = TRUE)

  # Explicit values are left as they are
  expect_equal(apa_slopes(fit, trend = "wt", by = "hp=c(100, 150)")$Hp, c("100", "150"))

  # Shortcut values in heading rows
  d <- mtcars
  d$am <- factor(d$am, labels = c("Auto", "Manual"))
  fit2 <- lm(mpg ~ wt * hp * am, data = d)
  headed <- apa_slopes(fit2, trend = "wt", by = c("hp", "am"))
  expect_equal(headed$Am[1], paste0("Hp: ", expected[1]))
  expect_equal(headed$Am[2], paste0(em, "Auto"))
})

test_that("numeric by defaults to [sd] in means and contrasts; contrasted shortcut values are named", {
  skip_on_cran()
  d <- mtcars
  d$am <- factor(d$am, labels = c("Auto", "Manual"))
  fit <- lm(mpg ~ am * hp, data = d)
  m <- mean(d$hp)
  s <- stats::sd(d$hp)
  sd_labels <- c(
    sprintf("%s1*SD* (%.2f)", minus, m - s),
    sprintf("*M* (%.2f)", m),
    sprintf("+1*SD* (%.2f)", m + s)
  )
  expect_equal(apa_means(fit, by = "hp")$Hp, sd_labels)
  by_hp <- apa_contrasts(fit, contrast = "am", by = "hp")
  expect_equal(by_hp$Am[c(1, 3, 5)], paste0("Hp: ", sd_labels))

  # Contrasts between shortcut values
  sd_contrasts <- apa_contrasts(fit, contrast = "hp=[sd]")
  expect_equal(colnames(sd_contrasts)[1], "Hp")
  expect_equal(
    sd_contrasts$Hp,
    c(
      paste0("*M* ", minus, " ", minus, "1*SD*"),
      paste0("+1*SD* ", minus, " ", minus, "1*SD*"),
      paste0("+1*SD* ", minus, " *M*")
    )
  )
  expect_match(
    apa_note(sd_contrasts),
    sprintf("The values of Hp are %s1*SD*\u00A0=\u00A0%.2f, *M*\u00A0=\u00A0%.2f, and +1*SD*\u00A0=\u00A0%.2f.", minus, m - s, m, m + s),
    fixed = TRUE
  )
  five <- apa_contrasts(fit, contrast = "hp=[fivenum]")
  expect_equal(five$Hp[4], paste0("Max ", minus, " Min"))
  expect_match(apa_note(five), "lower hinge", fixed = TRUE)

  # With other variables in by
  grouped <- apa_contrasts(fit, contrast = "hp=[sd]", by = "am")
  expect_equal(grouped$Hp[1], "Am: Auto")
  expect_equal(grouped$Hp[2], paste0(em, "*M* ", minus, " ", minus, "1*SD*"))
})

test_that("by, contrast, and trend take unquoted variable names", {
  skip_on_cran()
  d <- cars_data()
  fit <- lm(mpg ~ cyl * am + hp * wt, data = d)
  expect_equal(apa_means(fit, by = cyl), apa_means(fit, by = "cyl"))
  expect_equal(apa_means(fit, by = c(am, cyl)), apa_means(fit, by = c("am", "cyl")))
  expect_equal(
    apa_contrasts(fit, contrast = cyl, by = am, p_adjust = "holm"),
    apa_contrasts(fit, contrast = "cyl", by = "am", p_adjust = "holm")
  )
  expect_equal(apa_slopes(fit, trend = wt, by = hp), apa_slopes(fit, trend = "wt", by = "hp"))
  # Unquoted names mix with quoted values
  expect_equal(
    apa_slopes(fit, trend = wt, by = c(am, "hp=[sd]")),
    apa_slopes(fit, trend = "wt", by = c("am", "hp=[sd]"))
  )
  # Objects holding names and other arguments are evaluated
  vars <- c("am", "cyl")
  adjust <- "holm"
  expect_equal(apa_means(fit, by = vars), apa_means(fit, by = c("am", "cyl")))
  expect_match(apa_note(apa_contrasts(fit, contrast = cyl, p_adjust = adjust)), "Holm", fixed = TRUE)

  expect_error(apa_means(fit, by = zzz), "not a variable in the model's data")
  em_cyl <- modelbased::estimate_means(fit, by = "cyl")
  expect_warning(apa_means(em_cyl, by = cyl), "ignored")
})

test_that("by, contrast, and trend are named arguments that can be given by position", {
  skip_on_cran()
  expect_equal(names(formals(apa_means))[1:3], c("fit", "by", "..."))
  expect_equal(names(formals(apa_contrasts))[1:4], c("fit", "contrast", "by", "..."))
  expect_equal(names(formals(apa_slopes))[1:4], c("fit", "trend", "by", "..."))
  d <- cars_data()
  fit <- lm(mpg ~ cyl * am + wt, data = d)
  expect_equal(apa_means(fit, cyl), apa_means(fit, by = "cyl"))
  expect_equal(apa_contrasts(fit, cyl, am), apa_contrasts(fit, contrast = "cyl", by = "am"))
  expect_equal(apa_slopes(fit, wt, am), apa_slopes(fit, trend = "wt", by = "am"))
  # Named arguments are also ignored (with a warning) for modelbased output
  es <- modelbased::estimate_slopes(fit, trend = "wt", by = "am")
  expect_warning(apa_slopes(es, trend = wt), "ignored")
})

test_that("by given as a named list gets shortcut labels", {
  skip_on_cran()
  d <- cars_data()
  fit <- lm(mpg ~ wt * hp, data = d)
  five <- c("Min (52)", "*Q*~1~ (96)", "*Mdn* (123)", "*Q*~3~ (180)", "Max (335)")
  expect_equal(apa_slopes(fit, trend = wt, by = list(hp = "[fivenum]"))$Hp, five)
  expect_equal(apa_slopes(fit, trend = wt, by = list(hp = c(100, 150)))$Hp, c("100", "150"))
  # modelbased output made with a list keeps the labels
  es <- modelbased::estimate_slopes(fit, trend = "wt", by = list(hp = "[fivenum]"))
  expect_equal(apa_slopes(es)$Hp, five)

  # Contrasts with a list by (which modelbased cannot handle directly)
  fit2 <- lm(mpg ~ am * hp, data = d)
  m <- mean(d$hp)
  contrasts <- apa_contrasts(fit2, contrast = am, by = list(hp = "[sd]"))
  expect_equal(contrasts$Am[3], sprintf("Hp: *M* (%.2f)", m))

  # Unnamed elements are variable names
  fit3 <- lm(mpg ~ am * hp * wt, data = d)
  mixed <- apa_slopes(fit3, trend = wt, by = list("am", hp = "[sd]"))
  expect_equal(mixed, apa_slopes(fit3, trend = wt, by = c("am", "hp=[sd]")))
})

test_that("apa_contrasts() adds Cohen's d for models with a residual SD", {
  skip_on_cran()
  fit <- iris_fit()
  result <- apa_contrasts(fit, contrast = "Species")
  mb <- modelbased::estimate_contrasts(fit, contrast = "Species")
  sigma <- stats::sigma(fit)
  df <- stats::df.residual(fit)
  d <- mb$Difference / sigma
  se <- sqrt((mb$SE / sigma)^2 + d^2 / (2 * df))
  crit <- stats::qt(0.975, df)
  unpad <- function(x) gsub("[\u2002-\u200a ]", "", x)
  num <- function(v) gsub("-", "\u2212", sprintf("%.2f", v))
  expect_equal(unpad(result$`*d*`), num(d))
  expect_equal(
    unpad(result$`95% CI for *d*`[1]),
    paste0("[", num(d[1] - crit * se[1]), ",", num(d[1] + crit * se[1]), "]")
  )
  note <- apa_note(result)
  expect_match(note, "*d*\u00A0=\u00A0difference divided by the residual standard deviation of the model (", fixed = TRUE)
  expect_match(note, "accounts for the uncertainty in the residual standard deviation", fixed = TRUE)

  # Turned off, or with a given standardizer
  expect_false("*d*" %in% colnames(apa_contrasts(fit, contrast = "Species", effect_size = FALSE)))
  given <- apa_contrasts(fit, contrast = "Species", sd = 2)
  expect_equal(unpad(given$`*d*`[1]), num(mb$Difference[1] / 2))
  expect_match(apa_note(given), "*d*\u00A0=\u00A0difference divided by 2.", fixed = TRUE)

  # Also for modelbased output
  expect_equal(apa_contrasts(mb)$`*d*`, result$`*d*`)

  # Means and slopes have no d
  expect_false("*d*" %in% colnames(apa_means(fit, by = "Species")))
})

test_that("Cohen's d is skipped or refused for logistic and mixed models", {
  skip_on_cran()
  d <- mtcars
  d$cyl <- factor(d$cyl)
  g <- glm(am ~ cyl, data = d, family = binomial)
  expect_false("*d*" %in% colnames(apa_contrasts(g, contrast = cyl)))
  expect_error(apa_contrasts(g, contrast = cyl, effect_size = TRUE), "identity link")

  skip_if_not_installed("lme4")
  s <- lme4::sleepstudy
  s$period <- factor(s$Days %/% 4)
  m <- lme4::lmer(Reaction ~ period + (1 | Subject), data = s)
  expect_false("*d*" %in% colnames(apa_contrasts(m, contrast = period)))
  expect_error(apa_contrasts(m, contrast = period, effect_size = TRUE), "mixed models")
  expect_true("*d*" %in% colnames(apa_contrasts(m, contrast = period, sd = 50)))

  expect_error(apa_contrasts(g, contrast = cyl, sd = -1), "positive number")
  expect_error(apa_contrasts(g, contrast = cyl, effect_size = "yes"), "effect_size")
})

test_that("variables with non-syntactic names get correct standard errors and keep their names", {
  skip_on_cran()
  skip_if_not_installed("carData")
  d <- carData::Moore
  d$Authoritarianism <- factor(d$fcategory, levels = c("low", "medium", "high"))
  d$`Partner status` <- factor(d$partner.status, levels = c("low", "high"))
  d$`Authoritarianism score` <- d$fscore
  d_ok <- d
  names(d_ok)[names(d_ok) == "Partner status"] <- "Partner_status"
  names(d_ok)[names(d_ok) == "Authoritarianism score"] <- "Authoritarianism_score"

  fit <- suppressWarnings(lm(conformity ~ Authoritarianism * `Partner status`, data = d))
  fit_ok <- lm(conformity ~ Authoritarianism * Partner_status, data = d_ok)
  result <- suppressWarnings(apa_contrasts(fit, contrast = `Partner status`, by = Authoritarianism))
  expected <- apa_contrasts(fit_ok, contrast = Partner_status, by = Authoritarianism)
  expect_equal(colnames(result)[1], "Partner status")
  expect_equal(unname(as.list(result)[-1]), unname(as.list(expected)[-1]))
  expect_equal(result[[1]], expected[[1]])

  means <- suppressWarnings(apa_means(fit, by = c("Authoritarianism", "Partner status")))
  means_ok <- apa_means(fit_ok, by = c("Authoritarianism", "Partner_status"))
  expect_equal(unname(as.list(means)), unname(as.list(means_ok)))

  # Formula stored in an object, numeric variable with a shortcut, and slopes
  f <- conformity ~ `Authoritarianism score` * `Partner status`
  fit2 <- suppressWarnings(lm(f, data = d))
  fit2_ok <- lm(conformity ~ Authoritarianism_score * Partner_status, data = d_ok)
  contrasts <- suppressWarnings(
    apa_contrasts(fit2, contrast = "Partner status", by = "Authoritarianism score=[sd]")
  )
  contrasts_ok <- apa_contrasts(fit2_ok, contrast = "Partner_status", by = "Authoritarianism_score=[sd]")
  expect_equal(contrasts[[2]], contrasts_ok[[2]])
  expect_equal(contrasts[[3]], contrasts_ok[[3]])
  expect_match(contrasts[[1]][1], "^Authoritarianism score: ")

  slopes <- suppressWarnings(
    apa_slopes(fit2, trend = `Authoritarianism score`, by = `Partner status`)
  )
  slopes_ok <- apa_slopes(fit2_ok, trend = Authoritarianism_score, by = Partner_status)
  expect_equal(unname(as.list(slopes)), unname(as.list(slopes_ok)))
  expect_match(apa_note(slopes), "simple slopes of Authoritarianism score")
})

test_that("mixed models with non-syntactic names are refit", {
  skip_if_not_installed("lme4")
  skip_if_not_installed("afex")
  d <- afex::obk.long
  d$`Treatment Group` <- d$treatment
  fit <- suppressWarnings(lme4::lmer(value ~ `Treatment Group` + (1 | id), data = d))
  result <- suppressWarnings(apa_contrasts(fit, contrast = `Treatment Group`, effect_size = FALSE))
  expect_equal(colnames(result)[1], "Treatment Group")
  se <- as.numeric(unpad(result$`*SE*`))
  expect_true(all(!is.na(se) & se > 0.1))
})

test_that("notes say how the intervals of adjusted contrasts are adjusted", {
  skip_on_cran()
  skip_if_not_installed("modelbased")
  skip_if_not_installed("marginaleffects")
  skip_if_not_installed("emmeans")
  fit <- lm(mpg ~ cyl, transform(mtcars, cyl = factor(cyl)))
  note <- function(p_adjust, backend) {
    apa_note(apa_contrasts(modelbased::estimate_contrasts(
      fit, "cyl", p_adjust = p_adjust, backend = backend
    )))
  }
  expect_match(note("holm", "marginaleffects"), "Confidence intervals are not adjusted.", fixed = TRUE)
  expect_match(note("holm", "emmeans"), "Confidence intervals are adjusted with the Bonferroni correction.", fixed = TRUE)
  expect_match(note("tukey", "emmeans"), "Confidence intervals are adjusted with the same method. Confidence intervals for *d* are not adjusted.", fixed = TRUE)
  expect_no_match(note("none", "marginaleffects"), "Confidence intervals are")
  # Intervals that are not symmetric do not show their adjustment
  expect_null(contrast_ci_adjustment(
    data.frame(Difference = 1, SE = .5, CI_low = .1, CI_high = 5, df = 10), "Difference", .95, "holm"
  ))
})

test_that("numeric variables that the formula makes factors keep their levels", {
  fit <- lm(mpg ~ factor(cyl) + wt, data = mtcars)
  expect_equal(apa_means(fit, by = "cyl")$Cyl, c("4", "6", "8"))
  fit <- lm(mpg ~ as.factor(cyl) * wt, data = mtcars)
  expect_equal(apa_slopes(fit, trend = "wt", by = "cyl")$Cyl, c("4", "6", "8"))
})

test_that("notes give the number of cases (NOTE-6)", {
  fit <- lm(mpg ~ factor(cyl), data = mtcars)
  expect_match(gsub("\u00A0", " ", apa_note(apa_means(fit, by = "cyl"))), "*N* = 32.", fixed = TRUE)
})

test_that("notes name the transformation of the outcome", {
  skip_if_not_installed("marginaleffects")
  fit <- lm(log(mpg) ~ factor(cyl) + wt, data = mtcars)
  expect_match(apa_note(apa_means(fit, by = "cyl")), "marginal means of Mpg (log).", fixed = TRUE)
  expect_match(apa_note(apa_contrasts(fit, contrast = "cyl")), "marginal means of Mpg (log) (", fixed = TRUE)
  expect_match(apa_note(apa_slopes(fit, trend = "wt")), "expected change in Mpg (log)", fixed = TRUE)
  # Means that were transformed back are of the variable itself
  expect_match(apa_note(apa_means(fit, by = "cyl", transform = TRUE)), "marginal means of Mpg.", fixed = TRUE)
  logistic <- glm(factor(am) ~ wt, data = mtcars, family = binomial)
  expect_match(apa_note(apa_means(logistic, by = "wt")), "probabilities of Am.", fixed = TRUE)
})

test_that("apa_slopes() needs a continuous predictor of the model", {
  skip_if_not_installed("marginaleffects")
  fit <- lm(mpg ~ factor(cyl) + wt, data = mtcars)
  expect_error(apa_slopes(fit, trend = "hp"), "must be a predictor of the model")
  expect_error(apa_slopes(fit, trend = "cyl"), "categorical, so it has no slope")
})

test_that("contrasts of logarithms that are transformed back are ratios", {
  skip_if_not_installed("marginaleffects")
  d <- transform(mtcars, cyl = factor(cyl), log_mpg = log(mpg))
  number <- \(x) as.numeric(gsub("\u2212", "-", x))
  fit <- lm(log(mpg) ~ cyl, data = d)
  means <- as.vector(tapply(log(d$mpg), d$cyl, mean))
  result <- apa_contrasts(fit, contrast = "cyl", transform = TRUE)
  # No d, which would be computed from the ratios
  expect_equal(colnames(result), c("Cyl", "Ratio", "95% CI", "*t*(29)", "*p*"))
  expect_equal(result$Cyl, c("6 / 4", "8 / 4", "8 / 6"))
  expect_equal(number(result$Ratio), round(exp(means[c(2, 3, 3)] - means[c(1, 1, 2)]), 2))
  # The tests are those of the differences
  plain <- apa_contrasts(fit, contrast = "cyl")
  expect_equal(number(result$`*t*(29)`), number(plain$`*t*(29)`))
  expect_equal(result$`*p*`, plain$`*p*`)
  note <- apa_note(result)
  expect_match(note, "Values are ratios of back-transformed estimated marginal means of Mpg (the first", fixed = TRUE)
  expect_match(note, "The tests were done on the log scale.", fixed = TRUE)
  expect_no_match(note, "*d*", fixed = TRUE)
  # Other ways to write the same model
  same <- \(formula, transform) {
    apa_contrasts(lm(formula, data = d), contrast = "cyl", transform = transform)$Ratio
  }
  expect_equal(same(log10(mpg) ~ cyl, TRUE), result$Ratio)
  expect_equal(same(log10(mpg) ~ cyl, \(x) 10^x), result$Ratio)
  expect_equal(same(log_mpg ~ cyl, exp), result$Ratio)
  # modelbased output has no test statistics
  output <- modelbased::estimate_contrasts(fit, "cyl", transform = TRUE)
  expect_equal(apa_contrasts(output)$Ratio, result$Ratio)
  plus <- apa_contrasts(lm(log(mpg + 1) ~ cyl, data = d), contrast = "cyl", transform = exp)
  expect_match(apa_note(plus), "means of Mpg + 1 (", fixed = TRUE)
})

test_that("ratios can be tested for equivalence, as in emmeans", {
  skip_if_not_installed("marginaleffects")
  skip_if_not_installed("emmeans")
  fit <- lm(log(mpg) ~ factor(cyl), data = mtcars)
  result <- apa_contrasts(fit, contrast = "cyl", transform = TRUE, equivalence = 1.5)
  pairs <- emmeans::contrast(emmeans::emmeans(fit, "cyl"), "revpairwise", adjust = "none", type = "response")
  expected <- apa_contrasts(pairs, equivalence = 1.5)
  expect_equal(sort(trimws(result$`*p*~equiv~`)), sort(trimws(expected$`*p*~equiv~`)))
})

test_that("models with log and logit links give ratios", {
  skip_if_not_installed("marginaleffects")
  d <- transform(mtcars, cyl = factor(cyl))
  fit <- glm(am ~ wt, data = d, family = binomial)
  result <- apa_slopes(fit, trend = "wt", predict = "link", transform = exp)
  expect_equal(as.numeric(result$`*OR*`), round(exp(coef(fit)[["wt"]]), 2))
  expect_match(apa_note(result), "the factor by which the odds of Am are multiplied for a one-unit increase in Wt", fixed = TRUE)
  fit <- glm(carb ~ cyl, data = d, family = poisson)
  result <- apa_contrasts(fit, contrast = "cyl", predict = "link", transform = exp)
  expect_equal(as.numeric(result$Ratio[1:2]), round(unname(exp(coef(fit)[2:3])), 2))
  expect_error(apa_contrasts(fit, contrast = "cyl", transform = exp), "not on a log scale")
})

test_that("slopes of logarithms that are transformed back are ratios", {
  skip_if_not_installed("marginaleffects")
  fit <- lm(log(mpg) ~ wt, data = mtcars)
  for (transform in list(TRUE, exp)) {
    result <- apa_slopes(fit, trend = "wt", transform = transform)
    expect_equal(as.numeric(result$Ratio), round(exp(coef(fit)[["wt"]]), 2))
  }
  expect_match(apa_note(result), "the factor by which Mpg is multiplied for a one-unit increase in Wt", fixed = TRUE)
})

test_that("differences that cannot be transformed back give an error", {
  skip_if_not_installed("marginaleffects")
  d <- transform(mtcars, cyl = factor(cyl))
  contrasts <- \(formula, ...) apa_contrasts(lm(formula, data = d), contrast = "cyl", ...)
  expect_error(contrasts(sqrt(mpg) ~ cyl, transform = TRUE), "cannot be transformed back")
  expect_error(contrasts(sqrt(mpg) ~ cyl, transform = exp), "not a logarithm")
  expect_error(contrasts(log(mpg + 1) ~ cyl, transform = TRUE), "transform = exp", fixed = TRUE)
  expect_error(contrasts(log10(mpg) ~ cyl, transform = exp), "base 10")
  expect_error(contrasts(log(mpg) ~ cyl, transform = TRUE, effect_size = TRUE), "cannot be computed")
  expect_error(apa_slopes(lm(sqrt(mpg) ~ wt, d), trend = "wt", transform = TRUE), "Slopes of")
  # Other functions
  percent <- contrasts(log(mpg) ~ cyl, transform = \(x) 100 * (exp(x) - 1))
  expect_equal(colnames(percent)[2], "Estimate")
  expect_match(apa_note(percent), "Values are transformed differences", fixed = TRUE)
  expect_false("*d*" %in% colnames(contrasts(mpg ~ cyl, transform = \(x) 100 * x)))
})

test_that("ratios of means are not called differences", {
  skip_if_not_installed("marginaleffects")
  result <- apa_contrasts(lm(mpg ~ factor(cyl), data = mtcars), contrast = "cyl", comparison = "ratio")
  expect_equal(result$Cyl[1], "6 / 4")
  expect_match(apa_note(result), "Values are ratios of estimated marginal means of Mpg (", fixed = TRUE)
})

test_that("apa_slopes() shows the values of the predictor when its own slope is estimated at them", {
  skip_if_not_installed("modelbased")
  fit <- lm(mpg ~ hp + I(hp^2) + wt, data = mtcars)
  result <- apa_slopes(fit, trend = "hp", by = "hp = c(100, 150, 200)")
  expect_equal(colnames(result)[1], "Hp")
  expect_equal(result$Hp, c("100", "150", "200"))
  # The slope of b1 * x + b2 * x^2 is b1 + 2 * b2 * x
  b <- coef(fit)
  slope <- as.numeric(gsub("[^0-9.-]", "", gsub("\u2212", "-", result$Slope)))
  expect_equal(slope, unname(round(b[["hp"]] + 2 * b[["I(hp^2)"]] * c(100, 150, 200), 2)))
  note <- gsub("\u00A0", " ", apa_note(result))
  expect_match(note, "Values are simple slopes of Hp (the rate of change in Mpg per unit of Hp) at each value of Hp.", fixed = TRUE)
  expect_no_match(note, "average slope", fixed = TRUE)
  # modelbased output gives the same table
  es <- modelbased::estimate_slopes(fit, "hp", by = "hp = c(100, 150, 200)")
  expect_equal(apa_slopes(es)$Hp, result$Hp)
  # Values named by a shortcut
  expect_match(apa_slopes(fit, trend = "hp", by = "hp = [sd]")$Hp[1], "*SD*", fixed = TRUE)
  expect_equal(nrow(apa_slopes(fit, trend = hp, by = hp)), 3)

  # With a moderator, too, and without Johnson-Neyman intervals
  curved <- lm(mpg ~ (hp + I(hp^2)) * wt, data = mtcars)
  both <- apa_slopes(curved, trend = "hp", by = c("wt = c(2, 4)", "hp = c(100, 200)"))
  expect_equal(trimws(gsub("\u2003", "", both$Hp)), c("Wt = 2", "100", "200", "Wt = 4", "100", "200"))
  expect_match(gsub("\u00A0", " ", apa_note(both)), "at each value of Wt and Hp.", fixed = TRUE)
  expect_no_match(apa_note(both), "Neyman", fixed = TRUE)
  expect_error(
    apa_slopes(fit, trend = "hp", by = "hp = c(100, 200)", johnson_neyman = TRUE),
    "not the predictor itself"
  )
})

# Ordinal and multinomial models ----

ordinal_data <- function() {
  set.seed(5)
  n <- 150
  d <- data.frame(
    g = factor(sample(c("a", "b", "c"), n, TRUE)),
    h = factor(sample(c("u", "v"), n, TRUE)),
    x = rnorm(n)
  )
  d$o1 <- cut(d$x + rnorm(n), 3, labels = c("lo", "mid", "hi"), ordered_result = TRUE)
  d
}
ordinal_fit <- function() MASS::polr(o1 ~ g + h + x, data = ordinal_data(), Hess = TRUE)
categories <- c("O1: lo", "O1: mid", "O1: hi")

test_that("each category of an ordinal outcome is a heading over its means", {
  skip_on_cran()
  skip_if_not_installed("MASS")
  fit <- ordinal_fit()
  result <- apa_means(fit, by = "g")
  expect_equal(result$G, c(rbind(categories, paste0(em, "a"), paste0(em, "b"), paste0(em, "c"))))
  em_means <- as.data.frame(modelbased::estimate_means(fit, by = "g"))
  em_means <- em_means[order(match(em_means$Response, c("lo", "mid", "hi"))), ]
  shown <- !result$G %in% categories
  expect_equal(unpad(result$Probability[shown]), sub("^0", "", sprintf("%.2f", em_means$Probability)))
  expect_match(apa_note(result), "Values are estimated probabilities of each category of O1.", fixed = TRUE)
  expect_equal(apa_text(result, c("lo", "a")), apa_text(result, c("O1: lo", "a")))
  by_two <- apa_means(fit, by = c("h", "g"))
  expect_equal(by_two$G[c(1, 5, 9)], c("O1: lo, H: u", "O1: lo, H: v", "O1: mid, H: u"))
  expect_equal(nrow(apa_means(fit, by = "g", labels = c(o1 = "Rating"))), 12)
  expect_match(apa_means(fit, by = "g", labels = c(o1 = "Rating"))$G[1], "Rating: lo", fixed = TRUE)
})

test_that("contrasts of ordinal and multinomial models are within categories", {
  skip_on_cran()
  skip_if_not_installed("MASS")
  skip_if_not_installed("ordinal")
  skip_if_not_installed("nnet")
  skip_if_not_installed("emmeans")
  d <- ordinal_data()
  fits <- list(
    ordinal_fit(),
    ordinal::clm(o1 ~ g + h + x, data = d),
    nnet::multinom(o1 ~ g + h + x, data = d, trace = FALSE)
  )
  for (fit in fits) {
    result <- apa_contrasts(fit, contrast = "g")
    shown <- !result$G %in% categories
    expect_equal(result$G[!shown], categories)
    expect_equal(result$G[2:4], paste0(em, c("b", "c", "c"), " ", minus, " ", c("a", "a", "b")))
    expected <- as.data.frame(modelbased::estimate_contrasts(fit, contrast = "g", backend = "emmeans"))
    expected <- expected[order(match(expected$Response, c("lo", "mid", "hi"))), ]
    difference <- as.numeric(sub(minus, "-", unpad(result$Difference[shown])))
    expect_lt(max(abs(difference - expected$Difference)), .0051)
  }
  expect_match(
    apa_note(result),
    "Values are differences between estimated probabilities of each category of O1 (the first level minus the second).",
    fixed = TRUE
  )
  # Each category has its heading when it has one contrast
  expect_equal(apa_contrasts(fits[[1]], contrast = "h")$H[c(1, 3, 5)], categories)
  expect_equal(nrow(apa_contrasts(fits[[1]], contrast = "h", backend = "emmeans")), 6)
})

test_that("p-values are adjusted for the contrasts within categories", {
  skip_on_cran()
  skip_if_not_installed("ordinal")
  skip_if_not_installed("emmeans")
  # (modelbased adjusts for the comparisons of different categories, too)
  fit <- ordinal::clm(o1 ~ g + h + x, data = ordinal_data())
  adjusted <- \(method) {
    x <- modelbased::estimate_contrasts(fit, contrast = "g", p_adjust = method)
    modelbased_categories(as.data.frame(x), attributes(x), "contrasts")$d
  }
  emmeans_p <- \(method) as.data.frame(summary(
    pairs(emmeans::emmeans(fit, ~ g | o1, mode = "prob")),
    adjust = method
  ))$p.value
  raw <- adjusted("none")$p
  expect_equal(raw, emmeans_p("none"), tolerance = .001)
  expect_equal(adjusted("tukey")$p, emmeans_p("tukey"), tolerance = .001)
  expect_equal(adjusted("sidak")$p, emmeans_p("sidak"), tolerance = .001)
  # Other methods adjust for all of the table, as in other models
  expect_equal(adjusted("holm")$p, stats::p.adjust(raw, "holm"), tolerance = 1e-6)
  expect_error(apa_contrasts(fit, contrast = "g", p_adjust = "sup-t"), "not available for models with outcome categories")
})

test_that("comparisons of different outcome categories give an error", {
  skip_on_cran()
  skip_if_not_installed("MASS")
  fit <- ordinal_fit()
  for (comparison in c("reference", "meandev", "poly")) {
    expect_error(apa_contrasts(fit, contrast = "g", comparison = comparison), "different categories of the outcome")
  }
  expect_error(apa_means(lm(cbind(mpg, hp) ~ factor(am), data = mtcars), by = "am"), "several outcomes")
})

test_that("slopes of ordinal models have a row or a heading for each category", {
  skip_on_cran()
  skip_if_not_installed("MASS")
  fit <- ordinal_fit()
  average <- apa_slopes(fit, trend = "x")
  expect_equal(average$O1, c("lo", "mid", "hi"))
  expect_match(
    apa_note(average),
    "Values are average slopes of X (the expected change in the probability of each category of O1 for a one-unit increase in X).",
    fixed = TRUE
  )
  slopes <- as.data.frame(modelbased::estimate_slopes(fit, trend = "x"))
  expect_equal(as.numeric(sub(minus, "-", unpad(average$Slope))), round(slopes$Slope, 2))
  simple <- apa_slopes(fit, trend = "x", by = "g")
  expect_equal(simple$G[c(1, 5, 9)], categories)
  expect_match(apa_note(simple), "at each value of G.", fixed = TRUE)
  expect_error(
    apa_slopes(MASS::polr(o1 ~ g * x, data = transform(ordinal_data(), g = as.numeric(g)), Hess = TRUE),
      trend = "x", by = "g", johnson_neyman = TRUE
    ),
    "one linear predictor"
  )
})

# Contrasts that are not between means of two levels ----

test_that("contrasts of a numeric variable compare its slopes", {
  skip_on_cran()
  fit <- lm(mpg ~ wt * am, data = cars_data())
  result <- apa_contrasts(fit, contrast = "wt", by = "am")
  expect_equal(colnames(result), c("Am", "Difference", "*SE*", "95% CI", "*t*(28)", "*p*"))
  expect_equal(result$Am, paste("Manual", minus, "Auto"))
  expect_equal(unpad(sub(minus, "-", result$Difference)), sprintf("%.2f", stats::coef(fit)[["wt:amManual"]]))
  expect_match(
    apa_note(result),
    "Values are differences between slopes of Wt (the expected change in Mpg for a one-unit increase in Wt) across levels of Am (the first level minus the second).",
    fixed = TRUE
  )
  expect_error(apa_contrasts(fit, contrast = "wt", by = "am", sd = 1), "differences between slopes")
  # Values of the variable are means
  means <- apa_contrasts(fit, contrast = "wt=c(2,3)", by = "am")
  expect_match(apa_note(means), "differences between estimated marginal means of Mpg", fixed = TRUE)
  skip_if_not_installed("emmeans")
  other <- apa_contrasts(fit, contrast = "wt", by = "am", backend = "emmeans")
  expect_match(apa_note(other), "differences between slopes of Wt", fixed = TRUE)
})

test_that("contrasts that are not pairs keep modelbased's names", {
  skip_on_cran()
  fit <- lm(mpg ~ cyl, data = cars_data())
  names <- list(poly = c("Linear", "Quadratic"), helmert = c("Helmert 1", "Helmert 2"), `b1=b2` = "b1=b2")
  for (comparison in names(names)) {
    result <- apa_contrasts(fit, contrast = "cyl", comparison = comparison)
    expect_equal(result$Contrast, names[[comparison]])
    expect_match(apa_note(result), "Values are contrasts of estimated marginal means of Mpg.", fixed = TRUE)
    expect_no_match(apa_note(result), "first level")
  }
})

test_that("the note says that values were transformed", {
  skip_on_cran()
  times <- \(x) x * 100
  fit <- lm(mpg ~ cyl + wt, data = cars_data())
  said <- "Values were transformed after they were estimated."
  expect_match(apa_note(apa_means(fit, by = "cyl", transform = times)), said, fixed = TRUE)
  expect_match(apa_note(apa_contrasts(fit, contrast = "cyl", transform = times)), said, fixed = TRUE)
  expect_match(apa_note(apa_slopes(fit, trend = "wt", transform = times)), said, fixed = TRUE)
  expect_no_match(apa_note(apa_means(fit, by = "cyl")), "transformed")
  expect_no_match(apa_note(apa_means(lm(log(mpg) ~ cyl, data = cars_data()), by = "cyl", transform = exp)), "transformed")
  # Percentages are not bounded like probabilities
  percent <- apa_means(glm(am ~ wt, binomial, data = mtcars), by = "wt=c(2,4)", transform = times)
  expect_match(unpad(percent$Probability[2]), "^[0-9]+[.]")
})

test_that("means that are back-transformed from the link scale are not called that scale", {
  skip_on_cran()
  fit <- glm(carb ~ cyl, family = poisson, data = cars_data())
  note <- apa_note(apa_means(fit, by = "cyl", predict = "link", transform = exp))
  expect_match(
    note,
    "Estimates are on the response scale (computed on the log scale and then back-transformed).",
    fixed = TRUE
  )
  expect_no_match(note, "on the log scale.", fixed = TRUE)
  logit <- glm(am ~ cyl, family = binomial, data = cars_data())
  expect_true("Probability" %in% colnames(apa_means(logit, by = "cyl", predict = "link", transform = plogis)))
  doubled <- apa_note(apa_means(fit, by = "cyl", predict = "link", transform = \(x) 2 * x))
  expect_match(doubled, "computed on the log scale and then transformed", fixed = TRUE)
})

test_that("values of thousands have commas", {
  expect_equal(unpad(modelbased_values(c(1958.141, -2005))), c("1,958.14", paste0(minus, "2,005.00")))
  expect_equal(unpad(modelbased_values(c(1000, 2000))), c("1,000", "2,000"))
})
