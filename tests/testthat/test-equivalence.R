d <- local({
  set.seed(3)
  d <- data.frame(
    group = factor(rep(c("A", "B"), c(30, 45))),
    anx = rnorm(75, 50, 10),
    str = rnorm(75, 20, 4)
  )
  d$post <- d$anx + rnorm(75, 1, 5)
  d
})
# The p-value from two one-sided t.test() calls
tost <- function(..., bounds) {
  max(
    stats::t.test(..., mu = bounds[1], alternative = "greater")$p.value,
    stats::t.test(..., mu = bounds[2], alternative = "less")$p.value
  )
}
plain <- function(x) trimws(gsub("[\u00a0\u2007]", " ", x))
shown_p <- function(tbl) plain(tbl[["*p*~equiv~"]])
as_shown <- function(p) plain(the$pvalue_formatter(p))
shown_ci <- function(x) {
  paste0("[", paste(sub("-", "\u2212", formatC(x, format = "f", digits = 2)), collapse = ", "), "]")
}

test_that("equivalence tests equal two one-sided t tests", {
  skip_on_cran()
  a <- d$anx[d$group == "A"]
  b <- d$anx[d$group == "B"]
  for (bounds in list(c(-5, 5), c(-1, 9), c(-9, 1), c(1, 4))) {
    for (equal in c(TRUE, FALSE)) {
      test <- stats::t.test(a, b, var.equal = equal, conf.level = .9)
      row <- add_equivalence(tibble::tibble(t = 1), test, bounds)
      expect_equal(row$p_equivalence, tost(a, b, var.equal = equal, bounds = bounds))
      expect_equal(c(row$CI_low, row$CI_high), as.numeric(test$conf.int))
      expect_equal(row$Mean_difference, mean(a) - mean(b))
      tbl <- apa_htest(d, anx ~ group, var_equal = equal, equivalence = bounds)
      expect_equal(shown_p(tbl), as_shown(row$p_equivalence))
      expect_equal(plain(tbl[["90% CI"]]), shown_ci(test$conf.int))
    }
  }
  # A single number gives symmetric bounds
  expect_equal(
    apa_htest(d, anx ~ group, equivalence = 5),
    apa_htest(d, anx ~ group, equivalence = c(-5, 5))
  )
})

test_that("paired and one-sample tests have equivalence tests", {
  skip_on_cran()
  paired <- apa_htest(d, Pair(anx, post) ~ 1, equivalence = 2)
  expect_equal(shown_p(paired), as_shown(tost(d$anx, d$post, paired = TRUE, bounds = c(-2, 2))))
  one <- apa_htest(d, anx ~ 1, mu = 48, equivalence = c(-2, 5))
  expect_equal(shown_p(one), as_shown(tost(d$anx, bounds = 48 + c(-2, 5))))
  expect_equal(plain(one[["*M*~diff~"]]), plain(the$number_formatter(mean(d$anx) - 48)))
  expect_match(apa_note(one), "difference between the mean and 48", fixed = TRUE)
})

test_that("bounds in standard deviations use the SD of Cohen's d", {
  a <- d$anx[d$group == "A"]
  b <- d$anx[d$group == "B"]
  pairs <- list(d$anx, d$post)
  expect_equal(
    (mean(a) - mean(b)) / equivalence_sd(list(a, b), "cohens_d", TRUE),
    effectsize::cohens_d(a, b, pooled_sd = TRUE)$Cohens_d
  )
  expect_equal(
    (mean(a) - mean(b)) / equivalence_sd(list(a, b), "cohens_d", FALSE),
    effectsize::cohens_d(a, b, pooled_sd = FALSE)$Cohens_d
  )
  for (kind in c("av", "z", "rm")) {
    es <- effectsize::repeated_measures_d(d$anx, d$post, method = kind, adjust = FALSE)
    expect_equal((mean(d$anx) - mean(d$post)) / equivalence_sd(pairs, paste0("d_", kind)), es[[1]])
  }

  sd <- sqrt((var(a) + var(b)) / 2)
  tbl <- apa_htest(d, anx ~ group, equivalence = .5, equivalence_units = "sd")
  expect_equal(shown_p(tbl), as_shown(tost(a, b, bounds = c(-.5, .5) * sd)))
  expect_equal(plain(tbl[["90% CI"]]), shown_ci(stats::t.test(a, b, conf.level = .9)$conf.int / sd))
  # d is that of the usual table
  expect_equal(tbl[["Cohen's *d*"]], apa_htest(d, anx ~ group)[["Cohen's *d*"]])
  expect_match(apa_note(tbl), "between \u22120.5 and 0.5 standard deviations", fixed = TRUE)
  expect_match(apa_note(tbl), "This test is approximate", fixed = TRUE)

  # The units of the outcome do not matter
  rescaled <- transform(d, anx = anx * 1000)
  result <- apa_htest(rescaled, anx ~ group, equivalence = .5, equivalence_units = "sd")
  same <- c("90% CI", "*p*~equiv~", "Cohen's *d*")
  expect_equal(as.data.frame(result)[same], as.data.frame(tbl)[same])
  paired <- apa_htest(d, Pair(anx, post) ~ 1, equivalence = .2, equivalence_units = "sd", effect_size = "d_z")
  expect_equal(shown_p(paired), as_shown(tost(d$anx, d$post, paired = TRUE, bounds = c(-.2, .2) * sd(d$anx - d$post))))
})

test_that("correlations use Fisher's z", {
  r <- cor(d$anx, d$str)
  se <- 1 / sqrt(72)
  p <- max(
    pnorm((atanh(r) - atanh(-.3)) / se, lower.tail = FALSE),
    pnorm((atanh(r) - atanh(.3)) / se)
  )
  tbl <- apa_htest(d, anx ~ str, test = "cor", equivalence = .3)
  expect_equal(shown_p(tbl), as_shown(p))
  usual <- apa_htest(d, anx ~ str, test = "cor", ci = .9)
  expect_equal(tbl[["90% CI"]], usual[["90% CI"]])
  expect_match(apa_note(tbl), "whether the correlation is between \u2212.3 and .3", fixed = TRUE)
  # Fisher's z needs more than three pairs
  expect_no_error(small <- apa_htest(d[1:3, ], anx ~ str, test = "cor", equivalence = .3))
  expect_equal(shown_p(small), "")
})

test_that("the interval is within the bounds exactly when the test is significant", {
  set.seed(1)
  agree <- replicate(400, {
    x <- rnorm(12, runif(1, -1, 1))
    y <- rnorm(20)
    sd <- if (runif(1) < .5) equivalence_sd(list(x, y), "cohens_d")
    row <- add_equivalence(tibble::tibble(Cohens_d = 0), stats::t.test(x, y), c(-1, .8), sd = sd)
    (row$p_equivalence < .05) == (row$CI_low > -1 && row$CI_high < .8)
  })
  expect_true(all(agree))
})

test_that("bounds can differ by outcome", {
  tbl <- apa_htest(
    d,
    anx + str ~ group,
    equivalence = list(str = c(-1, 3), anx = 5),
    labels = c(anx = "Anxiety", str = "Stress")
  )
  by <- function(v, bounds) as_shown(tost(d[[v]][d$group == "A"], d[[v]][d$group == "B"], bounds = bounds))
  expect_equal(shown_p(tbl), c(by("anx", c(-5, 5)), by("str", c(-1, 3))))
  note <- apa_note(tbl)
  expect_match(note, "each difference is within its equivalence bounds", fixed = TRUE)
  expect_match(note, "The bounds are \u22125 to 5 for Anxiety and \u22121 to 3 for Stress.", fixed = TRUE)
  expect_equal(
    apa_htest(d, anx + str ~ group, equivalence = c(anx = 5, str = 2)),
    apa_htest(d, anx + str ~ group, equivalence = list(anx = 5, str = 2))
  )
  pairs <- apa_htest(d, Pair(anx, post) ~ 1, equivalence = list("anx vs. post" = 2))
  expect_equal(shown_p(pairs), shown_p(apa_htest(d, Pair(anx, post) ~ 1, equivalence = 2)))
})

test_that("an effect size and another confidence level can be asked for", {
  tbl <- apa_htest(d, anx ~ group, equivalence = 5, effect_size = "hedges_g", ci = .95)
  expect_true(all(c("Hedges' *g*", "*M*~diff~", "95% CI") %in% colnames(tbl)))
  expect_match(apa_note(tbl), "Hedges' *g* uses the average", fixed = TRUE)
  expect_match(plain(apa_note(tbl)), "CI = confidence interval for *M*~diff~", fixed = TRUE)
  # Without equivalence tests, nothing changes
  usual <- apa_htest(d, anx ~ group)
  expect_true(all(c("Cohen's *d*", "95% CI") %in% colnames(usual)))
  expect_no_match(apa_note(usual), "equiv")
})

test_that("test results that were already computed have equivalence tests", {
  columns <- c("*M*~diff~", "90% CI", "*p*~equiv~")
  same <- function(object, data) expect_equal(as.data.frame(object)[columns], as.data.frame(data)[columns])
  same(
    apa_htest(t.test(anx ~ group, d), equivalence = 5),
    apa_htest(d, anx ~ group, equivalence = 5)
  )
  same(
    apa_htest(t.test(d$anx, d$post, paired = TRUE), equivalence = 2),
    apa_htest(d, Pair(anx, post) ~ 1, equivalence = 2)
  )
  one <- apa_htest(t.test(d$anx, mu = 48), equivalence = 2)
  same(one, apa_htest(d, anx ~ 1, mu = 48, equivalence = 2))
  expect_match(apa_note(one), "difference between the mean and 48", fixed = TRUE)
  cors <- apa_htest(cor.test(d$anx, d$str), equivalence = .3)
  data <- apa_htest(d, anx ~ str, test = "cor", equivalence = .3)
  expect_equal(as.data.frame(cors)[columns[-1]], as.data.frame(data)[columns[-1]])
  tests <- list(Anxiety = t.test(anx ~ group, d), Stress = t.test(str ~ group, d))
  several <- apa_htest(tests, equivalence = list(Anxiety = 5, Stress = 2), effect_size = "cohens_d")
  expect_equal(shown_p(several), shown_p(apa_htest(d, anx + str ~ group, equivalence = c(anx = 5, str = 2))))
  expect_match(apa_note(several), "Cohen's *d* is approximated from *t*", fixed = TRUE)
})

test_that("notes and sentences report the equivalence test", {
  tbl <- apa_htest(d, anx + str ~ group, equivalence = 5)
  note <- apa_note(tbl)
  expect_match(note, "*p*~equiv~ is the larger *p*-value of two one-sided tests", fixed = TRUE)
  expect_match(note, "(Lakens, 2017; Schuirmann, 1987)", fixed = TRUE)
  expect_match(apa_note(tbl, exclude = "citations"), "between \u22125 and 5, so a small value", fixed = TRUE)
  expect_no_match(apa_note(tbl, exclude = "methods"), "one-sided tests")
  text <- plain(apa_text(tbl, "anx"))
  expect_match(text, "*M*~diff~ = ", fixed = TRUE)
  expect_match(text, "90% CI", fixed = TRUE)
  expect_match(text, "*p*~equiv~", fixed = TRUE)
  expect_match(apa_text(tbl, "anx", statistics = "p_equivalence"), "^\\*p\\*~equiv~")
  expect_s3_class(apa_flextable(tbl), "flextable")
})

test_that("equivalence tests that cannot be done give an error", {
  t_test <- function(...) apa_htest(d, anx ~ group, ...)
  expect_error(apa_htest(d, anx ~ group, test = "wilcoxon", equivalence = 2), "only with")
  expect_error(apa_htest(d, anx ~ str, test = "cor", method = "spearman", equivalence = .2), "only with")
  expect_error(apa_htest(wilcox.test(anx ~ group, d), equivalence = 2), "only with")
  expect_error(apa_htest(d, list(t = anx ~ group, cor = anx ~ str), equivalence = 2), "different kinds")
  expect_error(
    apa_htest(list(t.test(anx ~ group, d), cor.test(d$anx, d$str)), equivalence = 2),
    "different kinds"
  )
  expect_error(t_test(equivalence = 2, alternative = "less"), "one-sided")
  expect_error(apa_htest(t.test(anx ~ group, d, alternative = "less"), equivalence = 2), "one-sided")
  expect_error(t_test(equivalence = 2, mu = 1), "Give both bounds")
  expect_error(apa_htest(t.test(anx ~ group, d, mu = 1), equivalence = 2), "Give both bounds")
  expect_error(t_test(equivalence = 0), "greater than 0")
  expect_error(t_test(equivalence = c(3, -1)), "must be less than")
  expect_error(t_test(equivalence = c(1, 2, 3)), "one or two numbers")
  expect_error(t_test(equivalence = "2"), "one or two numbers")
  expect_error(t_test(equivalence = c(-Inf, 2)), "one or two numbers")
  expect_error(t_test(equivalence = list(2)), "needs the name")
  expect_error(t_test(equivalence = list(str = 2)), "not in the table")
  expect_error(apa_htest(d, anx + str ~ group, equivalence = list(str = 2)), "no bounds for")
  expect_error(apa_htest(d, anx ~ str, test = "cor", equivalence = 1), "between -1 and 1")
  expect_error(apa_htest(d, anx ~ str, test = "cor", equivalence = .2, equivalence_units = "sd"), "for .*t.* tests")
  expect_error(t_test(equivalence = .5, equivalence_units = "sd", effect_size = "hedges_g"), "cannot be")
  expect_error(apa_htest(t.test(anx ~ group, d), equivalence = .5, equivalence_units = "sd"), "needs the data")
  # Errors name the user's call (CODE-2)
  error <- tryCatch(t_test(equivalence = 0), error = identity)
  expect_equal(as.character(error$call[[1]]), "apa_htest")
})

test_that("columns named Difference keep their header in flextables", {
  skip_on_cran()
  header <- function(x) {
    rows <- apa_flextable(x)$header$content$data
    vapply(rows[nrow(rows), ], \(cell) paste(cell$txt, collapse = ""), character(1), USE.NAMES = FALSE)
  }
  expect_equal(header(tibble::tibble(Variable = "a", Difference = 2.5)), c("Variable", "Difference"))
  expect_true("Difference" %in% header(apa_pairwise(transform(d, g = rep(c("a", "b", "c"), 25)), anx ~ g)))
  skip_if_not_installed("modelbased")
  skip_if_not_installed("marginaleffects")
  fit <- lm(mpg ~ factor(cyl), mtcars)
  expect_true("Difference" %in% header(apa_contrasts(fit, "cyl", equivalence = 4)))
})

# Coefficients (apa_parameters()) ----

cars <- transform(mtcars, cyl = factor(cyl), am = factor(am))
# The p-value of an estimate, by hand
by_hand <- function(b, se, bounds, df = Inf) {
  max(1 - pt((b - bounds[1]) / se, df), pt((b - bounds[2]) / se, df))
}
column <- function(tbl, name) plain(tbl[[name]])
# Without the spaces that align the limits of intervals
squeeze <- function(x) gsub("[^0-9.,\u2212]", "", x)

test_that("a two-group coefficient has the equivalence test of Student's t test", {
  tbl <- apa_parameters(lm(anx ~ group, d), equivalence = c(-2, 6))
  test <- apa_htest(transform(d, group = factor(group, c("B", "A"))), anx ~ group, var_equal = TRUE, equivalence = c(-2, 6))
  expect_equal(shown_p(tbl), c("", shown_p(test)))
  expect_equal(squeeze(tbl[["90% CI"]])[2], squeeze(test[["90% CI"]]))
})

test_that("only the named coefficients are tested, by term, variable, or coefficient", {
  skip_on_cran()
  fit <- lm(mpg ~ factor(cyl) + wt * hp, mtcars)
  s <- summary(fit)$coefficients
  p <- function(i, bounds) as_shown(by_hand(s[i, 1], s[i, 2], bounds, df.residual(fit)))
  tbl <- apa_parameters(fit, equivalence = list(cyl = 4, "hp:wt" = c(-.01, .05)))
  expected <- c("", p(2, c(-4, 4)), p(3, c(-4, 4)), "", "", p(6, c(-.01, .05)))
  expect_equal(shown_p(tbl), expected)
  expect_equal(shown_p(apa_parameters(fit, equivalence = list("factor(cyl)" = 4, "wt:hp" = c(-.01, .05)))), expected)
  # The bounds of one coefficient replace those of its term
  one <- apa_parameters(fit, equivalence = list("factor(cyl)8" = 2, cyl = 4))
  expect_equal(shown_p(one), c("", p(2, c(-4, 4)), p(3, c(-2, 2)), "", "", ""))
  # All coefficients get the interval
  interval <- confint(fit, level = .9)
  number <- plain(the$number_formatter(interval["wt", ]))
  expect_match(column(tbl, "90% CI")[4], paste(number, collapse = ".*"))
  # One bound is enough when there is one predictor
  expect_equal(
    apa_parameters(lm(mpg ~ cyl, cars), equivalence = 4),
    apa_parameters(lm(mpg ~ cyl, cars), equivalence = list(cyl = 4))
  )
  # Not when a variable is in two terms
  twice <- lm(mpg ~ hp + I(hp^2), mtcars)
  expect_no_error(apa_parameters(twice, equivalence = list("I(hp^2)" = .1)))
  expect_no_error(apa_parameters(twice, equivalence = list(hp = .1)))
  names <- lm(y ~ `my x`, setNames(mtcars[c("mpg", "wt")], c("y", "my x")))
  expect_equal(shown_p(apa_parameters(names, equivalence = list("my x" = 7)))[1], "")
})

test_that("coefficients use the standard errors in the table", {
  skip_if_not_installed("sandwich")
  fit <- lm(mpg ~ wt + hp, mtcars)
  se <- sqrt(diag(sandwich::vcovHC(fit, "HC3")))
  tbl <- apa_parameters(fit, equivalence = list(hp = .05), vcov = "HC3")
  expect_equal(shown_p(tbl)[3], as_shown(by_hand(coef(fit)[["hp"]], se[["hp"]], c(-.05, .05), 29)))
  expect_match(apa_note(tbl), "HC3")
})

test_that("bounds are ratios when the table shows ratios", {
  logistic <- glm(vs ~ hp + am, cars, family = binomial)
  s <- summary(logistic)$coefficients
  p <- as_shown(by_hand(s["hp", 1], s["hp", 2], c(-1, 1) * log(1.05)))
  tbl <- apa_parameters(logistic, equivalence = list(hp = 1.05))
  expect_equal(shown_p(tbl), c("", p, ""))
  expect_equal(shown_p(apa_parameters(logistic, equivalence = list(hp = 1 / 1.05)))[2], p)
  expect_equal(shown_p(apa_parameters(logistic, equivalence = list(hp = c(1 / 1.05, 1.05))))[2], p)
  wald <- exp(confint.default(logistic, level = .9))["hp", ]
  expect_match(column(tbl, "90% CI for *OR*")[2], paste(plain(the$number_formatter(wald)), collapse = ".*"))
  note <- apa_note(tbl)
  expect_match(note, "the odds ratio of Hp is between 0.952 and 1.05", fixed = TRUE)
  expect_match(note, "Confidence intervals are Wald intervals", fixed = TRUE)
  expect_match(plain(apa_text(tbl, "hp")), "^\\*OR\\* = .*90% CI.*\\*p\\*~equiv~")

  # Without ratios, bounds are on the scale of B
  b <- apa_parameters(logistic, equivalence = list(hp = .05), exponentiate = FALSE)
  expect_equal(shown_p(b)[2], as_shown(by_hand(s["hp", 1], s["hp", 2], c(-.05, .05))))
  expect_true("90% CI" %in% colnames(b))

  counts <- MASS::glm.nb(Days ~ Sex + Age, MASS::quine)
  s <- summary(counts)$coefficients
  tbl <- apa_parameters(counts, equivalence = list(Sex = 1.5))
  expect_equal(shown_p(tbl)[2], as_shown(by_hand(s[2, 1], s[2, 2], c(-1, 1) * log(1.5))))
  expect_match(apa_note(tbl), "the incidence rate ratio of ", fixed = TRUE)

  # t tests when the dispersion is estimated
  gamma <- glm(hp ~ wt, mtcars, family = Gamma("log"))
  s <- summary(gamma)$coefficients
  expect_equal(
    shown_p(apa_parameters(gamma, equivalence = 1.5))[2],
    as_shown(by_hand(s[2, 1], s[2, 2], c(-1, 1) * log(1.5), 30))
  )
})

test_that("fixed effects of mixed models have equivalence tests", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  skip_if_not_installed("pbkrtest")
  fit <- lme4::lmer(Reaction ~ Days + (Days | Subject), lme4::sleepstudy)
  tbl <- apa_parameters(fit, equivalence = 14)
  s <- as.data.frame(parameters::model_parameters(fit, effects = "fixed", ci_method = "kenward", ci = .9))
  p <- as_shown(by_hand(s$Coefficient[2], s$SE[2], c(-14, 14), s$df_error[2]))
  days <- which(trimws(gsub("[^A-Za-z]", "", tbl[[1]])) == "Days")[1]
  expect_equal(shown_p(tbl)[days], p)
  expect_equal(sum(!shown_p(tbl) %in% c("", NA)), 1)
  expect_equal(squeeze(tbl[["90% CI"]])[days], squeeze(shown_ci(c(s$CI_low[2], s$CI_high[2]))))
  expect_match(plain(apa_text(tbl, "Days")), "*p*~equiv~", fixed = TRUE)

  odds <- lme4::glmer(cbind(incidence, size - incidence) ~ period + (1 | herd), lme4::cbpp, family = binomial)
  s <- summary(odds)$coefficients
  tbl <- apa_parameters(odds, equivalence = list(period = 2, period4 = c(.1, 1.2)), random = FALSE)
  expect_equal(shown_p(tbl), c(
    "",
    as_shown(by_hand(s[2, 1], s[2, 2], c(-1, 1) * log(2))),
    as_shown(by_hand(s[3, 1], s[3, 2], c(-1, 1) * log(2))),
    as_shown(by_hand(s[4, 1], s[4, 2], log(c(.1, 1.2))))
  ))
})

test_that("notes of coefficients say what was tested", {
  skip_on_cran()
  fit <- lm(mpg ~ cyl + wt, cars)
  expect_match(
    apa_note(apa_parameters(fit, equivalence = list(wt = 1), labels = c(wt = "Weight"))),
    "the coefficient of Weight is between \u22121 and 1",
    fixed = TRUE
  )
  expect_match(
    apa_note(apa_parameters(fit, equivalence = list(cyl = 4))),
    "each coefficient of Cyl is between \u22124 and 4",
    fixed = TRUE
  )
  several <- apa_parameters(fit, equivalence = list(cyl = 4, wt = 4))
  expect_match(apa_note(several), "whether each coefficient is within its equivalence bounds", fixed = TRUE)
  expect_match(apa_note(several), "The bounds are \u22124 to 4 for Cyl and \u22124 to 4 for Wt.", fixed = TRUE)
  expect_no_match(apa_note(several, exclude = "methods"), "one-sided tests")
  expect_match(plain(apa_text(several, "wt")), "90% CI .*\\*p\\*~equiv~")
  expect_s3_class(apa_flextable(several), "flextable")
})

test_that("bounds of coefficients that do not fit give an error", {
  fit <- lm(mpg ~ cyl + wt, cars)
  logistic <- glm(vs ~ hp, mtcars, family = binomial)
  expect_error(apa_parameters(fit, equivalence = 2), "must name the predictors")
  expect_error(apa_parameters(fit, equivalence = list(x = 2)), "not in the model")
  expect_error(apa_parameters(fit, equivalence = list(cyl = 2, 3)), "needs the name")
  expect_error(apa_parameters(fit, equivalence = list(wt = -1)), "greater than 0")
  expect_error(apa_parameters(logistic, equivalence = 1), "cannot be 1")
  expect_error(apa_parameters(logistic, equivalence = c(-1, 1)), "greater than 0")
  expect_error(apa_parameters(logistic, equivalence = c(2, 1.5)), "must be less than")
  expect_error(apa_parameters(fit, equivalence = list(wt = 2), ci = 2), "between 0 and 1")
  expect_error(apa_parameters(list(a = fit), equivalence = list(wt = 2)), "lists of models")
  expect_error(apa_parameters(aov(mpg ~ cyl, cars), equivalence = 2), "works only with models")
  expect_error(apa_parameters(MASS::polr(cyl ~ wt, cars), equivalence = 2), "works only with models")
})

# Contrasts (apa_contrasts()) ----

test_that("equivalence tests of contrasts equal those of emmeans and marginaleffects", {
  skip_if_not_installed("emmeans")
  skip_if_not_installed("marginaleffects")
  fit <- lm(mpg ~ cyl + wt, cars)
  pairs <- emmeans::contrast(emmeans::emmeans(fit, "cyl"), "pairwise", adjust = "none")
  expected <- as.data.frame(emmeans::test(pairs, delta = 4, side = "equivalence"))$p.value
  tbl <- apa_contrasts(pairs, equivalence = 4)
  expect_equal(shown_p(tbl), as_shown(expected))
  # Bounds that are not symmetric
  bounds <- c(-7, 1)
  x <- marginaleffects::avg_comparisons(fit, variables = "cyl", equivalence = bounds)
  tbl <- apa_contrasts(marginaleffects::avg_comparisons(fit, variables = "cyl"), equivalence = bounds)
  expect_equal(shown_p(tbl), as_shown(x$p.value.equiv))
})

test_that("contrasts of a model have equivalence tests and matching intervals", {
  skip_on_cran()
  skip_if_not_installed("modelbased")
  skip_if_not_installed("marginaleffects")
  fit <- lm(mpg ~ cyl + wt, cars)
  d <- as.data.frame(modelbased::estimate_contrasts(fit, "cyl"))
  p <- function(bounds) as_shown(mapply(by_hand, d$Difference, d$SE, MoreArgs = list(bounds = bounds, df = 28)))
  tbl <- apa_contrasts(fit, "cyl", equivalence = c(-1, 5))
  expect_equal(shown_p(tbl), p(c(-1, 5)))
  interval <- as.data.frame(modelbased::estimate_contrasts(fit, "cyl", ci = .9))
  expect_equal(tbl[["90% CI"]], apa_contrasts(fit, "cyl", ci = .9)[["90% CI"]])
  expect_false("*d*" %in% colnames(tbl))
  expect_true("*d*" %in% colnames(apa_contrasts(fit, "cyl", equivalence = 4, effect_size = TRUE)))
  expect_true("95% CI" %in% colnames(apa_contrasts(fit, contrast = cyl, equivalence = 4, ci = .95)))
  # Output of modelbased, whose intervals are 95% intervals
  expect_equal(
    as.data.frame(apa_contrasts(modelbased::estimate_contrasts(fit, "cyl"), equivalence = c(-1, 5))),
    as.data.frame(tbl)
  )

  # Standard deviations
  sds <- apa_contrasts(fit, "cyl", equivalence = .5, equivalence_units = "sd")
  expect_equal(shown_p(sds), p(c(-.5, .5) * sigma(fit)))
  expect_equal(
    squeeze(sds[["90% CI for *d*"]])[3],
    squeeze(shown_ci(c(interval$CI_low[3], interval$CI_high[3]) / sigma(fit)))
  )
  expect_match(apa_note(sds), "approximate, because the standard deviation is estimated", fixed = TRUE)
  given <- apa_contrasts(fit, "cyl", equivalence = .5, equivalence_units = "sd", sd = 6)
  expect_equal(shown_p(given), p(c(-3, 3)))
  expect_no_match(apa_note(given), "approximate")

  # Rows under headings
  by <- apa_contrasts(lm(mpg ~ am * cyl, cars), "am", by = "cyl", equivalence = 4)
  expect_equal(sum(shown_p(by) != ""), 3)
})

test_that("equivalence tests of contrasts are not adjusted, and the note says so", {
  skip_on_cran()
  skip_if_not_installed("modelbased")
  skip_if_not_installed("marginaleffects")
  skip_if_not_installed("emmeans")
  fit <- lm(mpg ~ cyl + wt, cars)
  sentence <- "The equivalence tests are not adjusted for multiple comparisons."
  adjusted <- apa_contrasts(fit, "cyl", equivalence = 4, p_adjust = "holm")
  plain_tbl <- apa_contrasts(fit, "cyl", equivalence = 4)
  same <- c("90% CI", "*p*~equiv~")
  expect_equal(as.data.frame(adjusted)[same], as.data.frame(plain_tbl)[same])
  expect_no_match(apa_note(plain_tbl), sentence, fixed = TRUE)
  tukey <- apa_contrasts(pairs(emmeans::emmeans(fit, "cyl")), equivalence = 4)
  multcomp <- if (rlang::is_installed("multcomp")) {
    apa_contrasts(
      marginaleffects::hypotheses(
        marginaleffects::avg_predictions(fit, by = "cyl"),
        hypothesis = ~pairwise,
        multcomp = "holm"
      ),
      equivalence = 4
    )
  }
  for (tbl in purrr::compact(list(adjusted, tukey, multcomp))) {
    expect_match(apa_note(tbl), sentence, fixed = TRUE)
    expect_match(apa_note(tbl), "Confidence intervals are not adjusted.", fixed = TRUE)
  }
})

test_that("contrasts that are ratios or differences in probabilities have equivalence tests", {
  skip_if_not_installed("marginaleffects")
  skip_if_not_installed("modelbased")
  skip_if_not_installed("emmeans")
  fit <- glm(vs ~ am, cars, family = binomial)
  s <- summary(fit)$coefficients
  p <- as_shown(by_hand(-s[2, 1], s[2, 2], log(c(.5, 4))))
  odds <- apa_contrasts(pairs(emmeans::emmeans(fit, "am"), type = "response"), equivalence = c(.5, 4))
  expect_equal(shown_p(odds), p)
  expect_match(apa_note(odds), "whether the odds ratio is between 0.5 and 4", fixed = TRUE)
  # The interval is recovered from marginaleffects' own
  me <- marginaleffects::avg_comparisons(fit, comparison = "lnoravg", transform = "exp")
  tbl <- apa_contrasts(me, equivalence = c(.25, 2))
  expect_equal(shown_p(tbl), p)
  expect_equal(
    tbl[["90% CI"]],
    apa_contrasts(marginaleffects::avg_comparisons(
      fit,
      comparison = "lnoravg", transform = "exp", conf_level = .9
    ))[["90% CI"]]
  )
  probability <- apa_contrasts(fit, "am", equivalence = .4)
  d <- as.data.frame(modelbased::estimate_contrasts(fit, "am"))
  expect_equal(shown_p(probability), as_shown(by_hand(d$Difference, d$SE, c(-.4, .4))))
  expect_match(apa_note(probability), "between \u2212.4 and .4", fixed = TRUE)
})

test_that("equivalence tests of contrasts that cannot be done give an error", {
  skip_if_not_installed("marginaleffects")
  skip_if_not_installed("modelbased")
  fit <- lm(mpg ~ cyl + wt, cars)
  logistic <- glm(vs ~ am, cars, family = binomial)
  avg <- marginaleffects::avg_comparisons
  expect_error(apa_contrasts(avg(fit), equivalence = 4), "contrasts of one variable")
  expect_error(apa_contrasts(marginaleffects::hypotheses(fit), equivalence = 4), "not with other hypotheses")
  expect_error(apa_contrasts(fit, "cyl", equivalence = list(cyl = 4)), "one or two numbers")
  expect_error(apa_contrasts(fit, "cyl", equivalence = 1, equivalence_units = "sd", effect_size = FALSE), "cannot be")
  expect_error(apa_contrasts(logistic, "am", equivalence = 2), "differences in probabilities")
  expect_error(apa_contrasts(logistic, "am", equivalence = .2, equivalence_units = "sd"), "continuous outcomes")
  expect_error(
    suppressWarnings(apa_contrasts(avg(logistic, comparison = "ratioavg"), equivalence = 2)),
    "standard errors"
  )
  expect_error(apa_contrasts(avg(fit, variables = "cyl", equivalence = c(-1, 1))), "use `equivalence`")
})
