# Terms of formulas that are computed from the data

d_formula <- mtcars
d_formula$am <- factor(d_formula$am, labels = c("Automatic", "Manual"))
number <- \(x) as.numeric(gsub("\u2212", "-", gsub("[^0-9.\u2212-]", "", x)))

test_that("outcomes computed in the formula are the ones tested", {
  result <- apa_htest(d_formula, log(mpg) ~ am)
  tt <- t.test(log(mpg) ~ am, d_formula)
  expect_equal(result$Variable, "Mpg (log)")
  expect_equal(number(result[[6]]), round(unname(tt$statistic), 2))
  expect_equal(number(result$`Automatic_*M*`), round(unname(tt$estimate[1]), 2))
  # Each term is one outcome
  result <- apa_htest(d_formula, qsec - wt + I(mpg * 2) ~ am)
  expect_equal(result$Variable, c("Qsec - wt", "Mpg * 2"))
  expect_equal(number(result$`Manual_*M*`[2]), round(2 * mean(mtcars$mpg[mtcars$am == 1]), 2))
  expect_equal(apa_htest(d_formula, cbind(mpg, wt) ~ am)$Variable, c("Mpg", "Wt"))
  # The label is that of the variable, and constants are found
  k <- 1
  expect_equal(apa_htest(d_formula, log(mpg) ~ am, labels = c(mpg = "Mileage"))$Variable, "Mileage (log)")
  expect_equal(apa_htest(d_formula, I(mpg + k) ~ am)$Variable, "Mpg + k")
  expect_match(apa_text(result <- apa_htest(d_formula, log(mpg) ~ am), "log(mpg)"), "*t*(", fixed = TRUE)
})

test_that("predictors, pairs, and conditions can be computed in the formula", {
  result <- apa_htest(d_formula, mpg ~ exp(wt), test = "cor")
  expect_equal(number(result$`*r*`), round(cor(mtcars$mpg, exp(mtcars$wt)), 2))
  expect_match(apa_note(result), "with Wt (exp)", fixed = TRUE)
  suppressWarnings(result <- apa_htest(d_formula, am ~ cut(wt, 2), test = "chisq"))
  expect_equal(number(result$`*df*`), 1)
  # The order of the levels is that of the formula
  result <- apa_htest(d_formula, mpg ~ factor(am, levels = c("Manual", "Automatic")))
  expect_equal(colnames(result)[2], "Manual_*M*")
  result <- apa_htest(d_formula, Pair(log(mpg), log(qsec)) ~ 1)
  tt <- t.test(log(mtcars$mpg), log(mtcars$qsec), paired = TRUE)
  expect_equal(number(result[["*t*(31)"]]), round(unname(tt$statistic), 2))
  result <- apa_htest(d_formula, list(t = log(mpg) ~ am, cor = mpg ~ log(wt)))
  expect_equal(result$Variable, c("Mpg (log)", "Mpg"))
})

test_that("apa_pairwise() computes terms, too", {
  result <- apa_pairwise(d_formula, log(mpg) ~ factor(cyl))
  means <- tapply(log(mtcars$mpg), mtcars$cyl, mean)
  expect_equal(number(result$Difference), round(unname(c(means[1] - means[2], means[1] - means[3], means[2] - means[3])), 2))
  expect_equal(colnames(result)[1], "Cyl")
  expect_match(apa_note(result), "the means of Mpg (log)", fixed = TRUE)
  long <- data.frame(id = rep(1:10, 2), time = rep(c("a", "b"), each = 10), y = exp(sin(1:20)))
  result <- apa_pairwise(long, log(y) ~ time | id)
  expect_equal(number(result$Difference), round(mean(sin(1:10) - sin(11:20)), 2))
})

test_that("terms that cannot be computed give clear errors", {
  expect_error(apa_htest(d_formula, mpg + 9 ~ am), "I(mpg + 9)", fixed = TRUE)
  expect_error(apa_htest(d_formula, mpg ~ wt * 2, test = "cor"), "I(wt * 2)", fixed = TRUE)
  expect_error(apa_htest(d_formula, log(nothing) ~ am), "has no column")
  expect_error(apa_htest(d_formula, mean(mpg) ~ am), "one value for each row")
  expect_error(apa_htest(d_formula, log(am) ~ vs), "could not be computed")
  # A constant has no effect on the variable, and two variables are an error
  expect_equal(apa_htest(d_formula, mpg ~ am - 1)$Variable, "Mpg")
  expect_error(apa_htest(d_formula, mpg ~ am + vs), "only one variable on the right")
})

test_that("errors of tests name the outcome", {
  d <- transform(d_formula, same = 1, none = NA_real_)
  expect_error(apa_htest(d, mpg + same ~ am), "`same` could not be run.*same value in every row")
  expect_error(apa_htest(d, none ~ am), "`none` could not be run.*no values")
  d$group <- c("one", rep(c("a", "b"), length.out = 31))
  expect_error(apa_pairwise(d, mpg ~ group), "`mpg` could not be run.*only one value: \"one\"")
})

test_that("arguments of other functions give clear errors", {
  expect_error(apa_htest(d_formula, mpg ~ am, subset = wt > 3), "no argument `subset`")
  expect_error(apa_chisq(d_formula, vs ~ am), "does not take a formula")
})

test_that("labels are for whole names and for variables in computed terms", {
  d <- data.frame(Group = rep(c("a", "b"), 20), Age = 40 + sin(1:40), y = 2 + cos(1:40))
  d$`Age at entry` <- 30 + sin(1:40 * 2)
  d$`Total y` <- 3 + sin(1:40 * 3)
  d$`Group size` <- rep(1:2, each = 20)
  labels <- c(Age = "Age (years)", y = "Reaction time", Group = "Condition")
  tbl <- apa_htest(d, Age + `Age at entry` + `Total y` + log(`Total y`) + log(y) ~ Group, labels = labels)
  expect_equal(
    tbl$Variable,
    c("Age (years)", "Age at entry", "Total y", "Total y (log)", "Reaction time (log)")
  )
  expect_match(apa_note(apa_htest(d, y ~ `Group size`, labels = labels)), "groups of Group size", fixed = TRUE)
  expect_equal(colnames(apa_pairwise(d, y ~ `Group size`, labels = labels))[1], "Group size")
  # Default labels, and models
  old <- apa7_defaults(labels = labels)
  withr::defer(do.call(apa7_defaults, old))
  expect_equal(apa_htest(d, `Age at entry` ~ Group)$Variable, "Age at entry")
  fit <- lm(y ~ Age + `Age at entry`, data = d)
  expect_equal(apa_parameters(fit)$Variable, c("Constant", "Age (years)", "Age at entry"))
})

test_that("calls are shown as they are written, and a change of levels as the variable", {
  d <- transform(d_formula, self_es = qsec - 17)
  terms <- apa_htest(
    d,
    scale(self_es) + round(mpg, 1) + rowMeans(cbind(mpg, wt)) + ifelse(hp > 100, 1, 0) + log(mpg, base = 2) ~ am,
    labels = c(mpg = "Mileage")
  )$Variable
  expect_equal(
    terms,
    c(
      "scale(self_es)", "round(Mileage, 1)", "rowMeans(cbind(Mileage, wt))",
      "ifelse(hp > 100, 1, 0)", "log(Mileage, base = 2)"
    )
  )
  tbl <- apa_htest(d, mpg ~ relevel(factor(am), ref = "Manual"), labels = c(am = "Transmission"))
  expect_match(apa_note(tbl), "groups of Transmission without", fixed = TRUE)
  expect_match(colnames(tbl)[2], "^Manual")
  expect_match(apa_note(apa_htest(d, mpg ~ droplevels(am))), "groups of Am without", fixed = TRUE)
  # An underscore in the first header does not split it
  expect_equal(colnames(apa_pairwise(d, mpg ~ cut(self_es, 2)))[1], "cut(self es, 2)")
})
