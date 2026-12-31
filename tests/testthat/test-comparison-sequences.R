# Sequences of models and the model to compare with, in
# apa_performance_comparison()

m <- function(outcome, ..., data = mtcars) {
  lm(reformulate(c(...), outcome), data = data)
}
mpg <- list(m("mpg", "wt"), m("mpg", "wt", "hp"), m("mpg", "wt", "hp", "qsec"))
qsec <- list(m("qsec", "wt"), m("qsec", "wt", "hp"))
plain <- function(x) gsub("\u00a0|&nbsp;", " ", as.character(x))
note_of <- function(x) plain(apa_note(x))
digits <- function(x) as.numeric(gsub("[^0-9.-]", "", gsub("\u2212", "-", x)))

test_that("each sequence has a heading and its own comparisons", {
  skip_on_cran()
  x <- apa_performance_comparison(list(MPG = mpg, Time = qsec))
  expect_s3_class(x, "apa7_tbl")
  expect_equal(x$Model, c(
    "MPG", "\u2003Model 1", "\u2003Model 2", "\u2003Model 3",
    "Time", "\u2003Model 1", "\u2003Model 2"
  ))
  a <- apa_performance_comparison(mpg)
  b <- apa_performance_comparison(qsec)
  expect_equal(names(x), names(a))
  for (column in names(a)[-1]) {
    # The same numbers as in separate tables
    expect_equal(digits(x[[column]][2:4]), digits(a[[column]]))
    expect_equal(digits(x[[column]][6:7]), digits(b[[column]]))
    expect_equal(x[[column]][c(1, 5)], c("", ""))
  }
  expect_match(note_of(x), "*N* = 32.", fixed = TRUE)
  # One sequence, and sequences without names
  expect_equal(nrow(apa_performance_comparison(list(MPG = mpg))), 4)
  expect_equal(apa_performance_comparison(list(mpg, qsec))$Model[c(1, 5)], c("Sequence 1", "Sequence 2"))
  # As separate arguments
  expect_equal(apa_performance_comparison(MPG = mpg, Time = qsec), x)
})

test_that("compare_with = \"first\" compares every model with the first", {
  x <- apa_performance_comparison(mpg, compare_with = "first")
  test <- anova(mpg[[1]], mpg[[3]])
  expect_equal(digits(x[["*F*"]][3]), round(test$F[2], 2))
  expect_equal(digits(x[["&Delta;*R*^2^"]][3]), round(summary(mpg[[3]])$r.squared - summary(mpg[[1]])$r.squared, 2))
  expect_match(note_of(x), "change in fit from the first model", fixed = TRUE)
  expect_no_match(note_of(x), "previous")
  expect_false("Compared with" %in% names(x))
  # The second model has the same reference as before
  expect_equal(x[["*F*"]][2], apa_performance_comparison(mpg)[["*F*"]][2])
  expect_match(plain(apa_text(x, "Model 3")), "*F*(2, 28)", fixed = TRUE)
})

test_that("compare_with names the models to compare with", {
  x <- apa_performance_comparison(mpg, compare_with = c("Model 3" = "Model 1"))
  expect_equal(x[["Compared with"]], c("", "Model 1", "Model 1"))
  expect_equal(x[["*F*"]], apa_performance_comparison(mpg, compare_with = "first")[["*F*"]])
  expect_match(note_of(x), "change in fit from the comparison model", fixed = TRUE)
  # In sequences, names apply where there is a model of that name
  s <- apa_performance_comparison(list(MPG = mpg, Time = qsec), compare_with = c("Model 3" = "Model 1"))
  expect_equal(s[["Compared with"]], c("", "", "Model 1", "Model 1", "", "", "Model 1"))
})

test_that("compare_with works with robust tests and models refit by ML", {
  skip_on_cran()
  skip_if_not_installed("sandwich")
  x <- apa_performance_comparison(mpg, compare_with = "first", vcov = "HC3")
  b <- coef(mpg[[3]])[3:4]
  v <- sandwich::vcovHC(mpg[[3]], "HC3")[3:4, 3:4]
  expect_equal(digits(x[["*F*"]][3]), round(drop(b %*% solve(v) %*% b) / 2, 2))
  skip_if_not_installed("lme4")
  d <- lme4::sleepstudy
  d$z <- sin(seq_len(nrow(d)))
  l <- list(
    lme4::lmer(Reaction ~ 1 + (1 | Subject), d),
    lme4::lmer(Reaction ~ Days + (1 | Subject), d),
    lme4::lmer(Reaction ~ Days + z + (1 | Subject), d)
  )
  x <- apa_performance_comparison(l, compare_with = "first")
  test <- suppressMessages(anova(l[[1]], l[[3]]))
  expect_equal(digits(x[["*&chi;*^2^"]][3]), round(test$Chisq[2], 2))
  expect_match(note_of(x), "refit by maximum likelihood")
})

test_that("models that are not nested with their comparison model have no test", {
  models <- list(A = m("mpg", "wt"), B = m("mpg", "wt", "hp"), C = m("mpg", "hp", "qsec"))
  x <- apa_performance_comparison(models, compare_with = "first")
  expect_true(is.na(x[["*F*"]][3]) || x[["*F*"]][3] == "")
  expect_match(note_of(x), "C has no test of the change in fit, because it does not simply add predictors to the model that it is compared with.", fixed = TRUE)
  # In sequences, the note names the sequence
  x <- apa_performance_comparison(list(MPG = models, Time = qsec))
  expect_match(note_of(x), "MPG: C has no test", fixed = TRUE)
})

test_that("a sequence that cannot be compared keeps the order of the columns", {
  mixed <- list(m("mpg", "wt"), m("qsec", "wt"))
  x <- apa_performance_comparison(list(Mixed = mixed, Time = qsec))
  expect_equal(names(x), names(apa_performance_comparison(qsec)))
  expect_match(note_of(x), "Mixed: Changes in fit are not shown", fixed = TRUE)
})

test_that("the note gives the sample size of each sequence", {
  small <- mtcars[1:20, ]
  x <- apa_performance_comparison(list(
    All = mpg,
    Some = list(m("mpg", "wt", data = small), m("mpg", "wt", "hp", data = small))
  ))
  expect_match(note_of(x), "*N* = 32 (All) and 20 (Some).", fixed = TRUE)
})

test_that("apa_text() finds the models of sequences", {
  x <- apa_performance_comparison(list(MPG = mpg, Time = qsec))
  expect_equal(apa_text(x, c("Time", "Model 2")), apa_text(apa_performance_comparison(qsec), "Model 2"))
  expect_equal(apa_text(x, "Model 3"), apa_text(apa_performance_comparison(mpg), "Model 3"))
  expect_error(apa_text(x, "Model 2"), "Give the sequence first")
})

test_that("lavaan models have sequences and comparison models", {
  skip_on_cran()
  skip_if_not_installed("lavaan")
  d <- lavaan::HolzingerSwineford1939
  d$sex <- factor(d$sex)
  fits <- function(group) {
    f <- function(...) {
      lavaan::cfa("visual =~ x1 + x2 + x3
                   textual =~ x4 + x5 + x6", data = d, group = group, ...)
    }
    list(
      Configural = f(),
      Metric = f(group.equal = "loadings"),
      Scalar = f(group.equal = c("loadings", "intercepts")),
      Strict = f(group.equal = c("loadings", "intercepts", "residuals"))
    )
  }
  s <- list(School = fits("school"), Sex = fits("sex"))
  x <- apa_performance_comparison(s, compare_with = c(Strict = "Metric"))
  expect_equal(nrow(x), 10)
  expect_equal(x[["Compared with"]][c(2:5, 10)], c("", "Configural", "Metric", "Metric", "Metric"))
  test <- lavaan::lavTestLRT(s$Sex$Metric, s$Sex$Strict)
  change <- x[["Change from comparison model_&Delta;*&chi;*^2^"]]
  expect_equal(digits(change[10]), round(test[["Chisq diff"]][2], 2))
  cfi <- vapply(s$Sex, lavaan::fitMeasures, numeric(1), fit.measures = "cfi")
  expect_equal(
    digits(x[["Change from comparison model_&Delta;CFI"]][10]),
    round(unname(cfi["Strict"] - cfi["Metric"]), 3)
  )
  expect_match(note_of(x), "change from the comparison model.", fixed = TRUE)
  expect_match(note_of(x), "&Delta;*&chi;*^2^ is a likelihood ratio", fixed = TRUE)
  first <- apa_performance_comparison(s$School, compare_with = "first")
  expect_true("Change from first model_&Delta;CFI" %in% names(first))
  # Only fit statistics: no comparisons, so no column that names the models
  fit <- apa_performance_comparison(s$School, metrics = "CFI", compare_with = c(Strict = "Metric"))
  expect_named(fit, c("Model", "CFI"))
  expect_s3_class(apa_flextable(x, table_width = "landscape"), "flextable")
  # A sequence of another kind of model
  expect_error(apa_performance_comparison(list(a = s$School, b = mpg)), "same kind of model")
})

test_that("unusable sequences and comparison models give errors", {
  expect_error(apa_performance_comparison(mpg, compare_with = "Model 1"), "must be")
  expect_error(apa_performance_comparison(mpg, compare_with = 1), "must be")
  expect_error(apa_performance_comparison(mpg, compare_with = c(X = "Model 1")), "not in the list")
  expect_error(apa_performance_comparison(mpg, compare_with = c("Model 1" = "Model 2")), "listed before it")
  expect_error(apa_performance_comparison(mpg, compare_with = c("Model 2" = "Model 2")), "listed before it")
  expect_error(apa_performance_comparison(list(mpg, mpg[[1]])), "not both")
  expect_error(apa_performance_comparison(list(a = mpg, b = list())), "number 2 has none")
  expect_error(apa_performance_comparison(list(a = mpg, a = qsec)), "own name")
  expect_error(apa_performance_comparison(list(a = mpg, b = qsec), compare_with = c(X = "Model 1")), "not in any sequence")
  logistic <- list(glm(am ~ wt, binomial, mtcars))
  expect_error(apa_performance_comparison(list(a = mpg, b = logistic)), "same kind of model")
})

test_that("stars on p-values keep the p-values", {
  s <- list(
    A = lm(mpg ~ wt, mtcars),
    B = lm(mpg ~ wt + hp, mtcars),
    C = lm(mpg ~ wt + hp + qsec, mtcars)
  )
  expect_no_warning(x <- apa_performance_comparison(s, starred = "p"))
  p <- anova(s$A, s$B, s$C)[["Pr(>F)"]]
  expect_equal(x[["*p*"]][1], "")
  expect_match(x[["*p*"]][2], "^\\.001\\^")
  expect_match(x[["*p*"]][2], strrep("\\\\\\*", if (p[2] <= .001) 3 else 2))
  expect_match(x[["*p*"]][3], "\\.25")
  expect_no_match(x[["*p*"]][3], "*", fixed = TRUE)
  expect_match(apa_note(x), "\u2264", fixed = TRUE)
  # In several sequences, and with the p-values of other tests
  expect_no_warning(x <- apa_performance_comparison(list(One = s, Two = s[1:2]), starred = "p"))
  expect_match(x[["*p*"]][c(3, 7)], "\\.001\\^")
  g <- list(A = glm(am ~ 1, binomial, mtcars), B = glm(am ~ wt, binomial, mtcars))
  expect_no_warning(x <- apa_performance_comparison(g, starred = c("p", "deltaR2")))
  expect_match(x[["*p*"]][2], "<\\.001\\^")
})

test_that("starring the change in R2 does not hide that of the first model", {
  m1 <- lm(mpg ~ wt, data = mtcars)
  m2 <- lm(mpg ~ wt + hp, data = mtcars)
  plain <- apa_performance_comparison(m1, m2)
  starred <- apa_performance_comparison(m1, m2, starred = "deltaR2")
  expect_equal(trimws(starred[["&Delta;*R*^2^"]][1]), trimws(plain[["&Delta;*R*^2^"]][1]))
  expect_match(starred[["&Delta;*R*^2^"]][2], "*", fixed = TRUE)
})
