# Predictors under headings (`predictor_headings`). The checks of every model
# class (helper-model-checks.R) also make a table with a heading.

d <- transform(
  mtcars,
  cyl_n = factor(cyl),
  grp = factor(rep(c("A", "B"), 16)),
  read.x = qsec
)
# Labels, with > for each level of indentation
rows <- function(x, column = 1) gsub("\u2003", ">", trimws(x[[column]], whitespace = "[ ]"))
row_heading <- function(x, heading) which(rows(x) == heading)

test_that("predictors go under headings, in the order of the list", {
  skip_on_cran()
  fit <- lm(mpg ~ wt + hp + qsec + am, d)
  x <- apa_parameters(fit, predictor_headings = list(Features = c("qsec", "wt"), Engine = "hp"))
  expect_equal(rows(x), c("Constant", "Am", "Features", ">Qsec", ">Wt", "Engine", ">Hp"))
  # The values go with their rows
  plain <- apa_parameters(fit)
  label <- gsub("\u2003", "", x[[1]])
  for (v in plain[[1]]) {
    expect_equal(unlist(x[label == v, -1]), unlist(plain[plain[[1]] == v, -1]))
  }
  expect_true(all(x[row_heading(x, "Engine"), -1] == ""))
  # The note and apa_text() are those of the table without headings
  expect_equal(apa_note(x), apa_note(plain))
  expect_equal(apa_text(x, "hp"), apa_text(plain, "hp"))
  expect_s3_class(x, "apa7_tbl")
  # The indentation and the headings are kept when the table is shown
  shown <- apa_flextable(x)$body$dataset[[1]]
  expect_equal(gsub("\u2003", ">", shown), rows(x))
})

test_that("predictors are named by variables, terms, or coefficients", {
  skip_on_cran()
  fit <- lm(mpg ~ log(wt) + cyl_n * hp + grp + read.x, d)
  x <- apa_parameters(fit, predictor_headings = list(
    Controls = c("read.x", "grp"),
    Main_effects = c("wt", "cyl_n"),
    Interaction = "hp:cyl_n"
  ))
  expect_equal(rows(x), c(
    "Constant", "Hp", "Controls", ">Read x", ">Grp\u2013B",
    "Main_effects", ">Wt (log)", ">Cyl n\u20136", ">Cyl n\u20138",
    "Interaction", ">Cyl n\u20136 \u00d7 Hp", ">Cyl n\u20138 \u00d7 Hp"
  ))
  # A variable is not the interaction that it is in
  one <- apa_parameters(fit, predictor_headings = list(A = "hp"))
  expect_equal(tail(rows(one), 2), c("A", ">Hp"))
  # One level, and a transformed term
  expect_equal(tail(rows(apa_parameters(fit, predictor_headings = list(A = "cyl_n8"))), 1), ">Cyl n\u20138")
  expect_equal(tail(rows(apa_parameters(fit, predictor_headings = list(A = "log(wt)"))), 1), ">Wt (log)")
  # A named character vector
  expect_equal(tail(rows(apa_parameters(fit, predictor_headings = c(A = "grp"))), 2)[1], "A")
})

test_that("headings work with labels, standard errors, and equivalence tests", {
  skip_on_cran()
  fit <- lm(mpg ~ wt + hp, d)
  h <- list(Engine = "hp")
  x <- apa_parameters(fit, predictor_headings = h, labels = c(hp = "Horsepower"))
  expect_equal(rows(x), c("Constant", "Wt", "Engine", ">Horsepower"))
  x <- apa_parameters(fit, predictor_headings = h, equivalence = list(hp = .05))
  expect_equal(rows(x), c("Constant", "Wt", "Engine", ">Hp"))
  skip_if_not_installed("sandwich")
  x <- apa_parameters(fit, predictor_headings = h, vcov = ~cyl)
  expect_equal(rows(x), c("Constant", "Wt", "Engine", ">Hp"))
  expect_match(apa_note(x), "cluster")
  # Arguments that are passed on by another function
  wrap <- function(m, ...) apa_parameters(m, ...)
  expect_equal(rows(wrap(fit, predictor_headings = h)), rows(x))
})

test_that("lists of models have headings", {
  skip_on_cran()
  models <- list(
    M1 = lm(mpg ~ qsec + am, d),
    M2 = lm(mpg ~ gear + wt, d),
    M3 = lm(mpg ~ gear + qsec + am + wt + hp, d)
  )
  h <- list(Controls = c("qsec", "am"), Engine = c("wt", "hp"))
  x <- apa_parameters(models, predictor_headings = h, performance_parameters = "R2")
  expect_equal(rows(x, 2), c(
    "", "Constant", "Controls", ">Qsec", ">Am", "*R*^2^",
    "", "Constant", "Gear", "Engine", ">Wt", "*R*^2^",
    "", "Constant", "Gear", "Controls", ">Qsec", ">Am", "Engine", ">Wt", ">Hp", "*R*^2^"
  ))
  expect_equal(apa_text(x, c("M3", "hp")), apa_text(apa_parameters(models), c("M3", "hp")))
  # Side by side, the headings are in the order of the list, although the
  # second model has only the second one
  y <- apa_parameters(models, predictor_headings = h, models = "columns", performance_parameters = "R2")
  expect_equal(rows(y), c("Constant", "Gear", "Controls", ">Qsec", ">Am", "Engine", ">Wt", ">Hp", "*R*^2^"))
  expect_true(all(y[row_heading(y, "Engine"), -1] == ""))
  plain <- apa_parameters(models, models = "columns", performance_parameters = "R2")
  expect_equal(
    unlist(y[rows(y) == ">Wt", -1]),
    unlist(plain[plain[[1]] == "Wt", -1])
  )
  expect_s3_class(apa_flextable(y), "flextable")
  # Without fit statistics, and with them in columns
  z <- apa_parameters(models, predictor_headings = h, models = "columns", performance_parameters = NA)
  expect_equal(rows(z), rows(y)[-9])
  z <- apa_parameters(models, predictor_headings = h, performance_layout = "columns")
  expect_equal(rows(z, 2)[1:5], rows(x, 2)[1:5])
})

test_that("each part of a model has its own headings", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  s <- lme4::sleepstudy
  s$x <- rep(c(1, 3, 2, 5, 4), 36)
  fit <- lme4::lmer(Reaction ~ Days + x + (Days | Subject), s)
  # Random slopes do not go under the headings
  x <- apa_parameters(fit, predictor_headings = list(Time = "Days"))
  expect_equal(rows(x)[1:5], c("Fixed effects", ">Constant", ">X", ">Time", ">>Days"))
  expect_equal(rows(x)[-(1:5)], rows(apa_parameters(fit))[-(1:4)])
  y <- apa_parameters(fit, predictor_headings = list(Time = "Days"), effect_headings = FALSE)
  expect_equal(rows(y)[1:4], c("Constant", "X", "Time", ">Days"))
  expect_equal(rows(y)[-(1:4)], rows(apa_parameters(fit, effect_headings = FALSE))[-(1:3)])
  skip_if_not_installed("pscl")
  fit <- pscl::zeroinfl(art ~ fem + ment | ment, pscl::bioChemists)
  x <- apa_parameters(fit, predictor_headings = list(Mentor = "ment"))
  expect_equal(sum(rows(x) == ">Mentor"), 2)
  expect_equal(rows(x)[1:2], c("Count model", ">Constant"))
})

test_that("rows that are not predictors stay last", {
  x <- apa_parameters(aov(mpg ~ grp + wt, d), predictor_headings = list(A = "grp"))
  expect_equal(rows(x), c("Wt", "A", ">Grp", "Error"))
  skip_if_not_installed("survival")
  fit <- survival::survreg(survival::Surv(time, status) ~ age + sex, survival::lung)
  x <- apa_parameters(fit, predictor_headings = list(Person = c("age", "sex")))
  expect_equal(rows(x), c("Constant", "Person", ">Age", ">Sex", "Log(scale)"))
})

test_that("smooth terms and several outcomes have headings", {
  skip_on_cran()
  skip_if_not_installed("mgcv")
  fit <- mgcv::gam(mpg ~ am + s(wt, k = 5) + s(hp, k = 5), data = d)
  x <- apa_parameters(fit, predictor_headings = list(Engine = c("hp", "am")))
  expect_equal(rows(x), c(
    "Parametric terms", ">Constant", ">Engine", ">>Am", "Smooth terms", ">s(Wt)", ">Engine", ">>s(Hp)"
  ))
  skip_if_not_installed("fixest")
  fit <- fixest::feols(c(mpg, qsec) ~ wt + hp, d)
  x <- apa_parameters(fit, predictor_headings = list(Engine = "hp"))
  expect_equal(rows(x, 2)[1:5], c("", "Constant", "Wt", "Engine", ">Hp"))
  expect_equal(sum(rows(x, 2) == "Engine"), 2)
})

test_that("headings that do not fit the model give an error", {
  skip_on_cran()
  fit <- lm(mpg ~ wt + hp, d)
  expect_error(apa_parameters(fit, predictor_headings = list("wt")), "named by the headings")
  expect_error(apa_parameters(fit, predictor_headings = TRUE), "named by the headings")
  expect_error(apa_parameters(fit, predictor_headings = list(A = 1)), "names of predictors")
  expect_error(apa_parameters(fit, predictor_headings = list(A = "wt", A = "hp")), "more than one heading named")
  expect_error(apa_parameters(fit, predictor_headings = list(A = "wt", B = c("hp", "wt"))), "under more than one heading")
  expect_error(apa_parameters(fit, predictor_headings = list(A = "weight")), "\"weight\", which is not in the model")
  models <- list(lm(mpg ~ wt, d), fit)
  expect_error(apa_parameters(models, predictor_headings = list(A = "weight")), "not in the models")
  e <- expect_error(apa_parameters(models, predictor_headings = list(1)))
  expect_equal(rlang::call_name(e$call), "apa_parameters")
  skip_if_not_installed("lavaan")
  path <- lavaan::sem("mpg ~ hp + wt", d)
  expect_error(suppressWarnings(apa_parameters(path, predictor_headings = list(A = "wt"))), "does not work with this kind of model")
})
