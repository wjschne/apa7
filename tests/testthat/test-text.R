library(apa7)
library(testthat)

minus <- "\u2212"
# Non-breaking spaces as spaces
plain <- function(x) gsub("\u00A0", " ", x)
said <- function(...) plain(apa_text(...))
# Table cells without the spaces that align them
cell <- function(x) gsub("[\u2000-\u200B ]", "", x)

cars <- transform(
  mtcars,
  am = factor(am),
  cyl = factor(cyl),
  id = factor(rep(1:8, 4)),
  cond = factor(rep(1:4, each = 8))
)
fit <- lm(mpg ~ wt * cyl, data = cars)

test_that("apa_text() reports the coefficients of linear models", {
  skip_on_cran()
  tbl <- apa_parameters(fit)
  expect_identical(
    said(tbl, "wt"),
    paste0(
      "*B* = ", minus, "5.65, 95% CI [", minus, "8.44, ", minus, "2.85], ",
      "*t*(26) = ", minus, "4.15, *p* < .001"
    )
  )
  # Checked against R, not only against the table
  b <- summary(fit)$coefficients["wt", ]
  ci <- confint(fit)["wt", ]
  expect_identical(
    gsub(minus, "-", said(tbl, "wt")),
    sprintf("*B* = %.2f, 95%% CI [%.2f, %.2f], *t*(26) = %.2f, *p* < .001", b[1], ci[1], ci[2], b[3])
  )
  expect_match(said(apa_parameters(fit, ci = .90), "wt"), "90% CI [", fixed = TRUE)
})

test_that("apa_text() values are those shown in the table", {
  skip_on_cran()
  tbl <- apa_parameters(fit, starred = "Coefficient", bolded = "p")
  plain_tbl <- apa_parameters(fit)
  for (i in seq_len(nrow(tbl))) {
    text <- said(tbl, tbl$Variable[i], c("Coefficient", "SE", "t", "p"))
    p <- cell(plain_tbl$`*p*`[i])
    p <- if (startsWith(p, "<")) sub("<", "< ", p) else paste("=", p)
    expect_identical(
      text,
      paste0(
        "*B* = ", cell(plain_tbl$`*B*`[i]), ", *SE* = ", cell(plain_tbl$`*SE*`[i]),
        ", *t*(26) = ", cell(plain_tbl$`*t*(26)`[i]), ", *p* ", p
      )
    )
  }
})

test_that("apa_text() finds rows by original names and by labels", {
  tbl <- apa_parameters(fit, labels = c(wt = "Weight"))
  expect_identical(apa_text(tbl, "wt"), apa_text(tbl, "Weight"))
  slope <- apa_text(tbl, "wt:cyl6")
  expect_match(plain(slope), "^\\*B\\* = 2.87")
  expect_identical(apa_text(tbl, "wt \u00D7 cyl [6]"), slope)
  expect_identical(apa_text(tbl, "Weight \u00D7 Cyl-6"), slope)
  expect_identical(apa_text(tbl, "(Intercept)"), apa_text(tbl, "Constant"))
})

test_that("apa_text() works after the table is edited", {
  tbl <- apa_parameters(fit)
  expected <- apa_text(tbl, "wt")
  expect_identical(apa_text(dplyr::filter(tbl, Variable != "Constant"), "wt"), expected)
  expect_identical(apa_text(dplyr::select(tbl, 1:2), "wt"), expected)
  # Which table a row is from is not known
  expect_error(apa_text(dplyr::bind_rows(tbl, tbl), "wt"), "more rows")
})

test_that("apa_text() reports z tests and odds ratios of logistic models", {
  logit <- glm(am ~ wt, family = binomial, data = mtcars)
  tbl <- apa_parameters(
    logit,
    predictor_parameters = c("Parameter", "Exp_Coefficient", "Exp_CI", "p")
  )
  expect_match(said(tbl, "wt"), paste0("*z* = ", minus, "2.80, *p* = .005"), fixed = TRUE)
  expect_match(
    said(tbl, "wt", c("Exp_Coefficient", "Exp_CI")),
    "^\\*OR\\* = 0\\.02, 95% CI \\[.*, 0\\.16\\]$"
  )
})

test_that("apa_text() chooses statistics and names those available", {
  tbl <- apa_parameters(fit)
  expect_identical(said(tbl, "wt", c("p", "Std_Coefficient")), paste0("*p* < .001, &beta; = ", minus, ".92"))
  expect_error(apa_text(tbl, "wt", "foo"), "Std_Coefficient")
  # The constant has no standardized coefficient
  expect_error(apa_text(tbl, "Constant", "Std_Coefficient"), "no statistic")
  expect_error(apa_text(tbl, "wt", 1), "statistics")
})

test_that("apa_text() names the estimate of an interval that does not follow it", {
  skip_on_cran()
  tbl <- apa_parameters(fit)
  expect_match(said(tbl, "wt", c("Std_Coefficient", "CI")), "95% CI for *B* [", fixed = TRUE)
  expect_match(said(tbl, "wt", c("Coefficient", "Std_Coefficient", "CI")), "95% CI for *B* [", fixed = TRUE)
  expect_match(said(tbl, "wt", "CI"), "^95% CI for \\*B\\* \\[")
  # A statistic that is not an estimate may come between them
  expect_match(said(tbl, "wt", c("Coefficient", "SE", "CI")), "95% CI [", fixed = TRUE)
  expect_match(said(apa_htest(mtcars, mpg ~ am), statistics = c("Effect_Size", "CI")), "95% CI [", fixed = TRUE)
  expect_match(said(apa_htest(mtcars, mpg ~ am), statistics = "CI"), "95% CI for Cohen's *d* [", fixed = TRUE)
  pairs <- apa_pairwise(cars, mpg ~ cyl)
  expect_match(said(pairs, "4 - 6", c("Effect_Size", "CI")), "95% CI for difference [", fixed = TRUE)
})

test_that("apa_text() reports ANOVA effects with both degrees of freedom", {
  tbl <- apa_anova(fit)
  a <- anova(fit)
  expect_identical(
    said(tbl, "wt:cyl"),
    sprintf("*F*(2, 26) = %.2f, *p* = .12, *&eta;*^2^~p~ = .15", a["wt:cyl", "F value"])
  )
  # The error row is not a result
  expect_error(apa_text(tbl, "Error"), "no result")
  one <- apa_anova(
    lm(mpg ~ cyl, data = cars),
    anova_parameters = c("Parameter", "F", "p", "Effect_Size", "CI")
  )
  expect_match(said(one), "*&eta;*^2^ = .73, 95% CI [.54, .83]", fixed = TRUE)
})

test_that("apa_text() uses the error term of each stratum", {
  d <- transform(cars, time = factor(rep(1:2, 2, each = 8)), dose = factor(rep(1:2, each = 16)))
  f <- aov(mpg ~ time * dose + Error(id / (time * dose)), data = d)
  tbl <- apa_anova(f)
  s <- summary(f)
  expect_match(
    said(tbl, "time"),
    sprintf("*F*(1, 7) = %.2f", s[["Error: id:time"]][[1]][["F value"]][1]),
    fixed = TRUE
  )
  expect_match(
    said(tbl, "time:dose"),
    sprintf("*F*(1, 7) = %.2f", s[["Error: id:time:dose"]][[1]][["F value"]][1]),
    fixed = TRUE
  )

  # A between-subjects effect and a within-subjects effect have different
  # error degrees of freedom
  d$group <- factor(ifelse(as.integer(d$id) <= 4, "a", "b"))
  mixed <- apa_anova(aov(mpg ~ group * cond + Error(id / cond), data = d))
  expect_match(said(mixed, "group"), "*F*(1, 6)", fixed = TRUE)
  expect_match(said(mixed, "cond"), "*F*(3, 18)", fixed = TRUE)
})

test_that("apa_text() uses error degrees of freedom that have a column", {
  skip_if_not_installed("afex")
  tbl <- suppressMessages(apa_anova(afex::aov_ez("id", "mpg", cars, within = "cond")))
  expect_match(said(tbl, "cond"), "^\\*F\\*\\(1\\.74, 12\\.2")
})

test_that("apa_text() stops when the error degrees of freedom are unknown", {
  tbl <- apa_anova(fit)
  attr(tbl, "apa7_text")$df_error[] <- NA
  expect_error(apa_text(tbl, "wt"), "degrees of freedom")
})

test_that("apa_text() reports hypothesis tests", {
  skip_on_cran()
  tt <- t.test(mpg ~ am, data = mtcars)
  expect_match(
    gsub(minus, "-", said(apa_htest(mtcars, mpg ~ am))),
    sprintf("*t*(%.2f) = %.2f, *p* = .001, Cohen's *d* = ", tt$parameter, tt$statistic),
    fixed = TRUE
  )
  two <- apa_htest(mtcars, mpg + wt ~ am)
  expect_error(apa_text(two), "2 results")
  expect_match(said(two, "wt"), "*t*(29.23) = 5.49", fixed = TRUE)
  expect_match(
    suppressWarnings(said(apa_htest(cars, am ~ cyl, test = "chisq"))),
    "^\\*&chi;\\*\\^2\\^\\(2, \\*N\\* = 32\\) = 8\\.74, \\*p\\* = \\.01, Cram\u00E9r's \\*V\\* = \\.52, 95% CI \\["
  )
  expect_match(said(apa_htest(cars, mpg ~ cyl, test = "kruskal")), "^\\*&chi;\\*\\^2\\^\\(2\\) = 25\\.75")
  expect_match(said(apa_htest(cars, mpg ~ cyl, test = "oneway")), "^\\*F\\*\\(2, 18\\.03\\) = 31\\.62")
  expect_identical(
    said(apa_htest(mtcars, mpg ~ wt, test = "cor")),
    paste0("*r*(30) = ", minus, ".87, *p* < .001, 95% CI [", minus, ".93, ", minus, ".74]")
  )
  # htest objects
  expect_match(said(apa_htest(tt)), "*t*(18.33)", fixed = TRUE)
})

test_that("apa_text() names paired variables", {
  d <- reshape(sleep, direction = "wide", idvar = "ID", timevar = "group")
  tbl <- apa_htest(d, Pair(extra.1, extra.2) ~ 1)
  expect_identical(apa_text(tbl, "extra.1 vs. extra.2"), apa_text(tbl))
})

test_that("apa_text() reports pairwise comparisons", {
  tbl <- apa_pairwise(cars, mpg ~ cyl)
  expect_match(
    said(tbl, "4 - 6"),
    "^difference = 6\\.92, 95% CI \\[3\\.75, 10\\.09\\], \\*t\\*\\(12\\.96\\) = 4\\.72, \\*p\\* < \\.001, Cohen's \\*d\\* = 2\\.07, 95% CI \\["
  )
  # Tests without a difference
  dunn <- apa_pairwise(cars, mpg ~ cyl, test = "dunn", ci = .90)
  expect_match(said(dunn, "4 - 6"), "^\\*z\\* = 2\\.10, \\*p\\* = \\.04, \\*r\\*~rb~ = .*, 90% CI \\[")
})

test_that("apa_text() needs a heading when labels repeat", {
  skip_on_cran()
  tbl <- apa_pairwise(cars, mpg + wt ~ cyl)
  expect_error(apa_text(tbl, "4 - 6"), "names 2 results")
  expect_identical(apa_text(tbl, c("mpg", "4 - 6")), apa_text(apa_pairwise(cars, mpg ~ cyl), "4 - 6"))
  expect_identical(apa_text(tbl, c("wt", "4 - 6")), apa_text(apa_pairwise(cars, wt ~ cyl), "4 - 6"))
  expect_error(apa_text(tbl, c("hp", "4 - 6")), "no heading")
  expect_error(apa_text(apa_parameters(fit), c("a", "wt")), "no headings")
})

test_that("apa_text() reports means, contrasts, and slopes", {
  skip_on_cran()
  skip_if_not_installed("modelbased")
  skip_if_not_installed("marginaleffects")
  expect_match(said(apa_means(lm(mpg ~ cyl, cars), by = "cyl"), "6"), "^\\*M\\* = 19\\.74, 95% CI \\[17\\.25, 22\\.23\\]$")
  contrasts <- apa_contrasts(lm(mpg ~ cyl, cars), contrast = "cyl")
  expect_match(said(contrasts, "6 - 4"), paste0("difference = ", minus, "6.92"), fixed = TRUE)
  expect_match(said(contrasts, "6 - 4"), paste0("*d* = ", minus, "2.15, 95% CI ["), fixed = TRUE)
  expect_match(said(apa_slopes(fit, trend = "wt", by = "cyl"), "6"), paste0("slope = ", minus, "2.78"), fixed = TRUE)
})

test_that("apa_text() finds emmeans contrasts below headings", {
  skip_if_not_installed("emmeans")
  means <- emmeans::emmeans(lm(breaks ~ tension * wool, warpbreaks), ~ tension | wool)
  tbl <- apa_contrasts(pairs(means))
  expect_match(said(tbl, c("A", "L - M")), "^difference = 20\\.56")
  expect_match(said(tbl, c("Wool: B", "L - M")), paste0("^difference = ", minus, "0\\.56"))
})

test_that("apa_text() writes Greek letters as math in LaTeX documents", {
  tbl <- apa_htest(cars, mpg ~ cyl, test = "kruskal")
  old <- knitr::opts_knit$get("rmarkdown.pandoc.to")
  on.exit(knitr::opts_knit$set(rmarkdown.pandoc.to = old))
  knitr::opts_knit$set(rmarkdown.pandoc.to = "latex")
  expect_match(said(tbl), "^\\$\\\\chi\\$\\^2\\^\\(2\\) = .*, \\$\\\\epsilon\\$\\^2\\^~R~ = ")
  expect_match(said(apa_parameters(fit), "wt", "Std_Coefficient"), "$\\beta$ = ", fixed = TRUE)
  knitr::opts_knit$set(rmarkdown.pandoc.to = "html")
  expect_match(said(tbl), "^\\*&chi;\\*")
})

test_that("apa_text() reports model fit with the test of the model", {
  tbl <- apa_performance(fit)
  s <- summary(fit)
  expect_identical(
    said(tbl),
    sprintf("*R*^2^ = %s, *F*(5, 26) = %.2f, *p* < .001", sub("^0", "", sprintf("%.2f", s$r.squared)), s$fstatistic[[1]])
  )
  expect_match(said(tbl, statistics = c("R2_adjusted", "AIC")), sprintf("*AIC* = %.2f", AIC(fit)), fixed = TRUE)
  # Shown in the table or not
  expect_identical(apa_text(apa_performance(fit, metrics = "AIC")), apa_text(tbl))
  expect_error(apa_text(tbl, "mpg"), "not used")

  # A model with only a constant has no test
  expect_match(said(apa_performance(lm(mpg ~ 1, mtcars))), "^\\*R\\*\\^2\\^ = [.0]+$")
})

test_that("apa_text() reports the likelihood ratio test of logistic models", {
  logit <- glm(am ~ wt, family = binomial, data = mtcars)
  lr <- anova(glm(am ~ 1, family = binomial, data = mtcars), logit, test = "Chisq")
  expect_identical(
    said(apa_performance(logit)),
    sprintf("*R*^2^~Tjur~ = .62, *&chi;*^2^(1) = %.2f, *p* < .001", lr$Deviance[2])
  )
  gamma <- glm(mpg ~ wt, family = Gamma, data = mtcars)
  expect_match(said(apa_performance(gamma)), "*F*(1, 30) = ", fixed = TRUE)
})

test_that("apa_text() reports model comparisons", {
  skip_on_cran()
  m1 <- lm(mpg ~ wt, mtcars)
  m2 <- lm(mpg ~ wt + hp, mtcars)
  m3 <- lm(mpg ~ wt + hp + cyl + disp, mtcars)
  # Two models have one test, so no row is needed
  a2 <- anova(m1, m2)
  expect_identical(
    said(apa_performance_comparison(m1, m2)),
    sprintf("&Delta;*R*^2^ = .07, *F*(1, 29) = %.2f, *p* = %s", a2$F[2], trimws(cell(apa_p(a2$`Pr(>F)`[2]))))
  )
  tbl <- apa_performance_comparison(list(One = m1, Two = m2, Three = m3), starred = "deltaR2")
  expect_error(apa_text(tbl), "2 results")
  # The error term of anova() is that of the largest model
  a3 <- anova(m1, m2, m3)
  expect_match(said(tbl, "Two"), sprintf("*F*(1, 27) = %.2f", a3$F[2]), fixed = TRUE)
  expect_match(said(tbl, "Three"), sprintf("*F*(2, 27) = %.2f", a3$F[3]), fixed = TRUE)
  # The first model has no change
  expect_identical(said(tbl, "One"), "*R*^2^ = .75")
  expect_error(apa_text(tbl, "One", "deltaR2"), "no statistic")

  logit1 <- glm(am ~ wt, family = binomial, data = mtcars)
  logit2 <- glm(am ~ wt + hp, family = binomial, data = mtcars)
  expect_match(said(apa_performance_comparison(logit1, logit2)), "*&chi;*^2^(1) = 9.12, *p* = .003", fixed = TRUE)
})

test_that("apa_text() reports correlations of two variables", {
  skip_on_cran()
  d <- mtcars[1:4]
  d$cyl[1:5] <- NA
  tbl <- apa_cor(d, labels = c(hp = "Horsepower"))
  # Each pair has its own degrees of freedom
  for (v in c("cyl", "hp")) {
    ct <- cor.test(d$mpg, d[[v]])
    fmt <- function(x) sub("^-0", minus, sprintf("%.2f", x))
    expect_identical(
      said(tbl, c("mpg", v)),
      sprintf(
        "*r*(%d) = %s, *p* < .001, 95%% CI [%s, %s]",
        ct$parameter, fmt(ct$estimate), fmt(ct$conf.int[1]), fmt(ct$conf.int[2])
      )
    )
  }
  expect_identical(apa_text(tbl, c("Horsepower", "Mpg")), apa_text(tbl, c("mpg", "hp")))
  # Two variables have one correlation, with the table's digits
  expect_match(said(apa_cor(d[1:2], digits = 3)), paste0("^\\*r\\*\\(25\\) = ", minus, "\\.866"))

  expect_error(apa_text(tbl), "two variables")
  expect_error(apa_text(tbl, "mpg"), "two variables")
  expect_error(apa_text(tbl, c("mpg", "wt")), "no variable")
  expect_error(apa_text(tbl, c("mpg", "Mpg")), "different")
})

test_that("apa_text() reports rank and partial correlations", {
  skip_on_cran()
  d <- mtcars[1:4]
  expect_match(said(apa_cor(d, method = "spearman"), c("mpg", "hp")), paste0("^&rho; = ", minus))
  expect_match(said(apa_cor(d, partial = TRUE), c("mpg", "cyl")), paste0("^\\*r\\*\\(28\\) = ", minus, "\\.28, \\*p\\* = \\.13"))
  # An adjustment that is not of stats::p.adjust() cannot be computed again, so
  # df that ignore the control variables (correlation 0.8.8) are left out. Later
  # versions of correlation count the control variables, so their df are shown.
  x <- correlation::correlation(d, partial = TRUE, p_adjust = "none")
  attr(x, "p_adjust") <- "other"
  df <- if (all(x$df_error == x$n_Obs - 2)) "" else "\\(28\\)"
  expect_match(said(apa_cor(x), c("mpg", "cyl")), paste0("^\\*r\\*", df, " = ", minus, "\\.28"))
})

test_that("apa_text() names the tables it supports", {
  skip_on_cran()
  expect_error(apa_text(mtcars), "apa_parameters")
  # A kind of model that is not supported
  skip_if_not_installed("lavaan")
  path <- lavaan::sem("mpg ~ wt + hp", data = mtcars)
  expect_error(apa_text(apa_parameters(path), "wt"), "not a table") |> suppressWarnings()
  # Models with several fits each have no single one in a list
  outcomes <- lm(cbind(mpg, qsec) ~ wt, data = cars)
  expect_error(apa_text(apa_performance(list(outcomes, outcomes)), "Model 2"), "not a table")
})

steps <- list(
  lm(mpg ~ wt, data = mtcars),
  lm(mpg ~ wt + hp, data = mtcars),
  lm(mpg ~ wt + hp + qsec, data = mtcars)
)

test_that("apa_text() reports coefficients of lists of models", {
  skip_on_cran()
  tbl <- apa_parameters(steps, labels = c(wt = "Weight"))
  for (i in 1:3) {
    # As in the table of the model alone
    expect_identical(
      apa_text(tbl, c(paste("Model", i), "wt")),
      apa_text(apa_parameters(steps[[i]]), "wt")
    )
  }
  expect_identical(apa_text(tbl, c("Model 2", "Weight")), apa_text(tbl, c("Model 2", "wt")))
  # A variable in one model does not need the model
  expect_identical(apa_text(tbl, "qsec"), apa_text(tbl, c("Model 3", "qsec")))
  expect_error(apa_text(tbl, "wt"), "names 3 results")
  expect_error(apa_text(tbl), "needed")
  expect_error(apa_text(tbl, c("Model 4", "wt")), "no model named")
  expect_error(apa_text(tbl, c("Model 1", "hp")), "no result named")
  expect_error(apa_text(tbl, 2), "must be the name")
  # Rows can be removed, but not added
  expect_identical(apa_text(tbl[1:3, ], c("Model 2", "wt")), apa_text(tbl, c("Model 2", "wt")))
  expect_error(apa_text(rbind(tbl, tbl), "Model 2"), "more rows")
})

test_that("apa_text() reports the change in fit of models in lists", {
  skip_on_cran()
  a <- do.call(anova, steps)
  for (layout in c("rows", "columns")) {
    tbl <- apa_parameters(rlang::set_names(steps, c("A", "B", "C")), performance_layout = layout)
    b <- said(tbl, "B")
    expect_match(b, paste0("*F*(1, 28) = ", sprintf("%.2f", a$F[2])), fixed = TRUE)
    expect_match(b, "^&Delta;")
    expect_identical(apa_text(tbl, "C"), apa_text(do.call(apa_performance_comparison, list(steps)), "Model 3"))
    # The first model is tested against a model with only a constant
    expect_identical(apa_text(tbl, "A"), apa_text(apa_performance(steps[[1]])))
  }
  # The values are those of the rows of the table
  tbl <- apa_parameters(steps)
  shown <- cell(tbl[[3]][tbl$Variable == "&Delta;*R*^2^"])
  expect_match(said(tbl, "Model 2"), paste("=", shown[1]), fixed = TRUE)
  expect_match(said(tbl, "Model 3"), paste("=", shown[2]), fixed = TRUE)
  expect_error(apa_text(apa_parameters(steps, performance_parameters = NULL), "Model 2"), "no fit statistics")

  logistic <- list(glm(am ~ wt, binomial, mtcars), glm(am ~ wt + hp, binomial, mtcars))
  chi2 <- anova(logistic[[1]], logistic[[2]], test = "Chisq")$Deviance[2]
  expect_match(
    said(apa_parameters(logistic), "Model 2"),
    paste0("*&chi;*^2^(1) = ", sprintf("%.2f", chi2)),
    fixed = TRUE
  )
})

test_that("a name of a model and a variable is taken as the model", {
  skip_on_cran()
  tbl <- apa_parameters(list(wt = steps[[1]], hp = steps[[2]]))
  expect_match(apa_text(tbl, "hp"), "^&Delta;")
  expect_match(apa_text(tbl, c("hp", "hp")), "^\\*B\\*")
})

test_that("apa_text() reports the whole-model test of each model in a list", {
  skip_on_cran()
  tbl <- apa_performance(steps)
  expect_identical(apa_text(tbl, "Model 2"), apa_text(apa_performance(steps[[2]])))
  expect_error(apa_text(tbl), "3 models")
  expect_error(apa_text(tbl, "Model 4"), "no model named")
  expect_error(apa_text(tbl, c("Model 1", "wt")), "only their fit")
  expect_identical(apa_text(apa_performance(steps[1])), apa_text(apa_performance(steps[[1]])))
})

test_that("apa_text() reports tests of different kinds in one table", {
  skip_on_cran()
  tbl <- apa_htest(cars, list(t = mpg + hp ~ am, cor = mpg ~ wt, kruskal = qsec ~ cyl))
  # As in the tables of one kind of test
  t <- apa_htest(cars, mpg + hp ~ am)
  expect_identical(apa_text(tbl, c("t", "mpg")), apa_text(t, "mpg"))
  expect_identical(apa_text(tbl, c("Welch's t", "mpg")), apa_text(t, "mpg"))
  expect_identical(apa_text(tbl, "hp"), apa_text(t, "hp"))
  expect_identical(apa_text(tbl, c("cor", "mpg")), apa_text(apa_htest(cars, mpg ~ wt, test = "cor")))
  # (The interval is bootstrapped, so it is compared with this table's)
  expect_match(said(tbl, "qsec"), "^\\*&chi;\\*\\^2\\^\\(2\\) = 10.16, \\*p\\* = .006")
  expect_identical(cell(sub("^.*CI", "", said(tbl, "qsec"))), cell(tbl$`95% CI`[4]))
  # Values of the table
  expect_match(said(tbl, "hp"), paste("=", cell(tbl$Statistic)[2]), fixed = TRUE)
  expect_match(said(tbl, "hp"), paste("=", cell(tbl$Value)[2]), fixed = TRUE)
  expect_error(apa_text(tbl, "mpg"), "names 2 results")
  expect_error(apa_text(tbl), "needed")
  expect_error(apa_text(tbl, c("fisher", "mpg")), "no test named")

  # Tests that were already computed
  objects <- apa_htest(list(t.test(mpg ~ am, mtcars), chisq.test(table(mtcars$cyl, mtcars$am)))) |>
    suppressWarnings()
  expect_match(said(objects, c("t", objects$Variable[1])), "^\\*t\\*\\(18.33\\)")
  expect_match(said(objects, c("chisq", objects$Variable[2])), "^\\*&chi;")
})

test_that("apa_text() reports the fixed effects of lme4 models", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  skip_if_not_installed("pbkrtest")
  fit <- lme4::lmer(Reaction ~ Days + (Days | Subject), data = lme4::sleepstudy)
  tbl <- apa_parameters(fit, labels = c(Days = "Days awake"))
  b <- summary(fit)$coefficients["Days", ]
  # Kenward-Roger df
  expect_match(said(tbl, "Days"), sprintf("*B* = %.2f, 95%% CI [", b[1]), fixed = TRUE)
  expect_match(said(tbl, "Days"), sprintf("*t*(17) = %.2f, *p* < .001", b[3]), fixed = TRUE)
  expect_identical(apa_text(tbl, "Days awake"), apa_text(tbl, "Days"))
  # The same with and without the rows of random effects
  expect_identical(apa_text(apa_parameters(fit, random = FALSE), "Days"), apa_text(tbl, "Days"))
  # A table without random effects has none to report
  expect_error(apa_text(apa_parameters(fit, random = FALSE), "Residual"), "no result named")

  # Different df for each coefficient, as in the table's column
  fit_1 <- lme4::lmer(Reaction ~ Days + (1 | Subject), data = lme4::sleepstudy)
  tbl_1 <- apa_parameters(fit_1)
  expect_match(said(tbl_1, "(Intercept)"), "*t*(22.81)", fixed = TRUE)
  expect_match(said(tbl_1, "Days"), "*t*(161)", fixed = TRUE)

  # Logistic models have z tests, and odds ratios by request
  logistic <- lme4::glmer(
    cbind(incidence, size - incidence) ~ period + (1 | herd),
    data = lme4::cbpp,
    family = binomial
  )
  z <- summary(logistic)$coefficients["period2", ]
  expect_match(said(apa_parameters(logistic), "period2"), sprintf("*z* = %s%.2f", minus, abs(z[3])), fixed = TRUE)
  expect_match(
    said(apa_parameters(logistic), "period2", "Exp_Coefficient"),
    sprintf("*OR* = %.2f", exp(z[1])),
    fixed = TRUE
  )
})

test_that("apa_text() reports the fit of mixed models and its changes", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  skip_if_not_installed("pbkrtest")
  f0 <- lme4::lmer(Reaction ~ 1 + (1 | Subject), data = lme4::sleepstudy)
  f1 <- lme4::lmer(Reaction ~ Days + (1 | Subject), data = lme4::sleepstudy)
  r2 <- performance::r2(f1)
  number <- function(x) sub("^0", "", sprintf("%.2f", x))
  expect_identical(
    said(apa_performance(f1)),
    paste0("*R*^2^~marginal~ = ", number(r2$R2_marginal), ", *R*^2^~conditional~ = ", number(r2$R2_conditional))
  )
  expect_identical(apa_text(apa_performance(list(f0, f1)), "Model 2"), apa_text(apa_performance(f1)))

  comparison <- apa_performance_comparison(f0, f1)
  expect_match(said(comparison), paste0("*&chi;*^2^(1) = ", cell(comparison$`*&chi;*^2^`)[2]), fixed = TRUE)
  expect_match(said(comparison), "^&Delta;")
  # The first model has no change
  expect_no_match(said(comparison, "Model 1"), "Delta|chi")

  # The tests are those in the rows of the table
  tbl <- apa_parameters(list(f1, f0))
  shown <- cell(tbl[[3]][grepl("chi", tbl$Variable)])
  shown <- sub("\\^.*$", "", shown)
  expect_match(said(tbl, "Model 1"), paste0("*&chi;*^2^(1) = ", shown[1]), fixed = TRUE)
  tbl <- apa_parameters(list(f0, f1))
  # A model with only a constant has no test
  expect_identical(said(tbl, "Model 1"), "*R*^2^~marginal~ = .00, *R*^2^~conditional~ = .39")
  shown <- sub("\\^.*$", "", cell(tbl[[3]][tbl$Variable == "*&chi;*^2^(1)"]))
  expect_match(said(tbl, "Model 2"), paste0("*&chi;*^2^(1) = ", shown), fixed = TRUE)
  expect_identical(apa_text(tbl, c("Model 2", "Days")), apa_text(apa_parameters(f1), "Days"))
}) |>
  suppressMessages()

test_that("apa_text() reports nlme models", {
  skip_on_cran()
  skip_if_not_installed("nlme")
  fit <- nlme::lme(distance ~ age + Sex, random = ~ 1 | Subject, data = nlme::Orthodont)
  t <- summary(fit)$tTable["SexFemale", ]
  expect_match(
    said(apa_parameters(fit), "SexFemale"),
    sprintf("*t*(%d) = %s%.2f, *p* = .005", as.integer(t[3]), minus, abs(t[4])),
    fixed = TRUE
  )
})

test_that("apa_text() names the part of a glmmTMB model", {
  skip_on_cran()
  skip_if_not_installed("glmmTMB")
  data(Salamanders, package = "glmmTMB", envir = environment())
  fit <- glmmTMB::glmmTMB(
    count ~ mined + (1 | site),
    ziformula = ~mined,
    family = poisson,
    data = Salamanders
  )
  tbl <- apa_parameters(fit)
  b <- summary(fit)$coefficients
  zero <- said(tbl, c("zero_inflated", "minedno"))
  expect_match(zero, sprintf("*z* = %s%.2f", minus, abs(b$zi["minedno", 3])), fixed = TRUE)
  expect_identical(said(tbl, c("Zero-inflation model", "minedno")), zero)
  expect_match(said(tbl, c("conditional", "minedno")), sprintf("*z* = %.2f", b$cond["minedno", 3]), fixed = TRUE)
  expect_error(apa_text(tbl, "minedno"), "heading first")
  # In a list, the part is named after the model
  tbl <- apa_parameters(list(fit, fit))
  expect_identical(said(tbl, c("Model 2", "zero_inflated", "minedno")), zero)
  expect_error(apa_text(tbl, c("Model 2", "minedno")), "the heading, and the name")
}) |>
  suppressMessages()

# Ordinal, multinomial, survival, and robust models ----

cars$gear_o <- factor(cars$gear, ordered = TRUE)
lung <- na.omit(survival::lung[c("time", "status", "age", "sex", "inst")])
lung$sex <- factor(lung$sex, labels = c("m", "f"))

# "b = , z = " from R's own output (no CI, whose methods differ)
b_test <- function(b, statistic, symbol = "*z*") {
  sprintf("*B* = %.2f, %s = %.2f", b, symbol, statistic)
}
hyphens <- function(x) gsub(minus, "-", x)
# "chi2(df) = value" from a likelihood ratio
lr_text <- function(large, small, df) {
  sprintf("*&chi;*^2^(%d) = %.2f", df, 2 * as.numeric(logLik(large) - logLik(small)))
}
# Text of a list, a comparison, and each model must agree
expect_same_fit_text <- function(m1, m2, ...) {
  tbl <- suppressMessages(apa_parameters(list(m1, m2)))
  comparison <- suppressMessages(apa_performance_comparison(m1, m2))
  s <- c("Chi2", "p")
  expect_identical(said(tbl, "Model 2", s), said(comparison, "Model 2", s))
  expect_identical(said(tbl, "Model 1"), said(apa_performance(m1)))
  expect_identical(
    suppressMessages(said(apa_performance(list(m1, m2)), "Model 2")),
    said(apa_performance(m2))
  )
  tbl
}

test_that("apa_text() reports ordinal models", {
  skip_on_cran()
  m0 <- MASS::polr(gear_o ~ 1, data = cars, Hess = TRUE)
  m1 <- MASS::polr(gear_o ~ wt, data = cars, Hess = TRUE)
  m2 <- MASS::polr(gear_o ~ wt + hp, data = cars, Hess = TRUE)
  tbl <- apa_parameters(m2, labels = c(wt = "Weight"))
  b <- summary(m2)$coefficients
  expect_identical(
    hyphens(said(tbl, "wt", c("Coefficient", "z"))),
    b_test(b["wt", 1], b["wt", 3])
  )
  expect_match(said(tbl, "wt"), "95% CI [", fixed = TRUE)
  expect_identical(said(tbl, "Weight"), said(tbl, "wt"))
  expect_identical(said(tbl, "wt", "Exp_Coefficient"), sprintf("*OR* = %.2f", exp(b["wt", 1])))
  # Thresholds have no test
  expect_match(hyphens(said(tbl, "3|4")), sprintf("^\\*B\\* = %.2f, 95%% CI \\[[^]]+\\]$", b["3|4", 1]))
  expect_identical(said(tbl, "3 | 4"), said(tbl, "3|4"))

  steps <- expect_same_fit_text(m1, m2)
  expect_identical(said(steps, "Model 1", "Chi2"), lr_text(m1, m0, 1))
  expect_identical(said(steps, "Model 2", "Chi2"), lr_text(m2, m1, 1))
  expect_identical(said(apa_performance(m2), statistics = "Chi2"), lr_text(m2, m0, 2))

  skip_if_not_installed("ordinal")
  c1 <- ordinal::clm(gear_o ~ wt, data = cars)
  c2 <- ordinal::clm(gear_o ~ wt + hp, data = cars)
  b <- summary(c2)$coefficients
  expect_identical(
    hyphens(said(apa_parameters(c2), "wt", c("Coefficient", "z"))),
    b_test(b["wt", 1], b["wt", 3])
  )
  expect_identical(said(expect_same_fit_text(c1, c2), "Model 2"), said(steps, "Model 2"))
})

test_that("apa_text() names multinomial coefficients by category and variable", {
  skip_on_cran()
  skip_if_not_installed("nnet")
  m0 <- nnet::multinom(gear_o ~ 1, data = cars, trace = FALSE)
  m1 <- nnet::multinom(gear_o ~ wt, data = cars, trace = FALSE)
  m2 <- nnet::multinom(gear_o ~ wt + hp, data = cars, trace = FALSE)
  s <- summary(m2)
  tbl <- apa_parameters(m2, labels = c(wt = "Weight"))
  flat <- apa_parameters(m2, category_headings = FALSE)
  for (category in c("4", "5")) {
    b <- s$coefficients[category, "wt"]
    expected <- b_test(b, b / s$standard.errors[category, "wt"])
    stats <- c("Coefficient", "z")
    expect_identical(hyphens(said(tbl, c(category, "wt"), stats)), expected)
    expect_identical(hyphens(said(tbl, c(paste(category, "vs. 3"), "Weight"), stats)), expected)
    expect_identical(hyphens(said(flat, c(category, "wt"), stats)), expected)
    expect_identical(hyphens(said(flat, paste0(category, ": Wt"), stats)), expected)
  }
  expect_error(apa_text(tbl, "wt"), "names 2 results")
  expect_error(apa_text(tbl, c("6", "wt")))

  steps <- expect_same_fit_text(m1, m2)
  expect_identical(said(steps, c("Model 2", "5", "wt")), said(tbl, c("5", "wt")))
  expect_identical(said(steps, "Model 1", "Chi2"), lr_text(m1, m0, 2))
  expect_identical(said(steps, "Model 2", "Chi2"), lr_text(m2, m1, 2))

  # With one category compared, the variable is enough
  two <- nnet::multinom(am ~ wt, data = cars, trace = FALSE)
  expect_match(said(apa_parameters(two), "wt"), "^\\*OR\\* = ")
})

test_that("apa_text() reports Cox models", {
  skip_on_cran()
  Surv <- survival::Surv
  m1 <- survival::coxph(Surv(time, status) ~ age, data = lung)
  m2 <- survival::coxph(Surv(time, status) ~ age + sex, data = lung)
  tbl <- apa_parameters(m2)
  b <- summary(m2)$coefficients["sexf", ]
  expect_identical(hyphens(said(tbl, "sexf", c("Coefficient", "z"))), b_test(b[1], b[4]))
  expect_identical(said(tbl, "sexf", "Exp_Coefficient"), sprintf("*HR* = %.2f", b[2]))
  steps <- expect_same_fit_text(m1, m2)
  expect_identical(said(steps, "Model 1", "Chi2"), sprintf("*&chi;*^2^(1) = %.2f", summary(m1)$logtest[1]))
  expect_identical(said(steps, "Model 2", "Chi2"), lr_text(m2, m1, 1))
  expect_identical(
    said(apa_performance(m2), statistics = "Chi2"),
    sprintf("*&chi;*^2^(2) = %.2f", summary(m2)$logtest[1])
  )

  # Conditional logistic regression (clogit() looks for coxph() here)
  coxph <- survival::coxph
  fit <- survival::clogit(case ~ spontaneous + induced + survival::strata(stratum), data = infert)
  b <- summary(fit)$coefficients["induced", ]
  expect_identical(
    said(apa_parameters(fit), "induced", c("Coefficient", "z", "Exp_Coefficient")),
    paste0(b_test(b[1], b[4]), sprintf(", *OR* = %.2f", b[2]))
  )

  # Penalized models, with their own table
  frail <- survival::coxph(Surv(time, status) ~ age + sex + survival::frailty(inst), data = lung)
  b <- summary(frail)$coefficients["sexf", ]
  expect_identical(
    hyphens(said(apa_parameters(frail), "sexf", "Coefficient")),
    sprintf("*B* = %.2f", b[["coef"]])
  )
})

test_that("apa_text() reports parametric survival models", {
  skip_on_cran()
  Surv <- survival::Surv
  m1 <- survival::survreg(Surv(time, status) ~ age, data = lung)
  m2 <- survival::survreg(Surv(time, status) ~ age + sex, data = lung)
  tbl <- apa_parameters(m2)
  b <- summary(m2)$table
  expect_identical(said(tbl, "sexf", c("Coefficient", "z")), b_test(b["sexf", 1], b["sexf", 3]))
  expect_identical(said(tbl, "sexf", "Exp_Coefficient"), sprintf("*TR* = %.2f", exp(b["sexf", 1])))
  expect_identical(
    hyphens(said(tbl, "Log(scale)", c("Coefficient", "z"))),
    b_test(b["Log(scale)", 1], b["Log(scale)", 3])
  )
  steps <- expect_same_fit_text(m1, m2)
  expect_identical(said(steps, "Model 1", "Chi2"), sprintf("*&chi;*^2^(1) = %.2f", summary(m1)$chi))
  expect_identical(said(steps, "Model 2", "Chi2"), lr_text(m2, m1, 1))
})

test_that("apa_text() reports robust regressions", {
  skip_on_cran()
  r1 <- MASS::rlm(mpg ~ wt, data = mtcars)
  r2 <- MASS::rlm(mpg ~ wt + hp, data = mtcars)
  b <- summary(r2)$coefficients["wt", ]
  expect_identical(
    hyphens(said(apa_parameters(r2), "wt", c("Coefficient", "t"))),
    b_test(b[1], b[3], "*t*(29)")
  )
  # M-estimation has neither an R2 nor a test of the model
  scale <- sprintf("*s*~robust~ = %.2f", c(r1$s, r2$s))
  expect_identical(said(apa_performance(r2)), scale[2])
  steps <- apa_parameters(list(r1, r2))
  comparison <- apa_performance_comparison(r1, r2)
  for (i in 1:2) {
    expect_identical(said(steps, paste("Model", i)), scale[i])
    expect_identical(said(comparison, paste("Model", i)), scale[i])
  }

  skip_if_not_installed("robustbase")
  r1 <- robustbase::lmrob(mpg ~ wt, data = mtcars)
  r2 <- robustbase::lmrob(mpg ~ wt + hp, data = mtcars)
  b <- summary(r2)$coefficients["wt", ]
  expect_identical(
    hyphens(said(apa_parameters(r2), "wt", c("Coefficient", "t"))),
    b_test(b[1], b[3], "*t*(29)")
  )
  steps <- expect_same_fit_text(r1, r2)
  expect_identical(
    said(steps, "Model 2", "Chi2"),
    sprintf("*&chi;*^2^(1) = %.2f", anova(r2, r1)$Test.Stat[2])
  )
  expect_match(said(apa_performance(r2)), "^\\*R\\*\\^2\\^~robust~ = \\.83, \\*&chi;\\*\\^2\\^\\(2\\)")

  g1 <- robustbase::glmrob(am ~ wt, family = binomial, data = mtcars)
  g2 <- robustbase::glmrob(am ~ wt + qsec, family = binomial, data = mtcars) |> suppressWarnings()
  b <- summary(g1)$coefficients["wt", ]
  expect_identical(
    hyphens(said(apa_parameters(g1), "wt", c("Coefficient", "z"))),
    b_test(b[1], b[3])
  )
  steps <- suppressWarnings(apa_parameters(list(g1, g2)))
  # One coefficient: the Wald chi-squared is the square of its z
  expect_match(said(steps, "Model 1"), sprintf("*&chi;*^2^(1) = %.2f, *p* = ", b[3]^2), fixed = TRUE)
  expect_match(said(steps, "Model 2"), "^\\*&chi;\\*\\^2\\^\\(1\\) = ")
})

test_that("apa_text() does not report tests of models of different kinds", {
  skip_on_cran()
  Surv <- survival::Surv
  cox <- survival::coxph(Surv(time, status) ~ age, data = lung)
  aft <- survival::survreg(Surv(time, status) ~ age + sex, data = lung)
  # (The table's own test of these models may give NaN)
  tbl <- suppressWarnings(suppressMessages(apa_parameters(list(cox, aft))))
  expect_error(apa_text(tbl, "Model 2"), "no fit statistics")
  # Their coefficients are available
  expect_identical(said(tbl, c("Model 1", "age")), said(apa_parameters(cox), "age"))
})

# Survey, GEE, panel, instrumental-variable, and two-part count models ----

# "F(df1, df2) = value"
f_text <- function(f, df1, df2) {
  sprintf("*F*(%d, %d) = %.2f", as.integer(df1), as.integer(df2), f)
}

test_that("apa_text() reports survey-weighted models", {
  skip_on_cran()
  skip_if_not_installed("survey")
  api <- new.env()
  utils::data("api", package = "survey", envir = api)
  schools <- api$apiclus1
  schools$level <- factor(schools$stype, ordered = TRUE)
  design <- survey::svydesign(id = ~dnum, weights = ~pw, data = schools, fpc = ~fpc)

  m1 <- survey::svyglm(api00 ~ ell, design = design)
  m2 <- survey::svyglm(api00 ~ ell + meals, design = design)
  b <- summary(m2)$coefficients["meals", ]
  expect_identical(
    hyphens(said(apa_parameters(m2), "meals", c("Coefficient", "t"))),
    b_test(b[1], b[3], "*t*(12)")
  )
  tbl <- apa_parameters(list(m1, m2))
  whole <- survey::regTermTest(m1, ~ell, method = "Wald")
  added <- survey::regTermTest(m2, ~meals, method = "Wald")
  expect_identical(said(tbl, "Model 1", "F"), f_text(whole$Ftest, whole$df, whole$ddf))
  expect_identical(said(tbl, "Model 2", "F"), f_text(added$Ftest, added$df, added$ddf))
  expect_match(said(tbl, "Model 2"), "^&Delta;")
  expect_identical(said(tbl, "Model 2"), said(apa_performance_comparison(m1, m2)))
  expect_identical(said(tbl, "Model 1"), said(apa_performance(m1)))

  ordinal <- survey::svyolr(level ~ ell + meals, design = design)
  b <- summary(ordinal)$coefficients
  tbl <- apa_parameters(ordinal)
  expect_identical(
    hyphens(said(tbl, "ell", c("Coefficient", "t"))),
    b_test(b["ell", 1], b["ell", 3], "*t*(12)")
  )
  # The rows are reordered in the table: the thresholds come last
  expect_match(said(tbl, "E|H"), sprintf("*B* = %.2f, 95%% CI [", b["E|H", 1]), fixed = TRUE)
  expect_match(said(apa_performance(ordinal)), "^[*]R[*]\\^2\\^~McFadden~ = [.]04, [*]F[*]\\(2, 12\\)")

  lung_design <- survey::svydesign(~1, weights = ~1, data = lung)
  cox <- survey::svycoxph(survival::Surv(time, status) ~ age + sex, design = lung_design)
  b <- summary(cox)$coefficients["sexf", ]
  expect_identical(
    hyphens(said(apa_parameters(cox), "sexf", c("Coefficient", "z"))),
    b_test(b[["coef"]], b[["z"]])
  )
  # These models have no R2
  expect_match(said(apa_performance(cox)), "^[*]F[*]\\(2, ")
  expect_match(said(apa_performance(cox), statistics = "Concordance"), "^[*]C[*] = [.]60")
})

test_that("apa_text() reports generalized estimating equations", {
  skip_on_cran()
  skip_if_not_installed("geepack")
  pigs <- new.env()
  utils::data("dietox", package = "geepack", envir = pigs)
  d <- pigs$dietox
  d$Cu <- factor(d$Cu)
  g1 <- geepack::geeglm(Weight ~ Time, id = Pig, data = d, corstr = "ar1")
  g2 <- geepack::geeglm(Weight ~ Time + Cu, id = Pig, data = d, corstr = "ar1")
  tbl <- apa_parameters(g2)
  b <- summary(g2)$coefficients["CuCu035", ]
  expect_identical(
    hyphens(said(tbl, "CuCu035", c("Coefficient", "z"))),
    b_test(b[[1]], b[[1]] / b[[2]])
  )
  # The working correlation is in the table, but is not a coefficient
  expect_true(any(grepl("alpha", tbl$Variable)))
  expect_error(apa_text(tbl), "has 4 results")
  steps <- apa_parameters(list(g1, g2))
  a <- anova(g2, g1)
  expect_identical(said(steps, "Model 2"), sprintf("*&chi;*^2^(%d) = %.2f, *p* = .66", a$Df, a$X2))
  expect_identical(said(steps, "Model 1"), said(apa_performance(g1)))
  expect_match(said(steps, "Model 2", "QIC"), "^[*]QIC[*] = 45,130[.]99")

  skip_if_not_installed("gee")
  invisible(utils::capture.output(suppressMessages({
    e1 <- gee::gee(Weight ~ Time, id = Pig, data = d, corstr = "exchangeable")
    e2 <- gee::gee(Weight ~ Time + Cu, id = Pig, data = d, corstr = "exchangeable")
    robust <- apa_parameters(list(e1, e2))
    naive <- apa_parameters(list(e1, e2), se = "naive")
  })))
  b <- summary(e2)$coefficients["CuCu035", ]
  expect_identical(
    hyphens(said(robust, c("Model 2", "CuCu035"), c("Coefficient", "z"))),
    b_test(b[["Estimate"]], b[["Robust z"]])
  )
  # Tests are those of the rows of each table
  for (tbl in list(robust, naive)) {
    shown <- trimws(gsub("[\\^*]+$", "", tbl[["*B*"]][grepl("&chi;", tbl$Variable)]), whitespace = "[\\h\\v]")
    for (i in 1:2) {
      expect_match(said(tbl, paste("Model", i)), paste(" =", shown[i]), fixed = TRUE)
    }
  }
  expect_false(said(robust, "Model 1") == said(naive, "Model 1"))
})

test_that("apa_text() reports panel models, with the standard errors of the table", {
  skip_on_cran()
  skip_if_not_installed("plm")
  firms <- new.env()
  utils::data("Grunfeld", package = "plm", envir = firms)
  p1 <- plm::plm(inv ~ value, data = firms$Grunfeld, index = c("firm", "year"))
  p2 <- plm::plm(inv ~ value + capital, data = firms$Grunfeld, index = c("firm", "year"))
  b <- summary(p2)$coefficients["capital", ]
  expect_identical(
    said(apa_parameters(p2), "capital", c("Coefficient", "t")),
    b_test(b[1], b[3], "*t*(188)")
  )
  f <- summary(p1)$fstatistic
  tbl <- apa_parameters(list(p1, p2))
  expect_identical(said(tbl, "Model 1", "F"), f_text(f$statistic, f$parameter[1], f$parameter[2]))
  # One added coefficient: F is the square of its t
  expect_identical(said(tbl, "Model 2", "F"), f_text(b[3]^2, 1, 188))
  expect_match(said(tbl, "Model 1"), "^[*]R[*]\\^2\\^ = [.]85, [*]R[*]\\^2\\^~within~ = [.]37, [*]F[*]")

  tbl <- apa_parameters(list(p1, p2), vcov = plm::vcovHC)
  robust <- b[1] / sqrt(diag(plm::vcovHC(p2)))[["capital"]]
  expect_identical(said(tbl, "Model 2", "F"), f_text(robust^2, 1, 9))
  expect_match(said(tbl, "Model 1", "F"), "^[*]F[*]\\(1, 9\\)")
})

test_that("apa_text() reports fixed-effects models", {
  skip_on_cran()
  skip_if_not_installed("fixest")
  f1 <- fixest::feols(mpg ~ wt | cyl, data = mtcars)
  f2 <- fixest::feols(mpg ~ wt + hp | cyl, data = mtcars)
  b <- fixest::coeftable(f2)["hp", ]
  tbl <- apa_parameters(list(f1, f2))
  expect_identical(
    hyphens(said(tbl, c("Model 2", "hp"), c("Coefficient", "t"))),
    b_test(b[1], b[3], "*t*(27)")
  )
  w <- fixest::wald(f2, "hp", print = FALSE)
  expect_identical(said(tbl, "Model 2"), sprintf("%s, *p* = .06", f_text(w$stat, w$df1, w$df2)))
  expect_identical(said(tbl, "Model 1"), said(apa_performance(f1)))
  expect_match(said(tbl, "Model 1"), "~within~ = ", fixed = TRUE)
  pois <- fixest::fepois(carb ~ hp | cyl, data = mtcars)
  expect_identical(
    said(apa_parameters(pois), "hp", "Exp_Coefficient"),
    sprintf("*IRR* = %.2f", exp(coef(pois)[["hp"]]))
  )
  expect_match(said(apa_performance(pois)), "^[*]R[*]\\^2\\^~McFadden~ = ")
})

test_that("apa_text() reports instrumental-variable models and tests of instruments", {
  skip_on_cran()
  skip_if_not_installed("ivreg")
  i1 <- ivreg::ivreg(mpg ~ wt | disp, data = mtcars)
  i2 <- ivreg::ivreg(mpg ~ wt + hp | disp + hp, data = mtcars)
  b <- summary(i2)$coefficients["wt", ]
  tbl <- apa_parameters(list(i1, i2))
  expect_identical(
    hyphens(said(tbl, c("Model 2", "wt"), c("Coefficient", "t"))),
    b_test(b[1], b[3], "*t*(29)")
  )
  whole <- summary(i1)$waldtest
  expect_identical(said(tbl, "Model 1"), sprintf("%s, *p* < .001", f_text(whole[1], whole[3], whole[4])))
  expect_match(said(tbl, "Model 2"), "^[*]F[*]\\(1, 29\\) = 9[.]65")
  expect_match(said(tbl, "Model 1", "Sigma"), " = 3.09", fixed = TRUE)
  expect_identical(said(apa_parameters(list(i1)), "Model 1"), said(tbl, "Model 1"))

  # The fit table tests the instruments
  over <- ivreg::ivreg(mpg ~ wt | disp + hp, data = mtcars)
  d <- summary(over, diagnostics = TRUE)$diagnostics
  tests <- apa_performance(over)
  weak <- sprintf("%s, *p* < .001", f_text(d[1, 3], d[1, 1], d[1, 2]))
  for (row in list("Weak_instruments", "wt", c("Weak_instruments", "wt"), c("Weak instruments", "Wt"))) {
    expect_identical(said(tests, row), weak)
  }
  expect_identical(said(tests, "Wu_Hausman", "F"), f_text(d[2, 3], d[2, 1], d[2, 2]))
  expect_identical(said(tests, "Wu\u2013Hausman"), said(tests, "Wu_Hausman"))
  expect_identical(said(tests, "Sargan"), sprintf("*&chi;*^2^(1) = %.2f, *p* = .007", d[3, 3]))
  expect_error(apa_text(tests), "Weak instruments: Wt")
  expect_identical(said(apa_performance(list(i1, over)), c("Model 2", "Sargan")), said(tests, "Sargan"))
  # The text of the first stage is that of its regression
  t <- summary(lm(wt ~ disp + hp, data = mtcars))$coefficients["disp", "t value"]
  expect_match(said(apa_parameters(over, stage = "first"), "disp"), sprintf("= %.2f, ", t), fixed = TRUE)

  skip_if_not_installed("fixest")
  f1 <- fixest::feols(mpg ~ hp | wt ~ disp, data = mtcars)
  f2 <- fixest::feols(mpg ~ hp + qsec | wt ~ disp, data = mtcars)
  expect_identical(said(apa_parameters(f1), "wt"), said(apa_parameters(f1), "Wt"))
  tbl <- apa_parameters(list(f1, f2))
  # R2 is not valid for these models
  expect_match(said(tbl, "Model 1"), "^[*]F[*]\\(2, 29\\)")
  expect_error(apa_text(tbl, "Model 1", "R2"), "no statistic")
})

test_that("apa_text() reports linear models with robust standard errors", {
  skip_on_cran()
  skip_if_not_installed("estimatr")
  r1 <- estimatr::lm_robust(mpg ~ wt, data = mtcars)
  r2 <- estimatr::lm_robust(mpg ~ wt + hp, data = mtcars)
  b <- summary(r2)$coefficients["hp", ]
  tbl <- apa_parameters(list(r1, r2))
  expect_identical(
    hyphens(said(tbl, "hp", c("Coefficient", "t"))),
    b_test(b[1], b[3], "*t*(29)")
  )
  expect_identical(said(tbl, "Model 1", "F"), f_text(r1$fstatistic[1], 1, 30))
  expect_identical(said(tbl, "Model 2", "F"), f_text(b[3]^2, 1, 29))
  expect_identical(said(tbl, "Model 1"), said(apa_performance(r1)))
})

test_that("apa_text() names coefficients of zero-inflated and hurdle models by part", {
  skip_on_cran()
  skip_if_not_installed("pscl")
  articles <- new.env()
  utils::data("bioChemists", package = "pscl", envir = articles)
  d <- articles$bioChemists
  for (fitter in c("zeroinfl", "hurdle")) {
    model <- getExportedValue("pscl", fitter)
    m0 <- do.call(model, list(art ~ 1, data = d))
    m1 <- do.call(model, list(art ~ ment, data = d))
    m2 <- do.call(model, list(art ~ fem + ment, data = d))
    tbl <- apa_parameters(m2)
    flat <- apa_parameters(m2, component_headings = FALSE)
    shown <- c(count = "Count model", zero = if (fitter == "hurdle") "Zero hurdle model" else "Zero-inflation model")
    for (part in c("count", "zero")) {
      b <- summary(m2)$coefficients[[part]]["ment", ]
      expected <- b_test(b[1], b[3])
      stats <- c("Coefficient", "z")
      expect_identical(hyphens(said(tbl, c(part, "ment"), stats)), expected)
      expect_identical(hyphens(said(tbl, c(shown[[part]], "Ment"), stats)), expected)
      expect_identical(hyphens(said(flat, c(part, "ment"), stats)), expected)
      expect_identical(hyphens(said(flat, c(shown[[part]], "Ment"), stats)), expected)
    }
    expect_error(apa_text(tbl, "ment"), "names 2 results")
    # (performance warns about a scoring rule that apa7 does not use)
    steps <- suppressWarnings(apa_parameters(list(m1, m2)))
    fit_table <- suppressWarnings(apa_performance(m2))
    expect_identical(said(steps, c("Model 2", "zero", "ment")), said(tbl, c("zero", "ment")))
    expect_identical(said(steps, "Model 1", "Chi2"), lr_text(m1, m0, 2))
    expect_identical(said(steps, "Model 2", "Chi2"), lr_text(m2, m1, 2))
    expect_identical(said(fit_table, statistics = "Chi2"), lr_text(m2, m0, 4))
  }
})

# Stage 3: pooled, additive, quantile, beta, and other models ----

two <- function(x) gsub("-", minus, formatC(x, format = "f", digits = 2, big.mark = ","), fixed = TRUE)
below_one <- function(x) sub("^0", "", two(x))
p_text <- function(p) if (p < .001) "*p* < .001" else paste0("*p* = ", trimws(gsub("[\u2000-\u200B]", "", apa_p(p))))

test_that("apa_text() reports pooled models after multiple imputation", {
  skip_on_cran()
  skip_if_not_installed("mice")
  set.seed(1)
  imputed <- mice::mice(mice::nhanes2, m = 5, printFlag = FALSE)
  fits <- list(with(imputed, lm(chl ~ bmi)), with(imputed, lm(chl ~ bmi + age)))
  s <- summary(mice::pool(fits[[2]]))
  bmi <- s[s$term == "bmi", ]
  expected <- paste0("*t*(", two(bmi$df), ") = ", two(bmi$statistic), ", ", p_text(bmi$p.value))
  for (tbl in list(apa_parameters(fits[[2]]), apa_parameters(mice::pool(fits[[2]])))) {
    expect_equal(said(tbl, "bmi", c("t", "p")), expected)
  }
  expect_match(said(apa_parameters(fits[[2]]), "age60-99"), "95% CI [", fixed = TRUE)

  d1 <- mice::D1(fits[[2]], fits[[1]])$result
  change <- paste0("*F*(", d1[2], ", ", two(d1[3]), ") = ", two(d1[1]), ", ", p_text(d1[4]))
  tbl <- apa_parameters(fits)
  expect_equal(said(tbl, "Model 2", c("F", "p")), change)
  expect_equal(said(apa_performance_comparison(fits), statistics = c("F", "p")), change)
  r2 <- mice::pool.r.squared(fits[[2]])[1]
  expect_match(said(apa_performance(fits[[2]])), paste0("*R*^2^ = ", below_one(r2), ", *F*(3, "), fixed = TRUE)

  # glm analyses have tests, but no fit statistics
  logistic <- list(with(imputed, glm(hyp ~ bmi, binomial)), with(imputed, glm(hyp ~ bmi + chl, binomial))) |>
    suppressWarnings()
  tbl <- suppressWarnings(apa_parameters(logistic))
  expect_match(said(tbl, "Model 2"), "^\\*F\\*\\(1, ")
})

test_that("apa_text() reports parametric and smooth terms of additive models", {
  skip_on_cran()
  skip_if_not_installed("mgcv")
  fits <- list(mgcv::gam(mpg ~ s(wt), data = mtcars), mgcv::gam(mpg ~ s(wt) + hp, data = mtcars))
  s <- summary(fits[[2]])
  tbl <- apa_parameters(fits[[2]])
  expected <- paste0("*edf* = ", two(s$s.table[1, "edf"]), ", *F* = ", two(s$s.table[1, "F"]), ", ", p_text(s$s.table[1, "p-value"]))
  expect_equal(said(tbl, "s(wt)"), expected)
  expect_equal(said(tbl, "s(Wt)"), expected)
  expect_equal(said(tbl, c("Smooth terms", "s(wt)")), expected)
  expect_equal(said(apa_parameters(fits[[2]], terms = "smooth")), expected)
  hp <- s$p.table["hp", ]
  half <- qt(.975, s$residual.df) * hp[2]
  expect_equal(
    said(tbl, "hp"),
    paste0(
      "*B* = ", two(hp[1]), ", 95% CI [", two(hp[1] - half), ", ", two(hp[1] + half), "], *t*(",
      two(s$residual.df), ") = ", two(hp[3]), ", ", p_text(hp[4])
    )
  )
  expect_equal(said(apa_performance(fits[[2]])), paste0("*R*^2^~adj~ = ", below_one(s$r.sq)))
  expect_match(said(apa_performance(fits[[2]]), statistics = "Deviance_explained"), "^deviance explained = [0-9.]+%$")
  # The statistics of a list are those of its rows
  tbl <- apa_parameters(fits)
  shown <- cell(tbl[[3]][grep("^\\*R\\*\\^2\\^$", cell(tbl[[2]]))])
  expect_equal(said(tbl, "Model 1"), paste0("*R*^2^ = ", shown[1]))
  expect_match(said(apa_performance_comparison(fits)), "^&Delta;\\*R\\*\\^2\\^ = [.0-9]+$")
  # Chi-squared tests, when the scale is known
  bam <- mgcv::bam(am ~ s(wt, k = 4), data = mtcars, family = binomial()) |> suppressWarnings()
  expect_match(said(apa_parameters(bam), "s(wt)"), "&chi;*^2^ = ", fixed = TRUE)
})

test_that("apa_text() reports quantile regressions", {
  skip_on_cran()
  skip_if_not_installed("quantreg")
  fits <- list(quantreg::rq(mpg ~ wt, data = mtcars), quantreg::rq(mpg ~ wt + hp, data = mtcars))
  b <- summary(fits[[2]], se = "nid")$coefficients["wt", ]
  expect_equal(
    said(apa_parameters(fits[[2]]), "wt", c("Coefficient", "t", "p")),
    paste0("*B* = ", two(b[1]), ", *t*(29) = ", two(b[3]), ", ", p_text(b[4]))
  )
  for (se in c("nid", "iid")) {
    a <- anova(fits[[1]], fits[[2]], se = se)$table
    expected <- paste0("*F*(1, 29) = ", two(a$Tn), ", ", p_text(a$pvalue))
    expect_equal(said(apa_parameters(fits, se = se), "Model 2"), expected)
    expect_equal(said(apa_performance_comparison(fits, se = se)), expected)
  }
  expect_match(said(apa_performance(fits[[2]])), "^\\*R\\*\\^1\\^ = \\.60, \\*F\\*\\(2, 29\\)")

  several <- quantreg::rq(mpg ~ wt + hp, data = mtcars, tau = c(.25, .5))
  # (quantreg warns about the standard errors)
  b <- suppressWarnings(summary(several, se = "nid"))[[1]]$coefficients["wt", ]
  for (quantiles in c("columns", "rows")) {
    tbl <- suppressWarnings(apa_parameters(several, quantiles = quantiles))
    expect_equal(said(tbl, c(".25", "wt"), "t"), paste0("*t*(29) = ", two(b[3])))
    expect_equal(said(tbl, c("*&tau;* = .25", "Wt"), "t"), paste0("*t*(29) = ", two(b[3])))
    expect_error(apa_text(tbl, "wt"), "names 2 results")
  }
  expect_equal(said(apa_performance(several), ".50"), "*R*^1^ = .60")
  expect_error(apa_text(apa_performance(several)), "is needed")
})

test_that("apa_text() names the part of a beta regression", {
  skip_on_cran()
  skip_if_not_installed("betareg")
  data <- transform(mtcars, y = (mpg - 9) / 30)
  fits <- list(betareg::betareg(y ~ wt, data = data), betareg::betareg(y ~ wt + hp | hp, data = data))
  s <- summary(fits[[2]])$coefficients
  precision <- (s$precision %||% s$phi)["hp", ]
  for (headings in c(TRUE, FALSE)) {
    tbl <- apa_parameters(fits[[2]], component_headings = headings)
    expect_equal(said(tbl, c("precision", "hp"), "z"), paste0("*z* = ", two(precision[3])))
    expect_equal(said(tbl, c("mean", "hp"), "z"), paste0("*z* = ", two(s$mean["hp", 3])))
    expect_error(apa_text(tbl, "hp"), "names 2 results")
  }
  # A constant precision has no test
  expect_match(said(apa_parameters(fits[[1]]), "(phi)"), "^\\*B\\* = [0-9.]+, 95% CI \\[[^]]+\\]$")
  chi2 <- 2 * (as.numeric(logLik(fits[[2]])) - as.numeric(logLik(fits[[1]])))
  expected <- paste0("*&chi;*^2^(2) = ", two(chi2), ", ", p_text(pchisq(chi2, 2, lower.tail = FALSE)))
  expect_equal(said(apa_parameters(fits), "Model 2"), expected)
})

test_that("apa_text() reports generalized least squares models", {
  skip_on_cran()
  skip_if_not_installed("nlme")
  fits <- list(nlme::gls(mpg ~ wt, data = mtcars), nlme::gls(mpg ~ wt + hp, data = mtcars))
  b <- summary(fits[[2]])$tTable["wt", ]
  tbl <- apa_parameters(fits[[2]])
  expect_equal(said(tbl, "wt", c("t", "p")), paste0("*t*(29) = ", two(b[3]), ", ", p_text(b[4])))
  expect_error(apa_text(tbl, "Residual *SD*"), "no result named")
  ml <- lapply(fits, update, method = "ML")
  chi2 <- anova(ml[[1]], ml[[2]])$L.Ratio[2]
  expect_equal(said(apa_parameters(fits), "Model 2", "Chi2"), paste0("*&chi;*^2^(1) = ", two(chi2)))
  expect_match(said(apa_performance(fits[[2]])), "^\\*&chi;\\*\\^2\\^\\(2\\)")
  # With vcov, the test is that of the table's row
  tbl <- apa_parameters(fits, vcov = function(x, ...) 4 * vcov(x))
  row <- grep("chi", tbl[[2]])[2]
  expect_equal(said(tbl, "Model 2", "Chi2"), paste0(cell(tbl[[2]][row]), " = ", gsub("[^0-9.]", "", tbl[[3]][row])))
})

test_that("apa_text() reports Tobit models", {
  skip_on_cran()
  skip_if_not_installed("AER")
  e <- new.env()
  utils::data("Affairs", package = "AER", envir = e)
  affairs <- e$Affairs
  fits <- list(AER::tobit(affairs ~ age, data = affairs), AER::tobit(affairs ~ age + rating, data = affairs))
  z <- summary(fits[[2]])$coefficients["rating", "z value"]
  expect_equal(said(apa_parameters(fits[[2]]), "rating", "z"), paste0("*z* = ", two(z)))
  chi2 <- 2 * (as.numeric(logLik(fits[[2]])) - as.numeric(logLik(fits[[1]])))
  expect_equal(said(apa_parameters(fits), "Model 2", "Chi2"), paste0("*&chi;*^2^(1) = ", two(chi2)))
  expected <- said(apa_performance(fits[[1]]))
  # Models of the same data have the same fit in other packages
  skip_if_not_installed("censReg")
  assign("affairs_data", affairs, envir = globalenv())
  withr::defer(rm("affairs_data", envir = globalenv()))
  same <- censReg::censReg(affairs ~ age, data = affairs_data)
  expect_equal(said(apa_performance(same)), expected)
  expect_match(said(apa_parameters(same), "age"), "^\\*B\\* = 0.10, 95% CI \\[.*, \\*z\\* = ")
})

test_that("apa_text() reports ordinal and Cox models with random effects", {
  skip_on_cran()
  skip_if_not_installed("ordinal")
  wine <- ordinal::wine
  fits <- list(
    ordinal::clmm(rating ~ temp + (1 | judge), data = wine),
    ordinal::clmm(rating ~ temp + contact + (1 | judge), data = wine)
  )
  tbl <- apa_parameters(fits[[2]])
  z <- summary(fits[[2]])$coefficients["tempwarm", "z value"]
  expect_equal(said(tbl, "tempwarm", "z"), paste0("*z* = ", two(z)))
  expect_match(said(tbl, "1|2"), "^\\*B\\* = .*\\]$")
  expect_match(said(tbl, "Judge"), "^\\*SD\\* = ")
  chi2 <- 2 * (as.numeric(logLik(fits[[2]])) - as.numeric(logLik(fits[[1]])))
  expect_equal(said(apa_parameters(fits), "Model 2", "Chi2"), paste0("*&chi;*^2^(1) = ", two(chi2)))
  expect_match(said(apa_performance(fits[[2]])), "marginal~ = [.0-9]+, .*conditional~ = [.0-9]+$")

  skip_if_not_installed("coxme")
  lung <- survival::lung
  Surv <- survival::Surv
  fits <- list(
    coxme::coxme(Surv(time, status) ~ age + (1 | inst), data = lung),
    coxme::coxme(Surv(time, status) ~ age + sex + (1 | inst), data = lung)
  )
  for (random in c(TRUE, FALSE)) {
    tbl <- apa_parameters(fits[[2]], random = random)
    ratio <- exp(coxme::fixef(fits[[2]])[["sex"]])
    expect_equal(said(tbl, "sex", "Exp_Coefficient"), paste0("*HR* = ", two(ratio)))
  }
  expect_match(said(apa_parameters(fits), "Model 2"), "^\\*&chi;\\*\\^2\\^\\(1\\) = 9.79")
  # Only information criteria, which are not reported by default
  expect_error(apa_text(apa_performance(fits[[2]])), "AIC")
  expect_match(said(apa_performance(fits[[2]]), statistics = "AIC"), "^\\*AIC\\* = 1,481")
})

test_that("apa_text() names the outcome of a multivariate model", {
  skip_on_cran()
  fits <- list(lm(cbind(mpg, qsec) ~ wt, data = mtcars), lm(cbind(mpg, qsec) ~ wt + hp, data = mtcars))
  s <- summary(fits[[2]])
  t <- s[["Response qsec"]]$coefficients["wt", "t value"]
  for (outcomes in c("rows", "columns")) {
    tbl <- apa_parameters(fits[[2]], outcomes = outcomes)
    expect_equal(said(tbl, c("qsec", "wt"), "t"), paste0("*t*(29) = ", two(t)))
    expect_equal(said(tbl, c("Qsec", "Wt"), "t"), paste0("*t*(29) = ", two(t)))
    expect_error(apa_text(tbl, "wt"), "names 2 results")
  }
  f <- s[["Response mpg"]]$fstatistic
  expect_match(said(apa_performance(fits[[2]]), "mpg"), paste0("= .83, *F*(2, 29) = ", two(f[1])), fixed = TRUE)
  a <- anova(fits[[1]], fits[[2]], test = "Pillai")
  expected <- paste0("*V* = ", two(a$Pillai[2]), ", *F*(2, 28) = ", two(a[["approx F"]][2]), ", *p* < .001")
  expect_equal(said(apa_parameters(fits), "Model 2"), expected)
  expect_equal(said(apa_performance_comparison(fits)), expected)
  expect_equal(said(apa_parameters(fits), c("Model 2", "qsec", "wt"), "t"), paste0("*t*(29) = ", two(t)))
})

test_that("apa_text() reports meta-analyses and meta-regressions", {
  skip_on_cran()
  skip_if_not_installed("metafor")
  skip_if_not_installed("metadat")
  bcg <- metafor::escalc(measure = "RR", ai = tpos, bi = tneg, ci = cpos, di = cneg, data = metadat::dat.bcg)
  fits <- list(metafor::rma(yi, vi, mods = ~ablat, data = bcg), metafor::rma(yi, vi, mods = ~ ablat + alloc, data = bcg))
  tbl <- apa_parameters(fits[[2]])
  expect_equal(said(tbl, "ablat", c("z", "p")), paste0("*z* = ", two(fits[[2]]$zval[2]), ", ", p_text(fits[[2]]$pval[2])))
  expect_equal(
    said(apa_performance(fits[[2]])),
    paste0("*Q*~M~(3) = ", two(fits[[2]]$QM), ", ", p_text(fits[[2]]$QMp), ", *R*^2^ = ", formatC(fits[[2]]$R2, format = "f", digits = 1), "%")
  )
  chi2 <- anova(fits[[2]], fits[[1]], refit = TRUE)$LRT
  expect_equal(said(apa_parameters(fits), "Model 2", "Chi2"), paste0("*&chi;*^2^(2) = ", two(chi2)))
  # metafor's test of the moderators is an F test with t tests of coefficients
  knha <- metafor::rma(yi, vi, mods = ~ ablat + alloc, data = bcg, test = "knha")
  expect_match(said(apa_performance(knha)), paste0("*F*(3, 9) = ", two(knha$QM)), fixed = TRUE)

  # The pooled effect and the studies, on the scale of the table
  pooled <- metafor::rma(yi, vi, data = bcg)
  effect <- paste0("*RR* = ", two(exp(pooled$b[1])), ", 95% CI [", two(exp(pooled$ci.lb)), ", ", two(exp(pooled$ci.ub)), "]")
  expect_equal(said(apa_parameters(pooled), "Pooled estimate"), effect)
  expect_equal(said(apa_parameters(pooled, studies = FALSE), "Pooled estimate", c("Coefficient", "CI")), effect)
  expect_match(said(apa_parameters(pooled), "1"), paste0("^\\*RR\\* = ", two(exp(bcg$yi[1]))))
  # The standard error is on the log scale
  expect_error(apa_text(apa_parameters(pooled, studies = FALSE), statistics = "SE"), "no statistic")
  expect_match(said(apa_performance(pooled)), "^\\*Q\\*\\(12\\) = 152.23, \\*p\\* < .001, \\*I\\*\\^2\\^ = 92.2%$")
})

test_that("apa_text() reports first-stage regressions", {
  skip_on_cran()
  skip_if_not_installed("ivreg")
  fit <- ivreg::ivreg(mpg ~ wt + hp | disp + hp, data = mtcars)
  t <- summary(lm(wt ~ disp + hp, data = mtcars))$coefficients["disp", "t value"]
  tbl <- apa_parameters(fit, stage = "first")
  expect_equal(said(tbl, "disp", "t"), paste0("*t*(29) = ", two(t)))
  expect_equal(said(tbl, c("wt", "disp"), "t"), paste0("*t*(29) = ", two(t)))
  expect_equal(said(tbl, c("Wt", "disp"), "t"), paste0("*t*(29) = ", two(t)))
})

test_that("apa_text() reports random effects by cluster and term", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  skip_if_not_installed("pbkrtest")
  fit <- lme4::lmer(Reaction ~ Days + (Days | Subject), data = lme4::sleepstudy)
  tbl <- apa_parameters(fit, labels = c(Days = "Days awake"))
  v <- as.data.frame(lme4::VarCorr(fit))
  sd <- function(x) sprintf("*SD* = %.2f", x)
  expect_identical(said(tbl, c("Subject", "(Intercept)")), sd(v$sdcor[1]))
  expect_identical(said(tbl, c("Subject", "Constant")), sd(v$sdcor[1]))
  expect_identical(said(tbl, c("Subject", "Days")), sd(v$sdcor[2]))
  expect_identical(said(tbl, c("Subject", "Days awake")), sd(v$sdcor[2]))
  expect_identical(said(tbl, "Residual"), sd(v$sdcor[4]))
  r <- sub("0", "", sprintf("*r* = %.2f", v$sdcor[3]))
  expect_identical(said(tbl, c("Subject", "(Intercept)~Days")), r)
  expect_identical(said(tbl, c("Subject", "r (Constant, Days awake)")), r)
  # A term by itself is its fixed effect
  expect_match(said(tbl, "Days"), "^\\*B\\*")

  # On the variance scale, without headings
  variance <- apa_parameters(fit, random_scale = "variance", effect_headings = FALSE)
  expect_identical(said(variance, c("Subject", "Days")), sprintf("*Var* = %.2f", v$vcov[2]))
  expect_identical(said(variance, c("Subject", "(Intercept)~Days")), sprintf("*Cov* = %.2f", v$vcov[3]))
  expect_identical(said(variance, "Residual *Var*"), said(variance, "Residual"))

  expect_error(apa_text(tbl, "Subject"), "names 3 random effects")
  expect_error(apa_text(tbl, c("Subject", "hp")), "no random effect of")
  expect_error(apa_text(tbl, c("School", "Days")), "no cluster")
  expect_error(apa_text(tbl, c("Subject", "Days"), "p"), "no statistic named")
  expect_error(apa_text(tbl, "hp"), "Subject: Constant")

  # In a list of models. A cluster with one random effect does not need a term
  fit_1 <- lme4::lmer(Reaction ~ Days + (1 | Subject), data = lme4::sleepstudy)
  models <- suppressMessages(apa_parameters(list(fit_1, fit)))
  expect_identical(said(models, c("Model 1", "Subject")), said(apa_parameters(fit_1), "Subject"))
  expect_identical(said(models, c("Model 2", "Subject", "Days")), sd(v$sdcor[2]))
  expect_identical(said(models, c("Model 2", "Residual")), sd(v$sdcor[4]))
  expect_error(apa_text(models, "Residual"), "name of its model")
  expect_error(apa_text(models, c("Model 2", "Subject")), "Model 2.*Subject.*Intercept")
  expect_error(apa_text(models, c("Model 2", "a", "b", "c")), "no result named")
})

test_that("apa_text() reports the random effects of other mixed models", {
  skip_on_cran()
  skip_if_not_installed("nlme")
  # Nested clusters
  nested <- nlme::lme(pixel ~ day, random = ~ 1 | Dog / Side, data = nlme::Pixel)
  sds <- as.numeric(nlme::VarCorr(nested)[c(2, 4), "StdDev"])
  expect_identical(said(apa_parameters(nested), "Dog"), sprintf("*SD* = %.2f", sds[1]))
  expect_identical(said(apa_parameters(nested), "Side"), sprintf("*SD* = %.2f", sds[2]))

  skip_if_not_installed("ordinal")
  wine <- ordinal::clmm(rating ~ temp + (1 | judge), data = ordinal::wine)
  expect_identical(said(apa_parameters(wine), "judge"), sprintf("*SD* = %.2f", wine$ST[[1]][1]))

  skip_if_not_installed("coxme")
  cox <- coxme::coxme(survival::Surv(time, status) ~ age + (1 | inst), data = survival::lung)
  expect_identical(
    said(apa_parameters(cox), "inst"),
    sprintf("*SD* = %.2f", sqrt(unlist(coxme::VarCorr(cox))[[1]]))
  )

  # The parts of a glmmTMB model can have the same cluster
  skip_if_not_installed("glmmTMB")
  data("Salamanders", package = "glmmTMB", envir = environment())
  parts <- suppressWarnings(glmmTMB::glmmTMB(
    count ~ mined + (1 | site),
    ziformula = ~ mined + (1 | site), family = poisson, data = Salamanders
  ))
  tbl <- apa_parameters(parts)
  sd_of <- \(part) sprintf("*SD* = %.2f", attr(glmmTMB::VarCorr(parts)[[part]]$site, "stddev"))
  expect_identical(said(tbl, c("conditional", "site", "(Intercept)")), sd_of("cond"))
  expect_identical(said(tbl, c("Zero-inflation model", "Site", "Constant")), sd_of("zi"))
  expect_identical(said(tbl, c("zero_inflated", "site")), sd_of("zi"))
  expect_error(apa_text(tbl, "site"), "part of the model")
  expect_match(said(tbl, c("conditional", "minedno")), "^\\*IRR\\*")
})

test_that("apa_text() reports the test of apa_chisq() tables", {
  tbl <- apa_chisq(mtcars, cyl, am)
  test <- suppressWarnings(chisq.test(mtcars$cyl, mtcars$am))
  expect_identical(
    said(tbl),
    sprintf("*&chi;*^2^(2, *N* = 32) = %.2f, *p* = .01, Cram\u00e9r's *V* = .52", test$statistic)
  )
  expect_identical(said(tbl, "cyl"), said(tbl))
  expect_identical(said(tbl, statistics = c("Effect_Size", "p")), "Cram\u00e9r's *V* = .52, *p* = .01")
  expect_match(said(apa_chisq(mtcars, vs, am)), "*&phi;* = .", fixed = TRUE)
  expect_match(said(apa_chisq(mtcars, cyl, am, test = "fisher")), "^\\*p\\* = \\.\\d+, Cram")
  expect_identical(said(apa_chisq(mtcars, cyl, am, test = "none")), "Cram\u00e9r's *V* = .52")
  expect_error(apa_text(apa_chisq(mtcars, cyl, am, test = "none", effect_size = "none")), "not a table")
})

test_that("apa_text() reports ratios and their intervals", {
  logit <- glm(am ~ wt, family = binomial, data = mtcars)
  tbl <- apa_parameters(logit)
  interval <- exp(suppressMessages(confint(logit)))["wt", ]
  expect_match(said(tbl, "wt"), "^\\*OR\\* = 0\\.02, 95% CI \\[.*\\], \\*z\\* = .2\\.80, \\*p\\* = \\.005$")
  expect_match(said(tbl, "wt"), sprintf(", %.2f\\]", interval[2]))
  # The constant is not a ratio
  expect_match(said(tbl, "(Intercept)"), "^\\*B\\* = ")
  # Coefficients are still available, and used when the table has no ratios
  expect_match(said(tbl, "wt", c("Coefficient", "CI")), "^\\*B\\* = .4\\.02, 95% CI \\[[^f]*\\]$")
  coefficients <- apa_parameters(logit, predictor_parameters = c("Parameter", "Coefficient", "p"))
  expect_match(said(coefficients, "wt"), "^\\*B\\* = ")
  expect_match(said(apa_parameters(list(logit)), "wt"), "^\\*OR\\* = ")
})

test_that("apa_text() reports reliabilities, loadings, and the fit of lavaan models", {
  d <- na.omit(psych::bfi[1:300, 1:10])
  tbl <- apa_reliability(d, scales = list(Agree = A2:A5, Cons = C1:C3))
  alpha <- \(items) suppressWarnings(psych::alpha(d[items])$total$raw_alpha)
  two <- \(x) sub("^0", "", formatC(x, digits = 2, format = "f"))
  expect_match(said(tbl, "Agree"), paste0("^&alpha; = ", two(alpha(paste0("A", 2:5))), ", 95% CI \\["))
  expect_match(said(tbl, "Cons", c("omega", "k")), "^\\*&omega;\\*~total~ = \\.\\d\\d, \\*k\\* = 3$")
  expect_error(apa_text(tbl), "`row` is needed")
  scales <- apa_reliability(d, scales = list(Agree = A2:A5, Cons = C1:C3), level = "scales")
  expect_identical(said(scales, "Cons"), said(tbl, "Cons"))
  expect_match(said(apa_reliability(d[2:5])), "^&alpha; = ")

  efa <- psych::fa(d, 2, rotate = "varimax")
  tbl <- apa_loadings(efa)
  value <- sub("-", "\u2212", sub("0[.]", ".", formatC(efa$loadings["A2", "MR1"], digits = 2, format = "f")))
  expect_identical(said(tbl, c("MR1", "A2")), paste0("&lambda; = ", value))
  expect_identical(said(tbl, c("A2", "MR1")), said(tbl, c("MR1", "A2")))
  expect_error(apa_text(tbl, "A2"), "names 2 results")
  expect_error(apa_text(tbl, c("F9", "A2")), "no heading")

  skip_if_not_installed("lavaan")
  cfa <- lavaan::cfa("agree =~ A2 + A3 + A4 + A5\ncons =~ C1 + C2 + C3", data = d)
  expect_match(said(apa_loadings(cfa), "A3"), "^&lambda; = \\.\\d\\d$")
  m <- lavaan::fitMeasures(cfa)
  fit <- apa_performance(cfa)
  expect_match(said(fit), sprintf("^\\*&chi;\\*\\^2\\^\\(13\\) = %.2f, \\*p\\* [=<]", m[["chisq"]]))
  expect_match(said(fit), "RMSEA = \\.\\d\\d, 90% CI \\[")
  expect_match(said(fit, statistics = c("CFI", "RMSEA_CI")), "90% CI for RMSEA \\[")
  expect_no_match(said(apa_performance(cfa, metrics = "CFI")), "RMSEA")
  groups <- lavaan::cfa("visual =~ x1 + x2 + x3", data = lavaan::HolzingerSwineford1939, group = "school")
  tbl <- apa_loadings(groups)
  std <- lavaan::standardizedSolution(groups)
  std <- std$est.std[std$op == "=~" & std$rhs == "x2" & std$group == 1]
  expect_identical(said(tbl, c(lavaan::lavInspect(groups, "group.label")[1], "x2")), paste0("&lambda; = ", two(std)))
  expect_error(apa_text(tbl, "x2"), "group first")
})

test_that("standardized coefficients have intervals", {
  fit <- lm(mpg ~ wt * hp, data = mtcars)
  std <- as.data.frame(parameters::standardise_parameters(fit, method = "basic"))
  tbl <- apa_parameters(fit, predictor_parameters = c("Std_Coefficient", "Std_Coefficient_CI", "p"))
  expect_identical(colnames(tbl)[3], "95% CI for &beta;")
  bounds <- \(tbl) as.numeric(gsub("\u2212", "-", unlist(regmatches(tbl[[3]][2], gregexpr("\u2212?\\d*\\.\\d+", tbl[[3]][2])))))
  expect_equal(bounds(tbl), round(c(std$CI_low[2], std$CI_high[2]), 2))
  expect_match(gsub("\u00a0", " ", apa_note(tbl)), "&beta; = standardized coefficient; CI = confidence interval", fixed = TRUE)
  expect_match(said(tbl, "wt", c("Std_Coefficient", "Std_Coefficient_CI")), "^&beta; = .1\\.33, 95% CI \\[")
  expect_warning(
    apa_parameters(nlme::gls(mpg ~ wt, data = mtcars), predictor_parameters = c("Coefficient", "Std_Coefficient_CI")),
    "not available for this kind of model"
  )
  # The standard errors of the table
  robust <- apa_parameters(fit, predictor_parameters = c("Std_Coefficient", "Std_Coefficient_CI"), vcov = "HC3")
  ci <- as.data.frame(parameters::model_parameters(fit, vcov = "HC3"))
  scale <- std$Std_Coefficient[2] / ci$Coefficient[2]
  expect_equal(bounds(robust), round(c(ci$CI_low[2], ci$CI_high[2]) * scale, 2))
})

test_that("apa7_defaults(ci = ) sets the level of every interval", {
  withr::defer(options(apa7.ci = NULL))
  expect_error(apa7_defaults(ci = 99), "between 0 and 1")
  fit <- lm(mpg ~ wt * hp, data = mtcars)
  d <- na.omit(psych::bfi[1:300, 1:10])
  pearson <- cor.test(mtcars$mpg, mtcars$wt)
  tables <- list(
    \(...) apa_parameters(fit, predictor_parameters = c("Coefficient", "CI"), ...),
    \(...) apa_parameters(list(fit, lm(mpg ~ wt, mtcars)), predictor_parameters = "Coefficient_CI", ...),
    \(...) apa_parameters(mgcv::gam(mpg ~ s(wt) + hp, data = mtcars), predictor_parameters = c("Coefficient", "CI"), ...),
    \(...) apa_anova(fit, anova_parameters = c("F", "p", "Effect_Size", "CI"), ...),
    \(...) apa_means(lm(mpg ~ factor(cyl), mtcars), by = "cyl", ...),
    \(...) apa_contrasts(lm(mpg ~ factor(cyl), mtcars), "cyl", ...),
    \(...) apa_slopes(fit, "wt", by = "hp", ...),
    \(...) apa_htest(mtcars, mpg ~ am, ...),
    \(...) apa_htest(pearson, ...),
    \(...) apa_pairwise(mtcars, mpg ~ cyl, ...),
    \(...) apa_reliability(d[2:5], ...),
    \(...) apa_collinearity(fit, ...),
    \(...) apa_cor(mtcars[1:4], columns = "mpg", show_ci = TRUE, ...)
  )
  for (i in seq_along(tables)) {
    apa7_defaults(ci = .9)
    set <- tables[[i]]()
    explicit <- tables[[i]](ci = .99)
    options(apa7.ci = NULL)
    expect_identical(set, tables[[i]](ci = .9), label = i)
    expect_true(any(grepl("90% CI", c(colnames(set), unlist(set)))), label = i)
    expect_identical(explicit, tables[[i]](ci = .99), label = i)
  }
  # Equivalence tests have their own level
  apa7_defaults(ci = .99)
  expect_true(any(grepl("90% CI", colnames(apa_htest(mtcars, mpg ~ am, equivalence = 2)))))
  expect_true(any(grepl("90% CI", colnames(apa_parameters(lm(mpg ~ wt, mtcars), equivalence = 1, predictor_parameters = c("Coefficient", "CI"))))))
  # The interval of a correlation test is computed again at the table's level
  for (alternative in c("two.sided", "less", "greater")) {
    level <- \(ci) cor.test(mtcars$mpg, mtcars$wt, conf.level = ci, alternative = alternative)
    expect_equal(apa7:::cor_object_ci(level(.95), .9), level(.9)$conf.int[1:2])
  }
})
