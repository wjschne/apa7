# Default statistics of lists of models in rows (CONVENTIONS.md, TAB-7)

strip <- function(x) trimws(x, whitespace = "[\\h\\v]")

# The statistic rows of each model: the labels after the model's parameters
statistic_rows <- function(tbl, statistics) {
  labels <- strip(tbl$Variable)
  model <- cumsum(tbl$Model != "")
  split(labels[labels %in% statistics | grepl("^[*][F&]", labels)], model[labels %in% statistics | grepl("^[*][F&]", labels)])
}

test_that("linear models get R2, its change, and an F test of the change", {
  skip_on_cran()
  m1 <- lm(mpg ~ wt, data = mtcars)
  m2 <- lm(mpg ~ wt + hp, data = mtcars)
  rows <- statistic_rows(apa_parameters(list(m1, m2)), c("*R*^2^", "&Delta;*R*^2^"))
  expect_equal(rows[[1]], c("*R*^2^", "*F*(1, 30)"))
  expect_equal(rows[[2]], c("*R*^2^", "&Delta;*R*^2^", "*F*(1, 29)"))
})

test_that("logistic regressions get a pseudo-R2, a likelihood ratio test, and AIC", {
  skip_on_cran()
  g1 <- glm(am ~ wt, data = mtcars, family = binomial)
  g2 <- glm(am ~ wt + hp, data = mtcars, family = binomial)
  tbl <- apa_parameters(list(g1, g2))
  rows <- statistic_rows(tbl, c("*R*^2^~Tjur~", "*AIC*"))
  expect_equal(rows[[1]], c("*R*^2^~Tjur~", "*&chi;*^2^(1)", "*AIC*"))
  expect_equal(rows[[2]], c("*R*^2^~Tjur~", "*&chi;*^2^(1)", "*AIC*"))
  # Model 1's test is against the null model: its deviance change
  chisq <- g1$null.deviance - g1$deviance
  values <- strip(tbl[["*B*"]][strip(tbl$Variable) == "*&chi;*^2^(1)"])
  expect_equal(sub("\\^.*$", "", values[1]), sprintf("%.2f", chisq))
})

test_that("Gaussian GLMs are tested like linear models", {
  skip_on_cran()
  g1 <- glm(mpg ~ wt, data = mtcars)
  g2 <- glm(mpg ~ wt + hp, data = mtcars)
  labels <- strip(apa_parameters(list(g1, g2))$Variable)
  expect_true(all(c("*F*(1, 30)", "*F*(1, 29)") %in% labels))
})

test_that("ordinal and multinomial models get likelihood ratio tests, model 1 included", {
  skip_on_cran()
  skip_if_not_installed("MASS")
  d <- mtcars
  d$gear <- factor(d$gear)
  p1 <- MASS::polr(gear ~ wt, data = d, Hess = TRUE)
  p2 <- MASS::polr(gear ~ wt + hp, data = d, Hess = TRUE)
  labels <- strip(apa_parameters(list(p1, p2))$Variable)
  expect_equal(sum(labels == "*&chi;*^2^(1)"), 2)
  skip_if_not_installed("nnet")
  n1 <- nnet::multinom(gear ~ wt, data = d, trace = FALSE)
  n2 <- nnet::multinom(gear ~ wt + hp, data = d, trace = FALSE)
  labels <- strip(apa_parameters(list(n1, n2))$Variable)
  expect_equal(sum(labels == "*&chi;*^2^(2)"), 2)
})

test_that("Cox models get Nagelkerke's R2, C, a likelihood ratio test, and AIC", {
  skip_on_cran()
  skip_if_not_installed("survival")
  skip_if_not_installed("carData")
  d <- carData::Rossi
  c1 <- survival::coxph(survival::Surv(week, arrest) ~ fin, data = d)
  c2 <- survival::coxph(survival::Surv(week, arrest) ~ fin + age + prio, data = d)
  rows <- statistic_rows(apa_parameters(list(c1, c2)), c("*R*^2^~Nagelkerke~", "*C*", "*AIC*"))
  expect_equal(rows[[2]], c("*R*^2^~Nagelkerke~", "*C*", "*&chi;*^2^(2)", "*AIC*"))
  # Model 1's test is the likelihood ratio test that coxph stores
  expect_true("*&chi;*^2^(1)" %in% rows[[1]])
})

test_that("mixed models get both R2, a likelihood ratio test, and AIC", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  d <- lme4::sleepstudy
  m1 <- lme4::lmer(Reaction ~ Days + (1 | Subject), data = d)
  m2 <- lme4::lmer(Reaction ~ Days + (Days | Subject), data = d)
  tbl <- suppressMessages(apa_parameters(list(m1, m2), ci_method = "wald"))
  rows <- statistic_rows(tbl, c("*R*^2^~marginal~", "*R*^2^~conditional~", "*AIC*"))
  expect_equal(rows[[1]], c("*R*^2^~marginal~", "*R*^2^~conditional~", "*&chi;*^2^(1)", "*AIC*"))
  expect_equal(rows[[2]], c("*R*^2^~marginal~", "*R*^2^~conditional~", "*&chi;*^2^(2)", "*AIC*"))
  # Model 1 is tested against a model with only a constant and its random
  # effects, by maximum likelihood
  null <- lme4::lmer(Reaction ~ 1 + (1 | Subject), data = d, REML = FALSE)
  chisq <- 2 * (as.numeric(stats::logLik(lme4::refitML(m1))) - as.numeric(stats::logLik(null)))
  values <- strip(tbl[["*B*"]][strip(tbl$Variable) == "*&chi;*^2^(1)"])
  expect_equal(sub("\\^.*$", "", values[1]), sprintf("%.2f", chisq))
  expect_match(apa_note(tbl), "from a model with only a constant and the random effects", fixed = TRUE)
})

test_that("models without valid nested tests get no test row", {
  skip_on_cran()
  skip_if_not_installed("MASS")
  r1 <- MASS::rlm(mpg ~ wt, data = mtcars)
  r2 <- MASS::rlm(mpg ~ wt + hp, data = mtcars)
  labels <- strip(apa_parameters(list(r1, r2))$Variable)
  expect_false(any(grepl("^[*](F|&chi;)", labels)))
  expect_equal(sum(labels == "*s*~robust~"), 2)
  skip_if_not_installed("mgcv")
  g1 <- mgcv::gam(mpg ~ s(wt), data = mtcars)
  g2 <- mgcv::gam(mpg ~ s(wt) + s(hp), data = mtcars)
  labels <- strip(apa_parameters(list(g1, g2))$Variable)
  expect_false(any(grepl("^[*](F|&chi;)", labels)))
  expect_equal(sum(labels == "*AIC*"), 2)
})

test_that("lists of different kinds of models keep R2 and its change", {
  m1 <- lm(mpg ~ wt, data = mtcars)
  g1 <- glm(am ~ wt, data = mtcars, family = binomial)
  expect_null(apa7:::list_row_defaults(list(m1, g1)))
})

test_that("the test row is starred and defined in the note", {
  skip_on_cran()
  m1 <- lm(mpg ~ wt, data = mtcars)
  m2 <- lm(mpg ~ wt + hp, data = mtcars)
  tbl <- apa_parameters(list(m1, m2))
  labels <- strip(tbl$Variable)
  f_values <- tbl[["*B*"]][startsWith(labels, "*F*(")]
  expect_true(all(grepl("^", f_values, fixed = TRUE)))
  delta <- tbl[["*B*"]][labels == "&Delta;*R*^2^"]
  expect_false(grepl("*", delta, fixed = TRUE))
  expect_match(apa_note(tbl), "*F*\u00A0=\u00A0test of the change in fit from the previous model", fixed = TRUE)
  # Stars only: no p rows
  expect_false("*p*" %in% labels)
})

test_that("F tests of three or more models show the error df they use", {
  skip_on_cran()
  m1 <- lm(mpg ~ wt, data = mtcars)
  m2 <- lm(mpg ~ wt + hp, data = mtcars)
  m3 <- lm(mpg ~ wt + hp + cyl + disp, data = mtcars)
  # The residual mean square is the largest model's, as in anova()
  a <- anova(m1, m2, m3)
  tests <- change_tests(list(m1, m2, m3), "F")
  expect_equal(tests$df2, c(30, 27, 27))
  expect_equal(tests$p[-1], pf(a$F[-1], a$Df[-1], 27, lower.tail = FALSE))
  expect_equal(pf(tests$statistic, tests$df1, tests$df2, lower.tail = FALSE), tests$p)
  labels <- apa_parameters(list(m1, m2, m3))$Variable
  expect_true(all(c("*F*(1, 30)", "*F*(1, 27)", "*F*(2, 27)") %in% labels))
  tbl <- apa_performance_comparison(m1, m2, m3, metrics = c("F", "df", "p"))
  expect_equal(tbl$`*df*`, c("", "(1, 27)", "(2, 27)"))
  # In either order
  expect_equal(apa_performance_comparison(m2, m1, metrics = c("F", "df"))$`*df*`[2], "(1, 29)")
})

test_that("mixed models fit by REML are refit for likelihood ratio tests", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  skip_if_not_installed("glmmTMB")
  skip_if_not_installed("pbkrtest")
  d <- nlme::Orthodont
  m1 <- lme4::lmer(distance ~ age + (1 | Subject), data = d)
  m2 <- lme4::lmer(distance ~ age * Sex + (1 | Subject), data = d)
  m3 <- lme4::lmer(distance ~ age * Sex + (age | Subject), data = d)
  a <- anova(m1, m2, m3)
  tests <- pairwise_tests(list(m1, m2, m3), "chisq")
  expect_equal(tests$statistic, a$Chisq, tolerance = 1e-5)
  expect_equal(tests$df1, a$Df)
  expect_equal(tests$p, a$`Pr(>Chisq)`, tolerance = 1e-4)

  # The same values in both kinds of table
  chisq <- sprintf("%.2f", a$Chisq[2])
  strip <- function(x) sub("\\^.*$", "", gsub("[\u2000-\u200B ]", "", x))
  tbl <- apa_performance_comparison(m1, m2)
  expect_equal(strip(tbl$`*&chi;*^2^`)[2], chisq)
  tbl <- apa_parameters(list(m1, m2))
  expect_equal(strip(tbl[["*B*"]])[endsWith(tbl$Variable, "*&chi;*^2^(2)")], chisq)

  # nlme and glmmTMB models, whose data are found inside a function
  others <- local({
    dd <- d
    list(
      nlme::lme(distance ~ age, random = ~ 1 | Subject, data = dd),
      nlme::lme(distance ~ age * Sex, random = ~ 1 | Subject, data = dd),
      glmmTMB::glmmTMB(distance ~ age + (1 | Subject), data = dd, REML = TRUE),
      glmmTMB::glmmTMB(distance ~ age * Sex + (1 | Subject), data = dd, REML = TRUE)
    )
  })
  expect_equal(pairwise_tests(others[1:2], "chisq")$statistic[2], a$Chisq[2], tolerance = 1e-5)
  expect_equal(pairwise_tests(others[3:4], "chisq")$statistic[2], a$Chisq[2], tolerance = 1e-5)
  # The first model against a model with only a constant
  null <- lme4::lmer(distance ~ 1 + (1 | Subject), data = d, REML = FALSE)
  first <- 2 * as.numeric(logLik(lme4::refitML(m2)) - logLik(null))
  expect_equal(null_test(m2, "chisq")$statistic, first, tolerance = 1e-5)
  expect_equal(null_test(others[[4]], "chisq")$statistic, first, tolerance = 1e-5)

  # nlme models with the same fixed effects are compared by REML, as in anova()
  same <- list(
    nlme::lme(distance ~ age, random = ~ 1 | Subject, data = d),
    nlme::lme(distance ~ age, random = ~ age | Subject, data = d)
  )
  expect_equal(
    pairwise_tests(same, "chisq")$statistic[2],
    2 * as.numeric(logLik(same[[2]]) - logLik(same[[1]]))
  )
  # but not when one of them was fit by maximum likelihood
  same_ml <- lapply(same, lme_refit)
  expect_equal(
    pairwise_tests(list(same[[1]], same_ml[[2]]), "chisq")$statistic[2],
    2 * as.numeric(logLik(same_ml[[2]]) - logLik(same_ml[[1]])),
    tolerance = 1e-5
  )

  # A refit that fails leaves the tests empty, and the table is still made
  local_mocked_bindings(ml_refit_mixed = function(fit) stop("no convergence"))
  expect_warning(tests <- mixed_lr_tests(list(m1, m2)), "no convergence")
  expect_true(all(is.na(tests$Chi2)))
  expect_warning(tbl <- apa_performance_comparison(m1, m2), "could not be refit")
  expect_equal(nrow(tbl), 2)

  # Models fit by maximum likelihood are not refit
  ml <- list(lme4::refitML(m1), lme4::refitML(m2))
  expect_false(is_reml_list(ml))
  expect_equal(pairwise_tests(ml, "chisq")$statistic[2], a$Chisq[2], tolerance = 1e-5)
}) |>
  suppressMessages()

# Generalized linear models, checked against stats ----

glm_test_data <- function() {
  set.seed(5)
  d <- data.frame(z = rnorm(40), x = rnorm(40), g = gl(3, 1, 40))
  d$n <- rpois(40, exp(.5 + .4 * d$z))
  d$e <- exp(.3 * d$z + .2 * d$x + rnorm(40, 0, .6))
  d$b <- rbinom(40, 1, plogis(.5 * d$z))
  d$k <- rbinom(40, 8, plogis(.4 * d$z))
  d
}

# Without the spaces that align the numbers
no_padding <- function(x) gsub("[\\s\\p{Zs}]", "", x, perl = TRUE)

test_that("GLMs with an estimated dispersion have p-values from t", {
  skip_on_cran()
  d <- glm_test_data()
  d <- d[1:15, ]
  fits <- list(
    glm(e ~ z + x, Gamma("log"), d),
    glm(n ~ z + x, quasipoisson, d),
    glm(e ~ z + x, gaussian, d),
    glm(cbind(k, 8 - k) ~ z + x, quasibinomial, d)
  )
  for (fit in fits) {
    expect_equal(
      no_padding(apa_parameters(fit)$`*p*`),
      no_padding(apa_p(summary(fit)$coefficients[, 4]))
    )
  }
  # Robust standard errors and adjusted p-values are kept
  robust <- parameters::model_parameters(fits[[1]], vcov = "HC3")
  expect_equal(
    no_padding(apa_parameters(fits[[1]], vcov = "HC3")$`*p*`),
    no_padding(apa_p(2 * pt(-abs(robust$t), 12)))
  )
  expect_equal(
    no_padding(apa_parameters(fits[[1]], p_adjust = "bonferroni")$`*p*`),
    no_padding(apa_p(p.adjust(summary(fits[[1]])$coefficients[, 4], "bonferroni")))
  )
  # A method that the user chooses is used
  expect_equal(
    no_padding(apa_parameters(fits[[1]], ci_method = "normal")$`*p*`),
    no_padding(apa_p(2 * pnorm(-abs(summary(fits[[1]])$coefficients[, 3]))))
  )
})

test_that("nested GLMs with an estimated dispersion are tested as in anova()", {
  skip_on_cran()
  d <- glm_test_data()
  cases <- list(
    list("e", Gamma("log")),
    list("n", quasipoisson()),
    list("b", quasibinomial()),
    list("e", gaussian())
  )
  for (case in cases) {
    m <- lapply(c("z", "z + x", "z + x + g"), \(rhs) {
      glm(as.formula(paste(case[[1]], "~", rhs)), family = case[[2]], data = d)
    })
    expected <- anova(m[[1]], m[[2]], m[[3]], test = "F")
    tests <- pairwise_tests(m, "F")
    expect_equal(tests$statistic, expected$F)
    expect_equal(tests$p, expected$`Pr(>F)`)
    expect_equal(tests$df1, expected$Df)
    expect_equal(unique(tests$df2), expected$`Resid. Df`[3])
    tbl <- suppressMessages(apa_performance_comparison(m, metrics = c("F", "df", "p")))
    expect_equal(as.numeric(tbl$`*F*`[2:3]), round(expected$F[2:3], 2))
    expect_equal(no_padding(tbl$`*p*`[2:3]), no_padding(apa_p(expected$`Pr(>F)`[2:3])))
  }
  # Models that are not nested are shown without a test
  tbl <- suppressMessages(apa_performance_comparison(
    glm(b ~ z, quasibinomial, d),
    glm(b ~ x, quasibinomial, d),
    metrics = c("F", "p")
  ))
  expect_true(all(is.na(tbl$`*F*`) | trimws(tbl$`*F*`) == ""))
  expect_match(apa_note(tbl), "Model 2 has no test", fixed = TRUE)
})

test_that("binomial models of counts have the AIC and tests of stats", {
  skip_on_cran()
  # performance says that these models have no R2
  suppress_all <- function(x) suppressWarnings(suppressMessages(x))
  d <- glm_test_data()
  d$size <- 8
  # The same model, with the total as a number and as a variable
  for (f in c("cbind(k, 8 - k) ~ z", "cbind(k, size - k) ~ z")) {
    m1 <- glm(as.formula(f), binomial, d)
    m2 <- update(m1, . ~ . + x)
    expected <- anova(m1, m2, test = "Chisq")
    fit <- suppress_all(apa_performance(m1, metrics = c("AIC", "BIC")))
    expect_equal(as.numeric(fit$`*AIC*`), round(AIC(m1), 2))
    expect_equal(as.numeric(fit$`*BIC*`), round(BIC(m1), 2))
    # These models have no R2, so the comparison has no change in R2
    tbl <- suppress_all(apa_performance_comparison(m1, m2))
    expect_named(tbl, c("Model", "*&chi;*^2^", "*df*", "*p*"))
    expect_equal(as.numeric(tbl$`*&chi;*^2^`[2]), round(expected$Deviance[2], 2))
    expect_equal(pairwise_tests(list(m1, m2), "chisq")$p[2], expected$`Pr(>Chi)`[2])
  }
  # A likelihood that would be finite but wrong
  d$one <- d$b
  m <- glm(cbind(one, 2 - one) ~ z, binomial, d)
  fit <- suppress_all(apa_performance(m, metrics = "AIC"))
  expect_equal(as.numeric(fit$`*AIC*`), round(AIC(m), 2))
})

test_that("AIC and BIC of REML models are those of the models that are tested", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  skip_if_not_installed("nlme")
  number <- function(x) as.numeric(gsub("[^0-9.]", "", x))
  data <- as.data.frame(nlme::Orthodont)
  m0 <- lme4::lmer(distance ~ age + (1 | Subject), data)
  m1 <- lme4::lmer(distance ~ age + Sex + (1 | Subject), data)
  expected <- suppressMessages(anova(m0, m1))
  tbl <- apa_performance_comparison(m0, m1, metrics = c("AIC", "BIC", "Chi2", "p"))
  expect_equal(number(tbl$`*AIC*`), round(expected$AIC, 2))
  expect_equal(number(tbl$`*BIC*`), round(expected$BIC, 2))
  expect_match(apa_note(tbl), "Likelihood ratio tests and information criteria are from the models refit", fixed = TRUE)

  # The same fixed effects: lme compares restricted likelihoods
  l0 <- nlme::lme(distance ~ age, random = ~ 1 | Subject, data = data)
  l1 <- nlme::lme(distance ~ age, random = ~ age | Subject, data = data)
  tbl <- apa_performance_comparison(l0, l1, metrics = c("AIC", "Chi2", "p"))
  expect_equal(number(tbl$`*AIC*`), round(anova(l0, l1)$AIC, 2))
  expect_false(grepl("refit", apa_note(tbl)))

  # A single gls model, as for mixed models
  g <- nlme::gls(distance ~ age + Sex, data, correlation = nlme::corCompSymm(form = ~ 1 | Subject))
  alone <- apa_performance(g)
  expect_equal(number(alone$`*AIC*`), round(AIC(g), 2))
  expect_equal(number(alone$`*BIC*`), round(BIC(g), 2))
})

test_that("BIC of Cox models uses the number of events, as BIC() does", {
  skip_if_not_installed("survival")
  number <- function(x) as.numeric(gsub("[^0-9.]", "", x))
  lung <- survival::lung
  c0 <- survival::coxph(survival::Surv(time, status) ~ age, lung)
  c1 <- survival::coxph(survival::Surv(time, status) ~ age + sex, lung)
  expect_equal(number(apa_performance(c1, metrics = "BIC")$`*BIC*`), round(BIC(c1), 2))
  expect_equal(
    number(apa_performance_comparison(c0, c1, metrics = "BIC")$`*BIC*`),
    round(c(BIC(c0), BIC(c1)), 2)
  )
})

test_that("notes of lists say which statistics are from maximum likelihood refits", {
  skip_on_cran()
  refit <- function(...) attr(apa_parameters(list(...)), "apa_note")$refit
  note <- function(...) apa_note(apa_parameters(list(...)))
  sentence <- "Likelihood ratio tests and information criteria are from the models refit by maximum likelihood."
  m0 <- lme4::lmer(Reaction ~ 1 + (1 | Subject), lme4::sleepstudy)
  m1 <- lme4::lmer(Reaction ~ Days + (1 | Subject), lme4::sleepstudy)
  expect_match(note(m0, m1), sentence, fixed = TRUE)
  ml <- lapply(list(m0, m1), lme4::refitML)
  expect_null(refit(ml[[1]], ml[[2]]))
  # Without tests, only the information criteria shown
  expect_equal(
    attr(apa_parameters(list(m0, m1), performance_layout = "columns", performance_parameters = "AIC"), "apa_note")$refit,
    "AIC"
  )

  # REML likelihoods compare models with the same fixed effects, but not the
  # first model with its null model
  skip_if_not_installed("nlme")
  l1 <- nlme::lme(distance ~ age, random = ~ 1 | Subject, data = nlme::Orthodont)
  l2 <- nlme::lme(distance ~ age, random = ~ age | Subject, data = nlme::Orthodont)
  expect_equal(refit(l1, l2), "Chi2_first")
  expect_match(note(l1, l2), "The likelihood ratio test of the first model is from the models refit", fixed = TRUE)

  skip_if_not_installed("metafor")
  skip_if_not_installed("metadat")
  d <- metafor::escalc("RR", ai = tpos, bi = tneg, ci = cpos, di = cneg, data = metadat::dat.bcg)
  r <- function(...) metafor::rma(yi, vi, data = d, ...)
  expect_match(note(r(), r(mods = ~ablat)), sentence, fixed = TRUE)
  expect_null(refit(r(method = "ML"), r(mods = ~ablat, method = "ML")))
  expect_null(refit(r(method = "FE"), r(mods = ~ablat, method = "FE")))
})

# Tables of two nested models, fit with the outcome `y` (code) or with the same
# values as a variable
outcome_tables <- function(fit_model, y, data) {
  data$outcome <- eval(str2lang(y), data)
  tables <- function(y) {
    models <- lapply(c("x", "x + z"), \(terms) fit_model(as.formula(paste(y, "~", terms)), data))
    suppressWarnings(suppressMessages(lapply(
      list(
        apa_performance(models[[2]], metrics = c("AIC", "BIC")),
        apa_performance_comparison(models[[1]], models[[2]]),
        apa_parameters(models)
      ),
      as.data.frame
    )))
  }
  list(computed = tables(y), variable = tables("outcome"))
}
outcome_data <- function() {
  set.seed(1)
  d <- data.frame(x = rnorm(80), z = rnorm(80), id = rep(1:8, 10))
  d$status <- 1 + rbinom(80, 1, plogis(d$x))
  d$k <- rpois(80, exp(.3 * d$x + 1))
  d$size <- 10 + 2 * d$x + rnorm(80)
  d
}

test_that("GLMs have the same fit and tests when the outcome is computed in the formula", {
  # The likelihood is that of the outcome, not of the variable in it
  d <- outcome_data()
  fit <- glm(status == 2 ~ x, family = binomial, data = d)
  result <- apa_performance(fit, metrics = "AIC")
  expect_equal(as.numeric(result$`*AIC*`), round(AIC(fit), 2))

  skip_on_cran()
  # (do.call() keeps the data in the call, where insight can find it)
  fit_glm <- function(family) \(f, d) do.call(glm, list(f, family = family, data = d))
  for (y in c("status == 2", "factor(status)", "ifelse(status == 2, 1, 0)", "status != 2")) {
    tables <- outcome_tables(fit_glm("binomial"), y, d)
    expect_equal(tables$computed, tables$variable, info = y)
  }
  # Without the correction, these would be finite but wrong
  tables <- outcome_tables(fit_glm("poisson"), "k + 1", d)
  expect_equal(tables$computed, tables$variable)
  tables <- outcome_tables(fit_glm("Gamma"), "size / 10", d)
  expect_equal(tables$computed, tables$variable)
  # The R2 of these was wrong, too
  for (family in c("gaussian", "inverse.gaussian")) {
    tables <- outcome_tables(fit_glm(family), "size / 10", d)
    expect_equal(tables$computed, tables$variable, info = family)
  }
})

test_that("GAMs and mixed models have the same tables when the outcome is computed", {
  skip_on_cran()
  skip_if_not_installed("mgcv")
  skip_if_not_installed("lme4")
  d <- outcome_data()
  tables <- outcome_tables(\(f, d) do.call(mgcv::gam, list(f, family = "binomial", data = d)), "status == 2", d)
  expect_equal(tables$computed, tables$variable)
  mixed <- \(f, d) do.call(lme4::glmer, list(update(f, . ~ . + (1 | id)), family = "binomial", data = d))
  tables <- outcome_tables(mixed, "status == 2", d)
  expect_equal(tables$computed, tables$variable)
  expect_equal(sum(startsWith(tables$computed[[3]]$Variable, "*&chi;*^2^")), 2)
})

# Models of different kinds ----

test_that("models are of the same kind only when they can be compared", {
  skip_on_cran()
  same <- function(...) apa7:::test_kinds(list(...)) == 1
  m <- transform(mtcars, gear = factor(gear))
  linear <- lm(mpg ~ wt, data = m)
  logit <- glm(am ~ wt, family = binomial, data = m)
  poisson <- glm(carb ~ wt, family = poisson, data = m)
  expect_true(same(linear, glm(mpg ~ wt + hp, data = m)))
  expect_true(same(poisson, MASS::glm.nb(Days ~ Sex, data = MASS::quine)))
  expect_false(same(linear, logit))
  expect_false(same(logit, glm(am ~ wt, family = binomial("probit"), data = m)))
  expect_false(same(poisson, glm(carb ~ wt, family = quasipoisson, data = m)))
  expect_false(same(linear, MASS::rlm(mpg ~ wt, data = m)))
  expect_false(same(linear, linear, logit))

  aft <- function(dist) survival::survreg(survival::Surv(time, status) ~ age, data = survival::lung, dist = dist)
  expect_true(same(aft("exponential"), aft("weibull")))
  expect_false(same(aft("weibull"), aft("lognormal")))
  sleep <- lme4::sleepstudy
  mixed <- lme4::lmer(Reaction ~ Days + (1 | Subject), data = sleep)
  expect_true(same(mixed, nlme::lme(Reaction ~ Days, random = ~ 1 | Subject, data = sleep)))
  expect_false(same(lm(Reaction ~ Days, data = sleep), mixed))
})

test_that("lists of models of different kinds have fit, but no changes or tests", {
  skip_on_cran()
  sentence <- "Changes in fit are not shown, because the models are of different kinds."
  Surv <- survival::Surv
  lung <- na.omit(survival::lung[c("time", "status", "age", "sex")])
  sleep <- lme4::sleepstudy
  lists <- list(
    list(
      survival::coxph(Surv(time, status) ~ age, data = lung),
      survival::survreg(Surv(time, status) ~ age + sex, data = lung)
    ),
    list(lm(mpg ~ wt, data = mtcars), MASS::rlm(mpg ~ wt + hp, data = mtcars)),
    list(
      lm(Reaction ~ 1, data = sleep),
      lme4::lmer(Reaction ~ Days + (1 | Subject), data = sleep)
    ),
    list(
      glm(am ~ wt, family = binomial, data = mtcars),
      glm(am ~ hp, family = binomial("probit"), data = mtcars)
    )
  )
  change <- "Delta|&chi;|^[*]F[*]|^[*]p[*]|^[*]df[*]"
  for (models in lists) {
    tbl <- suppressMessages(apa_parameters(models))
    expect_false(any(grepl(change, strip(tbl$Variable))))
    expect_match(apa_note(tbl), sentence, fixed = TRUE)
    columns <- suppressMessages(apa_parameters(models, performance_layout = "columns"))
    expect_false(any(grepl("Delta", colnames(columns))))
    comparison <- suppressMessages(apa_performance_comparison(models))
    expect_false(any(grepl(change, colnames(comparison))))
    expect_match(apa_note(comparison), sentence, fixed = TRUE)
  }
  # Each model's own fit is kept
  tbl <- apa_parameters(lists[[1]])
  aic <- tbl[["*B*"]][strip(tbl$Variable) == "*AIC*"]
  expect_equal(as.numeric(gsub(",", "", strip(aic))), round(sapply(lists[[1]], AIC), 2))
  # Nothing was left out when no changes were asked for
  expect_no_match(apa_note(apa_performance_comparison(lists[[1]], metrics = "AIC")), sentence, fixed = TRUE)
})

# Models of different outcomes or samples ----

test_that("models of different outcomes or samples are recognized", {
  skip_on_cran()
  why <- function(...) apa7:::why_not_comparable(list(...))
  m <- mtcars
  m1 <- lm(mpg ~ wt, data = m)
  expect_null(why(m1, lm(mpg ~ wt + hp, data = m)))
  expect_equal(why(m1, lm(qsec ~ wt, data = m)), "outcomes")
  expect_equal(why(m1, lm(log(mpg) ~ wt, data = m)), "outcomes")
  # An outcome with the same values in another order is another outcome
  m$other <- rev(m$mpg)
  expect_equal(why(m1, lm(other ~ wt, data = m)), "outcomes")
  # One outcome written in two ways
  binary <- function(f) glm(f, family = binomial, data = m)
  expect_null(why(binary(am ~ wt), binary(factor(am) ~ wt + hp)))
  manual <- m[m$am == 1, ]
  automatic <- m[m$am == 0, ]
  expect_equal(why(lm(mpg ~ wt, data = manual), lm(mpg ~ wt, data = automatic)), "samples")
  expect_equal(why(lm(mpg ~ wt, data = manual), lm(mpg ~ hp, data = automatic)), "samples")
  expect_equal(why(m1, lm(mpg ~ wt, data = manual)), "samples")
  # Nested models that lost cases to missing values are not samples
  m$hp[1:3] <- NA
  expect_equal(why(m1, lm(mpg ~ wt + hp, data = m)), "cases")
  # The same cases in another order
  expect_null(why(m1, lm(mpg ~ wt + qsec, data = m[nrow(m):1, ])))
  skip_if_not_installed("survival")
  Surv <- survival::Surv
  lung <- survival::lung
  cox <- survival::coxph(Surv(time, status) ~ age, data = lung)
  expect_null(why(cox, survival::coxph(survival::Surv(time, status) ~ age + sex, data = lung)))
  expect_equal(why(cox, survival::coxph(Surv(time, sex) ~ age, data = lung)), "outcomes")
  # (length() of the formula of a plm model is that of its parts)
  skip_if_not_installed("plm")
  data("Grunfeld", package = "plm", envir = environment())
  panel <- function(f) plm::plm(f, data = Grunfeld)
  expect_null(why(panel(inv ~ value), panel(inv ~ value + capital)))
  expect_equal(why(panel(inv ~ value), panel(capital ~ value)), "outcomes")
})

test_that("lists of models of different outcomes or samples have fit, but no changes or tests", {
  skip_on_cran()
  sleep <- lme4::sleepstudy
  sleep$other <- sleep$Reaction * (1 + sleep$Days / 100)
  imputed <- if (requireNamespace("mice", quietly = TRUE)) mice::mice(mice::nhanes, m = 5, printFlag = FALSE, seed = 1)
  outcomes <- list(
    lm = list(lm(mpg ~ wt, data = mtcars), lm(qsec ~ wt, data = mtcars)),
    glm = list(glm(am ~ wt, binomial, data = mtcars), glm(vs ~ wt, binomial, data = mtcars)),
    lmer = list(
      lme4::lmer(Reaction ~ Days + (1 | Subject), data = sleep),
      lme4::lmer(other ~ Days + (1 | Subject), data = sleep)
    ),
    gls = list(nlme::gls(mpg ~ wt, data = mtcars), nlme::gls(qsec ~ wt, data = mtcars)),
    lmrob = if (requireNamespace("robustbase", quietly = TRUE)) {
      list(robustbase::lmrob(mpg ~ wt, data = mtcars), robustbase::lmrob(qsec ~ wt, data = mtcars))
    },
    rq = if (requireNamespace("quantreg", quietly = TRUE)) {
      list(quantreg::rq(mpg ~ wt, data = mtcars), quantreg::rq(qsec ~ wt, data = mtcars))
    },
    feols = if (requireNamespace("fixest", quietly = TRUE)) {
      list(fixest::feols(mpg ~ wt | cyl, data = mtcars), fixest::feols(qsec ~ wt | cyl, data = mtcars))
    },
    # (These have no fit statistics of their own)
    mlm = list(lm(cbind(mpg, hp) ~ wt, data = mtcars), lm(cbind(mpg, disp) ~ wt, data = mtcars)),
    mira = if (!is.null(imputed)) list(with(imputed, lm(chl ~ age)), with(imputed, lm(bmi ~ age)))
  )
  sample <- function(fit) list(Manual = fit(mtcars[mtcars$am == 1, ]), Automatic = fit(mtcars[mtcars$am == 0, ]))
  samples <- list(
    sample(\(d) lm(mpg ~ wt, data = d)),
    sample(\(d) glm(gear ~ wt, poisson, data = d)),
    list(
      lme4::lmer(Reaction ~ Days + (1 | Subject), data = sleep, subset = as.integer(Subject) < 10),
      lme4::lmer(Reaction ~ Days + (1 | Subject), data = sleep, subset = as.integer(Subject) >= 10)
    )
  )
  change <- "Delta|&chi;|^[*]F[*]|^[*]p[*]|^[*]df[*]|^[*]V[*]"
  check <- function(models, sentence, label) {
    expect_no_message(expect_no_warning(tbl <- apa_parameters(models)))
    expect_false(any(grepl(change, strip(tbl$Variable))), label = label)
    expect_match(apa_note(tbl), sentence, fixed = TRUE, label = label)
    expect_no_match(apa_note(tbl), "change in fit|refit", label = label)
    expect_no_message(expect_no_warning(comparison <- apa_performance_comparison(models)))
    expect_false(any(grepl(change, colnames(comparison))), label = label)
    expect_match(apa_note(comparison), sentence, fixed = TRUE, label = label)
  }
  outcomes <- purrr::compact(outcomes)
  for (k in names(outcomes)) {
    check(outcomes[[k]], "Changes in fit are not shown, because the models have different outcomes.", k)
  }
  for (models in samples) {
    check(models, "Changes in fit are not shown, because the models are of different samples.", class(models[[1]])[1])
  }
  # Each model's own fit is kept, also of models fit by REML
  tbl <- apa_parameters(outcomes$lm)
  r2 <- tbl[["*B*"]][strip(tbl$Variable) == "*R*^2^"]
  expect_equal(as.numeric(strip(r2)), round(sapply(outcomes$lm, \(m) summary(m)$r.squared), 2))
  tbl <- apa_parameters(outcomes$lmer)
  aic <- tbl[["*B*"]][strip(tbl$Variable) == "*AIC*"]
  expect_equal(as.numeric(gsub(",", "", strip(aic))), round(sapply(outcomes$lmer, AIC), 2))
  # Running text has the fit of each model
  tbl <- apa_parameters(list(Mileage = outcomes$lm[[1]], Speed = outcomes$lm[[2]]))
  expect_equal(apa_text(tbl, "Speed"), apa_text(apa_performance(outcomes$lm[[2]])))
  # Nothing was left out when no changes were asked for
  expect_no_match(
    apa_note(apa_performance_comparison(outcomes$lm, metrics = "AIC")),
    "Changes in fit",
    fixed = TRUE
  )
})

test_that("nested models that lost cases to missing values are not compared, with a warning", {
  skip_on_cran()
  m <- mtcars
  m$hp[1:4] <- NA
  sleep <- lme4::sleepstudy
  sleep$x <- rep(c(NA, 1:9), 18)
  lists <- list(
    list(lm(mpg ~ wt, data = m), lm(mpg ~ wt + hp, data = m)),
    list(glm(am ~ wt, binomial, data = m), glm(am ~ wt + hp, binomial, data = m)),
    list(
      lme4::lmer(Reaction ~ Days + (1 | Subject), data = sleep),
      lme4::lmer(Reaction ~ Days + I(x^2) + (1 | Subject), data = sleep)
    )
  )
  sentence <- "Changes in fit are not shown, because the models were fit to different cases."
  for (models in lists) {
    # (Once, although the list uses apa_performance_comparison())
    warned <- 0
    tbl <- withCallingHandlers(
      apa_parameters(models),
      apa7_different_cases = \(w) {
        warned <<- warned + 1
        rlang::cnd_muffle(w)
      }
    )
    expect_equal(warned, 1)
    expect_false(any(grepl("Delta|chi|^[*]F", strip(tbl$Variable))))
    expect_match(apa_note(tbl), sentence, fixed = TRUE)
    # Both numbers of cases are given
    expect_match(gsub("\u00a0", " ", apa_note(tbl)), "(Model 1|for Model 1).*(Model 2|for Model 2)")
    expect_warning(comparison <- apa_performance_comparison(models), "drop_na")
    expect_match(apa_note(comparison), sentence, fixed = TRUE)
    # Nothing was left out, so nothing to warn about
    expect_no_warning(apa_performance_comparison(models, metrics = "AIC"))
    expect_no_warning(apa_parameters(models, performance_parameters = NA))
  }
  # Fit to the same cases, as the warning says
  same <- tidyr::drop_na(m)
  expect_no_warning(tbl <- apa_parameters(list(lm(mpg ~ wt, data = same), lm(mpg ~ wt + hp, data = same))))
  expect_true(any(grepl("Delta", tbl$Variable)))
})

test_that("robust GLMs have no fit statistics in lists with other models", {
  skip_on_cran()
  skip_if_not_installed("robustbase")
  models <- list(
    glm(am ~ wt, family = binomial, data = mtcars),
    robustbase::glmrob(am ~ wt, family = binomial, data = mtcars)
  )
  tbl <- apa_performance_comparison(models, metrics = c("R2", "AIC"))
  expect_true(all(is.na(tbl[2, -1]) | strip(unlist(tbl[2, -1])) == ""))
})

test_that("ordinal models without predictors have tables, alone and first in lists", {
  skip_on_cran()
  skip_if_not_installed("ordinal")
  d <- transform(mtcars, gear = factor(gear, ordered = TRUE))
  fits <- list(
    clm = list(ordinal::clm(gear ~ 1, data = d), ordinal::clm(gear ~ wt, data = d)),
    polr = list(
      MASS::polr(gear ~ 1, data = d, Hess = TRUE),
      MASS::polr(gear ~ wt, data = d, Hess = TRUE)
    )
  )
  for (models in fits) {
    expect_no_warning(tbl <- apa_parameters(models[[1]]))
    expect_equal(tbl$Variable, c("3 | 4", "4 | 5"))
    # The thresholds of an empty model are the logits of the cumulative proportions
    expect_equal(
      as.numeric(gsub("\u2212", "-", strip(tbl[["*B*"]]))),
      round(qlogis(cumsum(prop.table(table(d$gear)))[1:2]), 2),
      ignore_attr = TRUE
    )
    listed <- suppressMessages(apa_parameters(models))
    labels <- strip(listed$Variable)
    # Only the second model has a test
    expect_equal(sum(grepl("&chi;", labels)), 1)
  }
})

# Tests with the covariance matrix of vcov ----

# Wald chi-squared that some coefficients are 0, and its test row
wald_by_hand <- function(fit, coefs, v) {
  b <- coef(fit)[coefs]
  drop(t(b) %*% solve(v[coefs, coefs, drop = FALSE], b))
}

test_row_values <- function(tbl) {
  labels <- gsub("[*]|\\h", "", tbl$Variable, perl = TRUE)
  rows <- grepl("^F\\(|&chi;", labels)
  value <- gsub("[^0-9.]", "", tbl[["*B*"]][rows])
  stats::setNames(as.numeric(value), labels[rows])
}

test_that("lists given vcov are tested with the standard errors of the coefficients", {
  skip_on_cran()
  skip_if_not_installed("sandwich")
  m1 <- lm(mpg ~ wt, data = mtcars)
  m2 <- lm(mpg ~ wt + hp + qsec, data = mtcars)
  tbl <- apa_parameters(list(m1, m2), vcov = "HC3")
  expected <- c(
    `F(1,30)` = wald_by_hand(m1, "wt", sandwich::vcovHC(m1, "HC3")),
    `F(2,28)` = wald_by_hand(m2, c("hp", "qsec"), sandwich::vcovHC(m2, "HC3")) / 2
  )
  expect_equal(test_row_values(tbl), round(expected, 2))
  ordinary <- apa_parameters(list(m1, m2))
  expect_equal(
    test_row_values(ordinary),
    round(c(`F(1,30)` = summary(m1)$fstatistic[[1]], `F(2,28)` = anova(m1, m2)$F[2]), 2)
  )
  # The note, the text, and the comparison table agree with the rows
  expect_match(apa_note(tbl), "Wald test, based on these standard errors,", fixed = TRUE)
  expect_no_match(apa_note(ordinary), "Wald")
  expect_match(as.character(apa_text(tbl, "Model 2")), sprintf("%.2f", expected[[2]]), fixed = TRUE)
  comparison <- apa_performance_comparison(m1, m2, vcov = "HC3")
  expect_equal(as.numeric(gsub("[^0-9.]", "", comparison[["*F*"]][2])), round(expected[[2]], 2))
  expect_match(apa_note(comparison), "The standard errors of the tests are heteroskedasticity-consistent (HC3).", fixed = TRUE)

  # In columns, the stars of the change in R2 are those of the same test
  # (ordinary p = .004, HC3 p = .001)
  columns <- apa_parameters(list(m1, m2), vcov = "HC3", performance_layout = "columns")
  stars <- columns[["&Delta;*R*^2^"]][columns$Model == "Model 2"][1]
  p <- pf(expected[[2]], 2, 28, lower.tail = FALSE)
  expect_equal(lengths(regmatches(stars, gregexpr("*", stars, fixed = TRUE))), nchar(gsub("[^*]", "", p2stars(p, superscript = TRUE))))
})

test_that("glm lists given vcov have Wald tests", {
  skip_on_cran()
  skip_if_not_installed("sandwich")
  m1 <- glm(am ~ hp, data = mtcars, family = binomial())
  m2 <- glm(am ~ hp + qsec, data = mtcars, family = binomial())
  tbl <- apa_parameters(list(m1, m2), vcov = "HC0")
  expect_equal(
    unname(test_row_values(tbl)),
    round(c(
      wald_by_hand(m1, "hp", sandwich::vcovHC(m1, "HC0")),
      wald_by_hand(m2, "qsec", sandwich::vcovHC(m2, "HC0"))
    ), 2)
  )
  expect_no_match(apa_note(tbl), "likelihood ratio")
  gaussian <- list(glm(mpg ~ wt, data = mtcars), glm(mpg ~ wt + hp, data = mtcars))
  expect_equal(
    test_row_values(apa_parameters(gaussian, vcov = "HC3")),
    test_row_values(apa_parameters(list(lm(mpg ~ wt, mtcars), lm(mpg ~ wt + hp, mtcars)), vcov = "HC3"))
  )
})

test_that("model_wald() tests nested models that share no coefficient names", {
  skip_if_not_installed("sandwich")
  line <- lm(mpg ~ wt, data = mtcars)
  curve <- lm(mpg ~ wt + I(wt^2), data = mtcars)
  expected <- wald_by_hand(curve, "I(wt^2)", sandwich::vcovHC(curve, "HC3"))
  expect_equal(model_wald(curve, line, "HC3")$F, expected)
  expect_equal(model_wald(lm(mpg ~ poly(wt, 2), data = mtcars), line, "HC3")$F, expected)
  # The larger model may come first
  expect_equal(model_wald_tests(list(curve, line), "HC3")$F, c(NA, expected))
  # Not nested, other cases, or another outcome: no test
  expect_true(is.na(model_wald(lm(mpg ~ hp, data = mtcars), line, "HC3")$F))
  expect_true(is.na(model_wald(lm(mpg ~ wt + hp, data = mtcars[-1, ]), line, "HC3")$F))
  expect_true(is.na(model_wald(lm(qsec ~ wt + hp, data = mtcars), line, "HC3")$F))
  # Coefficients that could not be estimated are left out
  d <- transform(mtcars, wt2 = 2 * wt)
  expect_equal(
    model_wald(lm(mpg ~ wt + wt2 + hp, data = d), line, "HC3"),
    model_wald(lm(mpg ~ wt + hp, data = d), line, "HC3")
  )
})

test_that("vcov is ignored, with a warning, where the tests cannot use it", {
  surv <- survival::Surv
  fits <- list(
    survival::coxph(surv(time, status) ~ age, data = survival::lung),
    survival::coxph(surv(time, status) ~ age + sex, data = survival::lung)
  )
  expect_warning(out <- apa_performance_comparison(fits, vcov = "HC3"), "ignored")
  expect_equal(as.data.frame(out), as.data.frame(apa_performance_comparison(fits)))
})

test_that("lists of likelihood models given vcov have Wald tests", {
  skip_on_cran()
  # Standard errors twice as large, so that Wald chi-squared is a quarter
  doubled <- function(x, ...) 4 * as.matrix(stats::vcov(x))
  quiet <- function(x) suppressWarnings(suppressMessages(x))
  d <- transform(mtcars, gear = factor(gear, ordered = TRUE), k = rep_len(c(0, 0, 1, 2, 3, 0, 1), 32))
  lung <- stats::na.omit(survival::lung[c("time", "status", "age", "sex")])
  surv <- survival::Surv
  models <- list(
    polr = list(
      MASS::polr(gear ~ wt, data = d, Hess = TRUE),
      MASS::polr(gear ~ wt + hp, data = d, Hess = TRUE)
    ),
    survreg = list(
      survival::survreg(surv(time, status) ~ age, data = lung),
      survival::survreg(surv(time, status) ~ age + sex, data = lung)
    ),
    gls = list(nlme::gls(mpg ~ wt, data = mtcars), nlme::gls(mpg ~ wt + hp, data = mtcars))
  )
  if (requireNamespace("ordinal", quietly = TRUE)) {
    models$clm <- list(ordinal::clm(gear ~ wt, data = d), ordinal::clm(gear ~ wt + hp, data = d))
    models$clmm <- list(
      ordinal::clmm(gear ~ wt + (1 | carb), data = d),
      ordinal::clmm(gear ~ wt + hp + (1 | carb), data = d)
    )
  }
  if (requireNamespace("AER", quietly = TRUE)) {
    e <- new.env()
    utils::data("Affairs", package = "AER", envir = e)
    models$tobit <- list(
      AER::tobit(affairs ~ age, data = e$Affairs),
      AER::tobit(affairs ~ age + rating, data = e$Affairs)
    )
  }
  if (requireNamespace("pscl", quietly = TRUE)) {
    models$hurdle <- list(pscl::hurdle(k ~ wt, data = d), pscl::hurdle(k ~ wt + hp, data = d))
  }
  for (kind in names(models)) {
    fits <- models[[kind]]
    slopes <- setdiff(names(coef(fits[[1]])), c("(Intercept)", "count_(Intercept)", "zero_(Intercept)"))
    slopes <- slopes[!grepl("|", slopes, fixed = TRUE)]
    added <- setdiff(names(coef(fits[[2]])), names(coef(fits[[1]])))
    tbl <- quiet(apa_parameters(fits, vcov = doubled))
    expect_equal(
      unname(test_row_values(tbl)),
      unname(round(c(
        wald_by_hand(fits[[1]], slopes, doubled(fits[[1]])),
        wald_by_hand(fits[[2]], added, doubled(fits[[2]]))
      ), 2)),
      label = kind
    )
    expect_match(apa_note(tbl), "Wald test, based on these standard errors,", fixed = TRUE)
    expect_no_match(apa_note(tbl), "tests are from the models refit", fixed = TRUE)
  }
  # Values that the coefficients ignore leave the likelihood ratio tests
  if (!is.null(models$tobit)) {
    expect_equal(
      test_row_values(quiet(apa_parameters(models$tobit, vcov = "HC1"))),
      test_row_values(quiet(apa_parameters(models$tobit)))
    )
  }
})

test_that("tests that have no version with vcov say so in the note", {
  skip_on_cran()
  skip_if_not_installed("sandwich")
  fits <- list(lm(cbind(mpg, hp) ~ wt, data = mtcars), lm(cbind(mpg, hp) ~ wt + qsec, data = mtcars))
  robust <- apa_parameters(fits, vcov = "HC1")
  text <- "which does not use the covariance matrix of the standard errors"
  expect_match(apa_note(robust), text, fixed = TRUE)
  expect_no_match(apa_note(apa_parameters(fits)), text, fixed = TRUE)
  expect_equal(test_row_values(robust), test_row_values(apa_parameters(fits)))
})

test_that("se reaches the tests of comparison tables and of lists in columns", {
  skip_on_cran()
  number <- function(x) as.numeric(gsub("[^0-9.]", "", x))
  skip_if_not_installed("quantreg")
  q1 <- quantreg::rq(mpg ~ wt, data = mtcars)
  q2 <- quantreg::rq(mpg ~ wt + hp, data = mtcars)
  for (se in c("nid", "iid")) {
    expected <- round(anova(q1, q2, se = se)$table$Tn, 2)
    comparison <- apa_performance_comparison(q1, q2, se = se)
    expect_equal(number(comparison[["*F*"]][2]), as.numeric(expected))
    columns <- apa_parameters(
      list(q1, q2),
      se = se,
      performance_parameters = c("F", "p"),
      performance_layout = "columns"
    )
    expect_true(as.numeric(expected) %in% number(columns[["*F*"]]))
  }
  expect_match(apa_note(comparison), "The standard errors of the tests are estimates that assume", fixed = TRUE)
  expect_error(apa_performance_comparison(q1, q2, se = "naive"), "must be one of")
  expect_warning(
    apa_performance_comparison(lm(mpg ~ wt, mtcars), lm(mpg ~ wt + hp, mtcars), se = "iid"),
    "ignored"
  )

  skip_if_not_installed("gee")
  skip_if_not_installed("geepack")
  e <- new.env()
  utils::data("dietox", package = "geepack", envir = e)
  utils::capture.output(suppressMessages({
    g1 <- gee::gee(Weight ~ Time, id = Pig, data = e$dietox, corstr = "exchangeable")
    g2 <- gee::gee(Weight ~ Time + Cu, id = Pig, data = e$dietox, corstr = "exchangeable")
  }))
  added <- c("CuCu035", "CuCu175")
  naive <- apa_performance_comparison(g1, g2, se = "naive")
  expect_equal(number(naive[["*&chi;*^2^"]][2]), round(wald_by_hand(g2, added, g2$naive.variance), 2))
  robust <- apa_performance_comparison(g1, g2)
  expect_equal(number(robust[["*&chi;*^2^"]][2]), round(wald_by_hand(g2, added, g2$robust.variance), 2))
})

test_that("interactions named in another order are the same coefficients", {
  expect_equal(added_coefficients(c("a", "b", "b:a", "c"), c("a", "b", "a:b")), "c")
  expect_null(added_coefficients(c("a", "b"), c("a", "d")))
  expect_equal(added_coefficients(c("a", "b"), c("a", "b")), character(0))
  skip_if_not_installed("ivreg")
  m1 <- ivreg::ivreg(mpg ~ wt + hp + wt:hp, data = mtcars)
  m2 <- ivreg::ivreg(mpg ~ hp + wt + qsec + wt:hp, data = mtcars)
  expect_equal(coef_wald_tests(list(m1, m2))$F[2], summary(m2)$coefficients["qsec", "t value"]^2)
})

test_that("notes of models without a constant name their null model", {
  skip_on_cran()
  note <- \(...) gsub("\u00a0", " ", apa_note(apa_parameters(...)))
  m1 <- lm(mpg ~ 0 + hp, data = mtcars)
  m2 <- lm(mpg ~ 0 + hp + wt, data = mtcars)
  expect_match(note(list(m1, m2)), "from a model with no predictors", fixed = TRUE)
  expect_match(note(list(lm(mpg ~ hp, data = mtcars), lm(mpg ~ hp + wt, data = mtcars))), "from a model with only a constant", fixed = TRUE)
  expect_true(lacks_constant(m1))
  expect_false(nests_constant(m1))
  expect_true(nests_constant(lm(mpg ~ 0 + factor(cyl), data = mtcars)))
  # A model with only a constant is not nested in this one
  skip_if_not_installed("nlme")
  g1 <- nlme::gls(mpg ~ 0 + hp, data = mtcars)
  g2 <- nlme::gls(mpg ~ 0 + hp + wt, data = mtcars)
  expect_true(is.na(null_test(g1, "chisq")$statistic))
  expect_no_match(note(list(g1, g2)), "for the first model", fixed = TRUE)
  groups <- nlme::gls(mpg ~ 0 + factor(am), data = mtcars)
  expect_equal(
    null_test(groups, "chisq")$statistic,
    null_test(nlme::gls(mpg ~ factor(am), data = mtcars), "chisq")$statistic
  )
})

test_that("notes define only the fit statistics that lists show", {
  models <- list(lm(mpg ~ hp, data = mtcars), lm(mpg ~ hp + wt, data = mtcars))
  note <- apa_note(apa_parameters(models, performance_parameters = c("R2", "ICC", "RMSE")))
  expect_no_match(note, "ICC", fixed = TRUE)
  expect_match(note, "root mean square error", fixed = TRUE)
})

test_that("R2 of weighted GLMs uses the weights", {
  counts <- aggregate(list(n = rep(1, 32)), mtcars[c("am", "vs", "gear")], sum)
  r2 <- \(fit) as.numeric(gsub("[^0-9.]", "", apa_performance(fit, metrics = "R2")[[1]]))
  d <- tibble::tibble(R2_Tjur = 0, R2 = 0)
  long <- glm(am ~ vs, binomial, mtcars)
  short <- glm(am ~ vs, binomial, counts, weights = n)
  expect_equal(correct_criteria(d, list(short))$R2_Tjur, performance::r2_tjur(long)[[1]], tolerance = 1e-6)
  expect_equal(r2(short), r2(long))
  gaussian <- glm(mpg ~ wt, data = mtcars, weights = hp)
  expect_equal(correct_criteria(d["R2"], list(gaussian))$R2, summary(lm(mpg ~ wt, mtcars, weights = hp))$r.squared)
})

test_that("every kind of test in the default rows has a complete entry", {
  # The kinds that the entries name, and those they get from functions
  code <- paste(deparse(list(model_kinds, econ_row_defaults, mice_row_defaults)), collapse = " ")
  named <- regmatches(code, gregexpr('test = "[A-Za-z_]+"', code))[[1]]
  used <- c(gsub('test = |"', "", named), "logistf", "logistf_ml", "rlmer", "rlmer_wald")
  expect_setequal(names(change_test_kinds), used)
  for (test in names(change_test_kinds)) {
    kind <- change_test_kinds[[test]]
    expect_true(kind$statistic %in% c("F", "Chi2"), label = test)
    expect_true(is.character(kind$wording) && nzchar(kind$wording), label = test)
    # One function or the other
    expect_equal(sum(c("run", "run_all") %in% names(kind)), 1, label = test)
    expect_equal(is_f_test(test), kind$statistic == "F", label = test)
  }
  expect_false(is_f_test(NULL))
})

test_that("a list of models is of the first kind that fits every model", {
  kind_of <- function(...) {
    models <- lapply(list(...), \(cls) structure(list(), class = cls))
    names(purrr::keep(model_kinds, \(kind) identical(kind, model_kind(models))))
  }
  gam <- c("gam", "glm", "lm")
  glm <- c("glm", "lm")
  expect_equal(kind_of(gam, gam), "gam")
  expect_equal(kind_of(gam, glm), "glm")
  # (glm models are not of the lm kind, even though they inherit from lm)
  expect_length(kind_of(glm, "lm"), 0)
  expect_equal(kind_of(c("mlm", "lm"), "lm"), "lm")
  expect_equal(kind_of(c("tobit", "survreg"), c("tobit", "survreg")), "tobit")
  expect_equal(kind_of(c("tobit", "survreg"), "coxph"), "survival")
  expect_equal(kind_of(c("svycoxph", "coxph")), "svycoxph")
  expect_equal(kind_of(c("geeglm", "gee", "glm", "lm"), c("gee", "glm")), "gee")
  expect_length(kind_of("lmerMod", "rlmerMod"), 0)
  expect_null(model_kind(list()))
  # Every kind can be reached: none comes after one that takes all its models
  for (name in setdiff(names(model_kinds), c("mice_mixed", "lm"))) {
    expect_equal(kind_of(model_kinds[[name]]$classes[1]), name)
  }
})

test_that("entries of model_kinds have only the fields and values that are read", {
  fields <- c(
    "classes", "matches", "rows", "columns", "comparison", "table", "null_test", "null_model",
    "family", "vcov_tests", "null_constant", "by_reml", "refit_ml", "loglik"
  )
  values <- list(
    vcov_tests = c("model", "named", "own", "ignored"),
    null_constant = c("never", "always", "model")
  )
  for (name in names(model_kinds)) {
    kind <- model_kinds[[name]]
    # (A misspelled field would be ignored)
    expect_true(all(names(kind) %in% fields), label = name)
    for (field in names(values)) {
      value <- kind[[field]]
      if (is.function(value)) {
        # The text that the function can return, besides names of classes
        text <- unlist(lapply(kind$classes, \(cls) value(structure(list(), class = cls))))
      } else {
        text <- value
      }
      expect_true(all(text %in% values[[field]]), label = paste(name, field))
    }
    for (field in intersect(names(kind), c("family", "by_reml", "refit_ml", "loglik"))) {
      expect_equal(names(formals(kind[[field]])), "fit", label = paste(name, field))
    }
  }
})

test_that("models are compared only within their family", {
  like <- function(class, ...) structure(list(...), class = class)
  expect_equal(test_family(lm(mpg ~ wt, mtcars)), test_family(glm(mpg ~ wt, data = mtcars)))
  poisson <- glm(carb ~ wt, poisson, mtcars)
  expect_false(test_family(poisson) == test_family(glm(am ~ wt, binomial, mtcars)))
  expect_false(test_family(poisson) == test_family(glm(carb ~ wt, poisson("sqrt"), mtcars)))
  # Kinds with a family of their own for each class
  expect_equal(test_family(like("coxph")), "coxph")
  expect_equal(test_family(like(c("clogit", "coxph"))), "clogit")
  expect_equal(test_family(like("survreg", dist = "exponential")), test_family(like("survreg", dist = "weibull")))
  expect_equal(test_family(like(c("tobit", "survreg"), dist = "gaussian")), test_family(like("survreg", dist = "gaussian")))
  expect_false(test_family(like("zeroinfl")) == test_family(like("hurdle")))
  expect_false(test_family(like("clm", link = "logit")) == test_family(like("clm", link = "probit")))
  expect_false(test_family(like("clmm")) == test_family(like("lme")))
  pooled <- like("mira", analyses = list(lm(mpg ~ wt, mtcars)))
  expect_false(test_family(pooled) == test_family(lm(mpg ~ wt, mtcars)))
  # Kinds without one, and models of no kind
  expect_equal(test_family(like("ivreg")), "ivreg")
  expect_equal(test_family(like(c("unknown", "other"))), "unknown")
})

test_that("the entry for WeightIt models has the classes of weightit_classes", {
  expect_setequal(model_kinds$weightit$classes, weightit_classes)
})

test_that("the default metrics of comparisons have the statistic of their test", {
  static <- purrr::keep(model_kinds, \(kind) is.list(kind$comparison) && is.list(kind$rows))
  expect_gt(length(static), 10)
  for (name in names(static)) {
    kind <- static[[name]]
    test <- kind$comparison$test %||% kind$rows$test
    statistic <- if (!is.null(test)) change_test_kinds[[test]]$statistic
    for (metrics in list(kind$comparison$metrics, kind$comparison$all)) {
      expect_equal(intersect(as.character(metrics), c("F", "Chi2")), statistic %||% character(0), label = name)
    }
  }
})

test_that("comparisons of kinds without an entry of their own have the usual metrics", {
  linear <- list(lm(mpg ~ wt, mtcars), glm(mpg ~ wt + hp, data = mtcars))
  expect_null(model_kind(linear))
  expect_equal(comparison_defaults(linear)$test, "F")
  expect_equal(comparison_defaults(linear)$metrics, c("R2", "deltaR2", "F", "p"))
  logistic <- list(glm(am ~ wt, binomial, mtcars))
  expect_equal(comparison_defaults(logistic)$test, "chisq")
  expect_equal(comparison_defaults(logistic)$metrics, c("R2", "deltaR2", "Chi2", "df", "p"))
  expect_true("Sigma" %in% comparison_defaults(linear)$all)
  expect_false("Sigma" %in% comparison_defaults(logistic)$all)
})

test_that("models of comparisons can have the names of arguments", {
  m1 <- lm(mpg ~ wt, mtcars)
  m2 <- lm(mpg ~ wt + hp, mtcars)
  named <- apa_performance_comparison(m = m1, o = m2)
  expect_equal(named$Model, c("m", "o"))
  expect_equal(named[-1], apa_performance_comparison(m1, m2)[-1], ignore_attr = TRUE)
  expect_equal(apa_performance_comparison(models = m1, opts = m2)$Model, c("models", "opts"))
})

test_that("the first model of a list has the null test of its own kind", {
  for (name in names(model_kinds)) {
    kind <- model_kinds[[name]]
    if (!is.null(kind$null_test)) {
      # (Called with all of these by stored_null_test())
      expect_true("..." %in% names(formals(kind$null_test)), label = name)
      expect_true(all(names(formals(kind$null_test)) %in% c("fit", "test", "se", "vcov", "vcov_args", "...")), label = name)
    }
    if (!is.null(kind$null_model)) {
      expect_equal(names(formals(kind$null_model)), "fit", label = name)
    }
  }
  # Stored tests, and those of null models fit for the test
  linear <- lm(mpg ~ wt, mtcars)
  expect_equal(stored_null_test(linear, "F")$statistic, summary(linear)$fstatistic[["value"]])
  logistic <- glm(am ~ wt, binomial, mtcars)
  expect_equal(stored_null_test(logistic, "chisq")$statistic, logistic$null.deviance - logistic$deviance)
  skip_if_not_installed("MASS")
  ordinal <- MASS::polr(factor(gear) ~ wt, mtcars, Hess = TRUE)
  expect_null(stored_null_test(ordinal, "chisq"))
  expect_equal(
    null_test(ordinal, "chisq")$statistic,
    2 * as.numeric(logLik(ordinal) - logLik(MASS::polr(factor(gear) ~ 1, mtcars, Hess = TRUE))),
    tolerance = 1e-6
  )
})

test_that("columns explain stars only if the table has them", {
  skip_on_cran()
  stars <- "\u2264"
  linear <- list(lm(mpg ~ wt, mtcars), lm(mpg ~ wt + hp, mtcars))
  expect_match(apa_note(apa_parameters(linear, performance_layout = "columns")), stars, fixed = TRUE)
  skip_if_not_installed("robustbase")
  robust <- list(
    robustbase::glmrob(breaks ~ wool, poisson, warpbreaks),
    robustbase::glmrob(breaks ~ wool + tension, poisson, warpbreaks)
  )
  expect_no_match(apa_note(apa_parameters(robust, performance_layout = "columns")), stars, fixed = TRUE)
  expect_match(apa_note(apa_parameters(robust)), stars, fixed = TRUE)
  # Stars of coefficients are still explained
  starred <- apa_parameters(robust, performance_layout = "columns", starred = "Coefficient")
  expect_match(apa_note(starred), stars, fixed = TRUE)
})

test_that("lists of one Cox model and of fixest Poisson models do not warn", {
  skip_on_cran()
  skip_if_not_installed("survival")
  cox <- survival::coxph(survival::Surv(time, status) ~ age, survival::lung)
  expect_no_warning(tbl <- apa_parameters(list(cox)))
  expect_true("*C*" %in% tbl$Variable)
  skip_if_not_installed("fixest")
  p1 <- fixest::fepois(breaks ~ wool, warpbreaks)
  p2 <- fixest::fepois(breaks ~ wool + tension, warpbreaks)
  expect_no_warning(apa_parameters(list(p1, p2)))
  expect_no_warning(apa_performance_comparison(p1, p2, metrics = "all"))
})

test_that("lists of mixed and other models have the R2 of each", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  skip_if_not_installed("nlme")
  sleep <- lme4::sleepstudy
  cows <- lme4::cbpp
  cows$Any <- as.integer(cows$incidence > 1)
  counts <- stats::as.formula("cbind(incidence, size - incidence) ~ period")
  marginal <- "*R*^2^~marginal~"
  conditional <- "*R*^2^~conditional~"
  plain_note <- function(tbl) gsub("\u00a0", " ", apa_note(tbl))
  linear <- lm(Reaction ~ Days, data = sleep)
  mixed <- lme4::lmer(Reaction ~ Days + (1 | Subject), data = sleep)
  by_nlme <- nlme::lme(Reaction ~ Days, random = ~ 1 | Subject, data = sleep)
  lists <- list(
    `*R*^2^` = list(linear, mixed),
    `*R*^2^` = list(linear, by_nlme),
    `*R*^2^` = list(nlme::gls(Reaction ~ Days, data = sleep), by_nlme),
    `*R*^2^~Tjur~` = list(
      glm(Any ~ period, family = binomial, data = cows),
      lme4::glmer(Any ~ period + (1 | herd), family = binomial, data = cows)
    )
  )
  for (i in seq_along(lists)) {
    r2 <- c(names(lists)[i], marginal, conditional)
    for (metrics in list(NULL, "all")) {
      tbl <- suppressMessages(apa_performance_comparison(lists[[i]], metrics = metrics))
      expect_equal(colnames(tbl)[2:4], r2)
      # The R2 of the first model, and those of the mixed model
      filled <- !is.na(as.matrix(tbl[r2])) & strip(as.matrix(tbl[r2])) != ""
      expect_equal(unname(filled), rbind(c(TRUE, FALSE, FALSE), c(FALSE, TRUE, TRUE)))
      note <- plain_note(tbl)
      expect_match(note, paste(marginal, "= variance explained by fixed effects"), fixed = TRUE)
      expect_match(note, paste(conditional, "= variance explained by fixed and random effects"), fixed = TRUE)
      expect_no_match(note, "*R*^2^ = variance explained by", fixed = TRUE)
    }
    tbl <- suppressMessages(apa_parameters(lists[[i]], models = "columns"))
    expect_true(all(r2 %in% tbl$Variable))
    expect_match(plain_note(tbl), "because the models are of different kinds", fixed = TRUE)
    tbl <- suppressMessages(apa_parameters(lists[[i]], performance_layout = "columns"))
    expect_true(all(r2 %in% colnames(tbl)))
  }
  # Asked for by name, R2 is still that of the other models
  tbl <- apa_parameters(list(linear, mixed), performance_parameters = c("R2", "R2_conditional"))
  expect_no_match(plain_note(tbl), "*R*^2^ = variance explained by fixed effects", fixed = TRUE)
  # The note defines the statistics of "all"
  tbl <- apa_parameters(list(linear, mixed), performance_parameters = "all")
  expect_match(plain_note(tbl), paste(marginal, "= variance explained by fixed effects"), fixed = TRUE)
  # Models of counts have no R2, so none is the marginal R2 of the mixed model
  tbl <- apa_performance_comparison(list(
    glm(counts, family = binomial, data = cows),
    lme4::glmer(stats::update(counts, . ~ . + (1 | herd)), family = binomial, data = cows)
  ))
  expect_equal(colnames(tbl), c("Model", marginal, conditional))
  # Lists of mixed models alone have the changes, too
  tbl <- suppressMessages(apa_performance_comparison(list(
    mixed,
    lme4::lmer(Reaction ~ Days + (Days | Subject), data = sleep)
  )))
  expect_equal(
    colnames(tbl)[2:5],
    c(marginal, paste0("&Delta;", marginal), conditional, paste0("&Delta;", conditional))
  )
})
