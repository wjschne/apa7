skip_if_not_installed("logistf")

# The data of logistf's documentation: dia separates the outcomes
sex2 <- local({
  utils::data("sex2", package = "logistf", envir = environment())
  get("sex2")
})
m1 <- logistf::logistf(case ~ age + oc, data = sex2)
m2 <- logistf::logistf(case ~ age + oc + dia, data = sex2)
chi2_header <- "*&chi;*^2^"
# Without non-breaking and figure spaces
plain <- function(x) trimws(gsub("[\u00a0\u2007]", " ", as.character(x)))
note_of <- function(tbl, ...) plain(apa_note(tbl, ...))

# Coefficients ----

test_that("Firth logistic tables show the model's own tests and intervals", {
  tbl <- apa_parameters(m2)
  expect_s3_class(tbl, "apa7_tbl")
  expect_named(tbl, c("Variable", "*B*", "*SE*", "*OR*", "95% CI for *OR*", chi2_header, "*p*"))
  d <- logistf_coefficients(m2)
  expect_equal(d$Coefficient, unname(coef(m2)))
  expect_equal(d$SE, unname(sqrt(diag(vcov(m2)))))
  expect_equal(d$p, unname(m2$prob))
  expect_equal(cbind(d$CI_low, d$CI_high), unname(confint(m2)))
  # As parameters gives them
  p <- parameters::model_parameters(m2)
  expect_equal(d$Chi2, p$Chi2, tolerance = 1e-6)
  expect_equal(plain(tbl[["*OR*"]][4]), "16.03")
  expect_equal(plain(tbl[[chi2_header]][4]), "7.23")
})

test_that("exponentiate = FALSE shows the interval of the coefficient", {
  tbl <- apa_parameters(m2, exponentiate = FALSE)
  expect_named(tbl, c("Variable", "*B*", "*SE*", "95% CI", chi2_header, "*p*"))
  # Columns that are chosen are not changed
  tbl <- apa_parameters(m2, predictor_parameters = c("Parameter", "Coefficient", "p"), exponentiate = FALSE)
  expect_named(tbl, c("Variable", "*B*", "*p*"))
})

test_that("the note says how the model was fit and tested", {
  note <- note_of(apa_parameters(m2))
  expect_match(note, "Firth's penalized likelihood (Firth, 1993; Heinze & Schemper, 2002).", fixed = TRUE)
  expect_match(note, "penalized likelihood ratio tests with 1 degree of freedom, and confidence intervals are from the profile penalized likelihood; neither is based on the standard errors", fixed = TRUE)
  expect_match(note, "*N* = 239.", fixed = TRUE)
  expect_match(note, "*OR* = odds ratio", fixed = TRUE)
  expect_no_match(note_of(apa_parameters(m2), exclude = "n"), "239")
  expect_no_match(note_of(apa_parameters(m2), exclude = "citations"), "1993")
  # Only what the table shows is described
  b_only <- apa_parameters(m2, predictor_parameters = c("Parameter", "Coefficient", "SE"))
  expect_no_match(note_of(b_only), "ratio test|interval")
  p_only <- apa_parameters(m2, predictor_parameters = c("Parameter", "Coefficient", "p"))
  expect_match(note_of(p_only), "1 degree of freedom, not based on the standard errors.", fixed = TRUE)
})

test_that("Wald tests and intervals are described as such", {
  wald <- logistf::logistf(case ~ age + oc, data = sex2, pl = FALSE)
  d <- logistf_coefficients(wald)
  expect_equal(d$Chi2, unname(coef(wald)^2 / diag(vcov(wald))))
  expect_equal(d$p, unname(wald$prob))
  expect_equal(d$CI_low, d$Coefficient - qnorm(.975) * d$SE)
  note <- note_of(apa_parameters(wald))
  expect_match(note, "Wald tests (with 1 degree of freedom) and confidence intervals are based on the standard errors.", fixed = TRUE)
  expect_no_match(note, "ratio test")
})

test_that("coefficients that were not profiled have no test", {
  # logistf stores p = 0 and the interval [0, 0] for them
  part <- logistf::logistf(case ~ age + oc, data = sex2, plconf = 2)
  expect_equal(unname(part$prob[1]), 0)
  d <- logistf_coefficients(part)
  expect_equal(is.na(d$p), c(TRUE, FALSE, TRUE))
  expect_equal(is.na(d$CI_low), c(TRUE, FALSE, TRUE))
  expect_equal(is.na(d$Chi2), c(TRUE, FALSE, TRUE))
  expect_match(note_of(apa_parameters(part)), "Coefficients without a test were not profiled")
})

test_that("the confidence level is the model's", {
  m90 <- logistf::logistf(case ~ age, data = sex2, alpha = .1)
  expect_contains(names(apa_parameters(m90)), "90% CI for *OR*")
  expect_contains(names(apa_parameters(m90, ci = .9)), "90% CI for *OR*")
  expect_error(apa_parameters(m90, ci = .95), "set when it is fit")
})

test_that("other penalties are named", {
  weak <- logistf::logistf(case ~ age, data = sex2, modcontrol = logistf::logistf.mod.control(tau = .1))
  expect_match(note_of(apa_parameters(weak)), "with a penalty weight of .1 instead of .5.", fixed = TRUE)
  ml <- logistf::logistf(case ~ age, data = sex2, firth = FALSE)
  note <- note_of(apa_parameters(ml))
  expect_match(note, "maximum likelihood, without a penalty")
  expect_no_match(note, "penalized")
  glm_fit <- glm(case ~ age, data = sex2, family = binomial)
  expect_equal(logistf_coefficients(ml)$Coefficient, unname(coef(glm_fit)), tolerance = 1e-4)
})

test_that("factors, interactions, and labels are named as in other tables", {
  d <- transform(mtcars, cyl = factor(cyl))
  fit <- logistf::logistf(am ~ cyl + wt, data = d)
  tbl <- apa_parameters(fit, labels = c(wt = "Weight"))
  glm_tbl <- apa_parameters(glm(vs ~ cyl + wt, data = d, family = quasibinomial), labels = c(wt = "Weight"))
  expect_equal(tbl$Variable, glm_tbl$Variable)
  crossed <- apa_parameters(logistf::logistf(am ~ hp * vs, data = mtcars))
  expect_match(crossed$Variable[4], "Hp.*Vs")
})

test_that("N counts weighted and missing cases as logistf does", {
  doubled <- logistf::logistf(case ~ age, data = sex2, weights = rep(2, 239))
  note <- note_of(apa_parameters(doubled))
  expect_match(note, "*N* = 478.", fixed = TRUE)
  expect_match(note, "as many times as its weight")
  w <- rep(c(.8, 1.2), length.out = 239)
  weighted <- logistf::logistf(case ~ age, data = sex2, weights = w)
  note <- note_of(apa_parameters(weighted))
  expect_match(note, "*N* = 239. Cases were weighted.", fixed = TRUE)
  expect_match(note_of(apa_performance_comparison(weighted, weighted)), "*N* = 239.", fixed = TRUE)
  missing <- sex2
  missing$age[1:3] <- NA
  expect_match(note_of(apa_parameters(logistf::logistf(case ~ age, data = missing))), "*N* = 236.", fixed = TRUE)
})

# Errors and warnings ----

test_that("arguments that would change the tests give errors", {
  expect_error(apa_parameters(m2, vcov = "HC3"), "vcov.*cannot be used")
  expect_error(apa_parameters(list(m1, m2), vcov = "HC3"), "Model 1")
  expect_error(
    apa_parameters(m2, predictor_parameters = c("Parameter", "Std_Coefficient")),
    "Standardized"
  )
})

test_that("models with corrected predictions are refused", {
  flic <- logistf::flic(m2)
  expect_error(apa_parameters(flic), "corrected with")
  # (flac() does not find its data inside a test)
  flac <- structure(unclass(m2), class = "flac")
  expect_error(apa_performance(flac), "corrected with")
  expect_error(apa_performance_comparison(m1, flic), "corrected with")
  # (They keep the class logistf when made this way)
  expect_error(
    apa_parameters(logistf::logistf(case ~ age, data = sex2, flic = TRUE)),
    "corrected with"
  )
})

test_that("models that did not converge give a warning", {
  bad <- suppressWarnings(logistf::logistf(
    case ~ age + oc + vic + vicl,
    data = sex2, plcontrol = logistf::logistpl.control(maxit = 2)
  ))
  expect_warning(apa_parameters(bad), "confidence intervals.*did not converge")
  bad <- suppressWarnings(logistf::logistf(
    case ~ age + dia,
    data = sex2, pl = FALSE, control = logistf::logistf.control(maxit = 1)
  ))
  expect_warning(apa_parameters(bad), "estimates.*did not converge")
  expect_no_warning(apa_parameters(m2))
})

# Fit and comparisons ----

test_that("fit is Tjur's R2, as for glm models", {
  tbl <- apa_performance(m2)
  expect_named(tbl, "*R*^2^~Tjur~")
  y <- sex2$case
  expect_equal(
    logistf_performance(m2)$R2_Tjur,
    mean(m2$predict[y == 1]) - mean(m2$predict[y == 0])
  )
  ml <- logistf::logistf(case ~ age + oc, data = sex2, firth = FALSE)
  glm_fit <- glm(case ~ age + oc, data = sex2, family = binomial)
  expect_equal(
    logistf_performance(ml)$R2_Tjur,
    unname(performance::r2_tjur(glm_fit)[[1]]),
    tolerance = 1e-4
  )
})

test_that("added terms have penalized likelihood ratio tests", {
  skip_on_cran()
  m3 <- logistf::logistf(case ~ age + oc + dia + vic + vicl, data = sex2)
  tests <- change_tests(list(m1, m2, m3), "logistf")
  # The first against a model with only a constant
  expect_equal(tests$statistic[1], unname(2 * diff(m1$loglik[c("null", "full")])))
  # One added term has the test of its coefficient
  expect_equal(tests$p[2], unname(m2$prob["dia"]), tolerance = 1e-5)
  # Several, that of anova(), which is right for these models
  expected <- anova(m3, m2)
  expect_equal(tests$statistic[3], unname(expected$chisq), tolerance = 1e-5)
  expect_equal(tests$df1, c(2, 1, 2))
  # In either order
  expect_equal(logistf_lr_tests(list(m2, m1))$Chi2[2], tests$statistic[2])

  tbl <- apa_parameters(list(m1, m2, m3))
  expect_contains(tbl$Variable, c("*&chi;*^2^(2)", "*&chi;*^2^(1)", "*R*^2^~Tjur~"))
  expect_false(any(grepl("AIC", tbl$Variable)))
  expect_match(note_of(tbl), "penalized likelihood ratio test of the change in fit from the previous model (for the first model, from a model with only a constant)", fixed = TRUE)

  comparison <- apa_performance_comparison(m1, m2, m3)
  expect_named(comparison, c("Model", "*R*^2^~Tjur~", chi2_header, "*df*", "*p*"))
  expect_equal(plain(comparison[[chi2_header]][2]), "7.23")
  expect_no_match(note_of(comparison), "only a constant")
  expect_no_error(apa_flextable(tbl, note = TRUE))
})

test_that("tests are right for factor outcomes and added interactions", {
  d <- transform(mtcars, gear_box = factor(am, labels = c("auto", "manual")), engine = factor(vs))
  numeric <- change_tests(
    list(logistf::logistf(am ~ wt, data = d), logistf::logistf(am ~ wt + hp, data = d)), "logistf"
  )
  factor <- change_tests(
    list(logistf::logistf(gear_box ~ wt, data = d), logistf::logistf(gear_box ~ wt + hp, data = d)), "logistf"
  )
  expect_equal(factor, numeric)
  # From maximizing the penalized likelihood with optim() from 60 starts
  interaction <- logistf_lr_tests(list(
    logistf::logistf(am ~ hp, data = d),
    logistf::logistf(am ~ hp * engine + wt, data = d)
  ))
  expect_equal(interaction$Chi2[2], 24.27764, tolerance = 1e-5)
  expect_equal(interaction$df[2], 3)
})

test_that("weights and offsets are used in the tests", {
  w <- rep(1:2, length.out = 239)
  small <- logistf::logistf(case ~ age, data = sex2, weights = w)
  large <- logistf::logistf(case ~ age + dia, data = sex2, weights = w)
  expect_equal(logistf_lr_tests(list(small, large))$p[2], unname(large$prob["dia"]), tolerance = 1e-5)
  d <- transform(sex2, known = .3 * vic)
  small <- logistf::logistf(case ~ age + oc + offset(known), data = d)
  large <- logistf::logistf(case ~ age + oc + vic + offset(known), data = d)
  expect_equal(logistf_lr_tests(list(small, large))$p[2], unname(large$prob["vic"]), tolerance = 1e-5)
})

test_that("a smaller model that diverges is fit with the other algorithm", {
  # logistf's default algorithm diverges for case ~ age with this offset
  d <- transform(sex2, known = .3 * vic)
  irls <- logistf::logistf.control(fit = "IRLS")
  small <- logistf::logistf(case ~ age + offset(known), data = d, control = irls)
  large <- logistf::logistf(case ~ age + oc + offset(known), data = d, control = irls)
  expect_no_warning(test <- logistf_lr_tests(list(small, large)))
  expect_equal(test$p[2], unname(large$prob["oc"]), tolerance = 1e-4)
})

test_that("a list can start with a model with only a constant", {
  m0 <- logistf::logistf(case ~ 1, data = sex2)
  tests <- change_tests(list(m0, m1), "logistf")
  expect_true(is.na(tests$statistic[1]))
  expect_equal(tests$statistic[2], unname(2 * diff(m1$loglik[c("null", "full")])), tolerance = 1e-5)
  expect_equal(sum(grepl("chi", apa_parameters(list(m0, m1))$Variable)), 1)
})

test_that("models that cannot be compared are not tested, and the note says so", {
  untested <- function(...) {
    tbl <- apa_performance_comparison(...)
    expect_true(is.na(tbl[[chi2_header]][2]) || plain(tbl[[chi2_header]][2]) == "")
    note_of(tbl)
  }
  why <- "only if they are nested with the previous model"
  expect_match(untested(m1, logistf::logistf(case ~ dia + vic + vicl, data = sex2)), why)
  expect_warning(
    tbl <- apa_performance_comparison(m1, logistf::logistf(case ~ age + oc + dia, data = sex2[-1, ])),
    "different cases"
  )
  expect_false(chi2_header %in% colnames(tbl))
  expect_match(note_of(tbl), "the models were fit to different cases")
  weak <- logistf::logistf(
    case ~ age + oc + dia,
    data = sex2, modcontrol = logistf::logistf.mod.control(tau = .1)
  )
  expect_match(untested(m1, weak), why)
  expect_match(
    untested(m1, logistf::logistf(case ~ age + oc + dia, data = sex2, model = FALSE)),
    "without keeping their data"
  )
  expect_no_match(note_of(apa_performance_comparison(m1, m2)), why)
})

test_that("glm and Firth models can be shown together, without tests", {
  skip_on_cran()
  models <- list(ML = glm(case ~ age + oc, data = sex2, family = binomial), Firth = m1)
  tbl <- apa_parameters(models)
  expect_equal(sum(tbl$Variable == "*R*^2^~Tjur~"), 2)
  expect_false(any(grepl("chi", tbl$Variable)))
  note <- note_of(tbl)
  expect_match(note, "For Firth, estimates are from a logistic regression fit with Firth's", fixed = TRUE)
  expect_match(note, "models are of different kinds")
  comparison <- apa_performance_comparison(models)
  expect_false(anyNA(comparison[["*R*^2^~Tjur~"]]))
  # A definition of a change that the table does not show
  expect_no_match(note_of(comparison), "Delta")
})

# Text ----

test_that("apa_text() reports Firth logistic regressions", {
  skip_on_cran()
  expect_match(plain(apa_text(apa_parameters(m2), "dia")), "*&chi;*^2^(1) = 7.23, *p* = .007", fixed = TRUE)
  expect_match(plain(apa_text(apa_performance(m2))), "*R*^2^~Tjur~ = .05, *&chi;*^2^(3) = 12.91, *p* = .005", fixed = TRUE)
  expect_match(plain(apa_text(apa_parameters(list(m1, m2)), "Model 2")), "*&chi;*^2^(1) = 7.23", fixed = TRUE)
})

# Side effects ----

test_that("Welch's tests work when logistf is loaded", {
  # logistf loads formula.tools, with which stats::oneway.test() stops
  loadNamespace("logistf")
  result <- oneway_test(mtcars$mpg, mtcars$cyl)
  # From stats::oneway.test(mpg ~ cyl, data = mtcars) in a new session
  expect_equal(unname(result$statistic), 31.62424, tolerance = 1e-6)
  expect_no_error(apa_htest(mtcars, mpg ~ cyl, test = "oneway"))
  d <- transform(mtcars[c("mpg", "cyl")], cyl = factor(cyl))
  expect_match(unlist(apa_descriptives(d, by = "cyl", test = TRUE)[["*p*"]]) |> paste(collapse = " "), "<", fixed = TRUE)
})

# Upstream (TEST-7) ----

test_that("logistf's anova() still needs replacing", {
  skip_on_cran()
  # When this fails, logistf has fixed anova(), and the help can say so
  d <- transform(mtcars, gear_box = factor(am, labels = c("auto", "manual")))
  test <- anova(
    logistf::logistf(gear_box ~ wt + hp, data = d),
    logistf::logistf(gear_box ~ wt, data = d)
  )
  expect_lt(unname(test$chisq), 0)
})

test_that("the chi-squared of a strong predictor is not infinite", {
  skip_on_cran()
  # logistf stores its p as 0
  set.seed(1)
  x <- rnorm(500)
  strong <- data.frame(x, z = rnorm(500), y = rbinom(500, 1, plogis(1.2 * x)))
  fit <- logistf::logistf(y ~ x + z, data = strong)
  expect_equal(unname(fit$prob["x"]), 0)
  restricted <- logistf::logistf(
    y ~ x + z,
    data = strong, pl = FALSE, modcontrol = logistf::logistf.mod.control(terms.fit = c(1, 3))
  )
  d <- logistf_coefficients(fit)
  chi2 <- 2 * (fit$loglik[["full"]] - restricted$loglik[["full"]])
  expect_equal(d$Chi2[2], chi2, tolerance = 1e-4)
  expect_gt(d$p[2], 0)
  # Without its data, the model cannot be tested again
  no_data <- logistf::logistf(y ~ x + z, data = strong, model = FALSE)
  expect_true(is.na(logistf_coefficients(no_data)$Chi2[2]))
})

test_that("Tjur's R2 counts cases by their weights", {
  counts <- aggregate(list(n = rep(1, nrow(sex2))), sex2[c("case", "age", "vic")], sum)
  counts$n <- as.numeric(counts$n)
  long <- logistf::logistf(case ~ age + vic, data = sex2)
  short <- logistf::logistf(case ~ age + vic, data = counts, weights = n)
  expect_equal(logistf_performance(short)$R2_Tjur, logistf_performance(long)$R2_Tjur, tolerance = 1e-5)
  no_data <- logistf::logistf(case ~ age + vic, data = counts, weights = n, model = FALSE)
  expect_true(is.na(logistf_performance(no_data)$R2_Tjur))
})

test_that("notes describe only the tests that lists show", {
  skip_on_cran()
  no_constant <- list(logistf::logistf(case ~ 0 + age, data = sex2), logistf::logistf(case ~ 0 + age + oc, data = sex2))
  note <- note_of(apa_parameters(no_constant))
  expect_match(note, "change in fit from the previous model")
  expect_no_match(note, "for the first model")
  expect_no_match(note_of(apa_parameters(list(m1, m2), performance_parameters = c("R2", "AIC"))), "AIC")
})

# Clean up ----

# formula.tools changes as.character() of formulas for the rest of the R
# session, with which functions that other test files use fail (e.g.,
# stats::oneway.test() and survival's anova()), so its method is removed
local({
  s3_methods <- get(".__S3MethodsTable__.", envir = baseenv())
  if (exists("as.character.formula", envir = s3_methods, inherits = FALSE)) {
    rm("as.character.formula", envir = s3_methods)
  }
})
