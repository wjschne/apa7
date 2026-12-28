columns <- c("Parameter", "F", "df", "df_error", "p", "Effect_Size", "CI")
# Limits of the noncentrality parameter
ncp <- function(f, df, df_error, level = .95) {
  vapply(c((1 + level) / 2, (1 - level) / 2), \(p) {
    g <- function(x) stats::pf(f, df, df_error, ncp = x) - p
    if (g(0) < 0) 0 else stats::uniroot(g, c(0, 5000), tol = 1e-10)$root
  }, 0)
}
shown <- function(x) {
  two <- sub("^0", "", formatC(x, format = "f", digits = 2))
  paste0("[", two[1], ", ", two[2], "]")
}
plain <- function(x) trimws(gsub("[\u00a0\u2007]", " ", x))

test_that("intervals of omega and epsilon squared come from the observed F", {
  # The example of Steiger (2004) and MBESS::ci.omega2(): N = 55
  limits <- ncp(11.221, 4, 50)
  omega <- f_es_ci("omega", 11.221, 4, 50, .95)
  expect_equal(unlist(omega, use.names = FALSE), limits / (limits + 55), tolerance = 1e-5)
  expect_equal(unlist(omega, use.names = FALSE), c(.2263, .5873), tolerance = 1e-3)
  epsilon <- f_es_ci("epsilon", 11.221, 4, 50, .95)
  expect_equal(unlist(epsilon, use.names = FALSE), limits / (limits + 54), tolerance = 1e-5)
  # Rows without a test have no interval
  expect_equal(is.na(f_es_ci("omega", c(3, NA), c(1, 20), c(20, NA), .95)$CI_low), c(FALSE, TRUE))
})

test_that("intervals contain the estimate and exclude 0 when F is significant", {
  skip_on_cran()
  g <- expand.grid(f = c(.01, .5, 1, 1.5, 3, 5, 10, 50, 500), df = c(1, 3, 10), df_error = c(5, 30, 500))
  estimates <- list(omega = effectsize::F_to_omega2, epsilon = effectsize::F_to_epsilon2)
  p <- stats::pf(g$f, g$df, g$df_error, lower.tail = FALSE)
  for (es in names(estimates)) {
    x <- estimates[[es]](g$f, g$df, g$df_error, ci = NULL)[[1]]
    limits <- f_es_ci(es, g$f, g$df, g$df_error, .95)
    expect_true(all(x >= limits$CI_low & x <= limits$CI_high))
    expect_equal(limits$CI_low > 0, p < .025)
  }
})

test_that("ANOVA tables show these intervals", {
  skip_on_cran()
  fit <- aov(yield ~ N + P + K, npk)
  a <- anova(fit)
  for (es in c("omega", "epsilon")) {
    result <- apa_anova(fit, columns, effect_size = es)
    expected <- vapply(1:3, \(i) {
      l <- ncp(a[i, "F value"], 1, 20)
      shown(l / (l + if (es == "omega") 24 else 21))
    }, "")
    expect_equal(plain(result$`95% CI`[1:3]), expected)
  }
  # An effect with F < 1 had an interval of [0, 0]
  expect_no_match(plain(result$`95% CI`[2]), "[.00, .00]", fixed = TRUE)

  # Type 3 tests have a row for the intercept, which is not part of N
  skip_if_not_installed("car")
  type3 <- apa_anova(fit, columns, effect_size = "omega", type = 3)
  type1 <- apa_anova(fit, columns, effect_size = "omega")
  i <- match("N", trimws(type3$Source))
  expect_equal(type3$`95% CI`[i], type1$`95% CI`[1])
  # One-way designs
  one <- aov(len ~ supp, ToothGrowth)
  expect_equal(
    apa_anova(one, columns, effect_size = "omega", partial = FALSE)$`95% CI`,
    apa_anova(one, columns, effect_size = "omega")$`95% CI`
  )
})

test_that("one-way tests show these intervals", {
  test <- oneway.test(len ~ dose, ToothGrowth, var.equal = TRUE)
  l <- ncp(test$statistic, 2, 57)
  result <- apa_htest(ToothGrowth, len ~ dose, test = "oneway", var_equal = TRUE, effect_size = "omega")
  expect_equal(plain(result$`95% CI`), shown(l / (l + 60)))
})

test_that("repeated-measures designs have intervals of epsilon squared only", {
  skip_if_not_installed("afex")
  skip_on_cran()
  data(obk.long, package = "afex", envir = environment())
  quiet <- function(x) suppressMessages(x)
  fit <- quiet(afex::aov_car(value ~ treatment + Error(id / phase), obk.long, fun_aggregate = mean))
  means <- aggregate(value ~ treatment + phase + id, obk.long, mean)
  strata <- aov(value ~ treatment * phase + Error(id / phase), means)
  for (model in list(fit, strata)) {
    expect_warning(omega <- apa_anova(model, columns, effect_size = "omega"), "not shown for omega squared in repeated")
    expect_false("95% CI" %in% colnames(omega))
    expect_true("*&omega;*^2^~p~" %in% colnames(omega))
    expect_no_warning(apa_anova(model, effect_size = "omega"))
    expect_no_warning(epsilon <- apa_anova(model, columns, effect_size = "epsilon"))
    # treatment (2, 13), phase (2, 26), and treatment x phase (4, 26)
    f <- c(2.913883, 19.29395, 5.43038)
    if (inherits(model, "aovlist")) f[2] <- 23.625678
    df <- c(2, 2, 4)
    df_error <- c(13, 26, 26)
    expected <- vapply(1:3, \(i) {
      l <- ncp(f[i], df[i], df_error[i])
      shown(l / (l + df[i] + df_error[i]))
    }, "")
    ci <- plain(epsilon$`95% CI`)
    expect_equal(ci[!is.na(ci) & nzchar(ci)], expected)
  }

  # Between-subjects afex models have the intervals of the same linear model
  between <- quiet(afex::aov_car(value ~ treatment * gender + Error(id), obk.long, fun_aggregate = mean))
  expect_no_warning(result <- apa_anova(between, columns, effect_size = "omega"))
  l <- ncp(3.940495, 2, 10)
  expect_equal(plain(result$`95% CI`[1]), shown(l / (l + 16)))
})

test_that("tables of mixed models and multivariate tests show these intervals", {
  skip_on_cran()
  m <- manova(cbind(mpg, hp) ~ factor(cyl), mtcars)
  for (es in c("omega", "epsilon")) {
    result <- apa_anova(m, c("Parameter", "F", "Effect_Size", "CI"), effect_size = es)
    x <- as.numeric(plain(result[[grep(es, colnames(result))]][1]))
    limits <- as.numeric(strsplit(gsub("[][ ]", "", plain(result$`95% CI`[1])), ",")[[1]])
    expect_true(x > limits[1] && x < limits[2])
  }
  skip_if_not_installed("lmerTest")
  fit <- lmerTest::lmer(Reaction ~ Days + (Days | Subject), lme4::sleepstudy)
  l <- ncp(anova(fit)$`F value`, 1, 17)
  result <- apa_anova(fit, columns, effect_size = "omega")
  expect_equal(plain(result$`95% CI`), shown(l / (l + 19)))
})
