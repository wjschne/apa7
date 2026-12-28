skip_if_not_installed("lme4")

# g explains nothing, so its variance is estimated as 0, and the slopes of x
# do not vary, so their correlation with the intercepts is -1 or 1
d <- local({
  set.seed(4)
  k <- 20
  d <- expand.grid(s = factor(1:k), i = 1:8)
  d$x <- rnorm(160)
  d$g <- factor(rep(1:4, 40))
  d$y <- .5 * d$x + rnorm(k, 0, 1.2)[d$s] + rnorm(160)
  d$binary <- as.integer(d$y > 0)
  d$ordered <- cut(d$y, 3, labels = 1:3, ordered_result = TRUE)
  d
})
quiet <- function(x) suppressMessages(suppressWarnings(x))
# Without figure spaces
plain <- function(x) trimws(gsub("[\u00a0\u2007]", " ", as.character(x)))
shown <- function(fit) plain(unlist(apa_performance(fit)))

# Nakagawa's R2 of a linear mixed model, from its definition
r2_by_hand <- function(fit) {
  x <- lme4::getME(fit, "X")
  fixed <- stats::var(as.numeric(x %*% lme4::fixef(fit)))
  residual <- stats::sigma(fit)^2
  random <- residual * sum((lme4::getME(fit, "Z") %*% lme4::getME(fit, "Lambda"))^2) / nrow(x)
  total <- fixed + random + residual
  list(R2_marginal = fixed / total, R2_conditional = (fixed + random) / total, ICC = random / (random + residual))
}

test_that("R2 of singular linear mixed models includes all the random effects", {
  skip_on_cran()
  zero <- quiet(lme4::lmer(y ~ x + (1 | s) + (1 | g), d))
  correlated <- quiet(lme4::lmer(y ~ x + (x | s), d))
  d$balanced <- d$x - stats::ave(d$x, d$g)
  only <- quiet(lme4::lmer(balanced ~ i + (1 | g), d))
  for (fit in list(zero, correlated, only)) {
    expect_true(lme4::isSingular(fit))
    expect_equal(mixed_r2(fit), r2_by_hand(fit), tolerance = 1e-5)
    expect_equal(shown(fit), unname(vapply(r2_by_hand(fit), \(x) plain(sub("^0", "", formatC(x, format = "f", digits = 2))), "")))
  }
  # As in the model without the empty random effect
  expect_equal(shown(zero), shown(lme4::lmer(y ~ x + (1 | s), d)))
})

test_that("R2 does not depend on the units of the outcome", {
  sleep <- transform(lme4::sleepstudy, seconds = Reaction / 1000)
  ms <- quiet(lme4::lmer(Reaction ~ Days + (Days | Subject), sleep))
  s <- quiet(lme4::lmer(seconds ~ Days + (Days | Subject), sleep))
  expect_false(lme4::isSingular(s))
  expect_equal(shown(s), shown(ms))
  expect_equal(shown(s), c(".28", ".80", ".72"))
})

test_that("R2 of other singular mixed models includes all the random effects", {
  skip_on_cran()
  same <- function(singular, simpler) expect_equal(shown(singular)[1:2], shown(simpler)[1:2])
  same(
    quiet(lme4::glmer(binary ~ x + (1 | s) + (1 | g), d, family = binomial)),
    lme4::glmer(binary ~ x + (1 | s), d, family = binomial)
  )
  if (requireNamespace("glmmTMB", quietly = TRUE)) {
    same(
      quiet(glmmTMB::glmmTMB(y ~ x + (1 | s) + (1 | g), d)),
      quiet(glmmTMB::glmmTMB(y ~ x + (1 | s), d))
    )
  }
  if (requireNamespace("nlme", quietly = TRUE)) {
    same(quiet(nlme::lme(y ~ x, d, random = ~ x | s)), nlme::lme(y ~ x, d, random = ~ 1 | s))
  }
  if (requireNamespace("ordinal", quietly = TRUE)) {
    singular <- quiet(ordinal::clmm(ordered ~ x + (1 | s) + (1 | g), data = d))
    same(singular, ordinal::clmm(ordered ~ x + (1 | s), data = d))
    expect_silent(quiet(apa_performance(singular)))
  }
})

test_that("tables that compare mixed models use the same R2", {
  skip_on_cran()
  skip_if_not_installed("pbkrtest")
  m1 <- lme4::lmer(y ~ x + (1 | s), d)
  m2 <- quiet(lme4::lmer(y ~ x + (x | s), d))
  by_hand <- r2_by_hand(m2)
  comparison <- quiet(apa_performance_comparison(m1, m2))
  expect_equal(plain(comparison[["*R*^2^~marginal~"]]), c(".09", ".09"))
  expect_equal(plain(comparison[["*R*^2^~conditional~"]]), c(".65", ".65"))
  expect_equal(plain(comparison[["&Delta;*R*^2^~marginal~"]][2]), ".00")

  tbl <- quiet(apa_parameters(list(m1, m2)))
  expect_equal(plain(tbl[["*B*"]][grep("marginal", tbl$Variable)]), c(".09", ".09"))
  expect_equal(plain(tbl[["*B*"]][grep("conditional", tbl$Variable)]), c(".65", ".65"))

  expect_match(plain(apa_text(apa_performance(m2))), "~marginal~ = .09, *R*^2^~conditional~ = .65", fixed = TRUE)
  # One model alone
  expect_match(paste(plain(unlist(quiet(apa_performance_comparison(m2)))), collapse = " "), ".65", fixed = TRUE)
})

test_that("models without random effects are left alone", {
  skip_if_not_installed("glmmTMB")
  skip_on_cran()
  fit <- quiet(glmmTMB::glmmTMB(y ~ x, d))
  before <- data.frame(R2 = .5)
  expect_equal(correct_mixed_r2(before, list(fit)), before)
})

test_that("the comparison table of one model names its R2", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  fit <- lme4::lmer(Reaction ~ Days + (Days | Subject), data = lme4::sleepstudy)
  tbl <- apa_performance_comparison(fit)
  own <- apa_performance(fit)
  expect_equal(colnames(tbl), c("Model", "*R*^2^~marginal~", "*R*^2^~conditional~"))
  expect_equal(tbl[["*R*^2^~marginal~"]], own[["*R*^2^~marginal~"]])
  expect_equal(tbl[["*R*^2^~conditional~"]], own[["*R*^2^~conditional~"]])
  # Before, the R2 of one logistic regression was missing
  tbl <- apa_performance_comparison(glm(am ~ wt, binomial, mtcars))
  expect_equal(colnames(tbl), c("Model", "*R*^2^~Tjur~"))
  skip_if_not_installed("betareg")
  d <- data.frame(y = plogis(scale(mtcars$mpg)[, 1]), wt = mtcars$wt)
  tbl <- apa_performance_comparison(betareg::betareg(y ~ wt, data = d))
  expect_equal(colnames(tbl), colnames(apa_performance_comparison(
    betareg::betareg(y ~ 1, data = d), betareg::betareg(y ~ wt, data = d)
  ))[1:2])
})
