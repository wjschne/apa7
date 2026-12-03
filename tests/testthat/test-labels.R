# Variable labels in data tables (FMT-9) ----

# Sets default labels for one test and restores the earlier ones afterward
local_labels <- function(labels, env = parent.frame()) {
  old <- apa7_defaults(labels = labels)
  withr::defer(do.call(apa7_defaults, old), envir = env)
}

test_that("apa_descriptives() uses default labels, which the call's labels override", {
  local_labels(c(mpg = "Miles per gallon", wt = "Weight"))
  d <- mtcars[, c("mpg", "wt", "hp")]
  expect_equal(
    sub(", .*$", "", apa_descriptives(d)$Variable),
    c("Miles per gallon", "Weight", "Hp")
  )
  expect_equal(
    sub(", .*$", "", apa_descriptives(d, labels = c(wt = "Weight (1000 lbs)"))$Variable),
    c("Miles per gallon", "Weight (1000 lbs)", "Hp")
  )
})

test_that("apa_chisq() uses default labels for the variable and the groups", {
  local_labels(c(am = "Transmission", vs = "Engine"))
  d <- mtcars
  d$am <- factor(d$am, labels = c("Automatic", "Manual"))
  d$vs <- factor(d$vs, labels = c("V-shaped", "Straight"))
  tbl <- apa_chisq(d, variable = vs, by = am)
  expect_equal(colnames(tbl)[1], "Engine")
  expect_match(apa_note(tbl), "Transmission", fixed = TRUE)
})

test_that("apa_cor() names variables by their labels", {
  local_labels(c(mpg = "Miles per gallon"))
  d <- mtcars[, c("mpg", "wt", "hp")]
  expect_equal(apa_cor(d)$Variable, c("Miles per gallon", "Wt", "Hp"))
  expect_equal(
    apa_cor(d, labels = c(hp = "Horsepower"), format_variable_names = FALSE)$Variable,
    c("Miles per gallon", "wt", "Horsepower")
  )
})

test_that("apa_htest() names outcomes, pairs, and groups by their labels", {
  local_labels(c(mpg = "Miles per gallon"))
  d <- mtcars
  d$am <- factor(d$am, labels = c("Automatic", "Manual"))
  tbl <- apa_htest(d, mpg + wt ~ am, labels = c(am = "Transmission"))
  expect_equal(tbl$Variable, c("Miles per gallon", "Wt"))
  expect_match(apa_note(tbl), "Transmission", fixed = TRUE)

  d_pre <- data.frame(pre = c(5, 6, 7, 8, 9, 6), post = c(6, 8, 7, 10, 11, 9))
  paired <- apa_htest(d_pre, Pair(pre, post) ~ 1, labels = c(pre = "Pretest", post = "Posttest"))
  expect_equal(paired$Variable, "Pretest vs. Posttest")
  expect_match(apa_note(paired), "compares Pretest with Posttest", fixed = TRUE)
})

test_that("apa_reliability() names items and scales by their labels", {
  skip_if_not_installed("psych")
  d <- psych::bfi[1:300, c("A1", "A2", "A3", "C1", "C2", "C3")]
  tbl <- apa_reliability(
    d,
    scales = list(agree = A1:A3, consc = C1:C3),
    reverse = A1,
    labels = c(agree = "Agreeableness", A2 = "Inquire about others' well-being")
  )
  expect_true(all(c("Agreeableness", "Consc", "Inquire about others' well-being", "A3") %in%
    trimws(gsub("\u2003", "", tbl$Item))))
})

test_that("apa_loadings() and apa_factor_cor() use labels for items and latent variables", {
  skip_if_not_installed("lavaan")
  model <- "visual =~ x1 + x2 + x3\n textual =~ x4 + x5 + x6"
  fit <- lavaan::cfa(model, data = lavaan::HolzingerSwineford1939)
  lab <- c(x1 = "Visual perception", visual = "Visual ability")
  loadings <- apa_loadings(fit, labels = lab)
  expect_true("Visual perception" %in% loadings$Variable)
  expect_true("Visual ability" %in% colnames(loadings))
  expect_true("Visual ability" %in% gsub("^[0-9]+\\.\\s*", "", apa_factor_cor(fit, labels = lab)[[1]]))
})

test_that("apa_collinearity() names terms by their variables' labels", {
  skip_if_not_installed("performance")
  fit <- lm(mpg ~ factor(cyl) + wt * hp, data = mtcars)
  tbl <- apa_collinearity(fit, labels = c(cyl = "Cylinders", hp = "Horsepower"))
  expect_true(all(c("Cylinders", "Horsepower", "Wt \u00D7 Horsepower") %in% tbl$Variable))
  raw <- apa_collinearity(fit, labels = c(hp = "Horsepower"), format_variable_names = FALSE)
  expect_true("wt:Horsepower" %in% raw$Variable)
})
