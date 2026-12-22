# Bayes factor tests (BayesFactor package) ----

plain_note <- function(x) gsub(paste0("[", intToUtf8(c(0xA0, 0x2007, 0x2009, 0x202F)), "]"), " ", x)
bf_num <- function(x) as.numeric(gsub("[^0-9.eE+-]", "", sub(intToUtf8(0x2212), "-", x, fixed = TRUE)))

test_that("Bayesian t tests show delta, its credible interval, and BF10", {
  skip_if_not_installed("BayesFactor")
  d <- transform(mtcars, am = factor(am))
  set.seed(1)
  bt <- BayesFactor::ttestBF(formula = mpg ~ am, data = d)
  tbl <- apa_htest(bt)
  expect_equal(colnames(tbl), c("Variable", "*&delta;*", "95% CrI", "BF~10~"))
  expect_equal(tbl$Variable, "bt")
  expect_equal(bf_num(tbl[["BF~10~"]]), round(BayesFactor::extractBF(bt)$bf, 2))
  # The posterior median of delta, within sampling error
  expect_lt(abs(bf_num(tbl[["*&delta;*"]]) - (-1.3)), 0.1)
  note <- plain_note(apa_note(tbl))
  expect_match(note, "Cauchy prior on the standardized effect size *&delta;* with scale 0.71 (Rouder et al., 2009)", fixed = TRUE)
  expect_match(note, "BayesFactor package (Morey & Rouder, 2026)", fixed = TRUE)
  expect_match(note, "CrI = credible interval", fixed = TRUE)

  # A named list labels the rows, and large Bayes factors are in scientific
  # notation
  tbl_list <- apa_htest(list(
    MPG = bt,
    Weight = BayesFactor::ttestBF(formula = wt ~ am, data = d),
    Paired = BayesFactor::ttestBF(x = sleep$extra[1:10], y = sleep$extra[11:20], paired = TRUE)
  ))
  expect_equal(tbl_list$Variable, c("MPG", "Weight", "Paired"))
  expect_match(tbl_list[["BF~10~"]][2], "10^", fixed = TRUE)
  expect_equal(apa_htest(list(bt, bt))$Variable, c("Test 1", "Test 2"))
})

test_that("one-sided Bayesian t tests show the interval's Bayes factor", {
  skip_if_not_installed("BayesFactor")
  d <- transform(mtcars, am = factor(am))
  set.seed(1)
  one_sided <- BayesFactor::ttestBF(formula = mpg ~ am, data = d, nullInterval = c(-Inf, 0))
  tbl <- apa_htest(one_sided)
  expect_equal(trimws(tbl[["BF~10~"]]), trimws(the$sci_number_formatter(BayesFactor::extractBF(one_sided)$bf[1])))
  expect_match(plain_note(apa_note(tbl)), "The alternative hypothesis is one-sided (*&delta;* < 0.00).", fixed = TRUE)
})

test_that("Bayesian correlations and proportions have no leading zeros", {
  skip_if_not_installed("BayesFactor")
  set.seed(1)
  tbl <- apa_htest(list(Weight = BayesFactor::correlationBF(mtcars$mpg, mtcars$wt)))
  expect_equal(colnames(tbl), c("Variable", "*&rho;*", "95% CrI", "BF~10~"))
  expect_match(tbl[["*&rho;*"]], "^[^0-9]*[.][0-9]{2}$")
  expect_false(grepl("0.", tbl[["95% CrI"]], fixed = TRUE))
  expect_match(plain_note(apa_note(tbl)), "stretched beta prior on *&rho;* with scale 0.33 (Ly et al., 2016)", fixed = TRUE)

  proportion <- apa_htest(BayesFactor::proportionBF(15, 20, p = .5))
  expect_equal(colnames(proportion), c("Variable", "Proportion", "95% CrI", "BF~10~"))
  expect_equal(proportion$Variable, "Test 1")
  expect_match(proportion$Proportion, "^[^0-9]*[.][0-9]{2}$")
  expect_match(plain_note(apa_note(proportion)), "centered on the null value 0.50, with scale 0.50", fixed = TRUE)
})

test_that("contingency tables show only the Bayes factor", {
  skip_if_not_installed("BayesFactor")
  bf <- BayesFactor::contingencyTableBF(table(mtcars$am, mtcars$vs), sampleType = "indepMulti", fixedMargin = "rows")
  tbl <- apa_htest(list(`Transmission by engine` = bf))
  expect_equal(colnames(tbl), c("Variable", "BF~10~"))
  note <- plain_note(apa_note(tbl))
  expect_match(note, "null hypothesis (independence)", fixed = TRUE)
  expect_false(grepl("posterior medians", note, fixed = TRUE))
})

test_that("BayesFactor results that compare several models, or of different kinds, give errors", {
  skip_if_not_installed("BayesFactor")
  d <- transform(mtcars, am = factor(am), cyl = factor(cyl))
  expect_error(
    apa_htest(BayesFactor::anovaBF(mpg ~ am * cyl, data = d, progress = FALSE)),
    "one alternative model"
  )
  expect_error(apa_htest(BayesFactor::lmBF(mpg ~ am, data = d)), "does not support")
  expect_error(
    apa_htest(list(BayesFactor::ttestBF(formula = mpg ~ am, data = d), BayesFactor::correlationBF(d$mpg, d$wt))),
    "one kind"
  )
})

test_that("stars and bold give an error, because Bayes factor tables have no p-values", {
  skip_if_not_installed("BayesFactor")
  d <- transform(mtcars, am = factor(am))
  set.seed(1)
  bt <- BayesFactor::ttestBF(formula = mpg ~ am, data = d)
  expect_error(apa_htest(bt, starred = "BF"), "apply to tables of Bayes factors")
  expect_error(apa_htest(bt, bolded = "BF"), "bolded")
  expect_true("90% CrI" %in% colnames(apa_htest(bt, ci = 0.9)))
})

test_that("delta is measured from the mean under the null hypothesis", {
  skip_if_not_installed("BayesFactor")
  # The posterior of delta, from the noncentral t distribution
  delta <- function(x, mu, limits = c(-8, 8)) {
    t <- unname(stats::t.test(x, mu = mu)$statistic)
    grid <- seq(limits[1], limits[2], length.out = 20000)
    w <- suppressWarnings(stats::dt(t, length(x) - 1, grid * sqrt(length(x)))) * stats::dcauchy(grid, 0, sqrt(2) / 2)
    w[!is.finite(w)] <- 0
    grid[which(cumsum(w) / sum(w) >= .5)[1]]
  }
  set.seed(1)
  tbl <- apa_htest(BayesFactor::ttestBF(sleep$extra, mu = 5))
  expect_lt(abs(bf_num(tbl[["*&delta;*"]]) - delta(sleep$extra, 5)), .03)
  expect_match(plain_note(apa_note(tbl)), "difference from the mean under the null hypothesis (5).", fixed = TRUE)
  one_sided <- apa_htest(BayesFactor::ttestBF(sleep$extra, mu = 5, nullInterval = c(0, Inf)))
  expect_lt(abs(bf_num(one_sided[["*&delta;*"]]) - delta(sleep$extra, 5, c(0, 8))), .03)
  expect_no_match(apa_note(apa_htest(BayesFactor::ttestBF(sleep$extra))), "difference from the mean")
})

test_that("inverted Bayes factors are evidence for the null hypothesis", {
  skip_if_not_installed("BayesFactor")
  set.seed(1)
  bf <- BayesFactor::ttestBF(sleep$extra[1:10], sleep$extra[11:20])
  tbl <- apa_htest(1 / bf)
  expect_equal(colnames(tbl), c("Variable", "*&delta;*", "95% CrI", "BF~01~"))
  expect_equal(bf_num(tbl[["BF~01~"]]), round(1 / BayesFactor::extractBF(bf)$bf, 2))
  expect_lt(abs(bf_num(tbl[["*&delta;*"]]) - bf_num(apa_htest(bf)[["*&delta;*"]])), .05)
  note <- plain_note(apa_note(tbl))
  expect_match(note, "(BF~01~) compare the null hypothesis (*&delta;* = 0) with the alternative hypothesis", fixed = TRUE)
  expect_match(note, "scale 0.71", fixed = TRUE)
  expect_error(apa_htest(list(bf, 1 / bf)), "different directions")
  parts <- BayesFactor::ttestBF(sleep$extra, nullInterval = c(0, Inf))
  expect_error(apa_htest(parts[1] / parts[2]), "null hypothesis")
})
