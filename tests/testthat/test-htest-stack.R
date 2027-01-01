# Tables of different kinds of hypothesis tests ----

d_stack <- mtcars
d_stack$am <- factor(d_stack$am, labels = c("Automatic", "Manual"))
d_stack$vs <- factor(d_stack$vs, labels = c("V-shaped", "Straight"))

stack_formulas <- function(...) {
  apa_htest(
    d_stack,
    list(t = mpg + wt ~ am, chisq = vs ~ am, cor = mpg ~ hp, wilcoxon = qsec ~ am),
    ...
  )
}

test_that("a list of formulas gives one row per test, in order, with a shared layout", {
  skip_on_cran()
  tbl <- stack_formulas()
  expect_equal(
    colnames(tbl),
    c("Variable", "Test", "Statistic", "*df*", "*p*", "Effect size", "Value", "95% CI")
  )
  expect_equal(tbl$Variable, c("Mpg", "Wt", "Vs", "Mpg", "Qsec"))
  expect_equal(
    tbl$Test,
    c("Welch's *t*", "Welch's *t*", "*&chi;*^2^", "Pearson's *r*", "Wilcoxon *W*")
  )
  expect_equal(
    tbl[["Effect size"]],
    c("Cohen's *d*", "Cohen's *d*", "Cramér's *V*", "*r*", "*r*~rb~")
  )
  # Correlations show r with its df, not t; Wilcoxon tests have no df
  strip <- function(x) gsub("[\\h\\v]", "", x, perl = TRUE)
  expect_equal(strip(tbl$Statistic[4]), "")
  expect_equal(strip(tbl[["*df*"]][c(3, 4, 5)]), c("1", "30", ""))
})

test_that("stacked values are those of the single-kind tables", {
  skip_on_cran()
  strip <- function(x) gsub("[\\h\\v]", "", x, perl = TRUE)
  tbl <- stack_formulas()
  t_tbl <- apa_htest(d_stack, mpg + wt ~ am)
  expect_equal(strip(tbl$Statistic[1:2]), strip(t_tbl[["*t*"]]))
  expect_equal(strip(tbl$Value[1:2]), strip(t_tbl[["Cohen's *d*"]]))
  expect_equal(strip(tbl[["95% CI"]][1:2]), strip(t_tbl[["95% CI"]]))
  chi_tbl <- apa_htest(d_stack, vs ~ am, test = "chisq")
  expect_equal(strip(tbl$Value[3]), strip(chi_tbl[["Cramér's *V*"]]))
  cor_tbl <- apa_htest(d_stack, mpg ~ hp, test = "cor")
  expect_equal(strip(tbl$Value[4]), strip(cor_tbl[["*r*"]]))
  # Bounded effect sizes have no leading zero (FMT-3)
  expect_false(grepl("0.", strip(tbl$Value[3]), fixed = TRUE))
})

test_that("the note combines the sentences of each kind of test", {
  # Spaces around "=" are non-breaking (NOTE-7)
  note <- gsub("[\\h]", " ", apa_note(stack_formulas()), perl = TRUE)
  expect_match(note, "Welch's *t* tests compare the groups of Am", fixed = TRUE)
  expect_match(note, "Chi-square test of independence with Am.", fixed = TRUE)
  expect_match(note, "Pearson correlation with Hp.", fixed = TRUE)
  expect_match(note, "Wilcoxon rank-sum test compares the groups of Am.", fixed = TRUE)
  expect_match(note, "*r*~rb~ = rank-biserial correlation", fixed = TRUE)
  expect_match(note, "CI = confidence interval for the effect size.", fixed = TRUE)
  expect_false(grepl("CI = confidence interval for Cohen", note, fixed = TRUE))
})

test_that("labels, stars, and effect_size apply to the tests they concern", {
  tbl <- apa_htest(
    d_stack,
    list(t = mpg ~ am, chisq = vs ~ am),
    effect_size = "hedges_g",
    labels = c(am = "Transmission", mpg = "Miles per gallon"),
    starred = "p"
  )
  expect_equal(tbl$Variable, c("Miles per gallon", "Vs"))
  expect_equal(tbl[["Effect size"]], c("Hedges' *g*", "Cramér's *V*"))
  # p = .0013 gets two stars
  expect_match(tbl[["*p*"]][1], "^\\*\\*^", fixed = TRUE)
  note <- gsub("[\\h]", " ", apa_note(tbl), perl = TRUE)
  expect_match(note, "the groups of Transmission", fixed = TRUE)
  expect_match(note, "^\\*\\* ^*p* \u2264 .01", fixed = TRUE)
  expect_error(
    apa_htest(d_stack, list(t = mpg ~ am, chisq = vs ~ am), effect_size = "kendall"),
    "does not apply to any of the tests"
  )
})

test_that("unnamed formulas use test, and bad lists give clear errors", {
  tbl <- apa_htest(d_stack, list(mpg ~ am, chisq = vs ~ am), test = "wilcoxon")
  expect_equal(tbl$Test, c("Wilcoxon *W*", "*&chi;*^2^"))
  expect_error(apa_htest(d_stack, list(anova = mpg ~ am)), "must be tests")
  expect_error(apa_htest(d_stack, list(t = "mpg ~ am")), "list of formulas")
})

test_that("htest objects of different kinds give one stacked table", {
  skip_on_cran()
  tests <- list(
    Weight = t.test(wt ~ am, data = d_stack),
    Engine = chisq.test(table(d_stack$vs, d_stack$am)),
    Power = cor.test(d_stack$mpg, d_stack$hp)
  )
  tbl <- apa_htest(tests)
  expect_equal(tbl$Variable, c("Weight", "Engine", "Power"))
  expect_equal(tbl$Test, c("Welch's *t*", "*&chi;*^2^", "Pearson's *r*"))
  expect_match(apa_note(tbl), "chi-square test of independence", fixed = TRUE)
  # Objects of one kind still give the single-kind table
  expect_true(any(startsWith(colnames(apa_htest(tests[1])), "*t*")))
  expect_true(inherits(apa_flextable(tbl), "flextable"))
})

test_that("the stacked table's interval comes from its column format, and bold applies", {
  skip_on_cran()
  cf <- column_formats()
  cf$CI@header <- "{round(ci * 100)}% interval"
  cf$CI@abbreviation <- c(interval = "compatibility interval")
  tbl <- stack_formulas(column_formats = cf, ci = 0.9)
  expect_true("90% interval" %in% colnames(tbl))
  expect_match(gsub("\\h", " ", apa_note(tbl), perl = TRUE), "interval = compatibility interval", fixed = TRUE)
  bold <- stack_formulas(bolded = "p")
  expect_true(any(grepl("**", bold[["*p*"]], fixed = TRUE)))
})

test_that("the note gives the sample size of every test, once if it is the same", {
  d <- data.frame(g = rep(c("a", "b"), 30), y = exp(sin(1:60)) + 1, z = cos(1:60 * 1.7))
  note <- \(f) gsub("[\\h]", " ", apa_note(apa_htest(d, f)), perl = TRUE)
  n_times <- \(x) lengths(regmatches(x, gregexpr("*N* =", x, fixed = TRUE)))
  same <- note(list(t = z ~ g, chisq = y > 2 ~ g, cor = y ~ z))
  expect_equal(n_times(same), 1)
  d$y[1:3] <- NA
  differ <- note(list(t = z ~ g, chisq = y > 2 ~ g, cor = y ~ z))
  expect_equal(n_times(differ), 3)
  expect_match(differ, "equal variances. *N* = 60.", fixed = TRUE)
  expect_match(differ, "Pearson correlation with Z. *N* = 57.", fixed = TRUE)
  # Formulas of the same kind of test share a sentence
  shared <- note(list(t = z ~ g, cor = y ~ z, t = y ~ g))
  expect_match(shared, "Welch's *t* tests compare the groups of G", fixed = TRUE)
  expect_match(shared, "*n* = 57\u201360 for each test.", fixed = TRUE)
})
