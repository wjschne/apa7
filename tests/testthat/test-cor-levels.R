# Correlations within and between groups in one table

skip_if_not_installed("lme4")
skip_if_not_installed("nlme")

pupils <- as.data.frame(nlme::bdf)[c("schoolNR", "IQ.verb", "ses", "langPOST")]
pupils$schoolNR <- as.character(pupils$schoolNR)
v <- c("IQ.verb", "ses", "langPOST")
plain <- function(x) gsub("\u00a0|&nbsp;", " ", as.character(x))
number <- function(x) as.numeric(gsub("[^0-9.-]", "", gsub("\u2212", "-", x)))
cells <- function(x, k = 3) unname(as.matrix(as.data.frame(x)[as.character(seq_len(k))]))

test_that("correlations are within groups below, and between groups above", {
  x <- apa_cor(pupils, by = "schoolNR")
  expect_s3_class(x, "apa7_tbl")
  r <- cells(x)
  within <- cor(sapply(pupils[v], \(y) y - ave(y, pupils$schoolNR)))
  means <- sapply(pupils[v], \(y) tapply(y, pupils$schoolNR, mean))
  between <- cor(means)
  expect_equal(number(r[lower.tri(r)]), round(within[lower.tri(within)], 2))
  expect_equal(number(r[upper.tri(r)]), round(between[upper.tri(between)], 2))
  # psych's correlations within groups
  s <- psych::statsBy(transform(pupils, schoolNR = as.integer(factor(schoolNR))), "schoolNR")
  expect_equal(unname(within), unname(as.matrix(unclass(s$rwg))), tolerance = 1e-6)
})

test_that("tests within groups allow for the group means", {
  x <- apa_cor(pupils, by = "schoolNR")
  tests <- attr(x, "cortest")
  fit <- summary(lm(langPOST ~ ses + schoolNR, data = pupils))$coefficients["ses", ]
  expect_equal(tests$Within$p["langPOST", "ses"], fit[["Pr(>|t|)"]])
  means <- aggregate(pupils[v], pupils["schoolNR"], mean)
  between <- cor.test(means$ses, means$langPOST)
  expect_equal(tests$Between$p["langPOST", "ses"], between$p.value)
  expect_match(plain(apa_text(x, c("Within", "ses", "langPOST"))), "*r*(2,155) = .34", fixed = TRUE)
  text <- plain(apa_text(x, c("Between", "ses", "langPOST")))
  expect_match(text, "*r*(129) = .48", fixed = TRUE)
  ci <- sub("^0", "", sprintf("%.2f", between$conf.int))
  expect_match(text, paste0("[", ci[1], ", ", ci[2], "]"), fixed = TRUE)
  # Adjusted within each level
  p <- attr(apa_cor(pupils, by = "schoolNR", p_adjust = "bonferroni"), "cortest")
  expect_equal(p$Between$p[2, 1], min(1, 3 * tests$Between$p[2, 1]))
})

test_that("the summary columns have both SDs and the ICC", {
  x <- apa_cor(pupils, by = "schoolNR")
  expect_equal(names(x)[3:6], c("*M*", "*SD*~within~", "*SD*~between~", "ICC"))
  fit <- lm(ses ~ schoolNR, data = pupils)
  expect_equal(number(x[["*SD*~within~"]][2]), round(sigma(fit), 2))
  expect_equal(number(x[["*SD*~between~"]][2]), round(sd(tapply(pupils$ses, pupils$schoolNR, mean)), 2))
  m <- lme4::lmer(langPOST ~ 1 + (1 | schoolNR), data = pupils)
  between <- as.numeric(lme4::VarCorr(m)$schoolNR)
  expect_equal(number(x$ICC[3]), round(between / (between + sigma(m)^2), 2))
  expect_match(plain(apa_note(x)), "ICC = intraclass correlation.", fixed = TRUE)

  x <- apa_cor(pupils, by = "schoolNR", summary_functions = c("n", "M"))
  expect_equal(x[["*n*"]], rep("2,287", 3))
  expect_false(any(grepl("SD", names(x))))
  x <- apa_cor(pupils, by = "schoolNR", summary_functions = NULL)
  expect_false("ICC" %in% names(x))
  expect_no_match(plain(apa_note(x)), "ICC")
})

test_that("the note names the levels and the groups", {
  note <- plain(apa_note(apa_cor(pupils, by = "schoolNR", labels = c(schoolNR = "school"))))
  expect_match(note, "Correlations within groups (*n* = 2,287) are below the diagonal, and correlations between groups (of the group means, *n* = 131 groups) are above it. Groups are defined by school.", fixed = TRUE)
  expect_no_match(note, "Correlations for")
})

test_that("variables that vary at one level have blanks at the other", {
  d <- pupils
  d$size <- ave(d$ses, d$schoolNR, FUN = length)
  d$centered <- d$ses - ave(d$ses, d$schoolNR)
  expect_no_warning(x <- apa_cor(d, by = "schoolNR"))
  r <- cells(x, 5)
  expect_equal(r[4, 1:3], rep("", 3))
  expect_equal(r[1:4, 5], rep("", 4))
  expect_true(all(r[1:3, 4] != ""))
  expect_equal(number(x$ICC[4:5]), c(1, 0))
  expect_match(plain(apa_note(x)), "Correlations are blank for variables that do not vary within or between groups.", fixed = TRUE)
  expect_error(apa_text(x, c("Within", "size", "ses")), "no test")
  expect_match(cells(apa_cor(d, by = "schoolNR", bold_significant = TRUE), 5)[4, 1], "^$")
})

test_that("missing values are left out of each pair", {
  d <- pupils
  d$ses[c(1:50, 100:120)] <- NA
  d$schoolNR[2287] <- NA
  expect_warning(x <- apa_cor(d, by = "schoolNR"), "1 row without")
  used <- na.omit(d[c("schoolNR", "ses", "langPOST")])
  fit <- summary(lm(langPOST ~ ses + schoolNR, data = used))$coefficients["ses", ]
  expect_equal(attr(x, "cortest")$Within$p["langPOST", "ses"], fit[["Pr(>|t|)"]])
  expect_match(plain(apa_note(x)), "*n* = 2,215\u20132,286", fixed = TRUE)
})

test_that("unusable arguments give errors", {
  expect_error(apa_cor(pupils, by = "zz"), "name of a variable")
  expect_error(apa_cor(pupils, by = "schoolNR", method = "spearman"), "only Pearson")
  expect_error(apa_cor(pupils, by = "schoolNR", partial = TRUE), "only Pearson")
  expect_error(apa_cor(pupils, by = "schoolNR", robust = TRUE), "does not use")
  expect_error(apa_cor(pupils, by = "schoolNR", reliability = c(ses = .8)), "two levels")
  expect_error(apa_cor(pupils[1:2], by = "schoolNR"), "at least two numeric")
  expect_error(apa_cor(pupils[pupils$schoolNR %in% unique(pupils$schoolNR)[1:2], ], by = "schoolNR"), "three groups")
  expect_error(apa_cor(transform(pupils, id = seq_along(ses)), by = "id"), "more than one case")
  expect_error(apa_cor(list(pupils, pupils), by = "schoolNR"), "one data frame")
})
