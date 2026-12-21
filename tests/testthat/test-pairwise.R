skip_if_not_installed("WRS2")

d_tooth <- ToothGrowth
d_tooth$dose <- factor(d_tooth$dose, labels = c("Low", "Medium", "High"))
d_rm <- data.frame(
  id = rep(1:8, times = 3),
  condition = factor(rep(c("Quiet", "Music", "Noise"), each = 8), levels = c("Quiet", "Music", "Noise")),
  recall = c(12, 15, 11, 14, 13, 16, 12, 14, 11, 16, 10, 12, 14, 13, 11, 13, 9, 13, 8, 10, 10, 15, 9, 11)
)
# Values without their padding
unpad <- function(x) trimws(gsub("[\u2007\u200A\u00A0]", "", x))
num <- function(x) sub("-", "\u2212", sprintf("%.2f", x))

test_that("independent groups get Yuen's tests with lincon()'s intervals", {
  skip_on_cran()
  tbl <- apa_pairwise(d_tooth, len ~ dose)
  expect_equal(colnames(tbl), c("Dose", "Difference", "*SE*", "95% CI", "*t*", "*df*", "*p*"))
  expect_equal(tbl$Dose, c("Low \u2212 Medium", "Low \u2212 High", "Medium \u2212 High"))
  lc <- WRS2::lincon(len ~ dose, data = d_tooth)
  expect_equal(unpad(tbl$Difference), num(lc$comp[, "psihat"]))
  expect_equal(
    unpad(tbl$`95% CI`[1]),
    paste0("[", num(lc$comp[1, "ci.lower"]), ", ", num(lc$comp[1, "ci.upper"]), "]")
  )
  # t and df are those of Yuen's test of each pair
  pair <- droplevels(d_tooth[d_tooth$dose %in% c("Low", "Medium"), ])
  yt <- WRS2::yuen(len ~ dose, data = pair)
  expect_equal(unpad(tbl$`*t*`[1]), num(-yt$test))
  expect_equal(unpad(tbl$`*df*`[1]), sprintf("%.2f", yt$df))
  note <- apa_note(tbl)
  expect_match(note, "Values are differences between the 20% trimmed means of Len in the groups of Dose (the first group minus the second).", fixed = TRUE)
  expect_match(note, "Yuen's *t* test, without assuming equal variances (Yuen, 1974; Mair & Wilcox, 2020).", fixed = TRUE)
  expect_match(note, "studentized maximum modulus", fixed = TRUE)
  expect_match(note, "adjusted for multiple comparisons with Hochberg's method (Hochberg, 1988). *N*\u00A0=\u00A060.", fixed = TRUE)
})

test_that("p_adjust adjusts the p-values of each pair", {
  raw <- apa_pairwise(d_tooth, len ~ dose, p_adjust = "none")
  expect_match(apa_note(raw), "*p*-values are not adjusted for multiple comparisons.", fixed = TRUE)
  holm <- apa_pairwise(d_tooth, len ~ dose, p_adjust = "holm", trim = 0.1)
  expect_match(apa_note(holm), "Holm's method (Holm, 1979)", fixed = TRUE)
  expect_match(apa_note(holm), "10% trimmed means", fixed = TRUE)
  expect_error(apa_pairwise(d_tooth, len ~ dose, p_adjust = "tukey"), "p_adjust")
  expect_error(apa_pairwise(d_tooth, len + supp ~ dose), "one outcome")
  expect_error(apa_pairwise(d_tooth, len ~ dose, test = "dunn"), "test")
})

test_that("conditions in the same blocks are compared by their differences, as rmmcp() does", {
  # Row order does not change the comparisons
  shuffled <- d_rm[c(24:1), ]
  tbl <- apa_pairwise(shuffled, recall ~ condition | id)
  expect_equal(colnames(tbl), c("Condition", "Difference", "*SE*", "95% CI", "*t*(5)", "*p*"))
  rm <- WRS2::rmmcp(d_rm$recall, d_rm$condition, d_rm$id)
  expect_equal(unpad(tbl$Difference), num(rm$comp[, "psihat"]))
  expect_equal(
    unpad(tbl$`95% CI`[2]),
    paste0("[", num(rm$comp[2, "ci.lower"]), ", ", num(rm$comp[2, "ci.upper"]), "]")
  )
  expected_p <- stats::p.adjust(rm$comp[, "p.value"], method = "hochberg")
  expect_equal(unpad(tbl$`*p*`[1]), sub("^0", "", sprintf("%.2f", expected_p[1])))
  note <- apa_note(tbl)
  expect_match(note, "Values are 20% trimmed means of the differences in Recall between the conditions of Condition within Id", fixed = TRUE)
  expect_match(note, "Bonferroni-adjusted", fixed = TRUE)
  expect_match(note, "*N*\u00A0=\u00A08.", fixed = TRUE)
  expect_error(apa_pairwise(d_rm, recall ~ condition | id + time), "one variable on each side")
})
