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
  tbl <- apa_pairwise(d_tooth, len ~ dose, effect_size = "none")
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
  raw <- apa_pairwise(d_tooth, len ~ dose, p_adjust = "none", effect_size = "none")
  expect_match(apa_note(raw), "*p*-values are not adjusted for multiple comparisons.", fixed = TRUE)
  holm <- apa_pairwise(d_tooth, len ~ dose, p_adjust = "holm", trim = 0.1, effect_size = "none")
  expect_match(apa_note(holm), "Holm's method (Holm, 1979)", fixed = TRUE)
  expect_match(apa_note(holm), "10% trimmed means", fixed = TRUE)
  expect_error(apa_pairwise(d_tooth, len ~ dose, p_adjust = "tukey"), "p_adjust")
  expect_error(apa_pairwise(d_tooth, len + supp ~ dose), "one outcome")
  expect_error(apa_pairwise(d_tooth, len ~ dose, test = "dunn"), "test")
})

test_that("conditions in the same blocks are compared by their differences, as rmmcp() does", {
  # Row order does not change the comparisons
  shuffled <- d_rm[c(24:1), ]
  tbl <- apa_pairwise(shuffled, recall ~ condition | id, effect_size = "none")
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

test_that("effect sizes are AKP's robust d with bootstrap intervals, as in WRS2", {
  skip_on_cran()
  set.seed(1)
  tbl <- apa_pairwise(d_tooth, len ~ dose)
  expect_equal(
    colnames(tbl),
    c("Dose", "Difference", "*SE*", "95% CI", "*d*~R~", "95% CI for *d*~R~", "*t*", "*df*", "*p*")
  )
  set.seed(1)
  pair <- droplevels(d_tooth[d_tooth$dose %in% c("Low", "Medium"), ])
  akp <- WRS2::akp.effect(len ~ dose, data = pair)
  expect_equal(unpad(tbl$`*d*~R~`[1]), num(akp$AKPeffect))
  expect_equal(unpad(tbl$`95% CI for *d*~R~`[1]), paste0("[", num(akp$AKPci[1]), ", ", num(akp$AKPci[2]), "]"))
  note <- apa_note(tbl)
  expect_match(note, "*d*~R~ is the robust standardized difference of Algina et al. (2005): the difference in trimmed means divided by the pooled winsorized standard deviation", fixed = TRUE)
  expect_match(note, "*d*~R~\u00A0=\u00A0robust standardized difference", fixed = TRUE)

  # Paired data: the estimate of WRS2's dep.effect(); intervals with
  # infinite limits (8 blocks, 20% trimming) are left out and explained
  set.seed(1)
  tbl <- apa_pairwise(d_rm, recall ~ condition | id)
  wide <- reshape(d_rm, idvar = "id", timevar = "condition", direction = "wide")
  dep <- WRS2::dep.effect(wide$recall.Quiet, wide$recall.Music, nboot = 10)
  expect_equal(unpad(tbl$`*d*~R~`[1]), num(dep["AKP", "Est"]))
  expect_true(all(unpad(tbl$`95% CI for *d*~R~`) == ""))
  expect_match(apa_note(tbl), "The intervals of *d*~R~ are not shown because bootstrap samples", fixed = TRUE)
  # With more blocks, the intervals are finite
  set.seed(2)
  d_more <- data.frame(
    id = rep(1:30, times = 3),
    condition = factor(rep(c("A", "B", "C"), each = 30)),
    score = c(stats::rnorm(30), stats::rnorm(30, 0.5), stats::rnorm(30, 1))
  )
  tbl <- apa_pairwise(d_more, score ~ condition | id)
  expect_true(all(grepl("^\\[", unpad(tbl$`95% CI for *d*~R~`))))
  expect_no_match(apa_note(tbl), "not shown", fixed = TRUE)
  expect_error(apa_pairwise(d_rm, recall ~ condition | id, effect_size = "xi"), "effect_size")
})
