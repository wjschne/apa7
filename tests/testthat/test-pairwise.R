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
  tbl <- apa_pairwise(d_tooth, len ~ dose, test = "yuen", effect_size = "none")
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
  skip_on_cran()
  raw <- apa_pairwise(d_tooth, len ~ dose, test = "yuen", p_adjust = "none", effect_size = "none")
  expect_match(apa_note(raw), "*p*-values are not adjusted for multiple comparisons.", fixed = TRUE)
  holm <- apa_pairwise(d_tooth, len ~ dose, test = "yuen", p_adjust = "holm", trim = 0.1, effect_size = "none")
  expect_match(apa_note(holm), "Holm's method (Holm, 1979)", fixed = TRUE)
  expect_match(apa_note(holm), "10% trimmed means", fixed = TRUE)
  expect_error(apa_pairwise(d_tooth, len ~ dose, test = "yuen", p_adjust = "tukey"), "p_adjust")
  expect_error(apa_pairwise(d_tooth, Pair(len, len) ~ dose), "Pair")
  expect_error(apa_pairwise(d_tooth, len + supp ~ dose), "supp")
  expect_error(apa_pairwise(d_tooth, len ~ dose, test = "tukey"), "test")
})

test_that("conditions in the same blocks are compared by their differences, as rmmcp() does", {
  # Row order does not change the comparisons
  shuffled <- d_rm[c(24:1), ]
  tbl <- apa_pairwise(shuffled, recall ~ condition | id, test = "yuen", effect_size = "none")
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
  expect_error(apa_pairwise(d_rm, recall ~ condition | id + time, test = "yuen"), "one variable on each side")
})

test_that("effect sizes are AKP's robust d with bootstrap intervals, as in WRS2", {
  skip_on_cran()
  set.seed(1)
  tbl <- apa_pairwise(d_tooth, len ~ dose, test = "yuen")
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
  tbl <- apa_pairwise(d_rm, recall ~ condition | id, test = "yuen")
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
  tbl <- apa_pairwise(d_more, score ~ condition | id, test = "yuen")
  expect_true(all(grepl("^\\[", unpad(tbl$`95% CI for *d*~R~`))))
  expect_no_match(apa_note(tbl), "not shown", fixed = TRUE)
  expect_error(apa_pairwise(d_rm, recall ~ condition | id, test = "yuen", effect_size = "xi"), "effect_size")
})

test_that("t tests match stats::t.test() and pairwise.t.test()", {
  tbl <- apa_pairwise(d_tooth, len ~ dose)
  expect_equal(
    colnames(tbl),
    c("Dose", "Difference", "*SE*", "95% CI", "Cohen's *d*", "95% CI for Cohen's *d*", "*t*", "*df*", "*p*")
  )
  pair <- droplevels(d_tooth[d_tooth$dose %in% c("Low", "Medium"), ])
  tt <- stats::t.test(len ~ dose, data = pair)
  expect_equal(unpad(tbl$Difference[1]), num(unname(diff(rev(tt$estimate)))))
  expect_equal(unpad(tbl$`95% CI`[1]), paste0("[", num(tt$conf.int[1]), ", ", num(tt$conf.int[2]), "]"))
  expect_equal(unpad(tbl$`*t*`[1]), num(tt$statistic))
  d <- effectsize::cohens_d(len ~ dose, data = pair, pooled_sd = FALSE)
  expect_equal(unpad(tbl$`Cohen's *d*`[1]), num(d$Cohens_d))
  # The same adjusted p-values as pairwise.t.test()
  ptt <- stats::pairwise.t.test(d_tooth$len, d_tooth$dose, pool.sd = FALSE, p.adjust.method = "holm")
  holm <- apa_pairwise(d_tooth, len ~ dose, p_adjust = "holm", effect_size = "none")
  expect_equal(unpad(holm$`*p*`[3]), apa_p(ptt$p.value["High", "Medium"]))
  note <- apa_note(tbl)
  expect_match(note, "Values are differences between the means of Len in the groups of Dose (the first group minus the second). Each pair of groups is compared with Welch's *t* test. Confidence intervals are not adjusted for multiple comparisons. Cohen's *d* uses the average of the two groups' variances.", fixed = TRUE)

  student <- apa_pairwise(d_tooth, len ~ dose, var_equal = TRUE, effect_size = "hedges_g")
  expect_true("*t*(38)" %in% colnames(student))
  expect_match(apa_note(student), "Student's *t* test. Confidence intervals are not adjusted for multiple comparisons. Hedges' *g* uses the pooled standard deviation.", fixed = TRUE)
  expect_error(apa_pairwise(d_tooth, len ~ dose, effect_size = "d_z"), "effect_size")
  expect_error(apa_pairwise(d_tooth, len ~ dose, var_equal = NA), "var_equal")
})

test_that("paired t tests compare conditions in the same blocks", {
  tbl <- apa_pairwise(d_rm[24:1, ], recall ~ condition | id, effect_size = "d_z")
  expect_equal(
    colnames(tbl),
    c("Condition", "Difference", "*SE*", "95% CI", "*d*~z~", "95% CI for *d*~z~", "*t*(7)", "*p*")
  )
  quiet <- d_rm$recall[d_rm$condition == "Quiet"]
  noise <- d_rm$recall[d_rm$condition == "Noise"]
  tt <- stats::t.test(quiet, noise, paired = TRUE)
  expect_equal(unpad(tbl$Difference[2]), num(tt$estimate))
  expect_equal(unpad(tbl$`*t*(7)`[2]), num(tt$statistic))
  dz <- effectsize::repeated_measures_d(quiet, noise, method = "z", adjust = FALSE)
  expect_equal(unpad(tbl$`*d*~z~`[2]), num(dz[[1]]))
  expect_match(apa_note(tbl), "Each difference is tested with a paired *t* test, using the levels of Id observed in every condition.", fixed = TRUE)
  expect_match(apa_note(tbl), "*d*~z~ divides the mean difference by the standard deviation of the differences (Lakens, 2013).", fixed = TRUE)
})

test_that("Wilcoxon tests show W or V with rank-biserial correlations", {
  tbl <- apa_pairwise(d_tooth, len ~ dose, test = "wilcoxon")
  expect_equal(colnames(tbl), c("Dose", "*W*", "*p*", "*r*~rb~", "95% CI for *r*~rb~"))
  pair <- droplevels(d_tooth[d_tooth$dose %in% c("Medium", "High"), ])
  wt <- stats::wilcox.test(len ~ dose, data = pair)
  expect_equal(unpad(tbl$`*W*`[3]), sprintf("%.2f", wt$statistic))
  rb <- effectsize::rank_biserial(len ~ dose, data = pair)
  expect_equal(unpad(tbl$`*r*~rb~`[3]), sub("0\\.", ".", num(rb$r_rank_biserial)))
  note <- apa_note(tbl)
  expect_match(note, "Each pair of groups of Dose is compared on Len with a Wilcoxon rank-sum test. Confidence intervals for *r*~rb~ are not adjusted for multiple comparisons.", fixed = TRUE)
  expect_match(note, "*r*~rb~\u00A0=\u00A0rank-biserial correlation", fixed = TRUE)

  paired <- apa_pairwise(d_rm, recall ~ condition | id, test = "wilcoxon", effect_size = "none")
  expect_equal(colnames(paired), c("Condition", "*V*", "*p*"))
  expect_match(apa_note(paired), "Wilcoxon signed-rank test, using the levels of Id observed in every condition.", fixed = TRUE)
  expect_no_match(apa_note(paired), "Confidence intervals", fixed = TRUE)
})

test_that("Dunn's tests compare the mean ranks of all the groups ranked together", {
  tbl <- apa_pairwise(d_tooth, len ~ dose, test = "dunn", p_adjust = "none")
  expect_equal(colnames(tbl), c("Dose", "*z*", "*p*", "*r*~rb~", "95% CI for *r*~rb~"))
  # |z| from PMCMRplus::kwAllPairsDunnTest(len ~ dose, data = d_tooth), version 1.9.12
  expect_equal(unpad(tbl$`*z*`), num(c(-3.554911, -6.362612, -2.807701)))
  expect_equal(unpad(tbl$`*p*`[3]), ".005")
  rb <- effectsize::rank_biserial(len ~ dose, data = droplevels(d_tooth[d_tooth$dose != "Low", ]))
  expect_equal(unpad(tbl$`*r*~rb~`[3]), sub("0\\.", ".", num(rb$r_rank_biserial)))
  note <- apa_note(tbl)
  expect_match(note, "Each pair of groups of Dose is compared on the mean ranks of Len with Dunn's test (Dunn, 1964), which ranks all the groups together, with the standard error corrected for ties. Positive *z* values mean that the first group has the higher mean rank.", fixed = TRUE)
  expect_match(note, "*r*~rb~ uses only the two groups' observations", fixed = TRUE)

  # With two groups, z squared is the Kruskal-Wallis statistic (with ties,
  # unequal groups, and missing values)
  d <- d_tooth[-(1:3), ]
  d$len[5] <- NA
  two <- droplevels(d[d$dose != "High", ])
  z <- apa_pairwise(two, len ~ dose, test = "dunn", effect_size = "none", p_adjust = "none")
  expect_equal(colnames(z), c("Dose", "*z*", "*p*"))
  kw <- stats::kruskal.test(len ~ dose, data = two)
  expect_equal(unpad(z$`*z*`), num(-sqrt(kw$statistic)))
  expect_equal(pairwise_dunn(two$len, two$dose, levels(two$dose), 0.95, "none")$p, kw$p.value)

  expect_error(apa_pairwise(d_rm, recall ~ condition | id, test = "dunn"), "independent groups")
  expect_error(apa_pairwise(d_tooth, len ~ dose, test = "dunn", effect_size = "akp"), "effect_size")
})

test_that("several outcomes each get a heading row, with p-values adjusted within each", {
  skip_on_cran()
  d <- iris
  d$Sepal.Width[1:2] <- NA
  tbl <- apa_pairwise(d, Sepal.Length + Sepal.Width ~ Species)
  expect_equal(nrow(tbl), 8)
  expect_equal(tbl$Species[c(1, 5)], c("Sepal length", "Sepal width"))
  expect_equal(tbl$Species[6], "\u2003setosa \u2212 versicolor")
  expect_equal(unpad(tbl$`Cohen's *d*`[c(1, 5)]), c("", ""))
  expect_equal(unpad(tbl$`95% CI for Cohen's *d*`[1]), "")
  # The same values as a table of the second outcome alone
  alone <- apa_pairwise(d, Sepal.Width ~ Species)
  expect_equal(unpad(tbl$`*p*`[6:8]), unpad(alone$`*p*`))
  expect_equal(unpad(tbl$`*t*`[6:8]), unpad(alone$`*t*`))
  note <- apa_note(tbl)
  expect_match(note, "means of Sepal length and Sepal width in the groups of Species", fixed = TRUE)
  expect_match(note, "(Hochberg, 1988) within each outcome.", fixed = TRUE)
  expect_match(note, "*N*\u00A0=\u00A0150 for Sepal length and 148 for Sepal width.", fixed = TRUE)

  wil <- apa_pairwise(iris, Sepal.Length + Petal.Width ~ Species, test = "wilcoxon")
  expect_equal(unpad(wil$`*W*`[1]), "")
  expect_match(apa_note(wil), "*N*\u00A0=\u00A0150.", fixed = TRUE)
  expect_s3_class(apa_flextable(wil), "flextable")
})

test_that("notes say what paired standardized differences are divided by", {
  skip_on_cran()
  note <- \(es) apa_note(apa_pairwise(d_rm, recall ~ condition | id, effect_size = es))
  expect_match(note("d_av"), "*d*~av~ divides the mean difference by the average of the two conditions' standard deviations (Lakens, 2013).", fixed = TRUE)
  expect_match(note("d_rm"), "corrected for the correlation between the conditions (Lakens, 2013).", fixed = TRUE)
  expect_match(note("g_av"), "standard deviations, with a small-sample correction (Lakens, 2013).", fixed = TRUE)
})
