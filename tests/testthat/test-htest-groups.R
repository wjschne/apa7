library(apa7)
library(testthat)

# Tests of several groups and of repeated measures: one-way analyses of
# variance, Kruskal-Wallis tests, and Friedman tests

d_groups <- ToothGrowth
d_groups$dose <- factor(d_groups$dose, labels = c("Low", "Medium", "High"))
d_groups$id <- rep(1:10, 6)
d_oj <- d_groups[d_groups$supp == "OJ", ]

test_that("Welch's one-way analyses of variance match oneway.test(), with eta squared from F", {
  result <- apa_htest(d_groups, len ~ dose, test = "oneway")
  expect_s3_class(result, "apa7_tbl")
  expect_equal(
    colnames(result),
    c(
      "Variable", "Low_*M*", "Low_*SD*", "Medium_*M*", "Medium_*SD*",
      "High_*M*", "High_*SD*", "*F*", "*df*~1~", "*df*~2~", "*p*",
      "*&eta;*^2^", "95% CI"
    )
  )
  ot <- oneway.test(len ~ dose, data = d_groups)
  expect_equal(as_num(result$`*F*`), round(unname(ot$statistic), 2))
  expect_equal(as_num(result$`*df*~1~`), 2)
  expect_equal(as_num(result$`*df*~2~`), round(unname(ot$parameter[2]), 2))
  # 10.605: the formatter and round() break the tie differently
  expect_equal(as_num(result$`Low_*M*`), mean(d_groups$len[d_groups$dose == "Low"]), tolerance = 0.001)
  es <- effectsize::F_to_eta2(ot$statistic, ot$parameter[1], ot$parameter[2], alternative = "two.sided")
  expect_equal(as_num(result$`*&eta;*^2^`), round(es$Eta2_partial, 2))
  expect_equal(unname(ci_bounds(result$`95% CI`)[1, ]), round(c(es$CI_low, es$CI_high), 2))
  # Bounded effect sizes have no leading zero
  expect_match(result$`*&eta;*^2^`, "^\\.")

  note <- apa_note(result)
  expect_match(note, "Welch's one-way analysis of variance compares the groups of Dose without assuming equal variances.", fixed = TRUE)
  expect_match(note, "is approximated from Welch's *F*", fixed = TRUE)
})

test_that("one-way analyses of variance with equal variances give the exact eta squared", {
  skip_on_cran()
  result <- apa_htest(d_groups, len ~ dose, test = "oneway", var_equal = TRUE)
  ot <- oneway.test(len ~ dose, data = d_groups, var.equal = TRUE)
  expect_equal(as_num(result$`*F*`), round(unname(ot$statistic), 2))
  expect_equal(as_num(result$`*df*~2~`), 57)
  es <- suppressMessages(effectsize::eta_squared(aov(len ~ dose, data = d_groups)))
  expect_equal(as_num(result$`*&eta;*^2^`), round(es$Eta2, 2))
  note <- apa_note(result)
  expect_match(note, "A one-way analysis of variance compares the groups of Dose, assuming equal variances.", fixed = TRUE)
  expect_no_match(note, "approximated", fixed = TRUE)

  omega <- apa_htest(d_groups, len ~ dose, test = "oneway", var_equal = TRUE, effect_size = "omega_squared")
  es_omega <- effectsize::F_to_omega2(ot$statistic, ot$parameter[1], ot$parameter[2], alternative = "two.sided")
  expect_equal(as_num(omega$`*&omega;*^2^`), round(es_omega$Omega2_partial, 2))
  epsilon <- apa_htest(d_groups, len ~ dose, test = "oneway", effect_size = "epsilon_squared")
  expect_true("*&epsilon;*^2^" %in% colnames(epsilon))
  # The short names of apa_anova() work too
  expect_identical(
    apa_htest(d_groups, len ~ dose, test = "oneway", var_equal = TRUE, effect_size = "omega"),
    omega
  )
  expect_identical(apa_htest(d_groups, len ~ dose, test = "oneway", effect_size = "epsilon"), epsilon)
  expect_error(
    apa_htest(d_groups, len ~ dose, test = "kruskal", effect_size = "eta"),
    class = "rlang_error",
    regexp = "rank_epsilon_squared"
  )
  err <- rlang::catch_cnd(apa_htest(d_groups, len ~ dose, test = "oneway", effect_size = "d"))
  expect_identical(rlang::call_name(err$call), "apa_htest")
  none <- apa_htest(d_groups, len ~ dose, test = "oneway", effect_size = "none", descriptives = FALSE)
  expect_equal(colnames(none), c("Variable", "*F*", "*df*~1~", "*df*~2~", "*p*"))
})

test_that("Kruskal-Wallis tests match kruskal.test(), with rank epsilon squared", {
  set.seed(1)
  result <- apa_htest(d_groups, len ~ dose, test = "kruskal")
  expect_equal(
    colnames(result),
    c(
      "Variable", "Low_*Mdn*", "Medium_*Mdn*", "High_*Mdn*", "*&chi;*^2^",
      "*df*", "*p*", "*&epsilon;*^2^~R~", "95% CI"
    )
  )
  kt <- kruskal.test(len ~ dose, data = d_groups)
  expect_equal(as_num(result$`*&chi;*^2^`), round(unname(kt$statistic), 2))
  expect_equal(as_num(result$`*df*`), 2)
  expect_equal(as_num(result$`High_*Mdn*`), median(d_groups$len[d_groups$dose == "High"]))
  es <- effectsize::rank_epsilon_squared(len ~ dose, data = d_groups, ci = NULL)
  expect_equal(as_num(result$`*&epsilon;*^2^~R~`), round(es$rank_epsilon_squared, 2))

  note <- apa_note(result)
  expect_match(note, "Kruskal\u2013Wallis test compares the groups of Dose.", fixed = TRUE)
  expect_match(note, "rank epsilon squared", fixed = TRUE)

  set.seed(1)
  eta <- apa_htest(d_groups, len ~ dose, test = "kruskal", effect_size = "rank_eta_squared")
  es_eta <- effectsize::rank_eta_squared(len ~ dose, data = d_groups, ci = NULL)
  expect_equal(as_num(eta$`*&eta;*^2^~H~`), round(es_eta$rank_eta_squared, 2))
})

test_that("tests of several groups take several outcomes, two groups, and missing values", {
  d <- d_groups
  d$len2 <- d$len * 2
  d$len2[1:3] <- NA
  result <- apa_htest(d, len + len2 ~ dose, test = "oneway", effect_size = "none")
  expect_equal(result$Variable, c("Len", "Len2"))
  ok <- !is.na(d$len2)
  ot <- oneway.test(len2 ~ dose, data = d[ok, ])
  expect_equal(as_num(result$`*F*`[2]), round(unname(ot$statistic), 2))

  two <- apa_htest(d, len ~ supp, test = "kruskal", effect_size = "none")
  expect_equal(as_num(two$`*&chi;*^2^`), round(unname(kruskal.test(len ~ supp, data = d)$statistic), 2))

  d$one <- "Same"
  expect_error(apa_htest(d, len ~ one, test = "kruskal"), "at least 2 groups")
  d$label <- letters[seq_len(nrow(d))]
  expect_error(apa_htest(d, label ~ dose, test = "oneway"), "numeric outcome")
  expect_error(apa_htest(d, len ~ dose, test = "kruskal", effect_size = "cohens_d"), "rank_epsilon_squared")
  # Three groups in a t test point to the tests of several groups
  expect_error(apa_htest(d, len ~ dose), "oneway")
})

test_that("Friedman tests match friedman.test(), with Kendall's W", {
  set.seed(1)
  result <- apa_htest(d_oj, len ~ dose | id, test = "friedman")
  expect_equal(
    colnames(result),
    c(
      "Variable", "Low_*Mdn*", "Medium_*Mdn*", "High_*Mdn*", "*&chi;*^2^",
      "*df*", "*p*", "Kendall's *W*", "95% CI"
    )
  )
  ft <- friedman.test(len ~ dose | id, data = d_oj)
  expect_equal(as_num(result$`*&chi;*^2^`), round(unname(ft$statistic), 2))
  es <- effectsize::kendalls_w(len ~ dose | id, data = d_oj, ci = NULL)
  expect_equal(as_num(result$`Kendall's *W*`), round(es$Kendalls_W, 2))

  note <- apa_note(result)
  expect_match(note, "Friedman test compares the conditions of Dose within Id.", fixed = TRUE)
  expect_match(note, "The test uses the levels of Id observed in every condition.", fixed = TRUE)
  # Named statistics are not abbreviations (TAB-5)
  expect_no_match(note, "Kendall's coefficient of concordance", fixed = TRUE)
})

test_that("Friedman tests drop incomplete blocks and check the formula and the data", {
  d <- d_oj
  d$len[d$id == 3 & d$dose == "Low"] <- NA
  result <- apa_htest(d, len ~ dose | id, test = "friedman", effect_size = "none")
  complete <- d_oj[d_oj$id != 3, ]
  ft <- friedman.test(len ~ dose | id, data = complete)
  expect_equal(as_num(result$`*&chi;*^2^`), round(unname(ft$statistic), 2))

  expect_error(apa_htest(d_oj, len ~ dose, test = "friedman"), "conditions and the blocks")
  expect_error(apa_htest(d_oj, len ~ dose | id + supp, test = "friedman"), "conditions and the blocks")
  doubled <- rbind(d_oj, d_oj[1, ])
  expect_error(apa_htest(doubled, len ~ dose | id, test = "friedman"), "more than one value")
  expect_error(apa_htest(d_oj, len ~ dose | nope, test = "friedman"), "nope")

  # Kendall's W of 1 has no bootstrapped interval (effectsize 1.0.3); later
  # versions compute it from a noncentral distribution, giving [1.00, 1.00]
  perfect <- d_oj
  perfect$len <- as.numeric(perfect$dose) + perfect$id / 100
  w <- apa_htest(perfect, len ~ dose | id, test = "friedman")
  expect_equal(as_num(w$`Kendall's *W*`), 1)
  expect_match(trimws(w$`95% CI`), "^(|\\[1\\.00, 1\\.00\\])$")
})

test_that("htest objects of several groups give F tests with effect sizes, and rank tests without", {
  ot <- oneway.test(len ~ dose, data = d_groups)
  result <- apa_htest(ot)
  expect_equal(colnames(result), c("Variable", "*F*", "*df*~1~", "*df*~2~", "*p*", "*&eta;*^2^", "95% CI"))
  es <- effectsize::F_to_eta2(ot$statistic, ot$parameter[1], ot$parameter[2], alternative = "two.sided")
  expect_equal(as_num(result$`*&eta;*^2^`), round(es$Eta2_partial, 2))
  expect_match(apa_note(result), "The result is from Welch's one-way analysis of variance.", fixed = TRUE)
  expect_match(apa_note(result), "approximated from Welch's *F*", fixed = TRUE)

  equal <- apa_htest(
    list(Length = oneway.test(len ~ dose, data = d_groups, var.equal = TRUE)),
    effect_size = "omega_squared"
  )
  expect_equal(equal$Variable, "Length")
  expect_match(apa_note(equal), "The result is from a one-way analysis of variance.", fixed = TRUE)
  expect_match(apa_note(equal), "computed from *F*", fixed = TRUE)

  kw <- apa_htest(list(Length = kruskal.test(len ~ dose, data = d_groups), Supplement = kruskal.test(len ~ supp, data = d_groups)))
  expect_equal(colnames(kw), c("Variable", "*&chi;*^2^", "*df*", "*p*"))
  expect_match(apa_note(kw), "Results are from Kruskal\u2013Wallis tests.", fixed = TRUE)
  expect_match(apa_note(kw), "No effect size is shown", fixed = TRUE)
  expect_error(apa_htest(kruskal.test(len ~ dose, data = d_groups), effect_size = "rank_epsilon_squared"), "give .*the data")

  fr <- apa_htest(friedman.test(len ~ dose | id, data = d_oj))
  expect_equal(as_num(fr$`*&chi;*^2^`), round(unname(friedman.test(len ~ dose | id, data = d_oj)$statistic), 2))
  expect_match(apa_note(fr), "The result is from a Friedman test.", fixed = TRUE)
})

test_that("tests of several groups stack with other tests, with both df of F", {
  skip_on_cran()
  set.seed(1)
  result <- apa_htest(
    d_groups,
    list(oneway = len ~ dose, kruskal = len ~ dose, t = len ~ supp),
    effect_size = "omega_squared"
  )
  expect_equal(result$Test, c("Welch's *F*", "Kruskal\u2013Wallis *&chi;*^2^", "Welch's *t*"))
  ot <- oneway.test(len ~ dose, data = d_groups)
  expect_equal(trimws(result$`*df*`[1]), paste0("2, ", format(round(unname(ot$parameter[2]), 2), nsmall = 2)))
  # omega_squared applies to the analysis of variance only
  expect_equal(result$`Effect size`, c("*&omega;*^2^", "*&epsilon;*^2^~R~", "Cohen's *d*"))
  note <- apa_note(result)
  expect_match(note, "Welch's one-way analysis of variance compares", fixed = TRUE)
  expect_match(note, "Kruskal\u2013Wallis test compares", fixed = TRUE)

  friedman <- apa_htest(d_oj, list(friedman = len ~ dose | id, oneway = len ~ dose))
  expect_equal(friedman$Test, c("Friedman *&chi;*^2^", "Welch's *F*"))

  objects <- apa_htest(list(oneway.test(len ~ dose, data = d_groups), t.test(len ~ supp, data = d_groups)))
  expect_equal(objects$Test, c("Welch's *F*", "Welch's *t*"))
  expect_match(objects$`*df*`[1], ", ", fixed = TRUE)
})

test_that("plural notes of several groups and the Friedman checks are written", {
  d <- d_groups
  d$len2 <- d$len + 1
  set.seed(1)
  expect_match(
    apa_note(apa_htest(d, len + len2 ~ dose, test = "oneway", var_equal = TRUE, effect_size = "none")),
    "One-way analyses of variance compare the groups of Dose, assuming equal variances.",
    fixed = TRUE
  )
  expect_match(
    apa_note(apa_htest(d, len + len2 ~ dose, test = "oneway", effect_size = "none")),
    "Welch's one-way analyses of variance compare the groups of Dose without assuming equal variances.",
    fixed = TRUE
  )
  expect_match(
    apa_note(apa_htest(d, len + len2 ~ dose, test = "kruskal", effect_size = "none")),
    "Kruskal\u2013Wallis tests compare the groups of Dose.",
    fixed = TRUE
  )
  d_oj2 <- d_oj
  d_oj2$len2 <- d_oj2$len + 1
  fr_note <- apa_note(apa_htest(d_oj2, len + len2 ~ dose | id, test = "friedman", effect_size = "none"))
  expect_match(fr_note, "Friedman tests compare the conditions of Dose within Id.", fixed = TRUE)
  expect_match(fr_note, "Each test uses the levels of Id observed in every condition.", fixed = TRUE)

  # Fewer than 2 complete blocks
  few <- d_oj
  few$len[few$id > 1 & few$dose == "High"] <- NA
  expect_error(apa_htest(few, len ~ dose | id, test = "friedman"), "at least 2 levels of")
})

test_that("errors of tests of several groups name apa_htest() (CODE-2)", {
  error_call <- function(expr) {
    err <- tryCatch(expr, error = identity)
    deparse(conditionCall(err))[1]
  }
  d <- d_groups
  d$one <- "Same"
  expect_match(error_call(apa_htest(d, len ~ one, test = "kruskal")), "^apa_htest\\(")
  expect_match(error_call(apa_htest(d, len ~ dose)), "^apa_htest\\(")
  d$label <- letters[seq_len(nrow(d))]
  expect_match(error_call(apa_htest(d, label ~ dose, test = "oneway")), "^apa_htest\\(")
  doubled <- rbind(d_oj, d_oj[1, ])
  expect_match(error_call(apa_htest(doubled, len ~ dose | id, test = "friedman")), "^apa_htest\\(")
})
