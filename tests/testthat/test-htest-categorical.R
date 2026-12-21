library(apa7)
library(testthat)

# Fisher's exact tests and McNemar's tests of categorical variables

d_cat <- mtcars
d_cat$am <- factor(d_cat$am, labels = c("Automatic", "Manual"))
d_cat$vs <- factor(d_cat$vs, labels = c("V-shaped", "Straight"))
d_cat$cyl <- factor(d_cat$cyl)

d_vote <- data.frame(
  before = factor(rep(c("Yes", "No", "Yes", "No"), times = c(30, 12, 4, 26))),
  after = factor(rep(c("Yes", "Yes", "No", "No"), times = c(30, 12, 4, 26)))
)

test_that("Fisher's exact tests match fisher.test(), with Cramer's V", {
  skip_on_cran()
  result <- apa_htest(d_cat, vs + cyl ~ am, test = "fisher")
  expect_s3_class(result, "apa7_tbl")
  expect_equal(colnames(result), c("Variable", "*N*", "*p*", "Cram\u00E9r's *V*", "95% CI"))
  expect_equal(result$Variable, c("Vs", "Cyl"))
  p_vs <- fisher.test(table(d_cat$vs, d_cat$am))$p.value
  expect_equal(as_num(result$`*p*`[1]), round(p_vs, 2))
  v <- effectsize::cramers_v(table(d_cat$cyl, d_cat$am), adjust = FALSE)
  expect_equal(as_num(result[[4]][2]), round(v$Cramers_v, 2))
  expect_match(apa_note(result), "Fisher's exact tests of independence with Am.", fixed = TRUE)
  expect_no_match(apa_note(result), "continuity", fixed = TRUE)

  phi <- apa_htest(d_cat, vs ~ am, test = "fisher", effect_size = "phi")
  phi_value <- effectsize::phi(table(d_cat$vs, d_cat$am), adjust = FALSE)$phi
  expect_equal(as_num(phi[[4]]), round(phi_value, 2))
  none <- apa_htest(d_cat, vs ~ am, test = "fisher", effect_size = "none", descriptives = FALSE)
  expect_equal(colnames(none), c("Variable", "*p*"))
})

test_that("Fisher's exact tests show odds ratios of 2 x 2 tables", {
  result <- apa_htest(d_cat, vs ~ am, test = "fisher", effect_size = "oddsratio")
  expect_equal(colnames(result), c("Variable", "*N*", "*p*", "*OR*", "95% CI"))
  or <- effectsize::oddsratio(table(d_cat$vs, d_cat$am))
  # The odds ratio is exactly 2, and keeps its decimals
  expect_equal(trimws(result$`*OR*`), "2.00")
  expect_equal(unname(ci_bounds(result$`95% CI`)[1, ]), round(c(or$CI_low, or$CI_high), 2))
  note <- apa_note(result)
  expect_match(note, "*OR* is the odds of each outcome's first category in the first group of Am", fixed = TRUE)
  expect_match(note, "odds ratio; CI", fixed = TRUE)

  expect_error(
    apa_htest(d_cat, cyl ~ am, test = "fisher", effect_size = "oddsratio"),
    "2 .* 2 tables"
  )
  expect_error(apa_htest(d_cat, vs ~ am, test = "fisher", effect_size = "cohens_w"), "cramers_v")
})

test_that("McNemar's tests match mcnemar.test(), with Cohen's g", {
  result <- apa_htest(d_vote, Pair(before, after) ~ 1, test = "mcnemar")
  expect_equal(
    colnames(result),
    c("Variable", "*N*", "*&chi;*^2^", "*df*", "*p*", "Cohen's *g*", "95% CI")
  )
  expect_equal(result$Variable, "Before vs. After")
  tab <- table(d_vote$before, d_vote$after)
  mt <- mcnemar.test(tab)
  expect_equal(as_num(result$`*&chi;*^2^`), round(unname(mt$statistic), 2))
  expect_equal(as_num(result$`*N*`), 72)
  g <- effectsize::cohens_g(tab)
  expect_equal(as_num(result$`Cohen's *g*`), round(g$Cohens_g, 2))
  expect_match(result$`Cohen's *g*`, "^\\.")
  note <- apa_note(result)
  expect_match(note, "McNemar's test compares Before with After.", fixed = TRUE)
  expect_match(note, "Edwards's continuity correction", fixed = TRUE)

  uncorrected <- apa_htest(d_vote, Pair(before, after) ~ 1, test = "mcnemar", correct = FALSE)
  expect_equal(
    as_num(uncorrected$`*&chi;*^2^`),
    round(unname(mcnemar.test(tab, correct = FALSE)$statistic), 2)
  )
  expect_no_match(apa_note(uncorrected), "continuity", fixed = TRUE)
})

test_that("McNemar's tests combine the categories of both variables and drop missing pairs", {
  d <- d_vote
  d$before <- as.character(d$before)
  d$after <- as.character(d$after)
  d$before[1:2] <- NA
  # A category seen in only one variable still makes a square table
  d$after[3] <- "Unsure"
  result <- apa_htest(d, Pair(before, after) ~ 1, test = "mcnemar", effect_size = "none")
  ok <- !is.na(d$before) & !is.na(d$after)
  lv <- unique(c(sort(unique(d$before[ok])), sort(unique(d$after[ok]))))
  tab <- table(factor(d$before[ok], levels = lv), factor(d$after[ok], levels = lv))
  expect_equal(as_num(result$`*N*`), sum(ok))
  expect_equal(as_num(result$`*df*`), unname(mcnemar.test(tab)$parameter))

  expect_error(apa_htest(d_vote, before ~ 1, test = "mcnemar"), "Pair")
  expect_error(apa_htest(d_vote, before ~ after, test = "mcnemar"), "Pair")
  d$same <- "Yes"
  expect_error(apa_htest(d, Pair(same, same) ~ 1, test = "mcnemar"), "at least 2")
  expect_error(apa_htest(d_cat, Pair(vs, am) ~ 1, test = "chisq"), "mcnemar")
})

test_that("htest objects of Fisher's and McNemar's tests have no effect size", {
  result <- apa_htest(list(Engine = fisher.test(table(d_cat$vs, d_cat$am))))
  expect_equal(colnames(result), c("Variable", "*p*"))
  note <- apa_note(result)
  expect_match(note, "The result is from Fisher's exact test.", fixed = TRUE)
  expect_match(note, "No effect size is shown", fixed = TRUE)

  mc <- apa_htest(list(
    Vote = mcnemar.test(table(d_vote$before, d_vote$after)),
    Raw = mcnemar.test(table(d_vote$before, d_vote$after), correct = FALSE)
  ))
  expect_equal(colnames(mc), c("Variable", "*&chi;*^2^", "*df*", "*p*"))
  expect_match(apa_note(mc), "Results are from McNemar's tests.", fixed = TRUE)
  expect_match(apa_note(mc), "Edwards's continuity correction", fixed = TRUE)
  expect_error(
    apa_htest(fisher.test(table(d_cat$vs, d_cat$am)), effect_size = "oddsratio"),
    "give .*the data"
  )
})

test_that("Fisher's and McNemar's tests stack with other tests", {
  d <- cbind(d_cat[1:32, ], d_vote[1:32, ])
  result <- suppressWarnings(apa_htest(
    d,
    list(fisher = vs ~ am, mcnemar = Pair(before, after) ~ 1, t = mpg ~ am),
    effect_size = "oddsratio"
  ))
  expect_equal(result$Test, c("Fisher's exact", "McNemar *&chi;*^2^", "Welch's *t*"))
  # Fisher's exact tests have no statistic and no df
  expect_equal(trimws(result$Statistic[1]), "")
  expect_equal(trimws(result$`*df*`[1]), "")
  expect_equal(result$`Effect size`, c("*OR*", "Cohen's *g*", "Cohen's *d*"))
  expect_match(result$Value[1], "2.00", fixed = TRUE)
  note <- apa_note(result)
  expect_match(note, "Fisher's exact test of independence with Am.", fixed = TRUE)
  expect_match(note, "McNemar's test compares Before with After.", fixed = TRUE)

  objects <- apa_htest(list(
    fisher.test(table(d_cat$vs, d_cat$am)),
    mcnemar.test(table(d_vote$before, d_vote$after))
  ))
  expect_equal(objects$Test, c("Fisher's exact", "McNemar *&chi;*^2^"))
})

test_that("plural McNemar notes, workspace, and errors that name apa_htest()", {
  d <- d_vote
  d$before2 <- d$before
  d$after2 <- d$after
  note <- apa_note(apa_htest(d, Pair(before, after) + Pair(before2, after2) ~ 1, test = "mcnemar"))
  expect_match(note, "McNemar's tests compare the two variables in each row.", fixed = TRUE)

  # A workspace given in ... is used as it is
  ws <- apa_htest(d_cat, cyl ~ am, test = "fisher", workspace = 2e6, effect_size = "none")
  expect_equal(as_num(ws$`*p*`), round(fisher.test(table(d_cat$cyl, d_cat$am))$p.value, 3))

  error_call <- function(expr) {
    err <- tryCatch(expr, error = identity)
    deparse(conditionCall(err))[1]
  }
  expect_match(
    error_call(apa_htest(d_cat, cyl ~ am, test = "fisher", effect_size = "oddsratio")),
    "^apa_htest\\("
  )
  d$same <- "Yes"
  expect_match(error_call(apa_htest(d, Pair(same, same) ~ 1, test = "mcnemar")), "^apa_htest\\(")
  d_cat$one <- "Same"
  expect_match(error_call(apa_htest(d_cat, vs ~ one, test = "chisq")), "^apa_htest\\(")
})
