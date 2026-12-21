skip_if_not_installed("WRS2")

d_cars <- mtcars
d_cars$am <- factor(d_cars$am, labels = c("Automatic", "Manual"))
d_tooth <- ToothGrowth
d_tooth$dose <- factor(d_tooth$dose, labels = c("Low", "Medium", "High"))
d_rm <- data.frame(
  id = rep(1:8, times = 3),
  condition = factor(rep(c("Quiet", "Music", "Noise"), each = 8), levels = c("Quiet", "Music", "Noise")),
  recall = c(12, 15, 11, 14, 13, 16, 12, 14, 11, 16, 10, 12, 14, 13, 11, 13, 9, 13, 8, 10, 10, 15, 9, 11)
)

# Yuen's tests ----

test_that("Yuen's tests show trimmed means, a signed t, and xi", {
  skip_on_cran()
  set.seed(1)
  tbl <- apa_htest(d_cars, mpg ~ am, test = "yuen")
  expect_equal(
    colnames(tbl),
    c("Variable", "Automatic_*M*~t~", "Manual_*M*~t~", "*t*(11.85)", "*p*", "*&xi;*", "95% CI")
  )
  yt <- WRS2::yuen(mpg ~ am, data = d_cars)
  expect_equal(trimws(tbl$`Automatic_*M*~t~`), sprintf("%.2f", mean(mtcars$mpg[mtcars$am == 0], trim = .2)))
  # WRS2 prints |t|; the table gives the sign of the difference
  expect_equal(trimws(tbl$`*t*(11.85)`), paste0("\u2212", sprintf("%.2f", yt$test)))
  expect_equal(tbl$`*p*`, ".005")
  note <- apa_note(tbl)
  expect_match(note, "Yuen's *t* test compares the 20% trimmed means of the groups of Am without assuming equal variances (Yuen, 1974).", fixed = TRUE)
  expect_match(note, "The test is from the WRS2 package (Mair & Wilcox, 2020).", fixed = TRUE)
  expect_match(note, "explanatory measure of effect size (Wilcox & Tian, 2011), with a percentile bootstrap", fixed = TRUE)
  expect_match(note, "*M*~t~\u00A0=\u00A020% trimmed mean;", fixed = TRUE)
  expect_no_match(note, "Automatic_", fixed = TRUE)
})

test_that("trim sets the trimming, and AKP's robust d can be shown", {
  set.seed(1)
  tbl <- apa_htest(d_cars, mpg ~ am, test = "yuen", trim = 0.1, effect_size = "akp")
  expect_true("*d*~R~" %in% colnames(tbl))
  expect_equal(trimws(tbl$`Manual_*M*~t~`), sprintf("%.2f", mean(mtcars$mpg[mtcars$am == 1], trim = .1)))
  note <- apa_note(tbl)
  expect_match(note, "the 10% trimmed means", fixed = TRUE)
  expect_match(note, "robust standardized difference of Algina et al. (2005):", fixed = TRUE)
  expect_match(note, "*M*~t~\u00A0=\u00A010% trimmed mean", fixed = TRUE)
  expect_error(apa_htest(d_cars, mpg ~ am, test = "yuen", trim = 0.5), "trim")
  expect_error(apa_htest(d_cars, mpg ~ am, test = "t1way", effect_size = "akp"), "must be")
})

test_that("paired Yuen's tests compare trimmed means of two variables", {
  d_sleep <- data.frame(drug1 = sleep$extra[1:10], drug2 = sleep$extra[11:20])
  tbl <- apa_htest(d_sleep, Pair(drug1, drug2) ~ 1, test = "yuen")
  yd <- WRS2::yuend(d_sleep$drug1, d_sleep$drug2)
  expect_equal(trimws(tbl$`*t*(5)`), sub("-", "\u2212", sprintf("%.2f", yd$test)))
  expect_equal(trimws(tbl$`*&xi;*`), sub("^0", "", sprintf("%.2f", yd$effsize)))
  expect_false("95% CI" %in% colnames(tbl))
  note <- apa_note(tbl)
  expect_match(note, "Yuen's paired *t* test compares the 20% trimmed means of Drug1 with Drug2", fixed = TRUE)
  expect_no_match(note, "bootstrap", fixed = TRUE)
  expect_error(apa_htest(d_sleep, Pair(drug1, drug2) ~ 1, test = "yuen", effect_size = "akp"), "must be")
})

# Robust analyses of variance ----

test_that("robust one-way analyses of variance show trimmed means, F, and xi", {
  set.seed(1)
  tbl <- apa_htest(d_tooth, len ~ dose, test = "t1way")
  tw <- WRS2::t1way(len ~ dose, data = d_tooth)
  expect_equal(trimws(tbl$`*F*`), sprintf("%.2f", tw$test))
  expect_equal(trimws(tbl$`*df*~2~`), sprintf("%.2f", tw$df2))
  expect_equal(tbl$`Medium_*M*~t~`, sprintf("%.2f", mean(ToothGrowth$len[ToothGrowth$dose == 1], trim = .2)))
  expect_match(apa_note(tbl), "A robust one-way analysis of variance compares the 20% trimmed means of the groups of Dose", fixed = TRUE)
})

test_that("robust repeated-measures analyses of variance use complete blocks", {
  tbl <- apa_htest(d_rm, recall ~ condition | id, test = "rmanova")
  rm <- WRS2::rmanova(d_rm$recall, d_rm$condition, d_rm$id)
  expect_equal(trimws(tbl$`*F*`), sprintf("%.2f", rm$test))
  expect_equal(trimws(tbl$`*df*~1~`), sprintf("%.2f", rm$df1))
  expect_false(any(grepl("xi", colnames(tbl), fixed = TRUE)))
  note <- apa_note(tbl)
  expect_match(note, "compares the 20% trimmed means of the conditions of Condition within Id, with adjusted degrees of freedom.", fixed = TRUE)
  expect_match(note, "The test uses the levels of Id observed in every condition.", fixed = TRUE)
  expect_error(apa_htest(d_rm, recall ~ condition | id, test = "rmanova", effect_size = "xi"), "no effect size")
  expect_error(apa_htest(d_rm, recall ~ condition, test = "rmanova"), "conditions and the blocks")
})

# Robust tests with other tests ----

test_that("robust tests stack with other kinds of tests", {
  skip_on_cran()
  set.seed(1)
  tbl <- apa_htest(d_tooth, list(t1way = len ~ dose, oneway = len ~ dose))
  expect_equal(tbl$Test, c("Robust *F*", "Welch's *F*"))
  expect_equal(trimws(tbl$`*df*`[1]), "2, 21.53")
  set.seed(1)
  tbl <- apa_htest(d_cars, list(yuen = mpg ~ am, t = qsec ~ am))
  expect_equal(tbl$Test, c("Yuen's *t*", "Welch's *t*"))
  expect_equal(tbl$`Effect size`, c("*&xi;*", "Cohen's *d*"))
  note <- apa_note(tbl)
  expect_match(note, "Yuen's *t* test compares", fixed = TRUE)
  expect_match(note, "Welch's *t* test compares", fixed = TRUE)
})
