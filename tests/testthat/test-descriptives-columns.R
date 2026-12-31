d <- mtcars[c("mpg", "hp", "wt")]
d$am <- factor(mtcars$am, labels = c("Automatic", "Manual"))
plain <- function(x) trimws(gsub("\u2212", "-", gsub("[\u2007\u200a,]", "", x)))

# (Signs in notes have nonbreaking spaces around them, NOTE-7)
note_of <- function(x) gsub("\u00a0|&nbsp;", " ", apa_note(x))

test_that("each statistic can have a column of its own", {
  tbl <- apa_descriptives(d, c(mpg, hp, wt), summary_functions = c("n", "M", "SD", "Range", "Skewness", "Kurtosis"))
  expect_named(tbl, c("Variable", "*n*", "*M*", "*SD*", "Range", "Skewness", "Kurtosis"))
  expect_identical(tbl$Variable, c("Mpg", "Hp", "Wt"))
  two <- function(f) unname(sprintf("%.2f", vapply(d[1:3], f, numeric(1))))
  expect_identical(plain(tbl$`*n*`), rep("32", 3))
  expect_identical(plain(tbl$`*M*`), two(mean))
  expect_identical(plain(tbl$`*SD*`), two(sd))
  expect_identical(plain(tbl$Skewness), two(psych::skew))
  expect_identical(tbl$Range[1], "10.40\u201333.90")
  expect_identical(
    note_of(tbl),
    "*N* = 32. Ranges are the minimum and maximum."
  )
})

test_that("each group's statistics are under its heading", {
  tbl <- apa_descriptives(d, c(mpg, hp), by = am, summary_functions = list(Mean = mean, SD = sd), test = TRUE)
  groups <- paste0(c("Automatic (*n* = 19)", "Manual (*n* = 13)", "Total (*N* = 32)"), "_")
  expect_named(tbl, c("Variable", paste0(rep(groups, each = 2), c("*Mean*", "*SD*")), "*p*"))
  expect_identical(plain(tbl[[4]]), sprintf("%.2f", c(mean(d$mpg[d$am == "Manual"]), mean(d$hp[d$am == "Manual"]))))
  # The same tests as with the statistics in one cell
  expect_identical(tbl$`*p*`, apa_descriptives(d, c(mpg, hp), by = am, test = TRUE)$`*p*`)
  expect_match(note_of(tbl), "Welch's *t* tests (continuous variables) comparing the groups of Am.", fixed = TRUE)
  expect_no_match(note_of(tbl), "Values are", fixed = TRUE)
  ft <- apa_flextable(tbl)
  expect_identical(flextable::nrow_part(ft, "header"), 2L)
  expect_length(apa_descriptives(d, mpg, by = am, total = FALSE, summary_functions = "M"), 3)
})

test_that("statistics of two grouping variables are in the third row of headings", {
  d$vs <- factor(mtcars$vs, labels = c("V", "Straight"))
  tbl <- apa_descriptives(d, c(mpg, hp), by = c(am, vs), summary_functions = c("M", "SD"))
  expect_named(tbl[c(2, 11)], c("Automatic_V (*n* = 12)_*M*", "Total_*N* = 32_*SD*"))
  cells <- interaction(d$vs, d$am)
  expect_identical(plain(unlist(tbl[1, c(2, 4, 6, 8)], use.names = FALSE)), sprintf("%.2f", tapply(d$mpg, cells, mean)))
  expect_identical(plain(unlist(tbl[2, c(3, 5, 7, 9)], use.names = FALSE)), sprintf("%.2f", tapply(d$hp, cells, sd)))
  # Every statistic is in the last row, also for the whole sample
  header <- apa_flextable(tbl)$header$dataset
  expect_identical(nrow(header), 3L)
  expect_identical(unlist(header[3, names(tbl)[-1]], use.names = FALSE), names(tbl)[-1])
  all <- apa_descriptives(d, mpg, by = c(am, vs), summary_functions = "M", total = "all")
  expect_length(all, 10)
  expect_named(all[10], "Total_Total (*N* = 32)_*M*")
})

test_that("medians are defined, and continuous chooses the test", {
  tbl <- apa_descriptives(d, mpg, by = am, continuous = "median_iqr", test = TRUE, summary_functions = c("Median", "IQR"))
  expect_match(note_of(tbl), "Kruskal\u2013Wallis tests", fixed = TRUE)
  expect_match(note_of(tbl), "*Mdn* = median; IQR = interquartile range.", fixed = TRUE)
})

test_that("missing values are left out, and the note counts them unless n is shown", {
  d$mpg[1:3] <- NA
  tbl <- apa_descriptives(d, mpg, summary_functions = c("M", "Range"))
  expect_identical(plain(tbl$`*M*`), sprintf("%.2f", mean(d$mpg, na.rm = TRUE)))
  expect_match(note_of(tbl), "Missing values: 3 for Mpg.", fixed = TRUE)
  tbl <- apa_descriptives(d, mpg, summary_functions = c("n", "M"))
  expect_identical(tbl$`*n*`, "29")
  expect_no_match(note_of(tbl), "Missing")
  # A group with no values
  d$mpg[d$am == "Manual"] <- NA
  expect_no_warning(
    tbl <- apa_descriptives(d, mpg, by = am, total = FALSE, summary_functions = c("n", "M", "SD", "Range", "Skewness"))
  )
  expect_identical(unname(unlist(tbl[1, 7:11])), c("0", "", "", "", ""))
})

test_that("reliabilities have a column after the statistics", {
  tbl <- apa_descriptives(d, c(mpg, hp), summary_functions = "M", reliability = c(hp = .8), reliability_coefficient = "alpha")
  expect_named(tbl, c("Variable", "*M*", "&alpha;"))
  expect_identical(plain(tbl$`&alpha;`), c("", ".80"))
  expect_match(note_of(tbl), "&alpha; = Cronbach's &alpha;.", fixed = TRUE)
  tbl <- apa_descriptives(d, c(mpg, hp), summary_functions = "M", reliability = c(hp = .8))
  expect_named(tbl, c("Variable", "*M*", "Reliability"))
  expect_no_match(note_of(tbl), "eliability")
  tbl <- apa_descriptives(d, mpg, summary_functions = "M", reliability = c(mpg = .8), reliability_coefficient = "test-retest correlations")
  expect_match(note_of(tbl), "Reliability = test-retest correlations.", fixed = TRUE)
  expect_error(apa_descriptives(d, mpg, reliability = c(mpg = .8)), "one column for each statistic")
  expect_error(apa_descriptives(d, mpg, summary_functions = "M", reliability = c(hp = .8)), "not in the table")
})

test_that("reliabilities can come from an apa_reliability() table", {
  scales <- list(agree = c("A2", "A3", "A5"), con = c("C1", "C2", "C3"))
  scores <- data.frame(lapply(scales, \(x) rowMeans(psych::bfi[x])))
  rel <- apa_reliability(psych::bfi, scales = scales, level = "scales")
  tbl <- apa_descriptives(scores, summary_functions = c("M", "SD"), reliability = rel, reliability_coefficient = "omega")
  expect_identical(plain(tbl$`*&omega;*~total~`), plain(rel$`*&omega;*~total~`))
})

test_that("arguments that do not fit one column per statistic give errors", {
  e <- rlang::catch_cnd(apa_descriptives(d, summary_functions = "M"), "error")
  expect_match(conditionMessage(e), "\"am\" is\\s+categorical")
  expect_identical(rlang::call_name(e$call), "apa_descriptives")
  expect_error(apa_descriptives(d, mpg, categorical = mpg, summary_functions = "M"), "categorical")
  expect_error(apa_descriptives(d, mpg, summary_functions = "M", range = TRUE), "Range")
  expect_error(apa_descriptives(d, mpg, summary_functions = "M", missing = "row"), "nonmissing")
  expect_error(apa_descriptives(d, mpg, summary_functions = "M", continuous = c(mpg = "median_iqr")), "one value")
  expect_error(apa_descriptives(d, mpg, summary_functions = "Mode"), "no function named")
  expect_error(apa_descriptives(d, mpg, summary_functions = list(q = quantile)), "one number")
})
