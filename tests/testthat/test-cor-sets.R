# Correlations between two sets of variables, one in rows and one in columns

d <- mtcars[c("wt", "hp", "disp", "mpg", "qsec")]
rows <- c("wt", "hp", "disp")
columns <- c("mpg", "qsec")
plain <- function(x) gsub("\u00a0|&nbsp;", " ", as.character(x))
# Without the stars, bold, and padding
number <- function(x) {
  x <- gsub("\\^.*\\^|[*]", "", x)
  as.numeric(gsub("[^0-9.-]", "", gsub("\u2212", "-", x)))
}
stars <- function(x) lengths(regmatches(x, gregexpr("*", x, fixed = TRUE)))

test_that("one set is in rows and the other in columns", {
  x <- apa_cor(d, columns = columns)
  expect_s3_class(x, "apa7_tbl")
  expect_equal(names(x), c("Variable", "*M*", "*SD*", "Mpg", "Qsec"))
  expect_equal(x$Variable, c("Wt", "Hp", "Disp", "*M*", "*SD*"))
  r <- cor(d)[rows, columns]
  expect_equal(number(x$Mpg[1:3]), unname(round(r[, "mpg"], 2)))
  expect_equal(number(x$Qsec[1:3]), unname(round(r[, "qsec"], 2)))
  p <- vapply(rows, \(v) cor.test(d[[v]], d$qsec)$p.value, numeric(1))
  expect_equal(unname(stars(x$Qsec[1:3])), unname(rowSums(outer(p, c(.05, .01, .001), "<="))))
  # Summaries of the rows in columns, and of the columns in rows
  expect_equal(number(x[["*M*"]][1:3]), unname(round(colMeans(d[rows]), 2)))
  expect_equal(x[["*M*"]][4:5], c("", ""))
  expect_equal(number(x$Mpg[4:5]), round(c(mean(d$mpg), sd(d$mpg)), 2))
  expect_equal(plain(apa_note(x))[1], plain(apa_note(x, collapse = " ")))
  expect_match(plain(apa_note(x)), "^\\*N\\* = 32\\.")
})

test_that("columns have the order given, and rows that of the data", {
  x <- apa_cor(d, columns = c("qsec", "hp"), summary_functions = NULL)
  expect_equal(names(x), c("Variable", "Qsec", "Hp"))
  expect_equal(x$Variable, c("Wt", "Disp", "Mpg"))
  x <- apa_cor(d, columns = "mpg", labels = c(mpg = "Fuel_economy", wt = "Weight"))
  expect_equal(names(x)[4], "Fuel economy")
  expect_equal(x$Variable[1], "Weight")
})

test_that("intervals are beside the correlations", {
  x <- apa_cor(d, columns = columns, show_ci = TRUE, ci = .9)
  expect_equal(names(x)[4:7], c("Mpg_*r*", "Mpg_90% CI", "Qsec_*r*", "Qsec_90% CI"))
  ci <- cor.test(d$hp, d$qsec, conf.level = .9)$conf.int
  shown <- strsplit(x[["Qsec_90% CI"]][2], ", ")[[1]]
  expect_equal(number(shown), round(as.numeric(ci), 2))
  expect_equal(x[["Mpg_90% CI"]][4:5], c("", ""))
  # Bounds are padded on the left
  expect_no_match(x[["Qsec_90% CI"]], "[\u2002-\u200a]\\]")
  expect_match(plain(apa_note(x)), "CI = confidence interval.", fixed = TRUE)
  expect_match(plain(apa_text(x, c("hp", "qsec"))), "90% CI")
  # (ci also reaches apa_text() for the other tables)
  expect_match(plain(apa_text(apa_cor(d, ci = .9), c("hp", "qsec"))), "90% CI")
  expect_error(apa_cor(d, show_ci = TRUE), "only for correlations between two sets")
})

test_that("tables with several columns of intervals can be displayed", {
  skip_on_cran()
  ft <- apa_flextable(apa_cor(d, columns = columns, show_ci = TRUE))
  expect_s3_class(ft, "flextable")
  expect_equal(sum(grepl("95% CI", unlist(ft$header$dataset), fixed = TRUE)), 2)
  # The same for models side by side
  fits <- list(A = lm(mpg ~ wt, d), B = lm(mpg ~ wt + hp, d))
  x <- apa_parameters(fits, models = "columns", predictor_parameters = c("Coefficient", "CI"))
  ft <- apa_flextable(x)
  expect_s3_class(ft, "flextable")
  expect_equal(sum(grepl("95% CI", unlist(ft$header$dataset), fixed = TRUE)), 2)
  # Columns of t with the df in their names
  x <- apa_format_columns(data.frame(`A_t(28)` = 2.123, `B_t(30)` = 1.5, check.names = FALSE))
  expect_length(x, 2)
})

test_that("p-values are adjusted for the correlations in the table", {
  x <- apa_cor(d, columns = columns, p_adjust = "holm")
  p <- vapply(columns, \(j) vapply(rows, \(i) cor.test(d[[i]], d[[j]])$p.value, numeric(1)), numeric(3))
  expect_equal(c(attr(x, "cortest")$p), stats::p.adjust(c(p), "holm"))
  expect_match(plain(apa_note(x)), "Holm's method")
  expect_error(apa_cor(d, columns = columns, p_adjust = "somers"), "must be one of")
})

test_that("partial correlations control for both sets", {
  x <- apa_cor(d, columns = columns, partial = TRUE)
  fit <- summary(lm(mpg ~ wt + hp + disp + qsec, data = d))$coefficients
  p <- attr(x, "cortest")$p
  expect_equal(unname(p[, "mpg"]), unname(fit[rows, "Pr(>|t|)"]))
  expect_match(plain(apa_note(x)), "controlling for all other variables in the table")
  expect_match(plain(apa_text(x, c("wt", "mpg"))), "(27)", fixed = TRUE)
})

test_that("output of correlation::correlation() has the same table", {
  x <- apa_cor(d, columns = columns)
  y <- apa_cor(correlation::correlation(d[rows], d[columns], p_adjust = "none"))
  expect_equal(as.data.frame(y), as.data.frame(x))
  expect_equal(apa_note(y), apa_note(x))
  # Among all of the variables, and then the columns are chosen
  y <- apa_cor(correlation::correlation(d, p_adjust = "none"), columns = columns)
  expect_equal(as.data.frame(y), as.data.frame(x))
  expect_error(apa_cor(correlation::correlation(d[rows], d[columns]), columns = "mpg"), "not used")
  expect_error(apa_cor(correlation::correlation(d[rows], d[c("wt", "mpg")])), "both sets")
  partial <- correlation::correlation(d[rows], d[columns], partial = TRUE)
  expect_error(apa_cor(partial), "partial")
})

test_that("bold replaces stars, and the note says so", {
  x <- apa_cor(d, columns = columns, bold_significant = TRUE)
  expect_match(x$Mpg[1:3], "**", fixed = TRUE)
  expect_no_match(x$Mpg, "^", fixed = TRUE)
  expect_match(plain(apa_note(x)), "are **bolded**", fixed = TRUE)
  x <- apa_cor(d, columns = columns, star_significant = FALSE)
  expect_no_match(x$Mpg[1:3], "*", fixed = TRUE)
  expect_equal(plain(apa_note(x)), "*N* = 32.")
})

test_that("missing values give a range of sample sizes", {
  m <- d
  m$wt[1:4] <- NA
  m$mpg[3:9] <- NA
  x <- apa_cor(m, columns = columns, summary_functions = c("n", "Range"))
  expect_match(plain(apa_note(x)), "*n* = 23\u201332 for each correlation.", fixed = TRUE)
  expect_equal(number(x[["*n*"]][1:3]), c(28, 32, 32))
  expect_equal(number(x$Mpg[4]), 25)
  expect_match(x$Mpg[5], "\u2013", fixed = TRUE)
})

test_that("apa_text() finds pairs of the two sets", {
  x <- apa_cor(d, columns = columns)
  expect_equal(apa_text(x, c("wt", "mpg")), apa_text(x, c("mpg", "wt")))
  expect_equal(apa_text(x, c("wt", "mpg")), apa_text(apa_cor(d), c("wt", "mpg")))
  expect_error(apa_text(x, c("wt", "hp")), "same set of variables")
})

test_that("Spearman correlations name themselves", {
  x <- apa_cor(d, columns = columns, method = "spearman", show_ci = TRUE)
  expect_equal(names(x)[4], "Mpg_&rho;")
  rho <- cor(d, method = "spearman")[rows, "mpg"]
  expect_equal(number(x[["Mpg_&rho;"]][1:3]), unname(round(rho, 2)))
  expect_match(plain(apa_note(x)), "Spearman")
})

test_that("unusable arguments give errors", {
  expect_error(apa_cor(d, columns = "zz"), "no variable named")
  expect_error(apa_cor(d, columns = 1), "names of variables")
  expect_error(apa_cor(d, columns = names(d)), "none are left")
  expect_error(apa_cor(transform(d, g = "a"), columns = "g"), "not numeric")
  expect_error(apa_cor(d, columns = "mpg", by = "hp"), "cannot have both")
  expect_error(apa_cor(list(d, d), columns = "mpg"), "cannot have both")
  expect_error(apa_cor(d, columns = "mpg", reliability = c(wt = .8)), "no diagonal")
  expect_error(apa_cor(d, y = d), "columns")
  expect_error(apa_cor(d, columns = columns, labels = c(mpg = "A", qsec = "A")), "different names")
})
