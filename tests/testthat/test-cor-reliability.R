cells <- function(tbl) {
  k <- sum(!is.na(suppressWarnings(as.integer(names(tbl)))))
  vapply(seq_len(k), \(i) trimws(gsub("\u2007|\u200a", "", tbl[[as.character(i)]][i])), character(1))
}
d <- mtcars[c("mpg", "wt", "hp")]

test_that("apa_cor() shows reliabilities on the diagonal", {
  tbl <- apa_cor(d, reliability = c(hp = .8, mpg = .876))
  # The closing parenthesis is in the star column
  expect_identical(cells(tbl), c("(.88", "\u2014", "(.80"))
  expect_identical(tbl$mpgapa7starcolumn[1], ")")
  expect_identical(tbl$hpapa7starcolumn[3], ")")
  expect_false(")" %in% tbl$wtapa7starcolumn)
  expect_match(apa_note(tbl), "Values in parentheses on the diagonal are reliability coefficients.", fixed = TRUE)
  # The correlations and stars are the same as without them
  plain <- apa_cor(d)
  expect_identical(tbl[["1"]][-1], plain[["1"]][-1])
  expect_identical(tbl$mpgapa7starcolumn[-1], plain$mpgapa7starcolumn[-1])
  expect_identical(apa_cor(d, reliability = c(mpg = NA)), plain)
})

test_that("without star columns, reliabilities line up with the correlations", {
  skip_if_not(font_available("Times New Roman"))
  for (args in list(list(bold_significant = TRUE), list(star_significant = FALSE))) {
    tbl <- do.call(apa_cor, c(list(d, reliability = c(mpg = .876)), args))
    expect_match(tbl[["1"]][1], "(.88)", fixed = TRUE)
    before <- sub("[.].*", "", gsub("**", "", tbl[["1"]], fixed = TRUE))
    widths <- md_text_width(before, the$font_family)
    expect_lt(diff(range(widths)), .1)
  }
})

test_that("digits applies to the reliabilities, and names can be those shown", {
  tbl <- apa_cor(d, digits = 3, labels = c(mpg = "Miles per gallon"), reliability = c("Miles per gallon" = .8768, wt = 1))
  expect_identical(cells(tbl), c("(.877", "(1.000", "\u2014"))
})

test_that("reliabilities can come from an apa_reliability() table", {
  skip_on_cran()
  skip_if_not_installed("psych")
  scales <- list(agree = c("A2", "A3", "A5"), con = c("C1", "C2", "C3"))
  scores <- data.frame(lapply(scales, \(x) rowMeans(psych::bfi[x])), age = psych::bfi$age)
  alpha <- vapply(scales, \(x) psych::alpha(na.omit(psych::bfi[x]), warnings = FALSE)$total$raw_alpha, numeric(1))
  for (level in c("items", "scales")) {
    rel <- apa_reliability(psych::bfi, scales = scales, level = level)
    tbl <- apa_cor(scores, reliability = rel)
    expect_identical(cells(tbl), c(paste0("(", sub("^0", "", sprintf("%.2f", alpha))), "\u2014"))
    expect_match(apa_note(tbl), "on the diagonal are Cronbach's &alpha;.", fixed = TRUE)
  }
  tbl <- apa_cor(scores, reliability = rel, reliability_coefficient = "omega")
  expect_identical(cells(tbl)[1:2], paste0("(", trimws(rel[["*&omega;*~total~"]])))
  expect_match(apa_note(tbl), "McDonald's &omega;~total~ (McDonald, 1999) from a one-factor model.", fixed = TRUE)
  # Scales that are not correlated
  expect_warning(tbl <- apa_cor(scores[-1], reliability = rel), "agree")
  expect_identical(cells(tbl)[2], "\u2014")
  expect_error(
    apa_cor(scores, reliability = apa_reliability(psych::bfi, scales = scales, omega = FALSE), reliability_coefficient = "omega"),
    "no \"omega\""
  )
})

test_that("reliabilities that cannot be placed give errors that name apa_cor()", {
  expect_error(apa_cor(d, reliability = c(.8, .9, .7)), "named by the variables")
  expect_error(apa_cor(d, reliability = c(mpg = "high")), "numeric")
  expect_error(apa_cor(d, reliability = c(weight = .8)), "not in the table")
  expect_error(apa_cor(d, reliability = c(mpg = 87)), "above 1")
  expect_error(apa_cor(d, reliability = c(mpg = .8, mpg = .9)), "more than one")
  expect_error(apa_cor(d, reliability = c(mpg = .8, Mpg = .9)), "more than one")
  expect_error(apa_cor(d, reliability = c(mpg = .8), reliability_coefficient = 1), "reliability_coefficient")
  e <- rlang::catch_cnd(apa_cor(d, reliability = c(weight = .8)), "error")
  expect_identical(rlang::call_name(e$call), "apa_cor")
})

test_that("the note uses your own words for the reliabilities", {
  tbl <- apa_cor(d, reliability = c(mpg = .8), reliability_coefficient = "test-retest correlations")
  expect_match(apa_note(tbl), "on the diagonal are test-retest correlations.", fixed = TRUE)
  tbl <- apa_cor(d, reliability = c(mpg = .8), reliability_coefficient = "omega")
  expect_match(apa_note(tbl), "are McDonald's &omega;.", fixed = TRUE)
})

test_that("output of correlation::correlation() can have reliabilities", {
  tbl <- apa_cor(correlation::correlation(d), reliability = c(wt = .9))
  expect_identical(cells(tbl), c("\u2014", "(.90", "\u2014"))
})

test_that("several empty star columns can be removed", {
  d2 <- data.frame(a = c(1, 2, 3, 4, 5), b = c(2, 1, 4, 3, 6), e = c(1, -1, 1, -1, 1))
  d2 <- cbind(d2, mtcars[1:5, "wt", drop = FALSE])
  star_columns <- function(x) sum(endsWith(names(x), "apa7starcolumn"))
  expect_identical(star_columns(apa_cor(d2, alpha = 1e-10, keep_empty_star_columns = FALSE)), 0L)
  expect_identical(star_columns(apa_cor(mtcars[c("mpg", "wt", "qsec")], keep_empty_star_columns = FALSE)), 1L)
  # A column with a reliability is not empty
  tbl <- apa_cor(d2, alpha = 1e-10, keep_empty_star_columns = FALSE, reliability = c(b = .8))
  expect_identical(star_columns(tbl), 1L)
})
