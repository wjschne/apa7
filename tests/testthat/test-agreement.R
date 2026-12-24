# Six targets rated by four judges (Shrout & Fleiss, 1979, Table 2)
shrout_fleiss <- as.data.frame(matrix(
  c(9, 2, 5, 8, 6, 1, 3, 2, 8, 4, 6, 8, 7, 1, 2, 6, 10, 5, 6, 9, 6, 2, 4, 7),
  ncol = 4,
  byrow = TRUE
))

size_levels <- c("low", "medium", "high")
rater_1 <- c("low", "medium", "high", "low", "high", "medium", "low", "high", "medium", "low")
rater_2 <- c("low", "high", "high", "low", "medium", "medium", "medium", "high", "medium", "low")
sizes <- function(x) factor(x, levels = size_levels, ordered = TRUE)

# Weighted kappa from its definition
kappa_by_hand <- function(x, y, levels, power = NULL) {
  p <- table(factor(x, levels), factor(y, levels)) / length(x)
  e <- outer(rowSums(p), colSums(p))
  distance <- abs(outer(seq_along(levels), seq_along(levels), "-"))
  w <- if (is.null(power)) distance > 0 else distance^power
  1 - sum(w * p) / sum(w * e)
}

squish <- function(x) gsub("[[:space:]\u00A0\u2000-\u200B]", "", x)
# Notes and text have non-breaking spaces
note_of <- function(...) gsub("\u00A0", " ", apa_note(...))
text_of <- function(...) gsub("\u00A0", " ", apa_text(...))

test_that("ICCs are those of Shrout and Fleiss (1979)", {
  published <- c(
    oneway_single = ".17", oneway_average = ".44",
    agreement_single = ".29", agreement_average = ".62",
    consistency_single = ".71", consistency_average = ".91"
  )
  for (kind in names(published)) {
    parts <- strsplit(kind, "_")[[1]]
    tbl <- apa_agreement(shrout_fleiss, icc = parts[1], unit = parts[2])
    expect_named(tbl, c("Variable", "ICC", "95% CI"))
    expect_identical(squish(tbl$ICC), published[[kind]], label = kind)
  }
})

test_that("the interval of the ICC for agreement is McGraw and Wong's (1996)", {
  x <- as.matrix(shrout_fleiss)
  n <- nrow(x)
  k <- ncol(x)
  msr <- k * var(rowMeans(x))
  msc <- n * var(colMeans(x))
  mse <- (sum((x - mean(x))^2) - (n - 1) * msr - (k - 1) * msc) / ((n - 1) * (k - 1))
  icc <- (msr - mse) / (msr + (k - 1) * mse + k * (msc - mse) / n)
  a <- k * icc / (n * (1 - icc))
  b <- 1 + k * icc * (n - 1) / (n * (1 - icc))
  v <- (a * msc + b * mse)^2 / ((a * msc)^2 / (k - 1) + (b * mse)^2 / ((n - 1) * (k - 1)))
  for (ci in c(.95, .90)) {
    f_low <- qf(1 - (1 - ci) / 2, n - 1, v)
    f_high <- qf(1 - (1 - ci) / 2, v, n - 1)
    low <- n * (msr - f_low * mse) / (f_low * (k * msc + (k * n - k - n) * mse) + n * msr)
    high <- n * (f_high * msr - mse) / (k * msc + (k * n - k - n) * mse + n * f_high * msr)
    r <- agreement_icc(agreement_ratings(shrout_fleiss, "x", "auto", "auto"), "agreement", "single", ci)
    expect_equal(c(r$estimate, r$low, r$high), c(icc, low, high))
  }
  expect_named(apa_agreement(shrout_fleiss, ci = .90), c("Variable", "ICC", "90% CI"))
})

test_that("negative ICCs are not replaced by 0", {
  withr::local_seed(1)
  noise <- as.data.frame(matrix(rnorm(40), 10))
  r <- agreement_icc(agreement_ratings(noise, "x", "auto", "auto"), "agreement", "single", .95)
  expect_lt(r$estimate, 0)
})

test_that("Cohen's kappa equals its definition, in any order of the categories", {
  d <- data.frame(a = rater_1, b = rater_2, oa = sizes(rater_1), ob = sizes(rater_2))
  kappa <- function(vars, weights) {
    agreement_cohen(agreement_ratings(d[vars], "x", "auto", weights), .95)
  }
  expect_equal(kappa(c("a", "b"), "auto")$estimate, kappa_by_hand(rater_1, rater_2, size_levels))
  expect_equal(kappa(c("oa", "ob"), "none")$estimate, kappa_by_hand(rater_1, rater_2, size_levels))
  expect_equal(kappa(c("oa", "ob"), "linear")$estimate, kappa_by_hand(rater_1, rater_2, size_levels, 1))
  # (alphabetical order would give .31)
  expect_equal(kappa(c("oa", "ob"), "auto")$estimate, kappa_by_hand(rater_1, rater_2, size_levels, 2))
  expect_equal(kappa(c("a", "b"), "auto")$percent, .7)

  # Fleiss, Cohen, and Everitt's (1969) standard error of unweighted kappa
  p <- table(rater_1, rater_2) / 10
  k <- kappa_by_hand(rater_1, rater_2, size_levels)
  pe <- sum(rowSums(p) * colSums(p))
  r <- rowSums(p)
  cc <- colSums(p)
  a <- sum(diag(p) * (1 - (r + cc) * (1 - k))^2)
  off <- outer(cc, r, "+")^2
  diag(off) <- 0
  se <- sqrt((a + (1 - k)^2 * sum(p * off) - (k - pe * (1 - k))^2) / (10 * (1 - pe)^2))
  found <- kappa(c("a", "b"), "auto")
  expect_equal(c(found$low, found$high), k + c(-1, 1) * qnorm(.975) * se, tolerance = 1e-5)
})

test_that("numbers can be categories, whose distances count in weights", {
  d <- data.frame(a = c(1, 2, 4, 1, 2, 4, 4, 1), b = c(1, 2, 4, 2, 2, 1, 4, 1))
  expect_named(apa_agreement(d), c("Variable", "ICC", "95% CI"))
  expect_named(apa_agreement(d, statistic = "kappa"), c("Variable", "Agreement", "&kappa;", "95% CI"))
  linear <- agreement_cohen(agreement_ratings(d, "x", "kappa", "linear"), .95)
  expect_equal(linear$estimate, kappa_by_hand(d$a, d$b, 1:4, 1))
  # Not weighted unless asked for
  expect_equal(
    agreement_cohen(agreement_ratings(d, "x", "kappa", "auto"), .95)$estimate,
    kappa_by_hand(d$a, d$b, 1:4)
  )
  expect_error(apa_agreement(d + .5, statistic = "kappa", weights = "linear"), "no order")
})

test_that("Fleiss' kappa and its interval equal irrCAC's", {
  # Ten cases rated by 14 raters; values of irrCAC::fleiss.kappa.raw() 1.4
  counts <- matrix(
    c(
      0, 0, 0, 0, 14, 0, 2, 6, 4, 2, 0, 0, 3, 5, 6, 0, 3, 9, 2, 0, 2, 2, 8, 1, 1,
      7, 7, 0, 0, 0, 3, 2, 6, 3, 0, 2, 5, 3, 2, 2, 6, 5, 2, 1, 0, 0, 2, 2, 3, 7
    ),
    ncol = 5,
    byrow = TRUE
  )
  d <- as.data.frame(t(apply(counts, 1, \(z) rep(letters[1:5], z))))
  r <- agreement_fleiss(agreement_ratings(d, "x", "auto", "auto"), .95)
  expect_equal(round(c(r$percent, r$estimate), 5), c(.37802, .20993))
  expect_equal(r$estimate - r$low, qt(.975, 9) * .09237, tolerance = 1e-3)
  expect_identical(squish(apa_agreement(d)$Agreement), "38%")
})

test_that("undefined values are dashes and intervals without width are left out", {
  d <- data.frame(
    c1 = "x", c2 = "x", n1 = 3, n2 = 3, p1 = rater_1, p2 = rater_1,
    o1 = "low", o2 = rater_2, f1 = "x", f2 = "x", f3 = "x", q1 = 1:10, q2 = 1:10
  )
  tbl <- apa_agreement(d, list(
    Same = c(c1, c2), Numbers = c(n1, n2), Perfect = c(p1, p2), One = c(o1, o2),
    Three = c(f1, f2, f3), Equal = c(q1, q2)
  ))
  expect_identical(squish(tbl$`&kappa;`), c("\u2014", "", "1.00", ".00", "\u2014", ""))
  expect_identical(squish(tbl$ICC), c("", "\u2014", "", "", "", "1.00"))
  expect_identical(tbl$`95% CI`, rep("", 6))
  note <- note_of(tbl)
  expect_match(note, "A dash means that &kappa; or the ICC is undefined", fixed = TRUE)
  expect_match(note, "for Perfect and One, because the standard error is 0. No confidence interval is shown for Equal, because the interval", fixed = TRUE)
  expect_no_match(note, "CI = ", fixed = TRUE)
  expect_error(text_of(tbl, "Same"), "no result named")
  expect_identical(squish(text_of(tbl, "Perfect")), "&kappa;=1.00")
})

test_that("limits stay within the range of kappa", {
  d <- data.frame(a = sizes(rater_1), b = sizes(rater_2))
  expect_match(apa_agreement(d)$`95% CI`, "1.00]", fixed = TRUE)
})

test_that("cases that a rater skipped are left out of that variable only", {
  d <- data.frame(a = rater_1, b = rater_2, n1 = c(1:9, NA), n2 = c(2:10, 3))
  tbl <- apa_agreement(d, list(Size = c(a, b), Score = c(n1, n2)))
  expect_match(note_of(tbl), "every rater (Size: *n* = 10; Score: *n* = 9).", fixed = TRUE)
  expect_match(
    note_of(apa_agreement(d["Score" != names(d)], list(Score = c(n1, n2)))),
    "*N* = 9 cases with ratings from every rater.",
    fixed = TRUE
  )
  expect_error(apa_agreement(data.frame(a = c(1, NA), b = c(1, 2))), "at least 2 cases")
})

test_that("notes name the statistics, raters, and cases", {
  d <- data.frame(
    a = rater_1, b = rater_2, o1 = sizes(rater_1), o2 = sizes(rater_2), o3 = sizes(rev(rater_1)),
    n1 = 1:10, n2 = c(2:10, 3)
  )
  one <- note_of(apa_agreement(d, list(Size = c(a, b))), collapse = NULL)
  expect_match(one[1], "Cohen's &kappa; (Cohen, 1960).", fixed = TRUE)
  expect_true("*N* = 10 cases." %in% one)
  expect_true("Each case was rated by 2 raters." %in% one)

  several <- note_of(apa_agreement(d, list(Size = c(a, b), Ordered = c(o1, o2), Three = c(o1, o2, o3), Score = c(n1, n2))))
  expect_match(several, "Cohen's &kappa; (Cohen, 1960) for Size; weighted &kappa; with quadratic weights (Cohen, 1968) for Ordered; Fleiss' &kappa; (Fleiss, 1971) for Three.", fixed = TRUE)
  expect_match(several, "The order of the categories of Three is ignored.", fixed = TRUE)
  expect_match(several, "(Fleiss et al., 1969; Gwet, 2008)", fixed = TRUE)
  expect_match(several, "or, with more raters, the percentage of pairs", fixed = TRUE)
  expect_match(several, "varied (Size: 2; Ordered: 2; Three: 3; Score: 2).", fixed = TRUE)
  expect_match(note_of(apa_agreement(d, list(O = c(o1, o2)), weights = "linear")), "linear weights", fixed = TRUE)
  expect_match(note_of(apa_agreement(d, list(O = c(o1, o2)), weights = "none")), "order of the categories of O is ignored", fixed = TRUE)
  expect_match(note_of(apa_agreement(d, list(O = c(o1, o2, o3)))), "percentage of pairs of raters who chose", fixed = TRUE)

  icc <- function(...) note_of(apa_agreement(d, list(Score = c(n1, n2)), ...))
  expect_match(icc(), "absolute agreement of single ratings in a two-way random-effects model, ICC(2,1) (McGraw", fixed = TRUE)
  expect_match(icc(icc = "consistency"), "consistency of single ratings in a two-way mixed-effects model, ICC(3,1)", fixed = TRUE)
  expect_match(icc(icc = "oneway", unit = "average"), "absolute agreement of the mean of the raters' ratings in a one-way random-effects model, ICC(1,*k*)", fixed = TRUE)
})

test_that("note sentences can be left out", {
  tbl <- apa_agreement(data.frame(a = rater_1, b = rater_2))
  expect_no_match(note_of(tbl, exclude = "n"), "*N*", fixed = TRUE)
  expect_no_match(note_of(tbl, exclude = "abbreviations"), "CI = ", fixed = TRUE)
  expect_match(note_of(tbl, exclude = "citations"), "Cohen's &kappa;.", fixed = TRUE)
  expect_identical(note_of(tbl, exclude = c("methods", "abbreviations")), "*N* = 10 cases.")
})

test_that("results can be written in text", {
  d <- data.frame(a = rater_1, b = rater_2, n1 = 1:10, n2 = c(2:10, 3))
  tbl <- apa_agreement(d, list(group_size = c(a, b), Score = c(n1, n2)))
  expect_identical(text_of(tbl, "group_size"), "&kappa; = .55, 95% CI [.14, .97]")
  expect_identical(text_of(tbl, "Group size"), text_of(tbl, "group_size"))
  expect_match(text_of(tbl, "Score"), "^ICC = [.][0-9]{2}, 95% CI \\[")
  expect_match(text_of(tbl, "group_size", "Agreement"), "agreement = 70%", fixed = TRUE)
  expect_match(text_of(tbl, "group_size", "CI"), "95% CI for &kappa; [.14, .97]", fixed = TRUE)
  expect_error(text_of(tbl, "Score", "kappa"), "no statistic")
})

test_that("labels, names, and columns can be changed", {
  d <- data.frame(a = rater_1, b = rater_2)
  ratings <- list(group_size = c("a", "b"))
  expect_identical(apa_agreement(d, ratings)$Variable, "Group size")
  expect_identical(apa_agreement(d, ratings, format_variable_names = FALSE)$Variable, "group_size")
  expect_identical(apa_agreement(d, ratings, labels = c(group_size = "Size of group"))$Variable, "Size of group")
  tbl <- apa_agreement(d, ratings, percent = FALSE, digits = 3)
  expect_named(tbl, c("Variable", "&kappa;", "95% CI"))
  expect_identical(squish(tbl$`&kappa;`), ".552")
  expect_no_match(note_of(tbl), "percentage", fixed = TRUE)
  expect_s3_class(apa_flextable(tbl, note = TRUE), "flextable")
})

test_that("ratings that cannot be compared give errors", {
  d <- data.frame(
    a = rater_1, b = rater_2, n = 1:10, o1 = sizes(rater_1), o2 = sizes(rater_2),
    o3 = factor(rater_1, levels = rev(size_levels), ordered = TRUE)
  )
  d$date <- as.Date("2026-01-01") + 1:10
  expect_error(apa_agreement(1:3), "must be a data frame")
  expect_error(apa_agreement(d, c("a", "b")), "named list of columns")
  expect_error(apa_agreement(d, list(X = a)), "at least 2 raters")
  expect_error(apa_agreement(d, list(X = c(a, n))), "same type")
  expect_error(apa_agreement(d, list(X = c(a, date))), "must be numbers, factors")
  expect_error(apa_agreement(d, list(X = c(a, b)), statistic = "icc"), "needs numeric ratings")
  expect_error(apa_agreement(d, list(X = c(a, b)), weights = "linear"), "no order")
  expect_error(apa_agreement(d, list(X = c(o1, o2, a)), weights = "none"), "same levels")
  expect_error(apa_agreement(d, list(X = c(o1, o3))), "same levels")
  expect_error(apa_agreement(d, list(X = c(o1, o2, o1))), NA)
  d$o4 <- d$o1
  expect_error(apa_agreement(d, list(X = c(o1, o2, o4)), weights = "linear"), "3 raters")
  expect_error(apa_agreement(d, list(X = c(a, b)), ci = 95), "between 0 and 1")
  e <- tryCatch(apa_agreement(d, list(X = c(a, n))), error = identity)
  expect_identical(rlang::call_name(e$call), "apa_agreement")
})

test_that("agreement that is not perfect is not rounded to 100%", {
  a <- rep(c("x", "y", "z"), 100)
  b <- replace(a, 1, "y")
  tbl <- apa_agreement(data.frame(a, b))
  expect_match(tbl$Agreement, "&gt;99%", fixed = TRUE)
  expect_match(apa_text(tbl, statistics = "Agreement"), "&gt;99%", fixed = TRUE)
  expect_match(apa_agreement(data.frame(a, b = a))$Agreement, "100%", fixed = TRUE)
  expect_equal(agreement_percent(c(.001, 0, NA), c("0", "0", NA)), c("&lt;1%", "0%", "NA%"))
})

test_that("an ICC without an interval does not blame a standard error", {
  skip_if_not_installed("psych")
  note <- apa_note(apa_agreement(data.frame(a = 1:4, b = 4:1), statistic = "icc"))
  expect_match(note, "because the interval of the ICC cannot be computed", fixed = TRUE)
  expect_no_match(note, "standard error", fixed = TRUE)
})

test_that("decimal categories that differ only by rounding error are the same", {
  tbl <- apa_agreement(data.frame(a = c(.1 + .2, .5, 1), b = c(.3, .5, 1)), statistic = "kappa")
  expect_match(tbl$Agreement, "100%", fixed = TRUE)
})
