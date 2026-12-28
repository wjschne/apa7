strip <- function(x) trimws(x, whitespace = "[\\h\\v]")

mlm_fit <- function() lm(cbind(mpg, qsec) ~ wt + hp, data = mtcars)

test_that("multivariate models show each outcome's coefficients under a heading", {
  skip_on_cran()
  tbl <- apa_parameters(mlm_fit())
  expect_s3_class(tbl, "apa7_tbl")
  expect_equal(
    strip(tbl$Variable),
    c("Mpg", "Constant", "Wt", "Hp", "Qsec", "Constant", "Wt", "Hp")
  )
  expect_equal(colnames(tbl), c("Variable", "*B*", "*SE*", "&beta;", "*t*(29)", "*p*"))
  # The coefficients of each outcome's own regression
  single <- apa_parameters(lm(qsec ~ wt + hp, data = mtcars))
  expect_equal(tbl[6:8, -1], single[, -1], ignore_attr = TRUE)
  # Values are padded to align across outcomes
  single_mpg <- apa_parameters(lm(mpg ~ wt + hp, data = mtcars))
  expect_equal(
    lapply(tbl[2:4, -1], strip),
    lapply(single_mpg[, -1], strip),
    ignore_attr = TRUE
  )
})

test_that("multivariate models can show outcomes side by side", {
  skip_on_cran()
  tbl <- apa_parameters(mlm_fit(), outcomes = "columns")
  expect_equal(strip(tbl$Variable), c("Constant", "Wt", "Hp"))
  expect_true(all(c("Mpg_*B*", "Qsec_*B*", "Qsec_&beta;") %in% colnames(tbl)))
  expect_equal(
    tbl[["Qsec_*B*"]],
    apa_parameters(lm(qsec ~ wt + hp, data = mtcars))[["*B*"]]
  )
  expect_s3_class(apa_flextable(tbl), "flextable")
})

test_that("standardized coefficients match those of each outcome's lm()", {
  skip_if_not_installed("carData")
  d <- carData::Baumann
  fit <- lm(cbind(post.test.1, post.test.3) ~ group + pretest.1, data = d)
  std <- apa7:::mlm_std_coefficients(fit)
  for (y in c("post.test.1", "post.test.3")) {
    expected <- parameters::standardise_parameters(
      stats::lm(stats::reformulate(c("group", "pretest.1"), y), data = d),
      method = "basic"
    )
    mine <- std[std$Response == y, ]
    # The constant's beta is left blank (FMT-10); the others match
    expect_true(is.na(mine$Std_Coefficient[mine$Parameter == "(Intercept)"]))
    expect_equal(
      mine$Std_Coefficient[mine$Parameter != "(Intercept)"],
      expected$Std_Coefficient[expected$Parameter != "(Intercept)"],
      label = y
    )
  }
})

test_that("the note says the coefficients are from separate regressions", {
  note <- apa_note(apa_parameters(mlm_fit()))
  expect_match(
    note,
    "Coefficients are from separate regressions of Mpg and Qsec on the same predictors, so their tests do not take the correlations among the outcomes into account. *N*\u00A0=\u00A032.",
    fixed = TRUE
  )
  expect_match(note, "&beta;\u00A0=\u00A0standardized coefficient", fixed = TRUE)
})

test_that("names with spaces and matrix outcomes work", {
  d <- mtcars
  d$`Car Weight` <- d$wt
  tbl <- apa_parameters(lm(cbind(mpg, qsec) ~ `Car Weight`, data = d))
  expect_true("Car Weight" %in% strip(tbl$Variable))
  y <- as.matrix(mtcars[c("mpg", "qsec")])
  tbl <- apa_parameters(lm(y ~ wt, data = mtcars))
  expect_equal(strip(tbl$Variable)[c(1, 4)], c("Mpg", "Qsec"))
})

test_that("multivariate performance has a row for each outcome", {
  fit <- mlm_fit()
  tbl <- apa_performance(fit)
  expect_equal(tbl$Outcome, c("Mpg", "Qsec"))
  expect_equal(colnames(tbl), c("Outcome", "*R*^2^", "adj*R*^2^", "&sigma;~*e*~"))
  s <- summary(fit)
  expect_equal(
    tbl$`*R*^2^`,
    sub("^0", "", sprintf("%.2f", c(s[[1]]$r.squared, s[[2]]$r.squared)))
  )
  all <- apa_performance(fit, metrics = "all")
  expect_true(all(c("*F*", "*df*~1~", "*df*~2~", "*p*") %in% colnames(all)))
  expect_equal(strip(all$`*F*`), sprintf("%.2f", c(s[[1]]$fstatistic[1], s[[2]]$fstatistic[1])))
  # The call's labels name the outcomes (FMT-9), over the default labels
  old <- apa7_defaults(labels = c(mpg = "Miles per gallon", qsec = "Quarter-mile time"))
  withr::defer(do.call(apa7_defaults, old))
  expect_equal(apa_performance(fit)$Outcome, c("Miles per gallon", "Quarter-mile time"))
  expect_equal(
    apa_performance(fit, labels = c(qsec = "Quarter mile (s)"))$Outcome,
    c("Miles per gallon", "Quarter mile (s)")
  )
})

test_that("lists of multivariate models are compared with Pillai's trace", {
  skip_on_cran()
  d <- carData::Baumann
  null <- lm(cbind(post.test.1, post.test.2, post.test.3) ~ 1, data = d)
  m1 <- lm(cbind(post.test.1, post.test.2, post.test.3) ~ pretest.1, data = d)
  m2 <- lm(cbind(post.test.1, post.test.2, post.test.3) ~ pretest.1 + group, data = d)
  first <- as.data.frame(anova(null, m1))[2, ]
  second <- as.data.frame(anova(m1, m2))[2, ]

  # Rows: a starred F row for each model, the first against a constant
  tbl <- apa_parameters(list(m1, m2))
  f_rows <- tbl[startsWith(tbl$Variable, "*F*("), ]
  expect_equal(f_rows$Variable, c(
    paste0("*F*(", first[["num Df"]], ", ", first[["den Df"]], ")"),
    paste0("*F*(", second[["num Df"]], ", ", second[["den Df"]], ")")
  ))
  expect_equal(
    as.numeric(regmatches(f_rows[["*B*"]], regexpr("[0-9]+[.][0-9]+", f_rows[["*B*"]]))),
    round(c(first[["approx F"]], second[["approx F"]]), 2)
  )
  expect_match(apa_note(tbl), "approximate *F* of Pillai's trace (Pillai, 1955), a multivariate test of the change", fixed = TRUE)
  # The outcomes' note is given once
  expect_equal(lengths(regmatches(apa_note(tbl), gregexpr("separate regressions", apa_note(tbl)))), 1)

  # Comparison: Pillai's trace with its approximate F test
  comparison <- apa_performance_comparison(m1, m2)
  expect_equal(colnames(comparison), c("Model", "*V*", "*F*", "*df*", "*p*"))
  expect_equal(trimws(comparison$`*V*`[2]), sprintf("%.2f", second$Pillai))
  expect_equal(comparison$`*df*`[2], "(6, 122)")

  # Columns: Pillai's trace on each model's heading row
  columns <- apa_parameters(list(m1, m2), performance_layout = "columns")
  expect_true("*V*" %in% colnames(columns))

  # Lists that mix multivariate and other models
  expect_error(apa_parameters(list(m1, lm(post.test.1 ~ pretest.1, data = d))), "mix multivariate")
  expect_error(apa_performance_comparison(m1, lm(post.test.1 ~ pretest.1, data = d)), "mix multivariate")
})

test_that("manova models still get the MANOVA table", {
  fit <- manova(cbind(mpg, qsec) ~ factor(cyl), data = mtcars)
  expect_true("*V*" %in% colnames(apa_parameters(fit)))
})
