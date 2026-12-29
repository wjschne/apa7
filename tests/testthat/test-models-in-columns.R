mileage <- lm(mpg ~ wt + hp, mtcars)
speed <- lm(qsec ~ wt + cyl, mtcars)
blank <- \(x) trimws(x) == ""

test_that("models go side by side, with a row for each parameter", {
  skip_on_cran()
  tbl <- apa_parameters(list(Mileage = mileage, Speed = speed), models = "columns")
  expect_s3_class(tbl, "apa7_tbl")
  expect_identical(
    colnames(tbl),
    c("Variable", paste0("Mileage_", c("*B*", "*SE*", "*p*")), paste0("Speed_", c("*B*", "*SE*", "*p*")))
  )
  # A predictor that one model lacks goes where the other has it
  expect_identical(tbl$Variable, c("Constant", "Wt", "Hp", "Cyl", "*R*^2^"))
  expect_identical(blank(tbl[["Mileage_*B*"]]), c(FALSE, FALSE, FALSE, TRUE, FALSE))
  expect_identical(blank(tbl[["Speed_*B*"]]), c(FALSE, FALSE, TRUE, FALSE, FALSE))
  expect_equal(
    as.numeric(sub("\u2212", "-", trimws(tbl[["Speed_*B*"]][c(1, 2, 4)], whitespace = "[\\h\\v]"))),
    unname(round(coef(speed), 2))
  )
  expect_match(tbl[["Speed_*B*"]][5], ".56", fixed = TRUE)
  expect_match(apa_note(tbl), "different outcomes", fixed = TRUE)
  expect_identical(
    apa_text(tbl, c("Speed", "wt")),
    apa_text(apa_parameters(list(Mileage = mileage, Speed = speed)), c("Speed", "wt"))
  )
  expect_s3_class(apa_flextable(tbl), "flextable")
})

test_that("nested models side by side have tests, and their degrees of freedom", {
  skip_on_cran()
  small <- lm(mpg ~ wt, mtcars)
  tbl <- apa_parameters(list(small, mileage), models = "columns")
  expect_identical(tbl$Variable, c("Constant", "Wt", "Hp", "*R*^2^", "&Delta;*R*^2^", "*F*", "*df*"))
  expect_identical(tbl[["Model 1_*B*"]][7], "1, 30")
  expect_identical(tbl[["Model 2_*B*"]][7], "1, 29")
  expect_match(tbl[["Model 2_*B*"]][6], "12.38^", fixed = TRUE)
  expect_match(apa_note(tbl), "*F*\u00a0=\u00a0test of the change", fixed = TRUE)
  # Tests with the same degrees of freedom keep them in the label
  logistic <- list(glm(am ~ wt, binomial, mtcars), glm(am ~ wt + hp, binomial, mtcars))
  expect_true("*&chi;*^2^(1)" %in% apa_parameters(logistic, models = "columns")$Variable)
})

test_that("rows with the same label under different headings stay apart", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  tbl <- apa_parameters(
    list(
      lme4::lmer(Reaction ~ 1 + (1 | Subject), lme4::sleepstudy),
      lme4::lmer(Reaction ~ Days + (Days | Subject), lme4::sleepstudy)
    ),
    models = "columns"
  )
  labels <- trimws(tbl$Variable, whitespace = "[\\h\\v]")
  expect_identical(sum(labels == "Constant"), 2L)
  expect_identical(sum(labels == "Days"), 2L)
  expect_lt(match("Days", labels), match("Subject", labels))
  # The columns left out by default
  expect_false(any(grepl("*t*", colnames(tbl), fixed = TRUE)))
})

test_that("columns, labels, names, and layouts can be chosen", {
  fits <- list(a_b = mileage, `Model 2` = speed)
  tbl <- apa_parameters(
    fits,
    models = "columns",
    predictor_parameters = c("Coefficient", "t", "CI"),
    labels = c(wt = "Car weight"),
    performance_parameters = NA
  )
  # (An underscore in a name would make another spanner, TAB-1)
  expect_identical(colnames(tbl)[2:4], paste0("a b_", c("*B*", "*t*", "95% CI")))
  expect_identical(tbl$Variable, c("Constant", "Car weight", "Hp", "Cyl"))
  expect_error(apa_parameters(fits, models = "columns", performance_layout = "columns"), "does not work with")
  expect_error(apa_parameters(fits, models = "wide"), "should be one of")
})

test_that("the estimate and its standard error can be in one cell", {
  skip_on_cran()
  tbl <- apa_parameters(mileage, predictor_parameters = c("Coefficient_SE", "p"))
  expect_identical(colnames(tbl), c("Variable", "*B* (*SE*)", "*p*"))
  expect_identical(
    gsub("[\\h\\v]", "", tbl[["*B* (*SE*)"]], perl = TRUE),
    c("37.23(1.60)", "\u22123.88(0.63)", "\u22120.03(0.01)")
  )
  expect_no_match(apa_note(tbl), "\u2264", fixed = TRUE)
  # Stars go after the estimate, and the note explains them
  for (starred in c("Coefficient", "Coefficient_SE")) {
    x <- apa_parameters(mileage, predictor_parameters = "Coefficient_SE", starred = starred)
    expect_match(x[[2]][3], "0.03^\\*\\*^", fixed = TRUE)
    expect_match(x[[2]][3], "(0.01)", fixed = TRUE)
    expect_match(apa_note(x), "\u2264", fixed = TRUE)
  }
  bold <- apa_parameters(mileage, predictor_parameters = "Coefficient_SE", bolded = "Coefficient")
  expect_match(bold[[2]], "^\\*\\*.*\\)\\*\\*$")
  # In lists, too
  bold <- apa_parameters(list(mileage, speed), predictor_parameters = "Coefficient_SE", bolded = "Coefficient")
  expect_match(bold[["*B* (*SE*)"]][2:4], "^\\*\\*.*\\)\\*\\*$")
})

test_that("the estimate and its confidence interval can be in one cell", {
  skip_on_cran()
  cells <- \(x) gsub("[\\h\\v]", "", x, perl = TRUE)
  tbl <- apa_parameters(mileage, predictor_parameters = c("Coefficient_CI", "p"), ci = .9)
  expect_identical(colnames(tbl), c("Variable", "*B* [90% CI]", "*p*"))
  apart <- apa_parameters(mileage, predictor_parameters = c("Coefficient", "CI"), ci = .9)
  expect_identical(cells(tbl[[2]]), cells(paste0(apart[["*B*"]], apart[["90% CI"]])))
  expect_match(apa_note(tbl), "CI\\h=\\hconfidence\\hinterval", perl = TRUE)
  marked <- apa_parameters(mileage, predictor_parameters = "Coefficient_CI", starred = "Coefficient", bolded = "Coefficient")
  expect_match(marked[[2]], "^\\*\\*.*\\^\\h+\\[.*\\]\\*\\*$", perl = TRUE)
  expect_match(apa_note(marked), "\u2264", fixed = TRUE)
  # The intervals come right after the estimates, although an F below them has
  # stars
  tbl <- apa_parameters(list(mileage, speed), predictor_parameters = "Coefficient_CI")
  x <- grep("[", tbl[["*B* [95% CI]"]], fixed = TRUE, value = TRUE)
  expect_length(x, 6)
  expect_match(x, "[0-9] \\[")
})

test_that("standardized estimates are shown with their own standard errors and intervals", {
  skip_on_cran()
  skip_if_not_installed("lavaan")
  fit <- lavaan::sem("mpg ~ wt + hp", mtcars)
  tbl <- apa_parameters(
    fit,
    predictor_parameters = c("Std_Coefficient", "SE", "Coefficient_SE", "CI", "Coefficient_CI"),
    starred = "Coefficient", bolded = "Coefficient", variances = TRUE
  )
  expect_true(all(c("&beta; (*SE*)", "&beta; [95% CI]") %in% colnames(tbl)))
  cells <- \(x) gsub("[\\h\\v*^\\\\]", "", x, perl = TRUE)
  tested <- cells(tbl[["*SE*"]]) != ""
  expect_identical(cells(tbl[["&beta; (*SE*)"]])[tested], cells(paste0(tbl[["&beta;"]], "(", tbl[["*SE*"]], ")"))[tested])
  expect_identical(cells(tbl[["&beta; [95% CI]"]])[tested], cells(paste0(tbl[["&beta;"]], tbl[["95% CI"]]))[tested])
  # Estimates without a test are not bold
  expect_no_match(unlist(tbl), "NA", fixed = TRUE)
  expect_match(apa_note(tbl), "\u2264", fixed = TRUE)
})

test_that("an equivalence test does not repeat the interval in the cell of the estimate", {
  tbl <- apa_parameters(mileage, predictor_parameters = c("Coefficient_CI", "p"), equivalence = list(wt = 1))
  expect_identical(colnames(tbl), c("Variable", "*B* [90% CI]", "*p*", "*p*~equiv~"))
})

test_that("the header of the combined column follows its parts", {
  formats <- column_formats()
  formats$Coefficient@header <- "*b*"
  tbl <- apa_parameters(mileage, predictor_parameters = "Coefficient_SE", column_formats = formats)
  expect_identical(colnames(tbl)[2], "*b* (*SE*)")
  formats$Coefficient_SE@header <- "Estimate"
  tbl <- apa_parameters(mileage, predictor_parameters = "Coefficient_SE", column_formats = formats)
  expect_identical(colnames(tbl)[2], "Estimate")
})

test_that("estimates without a standard error are shown alone", {
  expect_identical(estimate_ci(c("1.00", NA, "2.00"), c("[0.50, 1.50]", "[0.10, 0.20]", NA)), c("1.00 [0.50, 1.50]", "", "2.00"))
  expect_identical(realign_values(c("**1.00 [0.50, 1.50]**", "2.00", "")), c("**1.00 [0.50, 1.50]**", "2.00", ""))
  expect_identical(estimate_se(c("1.00", NA, "2.00"), c("0.10", "0.20", NA)), c("1.00 (0.10)", "", "2.00"))
  # No spaces after the opening parenthesis
  expect_identical(estimate_se(c("1.00", "2.00"), c("0.10", "12.20")), c("1.00 (0.10)\u2007", "2.00 (12.20)"))
  # Aligned again, they are the same
  x <- estimate_se(c("10.00", "2.00"), c("0.10", "12.20"), c("^\\*^", ""))
  expect_identical(realign_values(x), x)
  expect_identical(realign_values(c("1, 30", "2.50")), c("1, 30", "2.50"))
  expect_identical(realign_values(c("(1, 30)", "(10, 128)")), c("(1, 30)", "(10, 128)"))
})
