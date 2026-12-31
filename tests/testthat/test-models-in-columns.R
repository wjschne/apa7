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

# Models with and without random effects (wjschne/apa7#4) ----

test_that("predictors of models without random effects are in the rows of the fixed effects", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  s <- lme4::sleepstudy
  s$z <- rep(c(1, 3, 2), 60)
  s$level <- factor(cut(s$Reaction, 3, labels = FALSE))
  s$errors <- round(s$Reaction / 50)
  squeeze <- \(x) gsub("[\\h\\v]", "", x, perl = TRUE)
  fixed_rows <- function(..., args = list()) {
    models <- list(...)
    tbl <- rlang::inject(apa_parameters(models, models = "columns", predictor_parameters = "Coefficient", !!!args))
    labels <- squeeze(tbl[[1]])
    # Every estimate is that of the model alone
    for (i in seq_along(models)) {
      alone <- apa_parameters(models[[i]], predictor_parameters = "Coefficient")
      expect_true(all(squeeze(alone[[2]]) %in% squeeze(tbl[[i + 1]])))
    }
    at <- which(labels == "Fixedeffects")[1]
    end <- which(startsWith(labels, "Randomeffects"))[1]
    expect_equal(sum(labels == "Days"), 1)
    expect_false(any(tbl[at, -1] != ""))
    tbl[at:(end - 1), ]
  }
  plain <- lm(Reaction ~ Days + z, s)
  mixed <- lme4::lmer(Reaction ~ Days + (Days | Subject), s) |> suppressMessages()

  # In either order
  for (models in list(list(A = plain, B = mixed), list(B = mixed, A = plain))) {
    labels <- c("Fixedeffects", "Constant", "Days", "Z")
    tbl <- apa_parameters(models, models = "columns", predictor_parameters = "Coefficient")
    expect_equal(squeeze(tbl[[1]])[1:4], labels)
    expect_equal(squeeze(tbl[["A_*B*"]])[2:4], squeeze(apa_parameters(plain)[["*B*"]]))
    expect_equal(squeeze(tbl[["B_*B*"]])[2:4], c("251.41", "10.47", ""))
    expect_match(squeeze(apa_text(tbl, c("A", "Days"))), "*B*=10.47", fixed = TRUE)
  }
  # The fit statistics do not go under the heading
  expect_equal(tbl[[1]][nrow(tbl)], trimws(tbl[[1]][nrow(tbl)], whitespace = "\u2003"))

  poisson <- glm(errors ~ Days, stats::poisson, s)
  expect_equal(nrow(fixed_rows(A = poisson, B = lme4::glmer(errors ~ Days + (1 | Subject), s, stats::poisson))), 3) |>
    suppressMessages()
  skip_if_not_installed("nlme")
  expect_equal(nrow(fixed_rows(A = lm(Reaction ~ Days, s), B = nlme::lme(Reaction ~ Days, s, random = ~ 1 | Subject))), 3)
  # Predictors can go under headings
  headed <- apa_parameters(
    list(A = plain, B = mixed),
    models = "columns", predictor_parameters = "Coefficient", predictor_headings = list(Time = "Days")
  )
  expect_equal(squeeze(headed[[1]])[1:5], c("Fixedeffects", "Constant", "Z", "Time", "Days"))
  skip_if_not_installed("ordinal")
  thresholds <- fixed_rows(
    A = ordinal::clm(level ~ Days, data = s),
    B = ordinal::clmm(level ~ Days + (1 | Subject), data = s)
  )
  expect_equal(nrow(thresholds), 4)
  expect_true(all(thresholds[-1, -1] != ""))
})

test_that("lists of models with and without random effects share the heading", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  s <- lme4::sleepstudy
  tbl <- apa_parameters(
    list(Plain = list(lm(Reaction ~ Days, s)), Mixed = list(lme4::lmer(Reaction ~ Days + (1 | Subject), s))),
    models = "columns", predictor_parameters = "Coefficient", performance_parameters = "AIC"
  )
  labels <- gsub("[\\h\\v]", "", tbl[[1]], perl = TRUE)
  expect_equal(labels[1:4], c("Fixedeffects", "Constant", "Days", "Randomeffects(*SD*)"))
  expect_equal(tbl[[1]][nrow(tbl)], "*AIC*")
  expect_true(all(tbl[c(2, 3, nrow(tbl)), -1] != ""))
})

test_that("only models without headings get the heading, and only beside a mixed model", {
  a <- tibble::tibble(Variable = c("Constant", "X"), `*B*` = c("1", "2"))
  mixed <- tibble::tibble(
    Variable = c("Fixed effects", "\u2003Constant", "Random effects", "\u2003G"),
    `*B*` = c(NA, "1", NA, "2")
  )
  own <- tibble::tibble(Variable = c("Count model", "\u2003X"), `*B*` = c(NA, "1"))
  expect_equal(share_fixed_heading(list(a, own)), list(a, own))
  shared <- share_fixed_heading(list(a, mixed, own))
  expect_equal(shared[2:3], list(mixed, own))
  expect_equal(shared[[1]]$Variable, c("Fixed effects", "\u2003Constant", "\u2003X"))
  # Under the first part of a model in parts
  parts <- tibble::tibble(
    Variable = c("Conditional model", "\u2003Fixed effects", "\u2003\u2003X"),
    `*B*` = c(NA, NA, "1")
  )
  expect_equal(share_fixed_heading(list(a, parts))[[1]]$Variable[c(1, 2, 4)], parts$Variable)
})

test_that("rows of a mixed model stay indented after a model without headings", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  s <- lme4::sleepstudy
  plain <- lm(Reaction ~ Days, s)
  mixed <- lme4::lmer(Reaction ~ Days + (1 | Subject), s)
  for (models in c("rows", "columns")) {
    labels <- function(fits) {
      tbl <- apa_parameters(fits, models = models)
      x <- tbl[[if (models == "rows") 2 else 1]]
      x[seq(which(x == "Fixed effects"), which(grepl("Residual", x)))]
    }
    first <- labels(list(A = plain, B = mixed))
    expect_equal(first, labels(list(B = mixed, A = plain)))
    expect_equal(first[2], "\u2003Constant")
    expect_equal(first[6], "\u2003\u2003Constant")
  }
})
