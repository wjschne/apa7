# Fixed-effects regression (fixest) ----

plain_note <- function(x) gsub(paste0("[", intToUtf8(c(0xA0, 0x2007, 0x2009, 0x202F)), "]"), " ", x)
fx_num <- function(x) as.numeric(gsub("[^0-9.eE+-]", "", sub(intToUtf8(0x2212), "-", x, fixed = TRUE)))

star_data <- function() {
  data("STAR", package = "AER", envir = environment())
  STAR[!is.na(STAR$readk) & !is.na(STAR$stark) & !is.na(STAR$experiencek), ]
}

test_that("fixest tables name the fixed effects and the clustering in the note", {
  skip_on_cran()
  skip_if_not_installed("fixest")
  skip_if_not_installed("AER")
  d <- star_data()
  fit <- fixest::feols(readk ~ stark + experiencek | schoolidk, data = d, cluster = ~schoolidk)
  tbl <- apa_parameters(fit, labels = c(schoolidk = "school", stark = "Class type"))
  expect_equal(colnames(tbl), c("Variable", "*B*", "*SE*", "*t*(78)", "*p*"))
  expect_equal(fx_num(tbl[["*SE*"]]), round(as.numeric(fixest::se(fit)), 2))
  # No row for the absorbed fixed effects (and no constant)
  expect_equal(nrow(tbl), 3)
  note <- plain_note(apa_note(tbl))
  expect_match(note, "Estimates are from a linear regression with fixed effects for school (79 levels), fit with the fixest package", fixed = TRUE)
  expect_match(note, "Standard errors are clustered by school (79 clusters).", fixed = TRUE)
  expect_match(note, "\\*N\\* = 5,769\\.$")

  # Ordinary standard errors: no sentence; vcov passed on: robust
  iid <- fixest::feols(readk ~ stark + experiencek | schoolidk, data = d)
  expect_no_match(apa_note(apa_parameters(iid)), "Standard errors", fixed = TRUE)
  hetero <- apa_parameters(iid, vcov = "hetero")
  expect_match(apa_note(hetero), "Standard errors are heteroskedasticity-robust.", fixed = TRUE)
  expect_equal(fx_num(hetero[["*SE*"]]), round(as.numeric(fixest::se(iid, vcov = "hetero")), 2))
  expect_error(apa_parameters(iid, predictor_parameters = c("Parameter", "Std_Coefficient")), "not available")
})

test_that("apa_performance() of fixest models gives R2 and the within R2", {
  skip_on_cran()
  skip_if_not_installed("fixest")
  skip_if_not_installed("AER")
  d <- star_data()
  fit <- fixest::feols(readk ~ stark + experiencek | schoolidk, data = d)
  perf <- apa_performance(fit)
  expect_equal(colnames(perf), c("*R*^2^", "*R*^2^~within~", "&sigma;~*e*~"))
  expect_equal(fx_num(perf[["*R*^2^~within~"]]), round(unname(fixest::fitstat(fit, "wr2", simplify = TRUE)), 2))
  expect_true(all(c("*AIC*", "*BIC*") %in% colnames(apa_performance(fit, metrics = "all"))))
  no_fe <- fixest::feols(readk ~ stark, data = d)
  expect_equal(colnames(apa_performance(no_fe)), c("*R*^2^", "&sigma;~*e*~"))
})

test_that("fixest GLMs are exponentiated and report dropped groups", {
  skip_on_cran()
  skip_if_not_installed("fixest")
  skip_if_not_installed("AER")
  d <- star_data()
  fp <- suppressMessages(fixest::fepois(I(readk > 440) ~ stark + experiencek | schoolidk, data = d))
  tbl <- apa_parameters(fp)
  expect_true(all(c("*IRR*", "*z*") %in% colnames(tbl)))
  expect_false("*df*" %in% colnames(tbl))
  note <- plain_note(apa_note(tbl))
  expect_match(note, "Estimates are from a Poisson regression with fixed effects for Schoolidk (78 levels)", fixed = TRUE)
  expect_match(note, "The observations in 1 level of Schoolidk were dropped", fixed = TRUE)
  expect_match(note, "*N* = 5,717.", fixed = TRUE)

  fl <- suppressMessages(fixest::feglm(I(readk > 440) ~ stark | schoolidk, data = d, family = "logit"))
  expect_true("*OR*" %in% colnames(apa_parameters(fl)))
  perf <- apa_performance(fl)
  expect_equal(colnames(perf), c("*R*^2^~McFadden~", "*AIC*"))
  expect_equal(fx_num(perf[[1]]), round(unname(fixest::fitstat(fl, "pr2", simplify = TRUE)), 2))
})

test_that("fixest IV models are described and tested like ivreg models", {
  skip_on_cran()
  skip_if_not_installed("fixest")
  skip_if_not_installed("ivreg")
  data("SchoolingReturns", package = "ivreg", envir = environment())
  fiv <- fixest::feols(
    log(wage) ~ experience + ethnicity + smsa + south | education ~ nearcollege,
    data = SchoolingReturns
  )
  iv <- ivreg::ivreg(
    log(wage) ~ education + experience + ethnicity + smsa + south |
      nearcollege + experience + ethnicity + smsa + south,
    data = SchoolingReturns
  )
  tbl <- apa_parameters(fiv)
  # fixest names the instrumented predictor "fit_education"
  expect_true("Education" %in% tbl$Variable)
  expect_equal(fx_num(tbl[["*B*"]]), fx_num(apa_parameters(iv)[["*B*"]]))
  note <- apa_note(tbl)
  expect_match(note, "Estimates are from a two-stage least squares regression, fit with the fixest package", fixed = TRUE)
  expect_match(note, "Education was instrumented by Nearcollege.", fixed = TRUE)
  perf <- apa_performance(fiv)
  expect_equal(perf, apa_performance(iv), ignore_attr = TRUE)
})

test_that("fixest models are compared with Wald F tests from fixest::wald()", {
  skip_on_cran()
  skip_if_not_installed("fixest")
  skip_if_not_installed("AER")
  d <- star_data()
  f0 <- fixest::feols(readk ~ stark | schoolidk, data = d, cluster = ~schoolidk)
  f1 <- fixest::feols(readk ~ stark + experiencek | schoolidk, data = d, cluster = ~schoolidk)
  cmp <- apa_performance_comparison(f0, f1)
  w <- fixest::wald(f1, keep = "^experiencek$", print = FALSE)
  expect_equal(fx_num(cmp[["*F*"]][2]), round(w$stat, 2))
  expect_equal(cmp[["*df*"]][2], "(1, 78)")

  tbl <- apa_parameters(list(f0, f1))
  labels <- trimws(tbl$Variable)
  expect_true(all(c("*R*^2^", "*R*^2^~within~", "*F*(2, 78)", "*F*(1, 78)") %in% labels))
  w0 <- fixest::wald(f0, print = FALSE)
  expect_equal(fx_num(tbl[[3]][labels == "*F*(2, 78)"]), round(w0$stat, 2))
  expect_match(
    plain_note(apa_note(tbl)),
    "for the first model, from a model with only the fixed effects",
    fixed = TRUE
  )

  # Different fixed effects: no test
  f2 <- fixest::feols(readk ~ stark + experiencek | schoolidk + gender, data = d)
  f1_iid <- fixest::feols(readk ~ stark | schoolidk, data = d)
  cmp2 <- apa_performance_comparison(f1_iid, f2)
  expect_true(is.na(cmp2[["*F*"]][2]) || trimws(cmp2[["*F*"]][2]) == "")
})

test_that("stage = 'first' shows fixest's first stage, with its fixed effects and standard errors", {
  skip_if_not_installed("fixest")
  skip_if_not_installed("ivreg")
  data("SchoolingReturns", package = "ivreg", envir = environment())
  fiv <- fixest::feols(
    log(wage) ~ experience | south | education ~ nearcollege,
    data = SchoolingReturns,
    vcov = "hetero"
  )
  tbl <- apa_parameters(fiv, stage = "first")
  fs <- fiv$iv_first_stage$education
  expect_equal(trimws(tbl$Variable, whitespace = "[\\h\\v]"), c("Education", "Nearcollege\u2013Yes", "Experience"))
  expect_equal(fx_num(tbl[["*SE*"]][-1]), round(as.numeric(fixest::se(fs)), 2))
  note <- plain_note(apa_note(tbl))
  expect_match(note, "two-stage least squares regression with fixed effects for South (2 levels), fit with the fixest package", fixed = TRUE)
  expect_match(note, "Standard errors are heteroskedasticity-robust.", fixed = TRUE)
  expect_error(
    apa_parameters(fixest::feols(log(wage) ~ education | south, data = SchoolingReturns), stage = "first"),
    "only for models with instruments"
  )
})

test_that("fixest_multi objects become lists of models named for what differs", {
  skip_on_cran()
  skip_if_not_installed("fixest")
  skip_if_not_installed("AER")
  d <- star_data()
  d <- d[!is.na(d$mathk), ]
  old <- fixest::getFixest_notes()
  fixest::setFixest_notes(FALSE)
  withr::defer(fixest::setFixest_notes(old))

  # Outcomes: named by their labels, without tests
  outcomes <- fixest::feols(c(readk, mathk) ~ stark | schoolidk, data = d)
  tbl <- apa_parameters(outcomes, labels = c(readk = "Reading", mathk = "Mathematics"))
  expect_equal(tbl$Model[tbl$Model != ""], c("Reading", "Mathematics"))
  labels <- trimws(tbl$Variable)
  expect_true(all(c("*R*^2^", "*R*^2^~within~") %in% labels))
  expect_false(any(startsWith(labels, "*F*(")))
  single <- apa_parameters(fixest::feols(mathk ~ stark | schoolidk, data = d))
  expect_equal(fx_num(tbl[["*B*"]][tbl$Model == "" & grepl("Small", labels)])[2], fx_num(single[["*B*"]])[1])

  # Samples
  samples <- fixest::feols(readk ~ stark | schoolidk, data = d, split = ~gender)
  st <- apa_parameters(samples)
  expect_equal(st$Model[st$Model != ""], c("Gender: Male", "Gender: Female"))
  expect_false(any(startsWith(trimws(st$Variable), "*F*(")))
  # One N sentence, naming each sample
  n_sentences <- grep("^[*]N[*] = ", attr(st, "apa_note")$model_sentences, value = TRUE)
  expect_equal(
    n_sentences,
    paste0("*N* = ", format(samples[[1]]$nobs, big.mark = ","), " (Gender: Male) and ",
           format(samples[[2]]$nobs, big.mark = ","), " (Gender: Female).")
  )

  # Right-hand sides: nested, with Wald tests as for a list of the same models
  steps <- fixest::feols(readk ~ csw(stark, experiencek) | schoolidk, data = d, cluster = ~schoolidk)
  m1 <- fixest::feols(readk ~ stark | schoolidk, data = d, cluster = ~schoolidk)
  m2 <- fixest::feols(readk ~ stark + experiencek | schoolidk, data = d, cluster = ~schoolidk)
  expect_equal(apa_parameters(steps), apa_parameters(list(m1, m2)), ignore_attr = TRUE)
  expect_equal(apa_performance_comparison(steps), apa_performance_comparison(m1, m2), ignore_attr = TRUE)
  expect_equal(apa_performance(steps)$Model, c("Model 1", "Model 2"))
  expect_no_warning(apa_parameters(steps))

  # More than one thing differs
  both <- fixest::feols(c(readk, mathk) ~ csw(stark, experiencek) | schoolidk, data = d)
  expect_error(apa_parameters(both), "Select part of the object first")
  expect_equal(nrow(apa_parameters(both[lhs = 1])), nrow(apa_parameters(steps)))
})

test_that("vcov gives the degrees of freedom of fixest, and the tests of lists", {
  skip_on_cran()
  skip_if_not_installed("fixest")
  f1 <- fixest::feols(mpg ~ wt | cyl, data = mtcars)
  f2 <- fixest::feols(mpg ~ wt + hp | cyl, data = mtcars)
  # The same as when the model is fit with these standard errors
  clustered <- fixest::feols(mpg ~ wt + hp | cyl, data = mtcars, vcov = ~carb)
  tbl <- apa_parameters(f2, vcov = ~carb)
  expect_equal(as.data.frame(tbl), as.data.frame(apa_parameters(clustered)), ignore_attr = TRUE)
  expect_true("*t*(5)" %in% colnames(tbl))
  expect_match(apa_note(tbl), "clustered by Carb (6 clusters)", fixed = TRUE)
  expect_match(apa_note(apa_parameters(f2, vcov = 2 * stats::vcov(f2))), "user-supplied covariance matrix", fixed = TRUE)

  steps <- apa_parameters(list(f1, f2), vcov = ~carb)
  w <- fixest::wald(clustered, "^hp$", print = FALSE)
  expect_equal(w$df2, 5)
  expect_match(
    gsub("\u00a0", " ", apa_text(steps, "Model 2", "F")),
    sprintf("(1, 5) = %.2f", w$stat),
    fixed = TRUE
  )
  comparison <- apa_performance_comparison(f1, f2, vcov = ~carb)
  expect_match(apa_note(comparison), "The standard errors of the tests are clustered by Carb", fixed = TRUE)
})
