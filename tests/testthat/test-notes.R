# apa_note for apa_parameters (regression) tables. ANOVA notes are tested in
# test-anova.R and factor analysis notes in test-loadings.R.

fit_lm <- lm(mpg ~ cyl + wt, data = mtcars)
star_note <- paste0(apa_p_star_note(), ".")

test_that("apa_note describes lm tables", {
  skip_on_cran()
  expect_equal(
    apa_note(apa_parameters(fit_lm)),
    "*N*\u00A0=\u00A032. &beta;\u00A0=\u00A0standardized coefficient."
  )

  starred <- apa_note(apa_parameters(fit_lm, starred = "p"), collapse = NULL)
  expect_equal(starred, c("*N*\u00A0=\u00A032.", "&beta;\u00A0=\u00A0standardized coefficient.", star_note))

  bolded <- apa_note(apa_parameters(fit_lm, bolded = "Parameter"), collapse = NULL)
  expect_match(bolded[3], "^Bold values are statistically significant")

  # Without the standardized coefficient, only N is given
  no_std <- apa_parameters(
    fit_lm,
    predictor_parameters = c("Parameter", "Coefficient", "SE", "t", "df_error", "p")
  )
  expect_equal(apa_note(no_std), "*N*\u00A0=\u00A032.")
})

test_that("apa_note describes robust standard errors and intervals", {
  skip_if_not_installed("sandwich")
  x <- apa_parameters(
    fit_lm,
    predictor_parameters = c("Parameter", "Coefficient", "SE", "CI", "t", "df_error", "p"),
    vcov = "HC3"
  )
  expect_equal(
    apa_note(x, collapse = NULL),
    c(
      "Standard errors are heteroskedasticity-consistent (HC3).",
      "*N*\u00A0=\u00A032.",
      "CI\u00A0=\u00A0confidence interval."
    )
  )
})

test_that("describe_vcov names covariance estimators", {
  expect_null(describe_vcov(NULL))
  expect_equal(describe_vcov("HC1"), "Standard errors are heteroskedasticity-consistent (HC1).")
  expect_equal(describe_vcov("vcovHC"), "Standard errors are heteroskedasticity-consistent.")
  expect_equal(describe_vcov("CR2"), "Standard errors are cluster-robust (CR2).")
  expect_equal(describe_vcov("vcovCL"), "Standard errors are cluster-robust.")
  expect_match(describe_vcov("vcovHAC"), "autocorrelation-consistent", fixed = TRUE)
  expect_equal(describe_vcov("vcovBS"), "Standard errors are bootstrapped.")
  expect_equal(describe_vcov("other"), "Standard errors are robust (other).")
  expect_match(describe_vcov(diag(2)), "user-supplied", fixed = TRUE)
})

test_that("apa_note defines exponentiated coefficients", {
  skip_on_cran()
  fit_logit <- glm(am ~ wt + hp, data = mtcars, family = binomial)
  x <- apa_parameters(
    fit_logit,
    predictor_parameters = c("Parameter", "Coefficient", "SE", "Exp_Coefficient", "Exp_CI", "z", "p")
  )
  expect_equal(apa_note(x), "*N*\u00A0=\u00A032. *OR*\u00A0=\u00A0odds ratio; CI\u00A0=\u00A0confidence interval.")

  fit_pois <- glm(carb ~ wt, data = mtcars, family = poisson)
  expect_equal(apa_note(apa_parameters(fit_pois)), "*N*\u00A0=\u00A032. *IRR*\u00A0=\u00A0incidence rate ratio.")

  fit_probit <- glm(am ~ wt, data = mtcars, family = binomial(link = "probit"))
  expect_equal(apa_note(apa_parameters(fit_probit, exponentiate = TRUE)), "*N*\u00A0=\u00A032. Exp(*B*)\u00A0=\u00A0exponentiated coefficient.")

  fit_rr <- structure(list(family = binomial(link = "log")), class = c("glm", "lm"))
  expect_equal(exp_coefficient_label(fit_rr)[["abbreviation"]], "risk ratio")
})

test_that("apa_note describes ordinal models", {
  skip_on_cran()
  skip_if_not_installed("MASS")
  skip_if_not_installed("carData")
  fit <- MASS::polr(poverty ~ gender + age, data = carData::WVS, Hess = TRUE)
  expect_equal(
    apa_note(apa_parameters(fit), collapse = NULL),
    c(
      "Thresholds (cutpoints) are on the logit scale and are not tested.",
      "*N*\u00A0=\u00A05,381.",
      "*OR*\u00A0=\u00A0cumulative odds ratio."
    )
  )
  expect_equal(
    apa_note(apa_parameters(fit, thresholds = FALSE)),
    "*N*\u00A0=\u00A05,381. *OR*\u00A0=\u00A0cumulative odds ratio."
  )

  fit_probit <- MASS::polr(poverty ~ gender + age, data = carData::WVS, Hess = TRUE, method = "probit")
  expect_match(apa_note(apa_parameters(fit_probit)), "on the probit scale", fixed = TRUE)
})

test_that("apa_note describes mixed models", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  skip_if_not_installed("pbkrtest")
  m1 <- lme4::lmer(Reaction ~ Days + (Days | Subject), data = lme4::sleepstudy)
  expect_equal(
    apa_note(apa_parameters(m1)),
    paste0(
      "Degrees of freedom are Kenward", intToUtf8(8211), "Roger approximations (Kenward & Roger, 1997). ",
      "*N*\u00A0=\u00A0180 observations (Subject: 18 clusters). ",
      "*SD*\u00A0=\u00A0standard deviation; *r*\u00A0=\u00A0correlation."
    )
  )

  m0 <- lme4::lmer(Reaction ~ 1 + (1 | Subject), data = lme4::sleepstudy)
  notes <- apa_note(apa_parameters(list(m0, m1)), collapse = NULL)
  expect_match(notes[1], "Kenward", fixed = TRUE)
  # The models share N, so it is given once
  expect_equal(notes[2], "*N*\u00A0=\u00A0180 observations (Subject: 18 clusters).")
  notes <- notes[-2]
  expect_match(notes[2], "are from the models refit by maximum likelihood", fixed = TRUE)
  expect_match(notes[3], "^[*]SD[*]\u00A0=\u00A0standard deviation; [*]r[*]\u00A0=\u00A0correlation; [*]R[*]\\^2\\^~marginal~\u00A0=\u00A0variance explained by fixed effects [(]Nakagawa & Schielzeth, 2013[)];")
  expect_match(notes[3], "variance explained by fixed and random effects", fixed = TRUE)
  expect_equal(notes[4], star_note)
})

test_that("apa_note describes satterthwaite df", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  skip_if_not_installed("lmerTest")
  m1 <- lme4::lmer(Reaction ~ Days + (Days | Subject), data = lme4::sleepstudy)
  expect_equal(
    apa_note(apa_parameters(m1, ci_method = "satterthwaite")),
    "Degrees of freedom are Satterthwaite approximations (Satterthwaite, 1946). *N*\u00A0=\u00A0180 observations (Subject: 18 clusters). *SD*\u00A0=\u00A0standard deviation; *r*\u00A0=\u00A0correlation."
  )
})

test_that("apa_note describes lists of models", {
  skip_on_cran()
  f1 <- lm(mpg ~ wt, data = mtcars)
  f2 <- lm(mpg ~ wt + hp, data = mtcars)
  expect_equal(
    apa_note(apa_parameters(list(f1, f2)), collapse = NULL),
    c(
      "*N*\u00A0=\u00A032.",
      "&beta;\u00A0=\u00A0standardized coefficient; &Delta;*R*^2^\u00A0=\u00A0change in *R*^2^; *F*\u00A0=\u00A0test of the change in fit from the previous model (for the first model, from a model with only a constant).",
      star_note
    )
  )
  # No model comparison columns, no stars
  expect_equal(
    apa_note(apa_parameters(list(f1, f2), performance_parameters = NULL, starred = NA)),
    "*N*\u00A0=\u00A032. &beta;\u00A0=\u00A0standardized coefficient."
  )
})

test_that("ANOVA tables keep their own notes", {
  fit <- aov(mpg ~ factor(cyl), data = mtcars)
  expect_match(apa_note(apa_anova(fit)), "^Sums of squares are sequential")
})

# apa_flextable(note = ...) ----
footer_text <- function(ft) {
  chunks <- flextable::information_data_chunk(ft)
  paste(chunks$txt[chunks$.part == "footer"], collapse = "")
}

test_that("apa_flextable adds the generated note with note\ =\ TRUE", {
  skip_on_cran()
  tbl <- apa_parameters(fit_lm, starred = "p")
  ft <- apa_flextable(tbl, note = TRUE)
  expect_equal(flextable::nrow_part(ft, "footer"), 1)
  text <- footer_text(ft)
  expect_true(startsWith(text, "Note. "))
  expect_match(text, "standardized coefficient", fixed = TRUE)
  expect_match(text, "p.\u2264.[.]05")

  # The note does not change column widths
  expect_equal(ft$body$colwidths, apa_flextable(tbl)$body$colwidths)

  # The note is left aligned
  expect_equal(unique(ft$footer$styles$pars$text.align$data[1, ]), "left")

  # The note is single-spaced, even when the table is double-spaced
  expect_equal(unique(ft$footer$styles$pars$line_spacing$data[1, ]), 1)
})

test_that("apa_flextable uses custom note text", {
  skip_on_cran()
  tbl <- apa_parameters(fit_lm)
  ft <- apa_flextable(tbl, note = "Data are from *mtcars*.")
  expect_equal(footer_text(ft), "Note. Data are from mtcars.")

  # Works for any data frame, and several strings are joined
  ft2 <- apa_flextable(mtcars[1:3, 1:3], note = c("First.", "Second."))
  expect_equal(footer_text(ft2), "Note. First. Second.")
})

test_that("apa_flextable adds no note by default or when there is nothing to say", {
  skip_on_cran()
  tbl <- apa_parameters(fit_lm)
  expect_equal(flextable::nrow_part(apa_flextable(tbl), "footer"), 0)
  expect_equal(flextable::nrow_part(apa_flextable(tbl, note = FALSE), "footer"), 0)
  expect_equal(flextable::nrow_part(apa_flextable(tbl, note = ""), "footer"), 0)

  # A data frame without a note record has no generated note
  expect_equal(flextable::nrow_part(apa_flextable(mtcars[1:3, 1:3]), "footer"), 0)
})

test_that("apa_flextable note errors are informative", {
  skip_on_cran()
  expect_error(apa_flextable(mtcars[1:3, 1:3], note = TRUE), "needs a table with a note")
  # Both errors list every function whose tables have notes
  for (f in c("apa_n_factors", "apa_clusters", "apa_performance_comparison")) {
    expect_error(apa_flextable(mtcars[1:3, 1:3], note = TRUE), f)
    expect_error(apa_note(mtcars[1:3, 1:3]), f)
  }
  expect_error(apa_flextable(apa_parameters(fit_lm), note = 3), "must be")
})

test_that("apa_flextable notes work for ANOVA and loadings tables", {
  skip_on_cran()
  fit <- aov(mpg ~ cyl * am, data = transform(mtcars, cyl = factor(cyl), am = factor(am)))
  expect_match(footer_text(apa_flextable(apa_anova(fit), note = TRUE)), "^Note[.] Sums of squares")

  fit_fa <- psych::fa(Harman74.cor$cov, 4, fm = "pa", rotate = "varimax")
  tbl <- apa_loadings(fit_fa, variance = TRUE)
  ft <- apa_flextable(tbl, note = TRUE)
  expect_match(footer_text(ft), "Principal axis factoring with varimax rotation.", fixed = TRUE)
  # The rule above the variance rows is still drawn
  expect_true(ft$body$styles$cells$border.width.bottom$data[24, 1] > 0)
})

# column_format abbreviations ----
test_that("column formats carry abbreviations", {
  cf <- column_formats()
  expect_equal(cf$Std_Coefficient@abbreviation, "standardized coefficient")
  expect_equal(cf$p@abbreviation, character(0))
  expect_equal(cf@get_abbreviations[["CI"]], "confidence interval")
  expect_equal(cf@get_abbreviations[["*AIC*"]], "Akaike information criterion")
  expect_error(
    column_format("x", header = "x", latex = "x", formatter = identity, abbreviation = c("a", "b")),
    "single string"
  )
  expect_equal(
    tibble::as_tibble(cf$Std_Coefficient)$abbreviation,
    "&beta; = standardized coefficient"
  )
})

test_that("column_abbreviations names terms by header and drops duplicates", {
  cf <- column_formats()
  a <- column_abbreviations(c("Parameter", "Std_Coefficient", "CI", "Exp_CI", "p"), cf)
  expect_equal(names(a), c("&beta;", "CI"))
  expect_equal(strip_note_kinds(abbreviation_sentence(a)), "&beta; = standardized coefficient; CI = confidence interval.")
  expect_null(abbreviation_sentence(character(0)))
})

test_that("custom abbreviations appear in notes for any table type", {
  skip_on_cran()
  cf <- column_formats()
  cf$SE@abbreviation <- "standard error"
  cf$Std_Coefficient@abbreviation <- "standardized regression coefficient"
  x <- apa_parameters(fit_lm, column_formats = cf)
  expect_equal(
    apa_note(x),
    "*N*\u00A0=\u00A032. *SE*\u00A0=\u00A0standard error; &beta;\u00A0=\u00A0standardized regression coefficient."
  )

  # A named abbreviation defines a term other than the header
  cf2 <- column_formats()
  cf2$t@abbreviation <- c(`*t*` = "Student's *t*")
  x2 <- apa_parameters(fit_lm, column_formats = cf2)
  expect_match(apa_note(x2), "*t*\u00A0=\u00A0Student's *t*", fixed = TRUE)

  # ANOVA
  d <- transform(mtcars, cyl = factor(cyl), am = factor(am))
  cf3 <- column_formats()
  cf3$Sum_Squares@abbreviation <- "sum of squares"
  tbl <- apa_anova(
    aov(mpg ~ cyl * am, data = d),
    anova_parameters = c("Parameter", "Sum_Squares", "df", "F", "p", "Effect_Size"),
    column_formats = cf3
  )
  expect_match(apa_note(tbl), "*SS*\u00A0=\u00A0sum of squares; *&eta;*^2^~p~\u00A0=\u00A0partial eta squared.", fixed = TRUE)
})

test_that("loadings notes use column format abbreviations", {
  fit_fa <- psych::fa(Harman74.cor$cov, 2, fm = "pa", rotate = "varimax")
  tbl <- apa_loadings(fit_fa, communality = TRUE, complexity = TRUE)
  expect_match(
    apa_note(tbl),
    "*h*^2^\u00A0=\u00A0communality; Complexity\u00A0=\u00A0Hofmann's complexity index.",
    fixed = TRUE
  )
})

test_that("table notes are single-spaced in all table functions", {
  skip_on_cran()
  footer_spacing <- function(ft) {
    unique(as.vector(ft$footer$styles$pars$line_spacing$data))
  }
  # apa_chisq() note
  expect_equal(footer_spacing(apa_flextable(apa_chisq(mtcars[, c("am", "vs")]), note = TRUE)), 1)
  # apa_cor() note
  expect_equal(footer_spacing(apa_flextable(apa_cor(mtcars[, 1:3]), note = TRUE)), 1)
  # apa_style() footer added by the user
  ft <- flextable::flextable(head(mtcars[, 1:3])) |>
    flextable::add_footer_lines("A note.") |>
    apa_style(line_spacing = 2)
  expect_equal(footer_spacing(ft), 1)
})

test_that("link_name() writes out R's link names", {
  expect_equal(link_name(c("cloglog", "sqrt", "logit", "made_up")), c("complementary log-log", "square root", "logit", "made_up"))
})

test_that("model notes give N, with clusters for mixed models", {
  skip_if_not_installed("lme4")
  expect_equal(model_n_sentence(fit_lm), "*N* = 32.")
  m <- lme4::lmer(Reaction ~ Days + (1 | Subject), data = lme4::sleepstudy)
  expect_equal(model_n_sentence(m), "*N* = 180 observations (Subject: 18 clusters).")
  # Nested clusters are spelled out
  d <- data.frame(
    y = rnorm(40),
    school = rep(c("a", "b"), each = 20),
    class = rep(1:4, each = 10)
  )
  expect_equal(
    model_cluster_sizes(suppressMessages(lme4::lmer(y ~ 1 + (1 | school / class), data = d))),
    c(`class:school` = 4L, school = 2L)
  )
})

test_that("notes put non-breaking spaces around comparison signs (NOTE-7)", {
  expect_equal(
    nbsp_comparisons("*N* = 32. *p* < .05, *p* \u2264 .01, x \u2260 y. a=b."),
    "*N*\u00A0=\u00A032. *p*\u00A0<\u00A0.05, *p*\u00A0\u2264\u00A0.01, x\u00A0\u2260\u00A0y. a=b."
  )
  note <- apa_note(apa_parameters(fit_lm))
  expect_false(grepl(" = ", note, fixed = TRUE))
  expect_match(note, "*N*\u00A0=\u00A032.", fixed = TRUE)
})

test_that("lists of models whose N differs give one N sentence", {
  skip_on_cran()
  m1 <- lm(mpg ~ wt, data = mtcars)
  m2 <- lm(mpg ~ wt, data = mtcars[-(1:5), ])
  record <- function(x) attr(x, "apa_note")

  # Each model named with its N (previously no N sentence at all)
  x <- apa_parameters(list(A = m1, B = m2), performance_parameters = NA)
  expect_equal(record(x)$n, "*N* = 32 (A) and 27 (B).")

  # Models that share N are named together
  x <- apa_parameters(list(m1, m1, m2), performance_parameters = NA)
  expect_equal(record(x)$n, "*N* = 32 (Models 1 and 2) and 27 (Model 3).")

  # Models that all share N keep one plain sentence
  x <- apa_parameters(list(m1, m1), performance_parameters = NA)
  expect_equal(record(x)$n, "*N* = 32.")

  # Details with parentheses or commas
  expect_equal(
    combined_n_sentence(
      c("*N* = 180 observations (Subject: 18 clusters).", "*N* = 144 observations (Subject: 18 clusters)."),
      c("Model 1", "Model 2")
    ),
    "*N* = 180 observations (Subject: 18 clusters) for Model 1 and 144 observations (Subject: 18 clusters) for Model 2."
  )
  expect_equal(
    combined_n_sentence(
      c("*N* = 228, with 165 events.", "*N* = 200, with 150 events.", NA, "*N* = 1,100, with 90 events."),
      c("A", "B", "C", "D")
    ),
    "*N* = 228, with 165 events (A); 200, with 150 events (B); and 1,100, with 90 events (D)."
  )
})

test_that("a combined N sentence keeps the other model sentences", {
  # One model gives N in its model sentences, the other in its n field
  records <- list(
    A = list(n = "*N* = 32.", model_sentences = "Model A."),
    B = list(n = NULL, model_sentences = c("Model B.", "*N* = 20."))
  )
  merged <- merge_n_sentences(records, "*N* = 32.", c("Model A.", "Model B.", "*N* = 20."))
  expect_null(merged$n)
  expect_equal(merged$model_sentences, c("Model A.", "Model B.", "*N* = 32 (A) and 20 (B)."))
})

test_that("LaTeX headers have no control characters from single backslashes", {
  cf <- the$column_formats
  latex <- unlist(lapply(names(cf), \(n) tryCatch(cf[[n]]@latex, error = function(e) NULL)))
  expect_gt(length(latex), 100)
  expect_false(any(grepl("[\t\f\b\r\v\a]", latex)))
})

test_that("notes do not name a vcov that the table does not use", {
  skip_on_cran()
  # parameters warns that it ignores vcov
  quiet_table <- function(...) suppressWarnings(suppressMessages(apa_parameters(...)))
  expect_ignored <- function(fit) {
    ordinary <- quiet_table(fit)
    given <- quiet_table(fit, vcov = "HC1")
    expect_equal(given[["*SE*"]], ordinary[["*SE*"]])
    expect_identical(apa_note(given), apa_note(ordinary))
  }
  coxph <- survival::coxph
  strata <- survival::strata
  expect_ignored(coxph(survival::Surv(time, status) ~ age, data = survival::lung))
  expect_ignored(survival::clogit(case ~ spontaneous + strata(stratum), data = infert))
  skip_if_not_installed("nnet")
  expect_ignored(nnet::multinom(factor(gear) ~ wt, data = mtcars, trace = FALSE))
  skip_if_not_installed("betareg")
  expect_ignored(betareg::betareg(I((mpg - 9) / 30) ~ wt, data = mtcars))
  skip_if_not_installed("AER")
  e <- new.env()
  utils::data("Affairs", package = "AER", envir = e)
  tobit <- AER::tobit(affairs ~ age, data = e$Affairs)
  expect_ignored(tobit)
  # A matrix is used, so the note says so
  given <- quiet_table(tobit, vcov = 4 * stats::vcov(tobit))
  expect_false(identical(given[["*SE*"]], quiet_table(tobit)[["*SE*"]]))
  expect_match(apa_note(given), "user-supplied covariance matrix", fixed = TRUE)
})

test_that("notes of mixed and robust models name a vcov that the table uses", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  skip_if_not_installed("robustbase")
  doubled <- function(x, ...) 4 * as.matrix(stats::vcov(x))
  sleep <- lme4::sleepstudy
  fits <- list(
    lmer = lme4::lmer(Reaction ~ Days + (1 | Subject), data = sleep),
    lme = nlme::lme(Reaction ~ Days, random = ~ 1 | Subject, data = sleep),
    rlm = MASS::rlm(mpg ~ wt, data = mtcars),
    lmrob = robustbase::lmrob(mpg ~ wt, data = mtcars),
    glmrob = robustbase::glmrob(am ~ hp, family = binomial(), data = mtcars)
  )
  for (kind in names(fits)) {
    own <- apa_parameters(fits[[kind]])
    given <- apa_parameters(fits[[kind]], vcov = doubled)
    expect_false(identical(given[["*SE*"]], own[["*SE*"]]), label = kind)
    sentences <- grep("^Standard errors are", apa_note(given, collapse = NULL), value = TRUE)
    # In place of the sentence about the model's own
    expect_equal(sentences, "Standard errors are from a user-supplied covariance matrix.", label = kind)
    expect_no_match(apa_note(own), "user-supplied")
  }
})

# What notes include (NOTE-8) ----

test_that("each kind of note sentence can be left out, and the rest stay", {
  skip_on_cran()
  skip_if_not_installed("car")
  skip_if_not_installed("effectsize")
  d <- mtcars
  d$cyl <- factor(d$cyl)
  d$am <- factor(d$am)
  items <- as.data.frame(lapply(1:4, \(i) (seq_len(60) * i + seq_len(60)^2) %% 5))
  names(items) <- paste0("i", 1:4)
  tables <- list(
    anova = apa_anova(aov(mpg ~ cyl * am, data = d), starred = "F"),
    parameters = apa_parameters(lm(mpg ~ wt + hp, data = d), starred = "p", vcov = "HC3"),
    list = apa_parameters(list(lm(mpg ~ wt, data = d), lm(mpg ~ wt + hp, data = d)), starred = "p"),
    descriptives = apa_descriptives(d, variables = c(mpg, hp), by = am, test = "auto"),
    cor = apa_cor(d[c("mpg", "wt", "hp")]),
    collinearity = apa_collinearity(lm(mpg ~ wt + hp, data = d), columns = c("VIF", "Tolerance")),
    htest = apa_htest(d, mpg ~ am, starred = "p"),
    chisq = apa_chisq(d, cyl, am) |> suppressWarnings()
  )
  kinds <- setdiff(note_exclude_choices, "citations")
  found <- character(0)
  for (nm in names(tables)) {
    note <- apa_note(tables[[nm]], collapse = NULL, exclude = NA)
    expect_no_match(note, "<<", fixed = TRUE)
    only <- lapply(kinds, \(k) apa_note(tables[[nm]], collapse = NULL, exclude = setdiff(kinds, k)))
    names(only) <- kinds
    # The kinds together are the whole note
    expect_setequal(unlist(only), note)
    expect_length(unlist(only), length(note))
    for (k in kinds) {
      expect_equal(
        apa_note(tables[[nm]], collapse = NULL, exclude = k),
        note[!(note %in% only[[k]])],
        label = paste(nm, "without", k)
      )
    }
    found <- c(found, names(only)[lengths(only) > 0])
  }
  expect_setequal(found, kinds)
})

test_that("note sentences are of the right kind", {
  tbl <- apa_parameters(lm(mpg ~ wt, data = mtcars), starred = "p")
  only <- function(kind, x = tbl) {
    apa_note(x, exclude = setdiff(c("n", "abbreviations", "probability", "methods"), kind)) |>
      gsub("\u00a0", " ", x = _)
  }
  expect_equal(only("n"), "*N* = 32.")
  expect_match(only("abbreviations"), "^&beta; = standardized coefficient")
  expect_match(only("probability"), "^[\\^]\\\\[*]")
  expect_equal(only("methods"), "")

  # Definitions that start like a sample size
  expect_equal(
    note_kinds(c("*k* = number of studies; CI = confidence interval.", "*k* = 13 studies.", "*N* = 1,100, with 90 events.")),
    c("methods", "n", "n")
  )
  expect_equal(note_kinds(abbreviation_sentence(c("*k*" = "number of studies"))), "abbreviations")
  expect_equal(note_kinds(character(0)), character(0))
})

test_that("citations can be left out of notes", {
  tbl <- apa_descriptives(mtcars, variables = mpg)
  attr(tbl, "apa_note") <- list(table = "parameters", model_sentences = c(
    paste0("Estimates are from quantile regression ", cite("koenkerRegressionQuantiles1978"), "."),
    paste0("Fit with one ", cite("coxRegressionModelsLifetables1972"), " and another ", cite("tobinEstimationRelationshipsLimited1958"), ", twice."),
    paste0("*d* is the difference", cite("alginaAlternativeCohensStandardized2005", narrative = TRUE, before = " of "), ": the mean.")
  ))
  none <- c(
    "Estimates are from quantile regression.",
    "Fit with one and another, twice.",
    "*d* is the difference: the mean."
  )
  expect_equal(apa_note(tbl, NULL, citations = "none"), none)
  expect_equal(apa_note(tbl, NULL, exclude = "citations"), none)
  expect_match(apa_note(tbl, NULL, citations = "text")[3], "the difference of Algina et al. (2005): the mean.", fixed = TRUE)
  expect_match(apa_note(tbl, NULL, citations = "keys")[3], "the difference of @alginaAlternative", fixed = TRUE)

  # Narrative citations of lavaan notes
  tests <- c("standard", "satorra.bentler.2001", "satorra.bentler.2010", "satorra.2000")
  expect_equal(
    resolve_citations(lavaan_lrt_description(tests), "none")[2:4],
    c(
      "the scaled *&chi;*^2^ difference test",
      "the strictly positive scaled *&chi;*^2^ difference test",
      "the scaled and shifted *&chi;*^2^ difference test"
    )
  )
  expect_match(resolve_citations(lavaan_lrt_description(tests), "text")[2], "difference test of Satorra and Bentler (2001)", fixed = TRUE)
  mlr <- lavaan_estimator_name(list(estimator = "ML", se = "robust.huber.white"), "yuan.bentler.mplus")
  expect_equal(resolve_citations(mlr, "none"), "robust maximum likelihood (MLR)")
  expect_match(resolve_citations(mlr, "text"), "(MLR), as described by Yuan and Bentler (2000)", fixed = TRUE)
})

test_that("defaults say what notes leave out, and the call overrides them", {
  withr::defer(apa7_defaults(reset = TRUE))
  tbl <- apa_parameters(lm(mpg ~ wt, data = mtcars))
  attr(tbl, "apa_note")$model_sentences <- paste0("By a method ", cite("koenkerRegressionQuantiles1978"), ".")
  cited <- "(Koenker & Bassett, 1978)"
  full <- apa_note(tbl)
  expect_match(full, cited, fixed = TRUE)

  old <- apa7_defaults(note_exclude = c("n", "citations"))
  expect_equal(old, list(note_exclude = NA))
  expect_no_match(apa_note(tbl), "*N*", fixed = TRUE)
  expect_match(apa_note(tbl), "By a method.", fixed = TRUE)
  # The citations of the call override the default, but N is still left out
  shown <- apa_note(tbl, citations = "text")
  expect_match(shown, cited, fixed = TRUE)
  expect_no_match(shown, "*N*", fixed = TRUE)
  expect_equal(apa_note(tbl, exclude = NA), full)
  # apa_flextable() follows the default
  expect_no_match(note_text(tbl, TRUE), "*N*", fixed = TRUE)
  expect_equal(note_text(tbl, apa_note(tbl, exclude = NA)), full)

  do.call(apa7_defaults, old)
  expect_equal(apa_note(tbl), full)
  apa7_defaults(citations = "none")
  expect_no_match(apa_note(tbl, exclude = "n"), "Koenker")
  expect_equal(apa_note(tbl, exclude = NA), full)
  # Within a call, exclude is followed
  expect_no_match(apa_note(tbl, citations = "text", exclude = "citations"), "Koenker")
  apa7_defaults(reset = TRUE)
  expect_null(getOption("apa7.note_exclude"))

  expect_error(apa_note(tbl, exclude = "N"), "Not recognized: \"N\"")
  expect_error(apa_note(tbl, exclude = TRUE), "must be")
  expect_error(apa7_defaults(note_exclude = "sample"), "Not recognized")
  expect_error(apa_note(tbl, citations = "no"), "none")
})

test_that("a note with everything left out adds no footer", {
  skip_on_cran()
  tbl <- apa_parameters(lm(mpg ~ wt, data = mtcars))
  everything <- c("n", "abbreviations", "probability", "methods")
  expect_identical(apa_note(tbl, exclude = everything), "")
  expect_identical(apa_note(tbl, NULL, exclude = everything), character(0))
  withr::local_options(apa7.note_exclude = everything)
  expect_equal(flextable::nrow_part(apa_flextable(tbl, note = TRUE), "footer"), 0)
})

test_that("lists of robust and ordinary regressions give N once", {
  skip_on_cran()
  ols <- lm(mpg ~ wt, data = mtcars)
  robust <- MASS::rlm(mpg ~ wt + hp, data = mtcars)
  fewer <- MASS::rlm(mpg ~ wt + hp, data = mtcars[1:27, ])
  n_of <- function(...) {
    note <- suppressWarnings(apa_parameters(list(...))) |> apa_note(collapse = NULL)
    grep("*N*", gsub("\u00a0", " ", note), fixed = TRUE, value = TRUE)
  }
  expect_equal(n_of(ols, robust), "*N* = 32.")
  expect_equal(n_of(robust, ols), "*N* = 32.")
  expect_equal(n_of(ols, fewer), "*N* = 32 (Model 1) and 27 (Model 2).")
})

# Adding sentences ----

test_that("add and add_note put sentences before abbreviations and probability notes", {
  tbl <- apa_parameters(
    list(lm(mpg ~ wt, data = mtcars), lm(mpg ~ wt + hp, data = mtcars)),
    models = "columns"
  )
  plain <- apa_note(tbl, collapse = NULL)
  added <- apa_note(tbl, collapse = NULL, add = c("Weight is centered.", "*N* = 3 cars were red."))
  # Nothing else changes, and comparison signs are written as in other sentences
  expect_equal(setdiff(plain, added), character(0))
  expect_equal(added[2:3], c("Weight is centered.", "*N*\u00A0=\u00A03 cars were red."))
  expect_match(added[4], "change in", fixed = TRUE)
  expect_equal(apa_note(tbl, add = NULL), apa_note(tbl))
  expect_equal(apa_note(tbl, add = c(NA, "")), apa_note(tbl))

  # They stay when the sentences around them are left out
  expect_equal(
    apa_note(tbl, exclude = c("n", "abbreviations", "probability"), add = "Weight is centered."),
    "Weight is centered."
  )

  footer <- \(x) paste(x$footer$content$data[[1]]$txt, collapse = "")
  expect_match(
    footer(apa_flextable(tbl, add_note = "Weight is centered.")),
    "N\u00A0=\u00A032. Weight is centered. \u0394R2",
    fixed = TRUE
  )
  expect_equal(
    footer(apa_flextable(tbl, note = TRUE, add_note = "Weight is centered.")),
    footer(apa_flextable(tbl, add_note = "Weight is centered."))
  )
})

test_that("add and add_note give an error for what they cannot use", {
  tbl <- apa_parameters(lm(mpg ~ wt, data = mtcars))
  expect_error(apa_note(tbl, add = 3), "character vector of sentences")
  expect_error(apa_flextable(tbl, add_note = TRUE), "character vector of sentences")
  expect_error(apa_flextable(tbl, note = "A.", add_note = "B."), "adds to the automatic note")
  expect_error(apa_flextable(tbl, note = FALSE, add_note = "B."), "adds to the automatic note")
  expect_error(apa_flextable(data.frame(a = 1), add_note = "B."), "needs a table with a note")
})
