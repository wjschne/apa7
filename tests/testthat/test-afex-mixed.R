# ANOVA tables of afex::mixed() models ----

mixed_data <- function() {
  data("sk2011.2", package = "afex", envir = environment())
  d <- droplevels(sk2011.2[sk2011.2$what == "affirmation", ])
  d$high <- as.integer(d$response > 50)
  d
}

strip <- function(x) {
  gsub("^\\h+|\\h+$", "", x, perl = TRUE)
}

note_text <- function(x) {
  gsub("\\h", " ", apa_note(x), perl = TRUE)
}

test_that("apa_anova() gives the F tests of afex::mixed() with Satterthwaite df", {
  skip_on_cran()
  skip_if_not_installed("afex")
  d <- mixed_data()
  fit <- suppressMessages(afex::mixed(
    response ~ instruction * inference + (inference | id),
    data = d,
    method = "S",
    progress = FALSE
  ))
  result <- apa_anova(fit)
  expect_s3_class(result, "apa7_tbl")
  expect_equal(
    colnames(result),
    c("Effect", "*df*~effect~", "*df*~error~", "*F*", "*p*")
  )
  expect_equal(
    result$Effect,
    c("Instruction", "Inference", "Instruction × Inference")
  )
  expect_equal(
    strip(result$`*F*`),
    sprintf("%.2f", fit$anova_table$F)
  )
  note <- note_text(result)
  expect_match(note, "*F* tests of fixed effects are Type III.", fixed = TRUE)
  expect_match(note, "Satterthwaite approximations", fixed = TRUE)

  # Type II tests, set when fitting
  fit_2 <- suppressMessages(afex::mixed(
    response ~ instruction * inference + (1 | id),
    data = d,
    method = "S",
    type = 2,
    progress = FALSE
  ))
  expect_match(note_text(apa_anova(fit_2)), "Type II.", fixed = TRUE)

  # type is set when fitting
  expect_warning(apa_anova(fit, type = 2), "ignored for afex models")

  # Labels
  result_l <- apa_anova(fit, labels = c(instruction = "Instruction type"))
  expect_equal(result_l$Effect[3], "Instruction type × Inference")

  # apa_parameters() gives the same table
  expect_equal(apa_parameters(fit), result)
})

test_that("apa_anova() gives Kenward-Roger df and effect sizes of afex::mixed()", {
  skip_on_cran()
  skip_if_not_installed("afex")
  skip_if_not_installed("pbkrtest")
  d <- mixed_data()
  fit <- suppressMessages(afex::mixed(
    response ~ instruction * inference + (inference | id),
    data = d,
    method = "KR",
    progress = FALSE
  ))
  result <- apa_anova(
    fit,
    effect_size = "eta",
    anova_parameters = c("Parameter", "df", "df_error", "F", "p", "Effect_Size", "CI")
  )
  expect_true(all(c("*&eta;*^2^~p~", "95% CI") %in% colnames(result)))
  eta <- effectsize::F_to_eta2(
    fit$anova_table$F,
    fit$anova_table$`num Df`,
    fit$anova_table$`den Df`
  )$Eta2_partial
  expect_equal(strip(result$`*&eta;*^2^~p~`), sub("^0", "", sprintf("%.2f", eta)))
  note <- note_text(result)
  expect_match(note, "Kenward–Roger approximations", fixed = TRUE)
  expect_match(note, "only approximates it in mixed models", fixed = TRUE)
})

test_that("apa_anova() gives likelihood ratio tests of afex::mixed()", {
  skip_on_cran()
  skip_if_not_installed("afex")
  d <- mixed_data()
  fit <- suppressMessages(afex::mixed(
    response ~ instruction * inference + (1 | id),
    data = d,
    method = "LRT",
    progress = FALSE
  ))
  result <- apa_anova(fit)
  expect_equal(colnames(result), c("Effect", "*df*", "*&chi;*^2^", "*p*"))
  expect_equal(
    strip(result$`*&chi;*^2^`),
    sprintf("%.2f", fit$anova_table$Chisq)
  )
  expect_equal(
    note_text(result),
    "Fixed effects are tested with Type III likelihood ratio tests. *N* = 1,134 observations (Id: 63 clusters)."
  )

  # F stands for chi-squared in custom columns
  result_f <- apa_anova(fit, anova_parameters = c("Parameter", "F", "p"))
  expect_equal(colnames(result_f), c("Effect", "*&chi;*^2^", "*p*"))

  # Stars and bold
  result_s <- apa_anova(fit, starred = "Chi2", bolded = "p")
  expect_match(result_s$`*&chi;*^2^`[2], "\\*\\*\\*", fixed = TRUE)
  note <- note_text(result_s)
  expect_match(note, "*p* ≤ .001", fixed = TRUE)
  expect_match(note, "Bold values", fixed = TRUE)

  # No effect sizes without F tests
  expect_error(apa_anova(fit, effect_size = "eta"), "Effect sizes")
})

test_that("apa_anova() gives the F tests of afex::mixed() with nested-KR", {
  skip_on_cran()
  skip_if_not_installed("afex")
  skip_if_not_installed("pbkrtest")
  d <- mixed_data()
  fit <- suppressMessages(afex::mixed(
    response ~ instruction * inference + (1 | id),
    data = d,
    method = "nested-KR",
    progress = FALSE
  ))
  result <- apa_anova(fit)
  expect_equal(
    colnames(result),
    c("Effect", "*df*~effect~", "*df*~error~", "*F*", "*p*")
  )
  expect_equal(strip(result$`*F*`), sprintf("%.2f", fit$anova_table$F))
  expect_match(note_text(result), "Kenward–Roger approximations", fixed = TRUE)
})

test_that("labels and column_formats apply to afex::mixed() tables (TEST-1)", {
  skip_on_cran()
  skip_if_not_installed("afex")
  d <- mixed_data()
  fit <- suppressMessages(afex::mixed(
    response ~ instruction * inference + (1 | id),
    data = d,
    method = "LRT",
    progress = FALSE
  ))
  # Labels in likelihood ratio tables
  result <- apa_anova(fit, labels = c(instruction = "Instruction type"))
  expect_equal(result$Effect[3], "Instruction type × Inference")

  # Custom column formats, in F tables and likelihood ratio tables
  cf <- column_formats()
  cf$p@header <- "*p*-value"
  expect_true("*p*-value" %in% colnames(apa_anova(fit, column_formats = cf)))
  fit_s <- suppressMessages(afex::mixed(
    response ~ instruction * inference + (1 | id),
    data = d,
    method = "S",
    progress = FALSE
  ))
  expect_true("*p*-value" %in% colnames(apa_anova(fit_s, column_formats = cf)))
})

test_that("apa_anova() gives likelihood ratio tests of generalized afex::mixed() models", {
  skip_on_cran()
  skip_if_not_installed("afex")
  d <- mixed_data()
  fit <- suppressMessages(afex::mixed(
    high ~ instruction * inference + (1 | id),
    data = d,
    family = stats::binomial,
    method = "LRT",
    progress = FALSE
  ))
  result <- apa_anova(fit)
  expect_equal(
    strip(result$`*&chi;*^2^`),
    sprintf("%.2f", fit$anova_table$Chisq)
  )
  expect_match(note_text(result), "likelihood ratio tests", fixed = TRUE)
})

test_that("apa_anova() gives parametric bootstrap tests of afex::mixed()", {
  skip_on_cran()
  skip_if_not_installed("afex")
  skip_if_not_installed("pbkrtest")
  d <- mixed_data()
  set.seed(1)
  fit <- suppressMessages(afex::mixed(
    response ~ inference + (1 | id),
    data = d,
    method = "PB",
    args_test = list(nsim = 20),
    progress = FALSE
  ))
  result <- apa_anova(fit)
  expect_equal(
    strip(result$`*p*`),
    sub("^0", "", sprintf("%.2f", fit$anova_table$`Pr(>PB)`))
  )
  note <- note_text(result)
  expect_match(note, "parametric bootstraps of 20 samples", fixed = TRUE)
  expect_match(note, "Halekoh & Højsgaard, 2014", fixed = TRUE)
  expect_equal(apa7:::mixed_bootstrap_samples(list(tests = list())), NA_real_)
})
