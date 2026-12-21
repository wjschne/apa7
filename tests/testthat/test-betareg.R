skip_if_not_installed("betareg")

data("ReadingSkills", package = "betareg")
# Removes the em-space indents and figure-space padding, too
strip <- function(x) trimws(x, whitespace = "[\\h\\v]")
reading <- ReadingSkills
reading$Dyslexia <- factor(reading$dyslexia, levels = c("no", "yes"), labels = c("No", "Yes"))
reading$IQ <- reading$iq
beta_modeled <- betareg::betareg(accuracy ~ Dyslexia * IQ | Dyslexia + IQ, data = reading)
beta_constant <- betareg::betareg(accuracy ~ Dyslexia * IQ, data = reading)

test_that("apa_parameters() puts the mean and precision models under headings", {
  tbl <- apa_parameters(beta_modeled)
  expect_s3_class(tbl, "apa7_tbl")
  expect_equal(colnames(tbl), c("Variable", "*B*", "*SE*", "*OR*", "*z*", "*p*"))
  expect_equal(tbl$Variable[c(1, 6)], c("Mean model", "Precision model"))
  expect_equal(nrow(tbl), 9)
  # Odds ratios for the mean model only
  or_iq <- exp(stats::coef(beta_modeled)[["IQ"]])
  expect_equal(trimws(tbl$`*OR*`[4]), sprintf("%.2f", or_iq))
  expect_true(all(tbl$`*OR*`[7:9] == ""))
  # Without headings, precision rows are labeled
  flat <- apa_parameters(beta_modeled, component_headings = FALSE)
  expect_equal(nrow(flat), 7)
  expect_true(all(startsWith(flat$Variable[5:7], "Precision: ")))
})

test_that("a constant precision is one untested phi row", {
  tbl <- apa_parameters(beta_constant)
  expect_equal(nrow(tbl), 7)
  phi <- tbl[nrow(tbl), ]
  expect_equal(strip(phi$Variable), "*&phi;*")
  expect_equal(strip(phi$`*B*`), sprintf("%.2f", stats::coef(beta_constant)[["(phi)"]]))
  expect_equal(strip(phi$`*z*`), "")
  expect_equal(strip(phi$`*p*`), "")
})

test_that("other mean links are not exponentiated", {
  probit <- betareg::betareg(accuracy ~ Dyslexia + IQ, data = reading, link = "probit")
  expect_false("*OR*" %in% colnames(apa_parameters(probit)))
  note <- apa_note(apa_parameters(probit))
  expect_match(note, "with a probit link for the mean.", fixed = TRUE)
  expect_no_match(note, "log odds", fixed = TRUE)
})

test_that("the note names the model, the links, and the cases", {
  note <- apa_note(apa_parameters(beta_modeled))
  expect_match(
    note,
    "beta regression (Ferrari & Cribari-Neto, 2004; Smithson & Verkuilen, 2006) with a logit link for the mean.",
    fixed = TRUE
  )
  expect_match(note, "*N*\u00A0=\u00A044.", fixed = TRUE)
  expect_match(note, "Precision coefficients are on the log scale.", fixed = TRUE)
  expect_match(note, "*OR*\u00A0=\u00A0odds ratio of the mean proportion", fixed = TRUE)
  expect_no_match(apa_note(apa_parameters(beta_constant)), "log scale", fixed = TRUE)
})

test_that("apa_performance() gives the pseudo-R2 and AIC", {
  perf <- apa_performance(beta_modeled)
  expect_equal(colnames(perf), c("*R*^2^~pseudo~", "*AIC*"))
  expect_equal(perf$`*R*^2^~pseudo~`, sub("^0", "", sprintf("%.2f", beta_modeled$pseudo.r.squared)))
})

test_that("nested beta regressions are compared with likelihood ratio tests", {
  skip_on_cran()
  comparison <- apa_performance_comparison(beta_constant, beta_modeled)
  chisq <- 2 * (as.numeric(stats::logLik(beta_modeled)) - as.numeric(stats::logLik(beta_constant)))
  expect_equal(trimws(comparison$`*&chi;*^2^`[2]), sprintf("%.2f", chisq))
  expect_equal(trimws(comparison$`*df*`[2]), "2")
  both <- apa_parameters(list(beta_constant, beta_modeled))
  note <- apa_note(both)
  # Sentences that the models share appear once
  expect_equal(lengths(regmatches(note, gregexpr("Estimates are from", note, fixed = TRUE))), 1)
  expect_match(note, "pseudo-*R*^2^, the squared correlation", fixed = TRUE)
})
