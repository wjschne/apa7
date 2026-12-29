skip_if_not_installed("modelbased")
skip_if_not_installed("marginaleffects")

d <- iris
d$Sepal.Width[1:4] <- NA
length_fit <- lm(Sepal.Length ~ Species, data = d)
width_fit <- lm(Sepal.Width ~ Species, data = d)
fits <- list(length_fit, width_fit)
squeeze <- function(x) gsub("[\\h\\v]", "", x, perl = TRUE)

test_that("each outcome is a heading over its contrasts", {
  tbl <- apa_contrasts(fits, contrast = "Species", p_adjust = "holm")
  expect_s3_class(tbl, "apa7_tbl")
  expect_equal(tbl$Species[c(1, 5)], c("Sepal length", "Sepal width"))
  shared <- c("Difference", "*SE*", "95% CI", "*d*", "95% CI for *d*", "*p*")
  for (i in 1:2) {
    alone <- apa_contrasts(fits[[i]], contrast = "Species", p_adjust = "holm")
    rows <- (i - 1) * 4 + 2:4
    for (column in shared) {
      expect_equal(squeeze(tbl[[column]][rows]), squeeze(alone[[column]]))
    }
  }
  # The degrees of freedom differ
  expect_equal(squeeze(tbl[["*df*"]][c(2, 6)]), c("147", "143"))
  expect_equal(
    apa_text(tbl, c("Sepal width", "virginica \u2212 setosa")),
    apa_text(apa_contrasts(width_fit, contrast = "Species", p_adjust = "holm"), "virginica \u2212 setosa")
  )
  expect_no_error(apa_text(tbl, c("Sepal.Width", "virginica \u2212 setosa")))
})

test_that("the note gives what differs by outcome", {
  tbl <- apa_contrasts(fits, contrast = "Species", p_adjust = "holm")
  note <- squeeze(apa_note(tbl))
  expect_match(note, "0.51forSepallengthand0.34forSepalwidth", fixed = TRUE)
  expect_match(note, "*N*=150forSepallengthand146forSepalwidth.", fixed = TRUE)
  expect_match(note, "withineachoutcomewithHolm", fixed = TRUE)
  expect_length(gregexpr("Values are", apa_note(tbl))[[1]], 1)
  expect_no_match(squeeze(apa_note(tbl, exclude = "n")), "*N*", fixed = TRUE)
})

test_that("one contrast gives a row for each outcome", {
  one <- list(
    Breaks = lm(breaks ~ wool, data = warpbreaks),
    Root = lm(sqrt(breaks) ~ wool, data = warpbreaks)
  )
  tbl <- apa_contrasts(one, contrast = "wool")
  expect_equal(tbl$Outcome, c("Breaks", "Root"))
  expect_true("*t*(52)" %in% colnames(tbl))
  expect_match(squeeze(apa_note(tbl)), "ThecontrastofWoolisB\u2212A.", fixed = TRUE)
  expect_match(squeeze(apa_note(tbl)), "*N*=54.", fixed = TRUE)
  expect_equal(apa_text(tbl, "Root"), apa_text(apa_contrasts(one$Root, contrast = "wool")))
})

test_that("contrasts go side by side", {
  tbl <- apa_contrasts(fits, contrast = Species, contrasts = "columns", bolded = "p", starred = "t")
  expect_equal(tbl$Outcome, c("Sepal length", "Sepal width"))
  expect_equal(ncol(tbl), 10)
  expect_equal(colnames(tbl)[2:4], paste0("versicolor \u2212 setosa_", c("Difference", "*d*", "*p*")))
  rows <- apa_contrasts(fits, contrast = "Species")
  expect_equal(squeeze(tbl[[5]]), squeeze(rows$Difference[c(3, 7)]))
  expect_equal(squeeze(tbl[[6]]), squeeze(rows[["*d*"]][c(3, 7)]))
  # Only what the table shows is explained
  note <- apa_note(tbl)
  expect_no_match(note, "onfidence interval|CI =")
  expect_no_match(note, "^\\*", fixed = TRUE)
  expect_match(note, "Bold values")
  expect_equal(
    apa_text(tbl, c("Sepal length", "virginica \u2212 setosa")),
    apa_text(rows, c("Sepal length", "virginica \u2212 setosa"))
  )
  expect_s3_class(apa_flextable(tbl, note = TRUE), "flextable")
})

test_that("by, equivalence, and the output of other packages work", {
  skip_on_cran()
  by_tension <- list(
    Breaks = lm(breaks ~ wool * tension, data = warpbreaks),
    Root = lm(sqrt(breaks) ~ wool * tension, data = warpbreaks)
  )
  tbl <- apa_contrasts(by_tension, contrast = "wool", by = "tension")
  expect_equal(tbl$Wool[c(1, 3, 7)], c("Breaks, Tension: L", "Breaks, Tension: M", "Root, Tension: L"))
  expect_error(apa_contrasts(by_tension, contrast = "wool", by = "tension", contrasts = "columns"), "does not work with `by`")
  tbl <- apa_contrasts(fits, contrast = "Species", equivalence = .3, equivalence_units = "sd", contrasts = "columns")
  expect_true("virginica \u2212 setosa_*p*~equiv~" %in% colnames(tbl))
  output <- lapply(fits, modelbased::estimate_contrasts, contrast = "Species")
  expect_equal(apa_contrasts(output), apa_contrasts(fits, contrast = "Species"), ignore_attr = TRUE)
  skip_if_not_installed("emmeans")
  output <- lapply(list(A = length_fit, B = width_fit), \(m) pairs(emmeans::emmeans(m, "Species")))
  expect_equal(apa_contrasts(output)[[1]][c(1, 5)], c("A", "B"))
})

test_that("mistakes with several outcomes are explained", {
  err <- expect_error(apa_contrasts(list(length_fit, length_fit), contrast = "Species"), "needs its own name")
  expect_match(rlang::call_name(err$call), "^apa_contrasts")
  err <- expect_error(apa_contrasts(list(A = length_fit, B = width_fit), contrast = "zzz"), "The contrasts of \"A\"")
  expect_match(rlang::call_name(err$call), "^apa_contrasts")
  expect_error(apa_contrasts(length_fit, contrast = "Species", contrasts = "columns"), "needs a list of models")
  mixed <- list(lm(mpg ~ factor(am), mtcars), glm(vs ~ factor(am), binomial, mtcars))
  expect_error(apa_contrasts(mixed, contrast = "am"), "same statistics")
  different <- list(length_fit, lm(Sepal.Width ~ Species, data = d[d$Species != "setosa", ]))
  expect_error(apa_contrasts(different, contrast = "Species", contrasts = "columns"), "same contrasts")
  expect_equal(nrow(apa_contrasts(different, contrast = "Species")), 6)
  expect_warning(apa_contrasts(fits, contrast = "Species", p_adjst = "holm"), "p_adjst")
})

test_that("sentences of several outcomes are merged", {
  merge <- \(...) merge_outcome_sentences(list(...), c("A", "B"))
  expect_equal(merge(c("Same.", "*N* = 32."), c("Same.", "*N* = 1,030.")), c("Same.", "*N* = 32 for A and 1,030 for B."))
  # A sentence that is true of one outcome keeps its place and its kind
  expect_equal(
    strip_note_kinds(merge(c("First.", "*N* = 32."), c("First.", "Averaged.", "*N* = 32."))),
    c("First.", "B: Averaged.", "*N* = 32.")
  )
  # Where a name cannot follow the number
  own <- merge("*N* = 32 cases.", "*N* = 30 cases.")
  expect_equal(strip_note_kinds(own), c("A: *N* = 32 cases.", "B: *N* = 30 cases."))
  expect_equal(note_kinds(own), c("n", "n"))
})
