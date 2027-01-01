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

# Means and slopes of several outcomes ----

d2 <- transform(
  mtcars,
  cyl = factor(cyl),
  am = factor(am, labels = c("Automatic", "Manual"))
)
d2$qsec[1:3] <- NA
group_fits <- list(MPG = lm(mpg ~ am * cyl + hp, data = d2), Time = lm(qsec ~ am * cyl + hp, data = d2))
slope_fits <- list(MPG = lm(mpg ~ wt * hp, data = d2), Time = lm(qsec ~ wt * hp, data = d2))

# The rows of a table of several outcomes are those of the tables of each model
expect_same_as_alone <- function(tbl, wide, alone, statistics) {
  filled <- function(x) x[nzchar(x[[2]]), ]
  rows <- filled(tbl)
  each <- dplyr::bind_rows(lapply(alone, filled))
  for (column in setdiff(intersect(colnames(rows), colnames(each)), colnames(rows)[1])) {
    expect_equal(squeeze(rows[[column]]), squeeze(each[[column]]))
  }
  for (name in names(alone)) {
    for (column in statistics) {
      expect_equal(
        squeeze(filled(wide)[[paste0(name, "_", column)]]),
        squeeze(filled(alone[[name]])[[column]])
      )
    }
  }
  expect_equal(ncol(wide), 1 + length(alone) * length(statistics))
}

test_that("means of several outcomes are those of each model", {
  for (by in list("cyl", c("am", "cyl"))) {
    for (letters in c(FALSE, TRUE)) {
      expect_same_as_alone(
        apa_means(group_fits, by = by, letters = letters),
        apa_means(group_fits, by = by, letters = letters, outcomes = "columns"),
        lapply(group_fits, apa_means, by = by, letters = letters),
        c("*M*", "*SE*")
      )
    }
  }
  tbl <- apa_means(group_fits, by = c("am", "cyl"))
  expect_equal(tbl$Cyl[c(1, 5, 9, 13)], paste0(rep(c("MPG", "Time"), each = 2), ", Am: ", c("Automatic", "Manual")))
  wide <- apa_means(group_fits, by = c("am", "cyl"), outcomes = "columns")
  expect_equal(wide$Cyl[c(1, 5)], c("Am: Automatic", "Am: Manual"))
})

test_that("slopes of several outcomes are those of each model", {
  expect_same_as_alone(
    apa_slopes(slope_fits, trend = "wt", by = "hp"),
    apa_slopes(slope_fits, trend = "wt", by = "hp", outcomes = "columns"),
    lapply(slope_fits, apa_slopes, trend = "wt", by = "hp"),
    c("Slope", "*SE*", "*p*")
  )
  one <- apa_slopes(slope_fits, trend = "wt")
  expect_equal(one$Outcome, c("MPG", "Time"))
  expect_equal(apa_text(one, "Time"), apa_text(apa_slopes(slope_fits$Time, trend = "wt")))
})

test_that("values that differ by outcome are named, and given in the note", {
  rows <- apa_slopes(slope_fits, trend = "wt", by = "hp")
  expect_match(squeeze(rows$Hp[c(3, 7)]), "^\\*M\\*\\((146.69|151.07)\\)$")
  wide <- apa_slopes(slope_fits, trend = "wt", by = "hp", outcomes = "columns")
  expect_equal(squeeze(wide$Hp), c("\u22121*SD*", "*M*", "+1*SD*"))
  note <- squeeze(apa_note(wide))
  expect_match(note, "MPG:ThevaluesofHpare\u22121*SD*=78.12,*M*=146.69,and+1*SD*=215.25.", fixed = TRUE)
  expect_match(note, "Time:ThevaluesofHpare\u22121*SD*=80.46,*M*=151.07,and+1*SD*=221.68.", fixed = TRUE)
  expect_no_match(apa_note(rows), "The values of")
  expect_equal(
    apa_text(wide, c("Time", "*M*")),
    apa_text(apa_slopes(slope_fits$Time, trend = "wt", by = "hp"), "*M* (151.07)")
  )
  # In headings, too
  both <- apa_means(slope_fits, by = c("hp", "wt"), outcomes = "columns")
  expect_equal(squeeze(both$Wt[c(1, 5, 9)]), c("Hp:\u22121*SD*", "Hp:*M*", "Hp:+1*SD*"))
  expect_match(squeeze(apa_note(both)), "MPG:ThevaluesofHp.*MPG:ThevaluesofWt")
  # The same values are in the rows
  same <- list(MPG = lm(mpg ~ wt * hp, mtcars), Disp = lm(disp ~ wt * hp, mtcars))
  expect_equal(squeeze(apa_slopes(same, "wt", "hp", outcomes = "columns")$Hp[2]), "*M*(146.69)")
})

test_that("the notes of means and slopes give what differs by outcome", {
  note <- squeeze(apa_note(apa_means(group_fits, "cyl", letters = TRUE, p_adjust = "tukey")))
  expect_match(note, "Hpisheldatitsmean(146.69forMPGand151.07forTime)", fixed = TRUE)
  expect_match(note, "*N*=32forMPGand29forTime.", fixed = TRUE)
  expect_match(note, "Withineachoutcome,meansthatdonotshare", fixed = TRUE)
  expect_match(note, "withineachoutcomewithTukey", fixed = TRUE)
  expect_match(
    apa_note(apa_means(group_fits, c("am", "cyl"), letters = TRUE)),
    "Within each outcome and each level of Am, means that"
  )
  expect_no_match(apa_note(apa_means(group_fits$MPG, "cyl", letters = TRUE)), "outcome")
  # Johnson-Neyman intervals in the order of the outcomes
  three <- c(slope_fits, list(Disp = lm(disp ~ wt * hp, data = d2)))
  expect_match(apa_note(apa_slopes(three, "wt", "hp")), "MPG: Johnson.*Time: Johnson.*Disp: Johnson")
  expect_no_match(apa_note(apa_slopes(three, "wt", "hp", johnson_neyman = FALSE)), "Johnson")
  wide <- apa_note(apa_slopes(slope_fits, "wt", "hp", outcomes = "columns", starred = "Coefficient", bolded = "p"))
  expect_no_match(wide, "CI =")
  expect_match(wide, "Bold values")
  expect_match(squeeze(wide), "*p*\u2264.001.", fixed = TRUE)
})

test_that("other models and output work for several outcomes", {
  skip_on_cran()
  logistic <- list(
    VS = glm(vs ~ wt + am, binomial, data = d2),
    Carbs = glm(I(carb > 2) ~ wt + am, binomial, data = d2)
  )
  tbl <- apa_means(logistic, "am", outcomes = "columns")
  expect_true(all(grepl("^\\.", squeeze(tbl[[2]]))))
  expect_match(apa_note(tbl), "Values are estimated probabilities")
  robust <- apa_means(group_fits, "cyl", vcov = "HC3")
  alone <- apa_means(group_fits$Time, "cyl", vcov = "HC3")
  expect_equal(squeeze(robust[["*SE*"]][6:8]), squeeze(alone[["*SE*"]]))
  expect_match(apa_note(robust), "HC3")
  output <- lapply(group_fits, modelbased::estimate_means, by = "cyl")
  expect_equal(apa_means(output), apa_means(group_fits, "cyl"), ignore_attr = TRUE)
  output <- lapply(slope_fits, marginaleffects::avg_slopes, variables = "wt")
  expect_true(all(c("MPG", "Time") %in% apa_slopes(output)[[1]]))
  expect_equal(ncol(apa_slopes(output, outcomes = "columns")), 7)
  skip_if_not_installed("emmeans")
  output <- lapply(group_fits, emmeans::emmeans, specs = "cyl")
  tbl <- suppressMessages(apa_means(output, outcomes = "columns"))
  expect_equal(squeeze(tbl[["Time_*M*"]]), squeeze(apa_means(output$Time)[["*M*"]]))
  skip_if_not_installed("lme4")
  mixed <- list(
    A = lme4::lmer(Reaction ~ Days + (1 | Subject), data = lme4::sleepstudy),
    B = lme4::lmer(log(Reaction) ~ Days + (1 | Subject), data = lme4::sleepstudy)
  )
  expect_equal(apa_slopes(mixed, "Days")$Outcome, c("A", "B"))
})

test_that("names of outcomes and variables are shown in both layouts", {
  named <- stats::setNames(group_fits, c("Miles_per", "Time"))
  wide <- apa_means(named, "cyl", outcomes = "columns", labels = c(cyl = "Cylinders"))
  expect_equal(colnames(wide)[1:3], c("Cylinders", "Miles per_*M*", "Miles per_*SE*"))
  expect_match(squeeze(apa_note(wide)), "32forMilesperand29", fixed = TRUE)
  expect_equal(apa_means(unname(group_fits), "cyl")[[1]][c(1, 5)], c("Mpg", "Qsec"))
  rows <- apa_means(named, cyl)
  for (tbl in list(rows, wide)) {
    expect_equal(apa_text(tbl, c("Time", "6")), apa_text(apa_means(group_fits$Time, "cyl"), "6"))
    expect_s3_class(apa_flextable(tbl, note = TRUE), "flextable")
  }
})

test_that("mistakes with means and slopes of several outcomes are explained", {
  expect_error(apa_means(group_fits$MPG, "cyl", outcomes = "columns"), "needs a list of models")
  expect_error(apa_slopes(slope_fits$MPG, "wt", outcomes = "columns"), "needs a list of models")
  err <- expect_error(apa_means(group_fits, "zzz"), "The means of \"MPG\"")
  expect_match(rlang::call_name(err$call), "^apa_means")
  err <- expect_error(apa_slopes(slope_fits, "zzz"), "The slopes of \"MPG\"")
  expect_match(rlang::call_name(err$call), "^apa_slopes")
  different <- list(MPG = group_fits$MPG, Time = lm(qsec ~ cyl, data = d2[d2$cyl != "4", ]))
  expect_error(apa_means(different, "cyl", outcomes = "columns"), "\"Time\" differ from those of \"MPG\"")
  expect_equal(nrow(apa_means(different, "cyl")), 7)
  kinds <- list(MPG = group_fits$MPG, VS = glm(vs ~ cyl, binomial, data = d2))
  expect_error(suppressWarnings(apa_means(kinds, "cyl")), "same statistics")
  expect_warning(apa_means(group_fits, "cyl", outcome = "columns"), "outcome")
  expect_error(apa_means(group_fits, "cyl", p_adjust = "holm"), "letters = TRUE")
})

test_that("only statistics are merged, not digits in names", {
  merge <- \(...) merge_outcome_sentences(list(...), c("A", "B"))
  expect_equal(
    strip_note_kinds(merge(
      "Estimates are averaged over the levels of Site 1.",
      "Estimates are averaged over the levels of Site 2."
    )),
    c("A: Estimates are averaged over the levels of Site 1.", "B: Estimates are averaged over the levels of Site 2.")
  )
  expect_equal(
    merge("Score 2 is held at its mean (1.50).", "Score 2 is held at its mean (1.75)."),
    "Score 2 is held at its mean (1.50 for A and 1.75 for B)."
  )
})

test_that("outcomes with categories work in lists", {
  skip_on_cran()
  skip_if_not_installed("MASS")
  set.seed(5)
  n <- 150
  d <- data.frame(h = factor(sample(c("u", "v"), n, TRUE)), x = rnorm(n))
  levels <- c("lo", "mid", "hi")
  d$o1 <- cut(d$x + rnorm(n), 3, labels = levels, ordered_result = TRUE)
  d$o2 <- cut(rnorm(n), 3, labels = levels, ordered_result = TRUE)
  fits <- list(
    One = MASS::polr(o1 ~ h + x, data = d, Hess = TRUE),
    Two = MASS::polr(o2 ~ h + x, data = d, Hess = TRUE)
  )
  headings <- paste0(rep(c("One, ", "Two, "), each = 3), levels)
  means <- apa_means(fits, by = "h")
  expect_equal(means$H[seq(1, 16, 3)], headings)
  alone <- apa_means(fits$Two, by = "h")
  expect_equal(trimws(means$Probability[10:18]), trimws(alone$Probability))
  expect_equal(apa_text(means, c("Two, mid", "u")), apa_text(alone, c("mid", "u")))
  wide <- apa_means(fits, by = "h", outcomes = "columns")
  expect_equal(wide$H[c(1, 4, 7)], levels)
  expect_equal(trimws(wide$Two_Probability), trimws(alone$Probability))
  expect_equal(apa_contrasts(fits, contrast = "h")$H[seq(1, 11, 2)], headings)
  expect_error(apa_contrasts(fits, contrast = "h", contrasts = "columns"), "outcome categories")
  expect_equal(nrow(apa_slopes(fits, trend = "x")), 8)
  slopes <- apa_slopes(fits, trend = "x", outcomes = "columns")
  expect_equal(slopes$Category, levels)
})

test_that("contrasts of slopes work in lists", {
  skip_on_cran()
  d <- transform(mtcars, am = factor(am))
  result <- apa_contrasts(list(lm(mpg ~ wt * am, d), lm(qsec ~ wt * am, d)), contrast = "wt", by = "am")
  expect_equal(colnames(result)[1:2], c("Outcome", "Difference"))
  expect_match(apa_note(result), "Values are differences between slopes of Wt", fixed = TRUE)
  expect_match(apa_note(result), "The contrast of Am is 1 \u2212 0.", fixed = TRUE)
  expect_no_match(apa_note(result), "*d* =", fixed = TRUE)
})
