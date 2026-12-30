library(apa7)
library(testthat)

# The letters after each estimate
marks <- function(x) sub("^.*\\^([A-Za-z]+)\\^.*$", "\\1", x)
share <- function(a, b) length(intersect(strsplit(a, "")[[1]], strsplit(b, "")[[1]])) > 0
warp_fit <- function() lm(breaks ~ wool * tension, data = warpbreaks)
plant_fit <- function() {
  d <- PlantGrowth
  names(d)[2] <- "Condition"
  lm(weight ~ Condition, data = d)
}

test_that("means share a letter if and only if they do not differ", {
  set.seed(1)
  for (n in c(1, 2, 3, 5, 8)) {
    for (chance in c(0, .2, .5, .8, 1)) {
      differs <- matrix(runif(n^2) < chance, n, n)
      differs <- differs | t(differs)
      letters <- apa7:::compact_letters(differs)
      expect_length(letters, n)
      expect_true(all(nzchar(letters)))
      expect_true(startsWith(letters[1], "a"))
      for (i in seq_len(n)) {
        for (j in seq_len(n)[-i]) {
          expect_identical(share(letters[i], letters[j]), !differs[i, j])
        }
      }
    }
  }
  # The first and last of three differ, but neither differs from the second
  m <- matrix(FALSE, 3, 3)
  m[1, 3] <- m[3, 1] <- TRUE
  expect_equal(apa7:::compact_letters(m), c("a", "ab", "b"))
  # Every pair of 60 means differs
  expect_error(apa7:::compact_letters(matrix(TRUE, 60, 60)), "too many to read")
})

test_that("apa_means(letters = TRUE) marks the means that differ", {
  skip_on_cran()
  skip_if_not_installed("modelbased")
  skip_if_not_installed("marginaleffects")
  fit <- plant_fit()
  plain <- apa_means(fit, by = Condition)
  result <- apa_means(fit, by = Condition, letters = TRUE, p_adjust = "tukey")
  expect_equal(marks(result$`*M*`), c("ab", "a", "b"))
  # The digits start at the same place, whatever the number of letters
  expect_match(result$`*M*`, "^\\d\\.\\d\\d\\^[ab]+\\^")
  # Nothing else changes
  expect_equal(result[-2], plain[-2], ignore_attr = TRUE)
  # The same differences as stats::TukeyHSD()
  p <- TukeyHSD(aov(weight ~ group, PlantGrowth))$group[, "p adj"]
  expect_equal(unname(p <= .05), c(FALSE, FALSE, TRUE))

  note <- apa_note(result)
  expect_match(note, "Means that do not share a superscript letter differ at *p*\u00a0\u2264\u00a0.05.", fixed = TRUE)
  expect_match(note, "adjusted for multiple comparisons with Tukey's method", fixed = TRUE)
  expect_match(
    apa_note(apa_means(fit, by = Condition, letters = TRUE)),
    "*p*-values are not adjusted for multiple comparisons.",
    fixed = TRUE
  )
  expect_no_match(apa_note(plain), "superscript|adjusted")
  expect_no_match(apa_note(result, exclude = "probability"), "superscript")

  # Sentences do not have the letters
  expect_equal(apa_text(result, "trt1"), apa_text(plain, "trt1"))
})

test_that("letters compare the means under each heading, as apa_contrasts() does", {
  skip_on_cran()
  skip_if_not_installed("modelbased")
  skip_if_not_installed("marginaleffects")
  fit <- warp_fit()
  for (method in c("none", "tukey", "holm")) {
    result <- apa_means(fit, by = c(wool, tension), letters = TRUE, p_adjust = method)
    expect_equal(result$`*M*`[c(1, 5)], c("", ""))
    letters <- list(A = marks(result$`*M*`[2:4]), B = marks(result$`*M*`[6:8]))
    contrasts <- modelbased::estimate_contrasts(fit, contrast = "tension", by = "wool", p_adjust = method)
    for (i in seq_len(nrow(contrasts))) {
      block <- letters[[as.character(contrasts$wool[i])]]
      names(block) <- c("L", "M", "H")
      expect_identical(
        share(block[[as.character(contrasts$Level1[i])]], block[[as.character(contrasts$Level2[i])]]),
        contrasts$p[i] > .05
      )
    }
  }
  expect_match(
    apa_note(result),
    "Within each level of Wool, means that do not share a superscript letter",
    fixed = TRUE
  )
  # Labels are used in the note
  labeled <- apa_means(fit, by = c(wool, tension), letters = TRUE, labels = c(wool = "Type of wool"))
  expect_match(apa_note(labeled), "Within each level of Type of wool, means", fixed = TRUE)
  # Some of the levels
  some <- apa_means(fit, by = "tension=c('L', 'H')", letters = TRUE)
  expect_equal(marks(some$`*M*`), c("a", "b"))
})

test_that("letters work for probabilities, numeric factors, and names that are not syntactic", {
  skip_on_cran()
  skip_if_not_installed("modelbased")
  skip_if_not_installed("marginaleffects")
  fit <- glm(am ~ factor(cyl), family = binomial, data = mtcars)
  result <- suppressMessages(apa_means(fit, by = "cyl", letters = TRUE))
  expect_equal(marks(result$Probability), c("a", "ab", "b"))
  expect_match(apa_note(result), "Probabilities that do not share a superscript letter", fixed = TRUE)

  d <- PlantGrowth
  names(d) <- c("Plant weight", "My condition")
  fit <- lm(`Plant weight` ~ `My condition`, data = d)
  result <- suppressWarnings(apa_means(fit, by = `My condition`, letters = TRUE, p_adjust = "tukey"))
  expect_equal(marks(result$`*M*`), c("ab", "a", "b"))
  expect_equal(colnames(result)[1], "My condition")
})

test_that("letters stop with a clear error when they cannot be given", {
  skip_on_cran()
  skip_if_not_installed("modelbased")
  skip_if_not_installed("marginaleffects")
  fit <- plant_fit()
  expect_error(apa_means(fit, by = Condition, letters = "a"), "must be `TRUE` or `FALSE`")
  expect_error(apa_means(fit, by = Condition, p_adjust = "holm"), "needs `letters = TRUE`")
  means <- modelbased::estimate_means(fit, by = "Condition")
  expect_error(apa_means(means, letters = TRUE), "needs the model")
  slope <- lm(mpg ~ wt, mtcars)
  expect_error(apa_means(slope, by = "wt", letters = TRUE), "continuous variable")
  expect_error(apa_means(slope, by = "wt=c(2, 3)", letters = TRUE), "continuous variable")
  skip_if_not_installed("MASS")
  ordinal <- MASS::polr(Sat ~ Type, data = MASS::housing, weights = Freq, Hess = TRUE)
  expect_error(apa_means(ordinal, by = "Type", letters = TRUE), "outcome categories")
})

test_that("letters_alpha sets the significance level of the letters", {
  # (With ordinary spaces)
  note <- \(...) gsub("\u00a0", " ", apa_note(...))
  # The smallest p-value of the three comparisons
  p <- sort(as.data.frame(modelbased::estimate_contrasts(plant_fit(), contrast = "Condition"))$p)
  strict <- apa_means(plant_fit(), by = "Condition", letters = TRUE, letters_alpha = p[1] / 2)
  expect_true(all(marks(strict[[2]]) == "a"))
  expect_match(note(strict), paste0("differ at *p* \u2264 ", sub("^0", "", format(p[1] / 2)), "."), fixed = TRUE)
  usual <- apa_means(plant_fit(), by = "Condition", letters = TRUE)
  expect_identical(usual, apa_means(plant_fit(), by = "Condition", letters = TRUE, letters_alpha = .05))
  expect_false(all(marks(usual[[2]]) == "a"))
  expect_error(apa_means(plant_fit(), by = "Condition", letters_alpha = .01), "letters = TRUE")
  expect_error(apa_means(plant_fit(), by = "Condition", letters = TRUE, letters_alpha = 5), "between 0 and 1")
})
