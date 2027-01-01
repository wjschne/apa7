library(apa7)
library(testthat)

skip_if_not_installed("emmeans")

# Padding spaces that align values
unpad <- function(x) gsub("[\u2002-\u200a ]", "", x)
# Non-breaking spaces around signs in notes
plain <- function(x) gsub("\u00A0", " ", x)
minus <- "\u2212"
em <- "\u2003"

wool_fit <- function() lm(breaks ~ tension * wool, data = warpbreaks)
tension_means <- function(...) {
  emmeans::emmeans(lm(breaks ~ tension, data = warpbreaks), "tension", ...)
}
logit_means <- function(...) {
  fit <- glm(am ~ factor(cyl) + wt, family = binomial, data = mtcars)
  emmeans::emmeans(fit, "cyl", ...)
}

test_that("apa_means() shows the means of emmeans output", {
  means <- tension_means()
  result <- apa_means(means)
  s <- as.data.frame(means)
  expect_s3_class(result, "apa7_tbl")
  expect_equal(colnames(result), c("Tension", "*M*", "*SE*", "95% CI"))
  expect_equal(result$Tension, c("L", "M", "H"))
  expect_equal(unpad(result$`*M*`), sprintf("%.2f", s$emmean))
  expect_equal(unpad(result$`95% CI`), sprintf("[%.2f,%.2f]", s$lower.CL, s$upper.CL))
  note <- plain(apa_note(result))
  expect_match(note, "Values are estimated marginal means of Breaks.", fixed = TRUE)
  expect_no_match(note, "adjusted")
  expect_no_warning(apa_means(means))
})

test_that("apa_means() gives the numbers it gives with the model", {
  skip_on_cran()
  skip_if_not_installed("modelbased")
  skip_if_not_installed("marginaleffects")
  fit <- wool_fit()
  from_model <- apa_means(fit, by = c("wool", "tension"))
  expect_equal(
    apa_means(emmeans::emmeans(fit, ~ tension | wool)),
    from_model,
    ignore_attr = TRUE
  )
  # The first variable labels the rows, as when emmeans prints them
  expect_equal(
    apa_means(emmeans::emmeans(fit, ~ tension * wool)),
    from_model,
    ignore_attr = TRUE
  )
  from_model <- apa_contrasts(fit, contrast = "tension", by = "wool", effect_size = FALSE)
  contrasts <- emmeans::contrast(
    emmeans::emmeans(fit, ~ tension | wool), "revpairwise", adjust = "none"
  )
  from_emmeans <- apa_contrasts(contrasts)
  expect_equal(colnames(from_emmeans), colnames(from_model))
  expect_setequal(do.call(paste, from_emmeans), do.call(paste, from_model))
})

test_that("apa_contrasts() labels pairs, and names the adjustment of p and CI", {
  contrasts <- pairs(emmeans::emmeans(wool_fit(), ~ tension | wool))
  result <- apa_contrasts(contrasts)
  s <- as.data.frame(summary(contrasts, infer = TRUE))
  expect_equal(colnames(result), c("Tension", "Difference", "*SE*", "95% CI", "*t*(48)", "*p*"))
  expect_equal(
    result$Tension,
    c("Wool: A", paste0(em, c("L \u2212 M", "L \u2212 H", "M \u2212 H")))[c(1:4, 1:4)] |>
      replace(5, "Wool: B")
  )
  expect_equal(unpad(result$Difference[2:4]), sub("-", minus, sprintf("%.2f", s$estimate[1:3])))
  expect_match(
    plain(apa_note(result, citations = "text")),
    "*p*-values and confidence intervals are adjusted for multiple comparisons with Tukey's method (Kramer, 1956; Tukey, 1953/1994), separately for each level of Wool.",
    fixed = TRUE
  )
  expect_match(apa_note(result), "(the first level minus the second)", fixed = TRUE)
})

test_that("the note names the adjustments emmeans used, not those asked for", {
  means <- tension_means()
  holm <- apa_note(apa_contrasts(pairs(means, adjust = "holm")))
  expect_match(holm, "*p*-values are adjusted for multiple comparisons with Holm's method", fixed = TRUE)
  expect_match(holm, "Confidence intervals are adjusted with the Bonferroni correction.", fixed = TRUE)

  none <- apa_note(apa_contrasts(pairs(means, adjust = "none")))
  expect_match(none, "*p*-values are not adjusted for multiple comparisons.", fixed = TRUE)
  expect_no_match(none, "Confidence intervals are")

  subset <- suppressMessages(apa_contrasts(pairs(means)[1:2]))
  expect_match(apa_note(subset), "\u0160id\u00e1k", fixed = TRUE)
  expect_equal(subset$Contrast[1], paste0("L ", minus, " M"))

  dunnett <- apa_contrasts(emmeans::contrast(means, "trt.vs.ctrl"))
  expect_equal(dunnett$Tension, paste0(c("M ", "H "), minus, " L"))
  expect_match(apa_note(dunnett), "an approximation of Dunnett's method", fixed = TRUE)

  bonferroni <- apa_note(apa_means(update(means, adjust = "bonferroni")))
  expect_match(
    bonferroni,
    "Confidence intervals are adjusted for multiple comparisons with the Bonferroni correction.",
    fixed = TRUE
  )

  cross <- pairs(emmeans::emmeans(wool_fit(), ~ tension | wool))
  cross <- apa_note(apa_contrasts(update(cross, cross.adjust = "bonferroni")))
  expect_match(cross, "also adjusted across the levels of Wool with the Bonferroni correction", fixed = TRUE)
})

test_that("the confidence level of emmeans output is kept", {
  result <- apa_means(update(tension_means(), level = .90))
  expect_equal(colnames(result)[4], "90% CI")
})

test_that("lists with means and contrasts work in both functions", {
  fit <- lm(breaks ~ tension, data = warpbreaks)
  both <- emmeans::emmeans(fit, pairwise ~ tension)
  expect_s3_class(both, "emm_list")
  expect_equal(apa_means(both), apa_means(both$emmeans))
  expect_equal(apa_contrasts(both), apa_contrasts(both$contrasts))
  two <- suppressMessages(emmeans::emmeans(wool_fit(), list(pairwise ~ tension, pairwise ~ wool)))
  expect_error(apa_contrasts(two), "2 sets of contrasts")
})

test_that("contrasts that are not pairs keep their emmeans labels", {
  means <- tension_means()
  poly <- apa_contrasts(emmeans::contrast(means, "poly"))
  expect_equal(colnames(poly)[1:2], c("Contrast", "Estimate"))
  expect_equal(poly$Contrast, c("linear", "quadratic"))
  expect_match(apa_note(poly), "Values are contrasts of estimated marginal means of Breaks.", fixed = TRUE)

  # Labels written by the user, even of a pair
  custom <- apa_contrasts(emmeans::contrast(means, list("High - low" = c(-1, 0, 1))))
  expect_equal(custom$Contrast, paste0("High ", minus, " low"))

  both <- emmeans::emmeans(wool_fit(), ~ tension * wool)
  interaction <- apa_contrasts(emmeans::contrast(both, interaction = "pairwise"))
  expect_equal(interaction$Contrast[1], paste0("(L ", minus, " M) \u00d7 (A ", minus, " B)"))

  # Pairs of cells
  cells <- apa_contrasts(pairs(both))
  expect_equal(cells$Contrast[1], paste0("L, A ", minus, " M, A"))

  # Pairs of pairs are not differences between means
  pairs_of_pairs <- pairs(pairs(emmeans::emmeans(wool_fit(), ~ tension | wool)), by = NULL)
  expect_equal(colnames(apa_contrasts(pairs_of_pairs))[1:2], c("Contrast", "Estimate"))
})

test_that("combined sets of contrasts get the headings that apply", {
  by_wool <- emmeans::emmeans(wool_fit(), ~ tension | wool)
  combined <- rbind(pairs(by_wool), pairs(by_wool, simple = "wool"))
  result <- apa_contrasts(combined)
  headings <- result$Contrast[!startsWith(result$Contrast, em)]
  expect_equal(headings, c("Wool: A", "Wool: B", "Tension: L", "Tension: M", "Tension: H"))
})

test_that("the note gives covariates and variables averaged over", {
  fit <- lm(mpg ~ factor(cyl) + factor(am) + wt, data = mtcars)
  means <- emmeans::emmeans(fit, "cyl")
  note <- apa_note(apa_means(means))
  expect_match(note, "averaged over the levels of Am", fixed = TRUE)
  expect_match(note, sprintf("Wt is held at %.2f.", mean(mtcars$wt)), fixed = TRUE)
  # (Without the spaces that align values)
  two <- lm(mpg ~ factor(cyl) + wt + disp, data = mtcars)
  expect_match(
    apa_note(apa_means(emmeans::emmeans(two, "cyl"))),
    sprintf("are held at %.2f and %.2f, respectively.", mean(mtcars$wt), mean(mtcars$disp)),
    fixed = TRUE
  )
  # Contrasts do not keep the value
  expect_match(apa_note(apa_contrasts(pairs(means))), "Estimates are adjusted for Wt.", fixed = TRUE)
})

test_that("models with a link function are described on their scale", {
  link <- apa_note(apa_means(logit_means()))
  expect_match(link, "Estimates are on the logit scale.", fixed = TRUE)

  response <- apa_means(logit_means(type = "response"))
  expect_equal(colnames(response)[2], "Probability")
  expect_equal(unpad(response$Probability), c(".01", ".21", ".72"))
  expect_match(apa_note(response), "back-transformed from the logit scale", fixed = TRUE)

  odds <- apa_contrasts(pairs(logit_means(type = "response")))
  expect_equal(colnames(odds)[1:2], c("Cyl", "*OR*"))
  expect_equal(odds$Cyl, c("4 / 6", "4 / 8", "6 / 8"))
  expect_true("*z*" %in% colnames(odds))
  note <- plain(apa_note(odds))
  expect_match(note, "the odds at the first level divided by the odds at the second", fixed = TRUE)
  expect_match(note, "*OR* = odds ratio", fixed = TRUE)
  expect_match(note, "back-transformed from the log odds ratio scale, on which the tests were done", fixed = TRUE)

  logits <- apa_contrasts(pairs(logit_means()))
  expect_equal(colnames(logits)[2], "Difference")
  expect_match(apa_note(logits), "Differences are on the logit scale.", fixed = TRUE)

  regrid <- apa_note(apa_contrasts(pairs(emmeans::regrid(logit_means()))))
  expect_match(regrid, "Estimates are on the response scale.", fixed = TRUE)
})

test_that("transformed responses are described on their scale", {
  log_means <- emmeans::emmeans(lm(log(breaks) ~ tension, data = warpbreaks), "tension", type = "response")
  ratios <- apa_contrasts(pairs(log_means))
  expect_equal(colnames(ratios)[2], "Ratio")
  expect_match(apa_note(ratios), "Values are ratios of estimated marginal means of Breaks", fixed = TRUE)

  # Differences of square roots cannot be back-transformed
  sqrt_means <- emmeans::emmeans(lm(sqrt(breaks) ~ tension, data = warpbreaks), "tension", type = "response")
  expect_match(
    apa_note(apa_contrasts(pairs(sqrt_means))),
    "Differences are on the square root scale.",
    fixed = TRUE
  )
  scaled <- emmeans::emmeans(lm(scale(breaks) ~ tension, data = warpbreaks), "tension")
  expect_match(apa_note(apa_means(scaled)), "Estimates are on the standardized scale.", fixed = TRUE)
})

test_that("Cohen's d of emmeans contrasts needs sd", {
  contrasts <- pairs(tension_means())
  expect_false("*d*" %in% colnames(apa_contrasts(contrasts)))
  expect_error(apa_contrasts(contrasts, effect_size = TRUE), "sd")
  result <- apa_contrasts(contrasts, sd = 10)
  s <- as.data.frame(contrasts)
  expect_equal(unpad(result$`*d*`), sprintf("%.2f", s$estimate / 10))
  expect_match(apa_note(result), "Confidence intervals for *d* are not adjusted.", fixed = TRUE)
  expect_error(apa_contrasts(pairs(logit_means()), sd = 1, effect_size = TRUE), "identity link")
})

test_that("labels and format_variable_names apply to emmeans output", {
  contrasts <- pairs(emmeans::emmeans(wool_fit(), ~ tension | wool))
  result <- apa_contrasts(contrasts, labels = c(wool = "Type of Wool", breaks = "Warp Breaks"))
  expect_equal(result$Tension[1], "Type of Wool: A")
  expect_match(apa_note(result), "of Warp Breaks", fixed = TRUE)
  expect_match(apa_note(result), "each level of Type of Wool", fixed = TRUE)
  expect_equal(colnames(apa_contrasts(contrasts, format_variable_names = FALSE))[1], "tension")
})

test_that("arguments for modelbased are ignored with a warning", {
  expect_warning(apa_means(tension_means(), by = "tension"), "ignored")
  expect_warning(apa_contrasts(pairs(tension_means()), p_adjust = "holm"), "p_adjust")
})

test_that("emmeans output that is not supported gives a clear error", {
  means <- tension_means()
  expect_error(apa_contrasts(means), "holds means, not contrasts")
  expect_error(apa_means(pairs(means)), "holds contrasts, not means")
  expect_error(apa_means(summary(means)), "summary")
  expect_error(apa_slopes(means), "does not take")
  expect_error(apa_parameters(means), "apa_means")
  expect_error(suppressMessages(apa_contrasts(update(pairs(means), side = ">"))), "One-sided")
  expect_error(apa_contrasts(emmeans::eff_size(means, sigma = 1, edf = 51)), "eff_size")
  trends <- emmeans::emtrends(lm(mpg ~ wt * factor(cyl), data = mtcars), ~cyl, var = "wt")
  expect_error(apa_means(trends), "apa_slopes")
  expect_error(apa_contrasts(pairs(trends)), "apa_slopes")
})

test_that("tables of emmeans output render", {
  skip_on_cran()
  result <- apa_contrasts(pairs(emmeans::emmeans(wool_fit(), ~ tension | wool)))
  expect_equal(apa_flextable(result, note = TRUE)$body$dataset[[1]], result$Tension)
})

test_that("exponentiated contrasts that are not pairs are described", {
  fit <- glm(carb ~ factor(cyl), family = poisson, data = mtcars)
  means <- emmeans::emmeans(fit, "cyl", type = "response")
  note <- plain(apa_note(apa_contrasts(emmeans::contrast(means, "eff"))))
  expect_match(note, "Values are exponentiated contrasts of estimated marginal means of Carb.", fixed = TRUE)
})
