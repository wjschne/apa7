# Covariate balance (apa_balance())

skip_if_no_balance <- function(package = "WeightIt") {
  skip_on_cran()
  skip_if_not_installed("cobalt")
  skip_if_not_installed(package)
}

balance_data <- function() {
  data("lalonde", package = "cobalt", envir = environment())
  lalonde
}

balance_number <- function(x) as.numeric(gsub("[^0-9.-]", "", gsub("\u2212", "-", x)))

# cobalt's values with the table's settings
cobalt_values <- function(x, ...) {
  suppressMessages(cobalt::bal.tab(x, un = TRUE, disp = "means", binary = "std", ...))
}

test_that("balance of weights is that of cobalt::bal.tab()", {
  skip_if_no_balance()
  d <- balance_data()
  for (estimand in c("ATT", "ATC", "ATE", "ATO", "ATM")) {
    w <- WeightIt::weightit(treat ~ age + race + married, data = d, estimand = estimand)
    b <- cobalt_values(w)$Balance
    v <- balance_values(w, "smd", "std")
    expect_equal(v$values$`SMD Un`, b$Diff.Un, label = estimand)
    expect_equal(v$values$`SMD Adj`, b$Diff.Adj, label = estimand)
    expect_equal(v$values$`M Treated Adj`, b$M.1.Adj)
    expect_equal(v$values$`M Control Un`, b$M.0.Un)
    tbl <- apa_balance(w)
    shown <- balance_number(tbl$`After weighting_*SMD*`)
    expect_equal(shown[!is.na(shown)], abs(round(b$Diff.Adj, 2)) * sign(shown[!is.na(shown)]), tolerance = 1e-6)
  }
})

test_that("standardized differences and effective sizes equal those by hand", {
  skip_if_no_balance()
  d <- balance_data()
  w <- WeightIt::weightit(treat ~ age + educ, data = d, estimand = "ATT")
  v <- balance_values(w, "smd", "std")
  treated <- d$treat == 1
  weighted <- stats::weighted.mean(d$age[!treated], w$weights[!treated])
  by_hand <- (mean(d$age[treated]) - weighted) / stats::sd(d$age[treated])
  expect_equal(v$values$`SMD Adj`[v$values$name == "age"], by_hand)
  expect_equal(v$effective[2], sum(w$weights[!treated])^2 / sum(w$weights[!treated]^2))
  expect_equal(v$n, c(185, 429))
})

test_that("the layout follows the weights, means, and un", {
  skip_if_no_balance()
  d <- balance_data()
  att <- apa_balance(WeightIt::weightit(treat ~ age + race, data = d, estimand = "ATT"))
  expect_s3_class(att, "apa7_tbl")
  # The treated cases all have a weight of 1
  expect_equal(
    colnames(att),
    c(
      "Variable", "Before weighting_Treated *M*", "Before weighting_Control *M*",
      "Before weighting_*SMD*", "After weighting_Control *M*", "After weighting_*SMD*"
    )
  )
  expect_equal(att$Variable, c("Propensity score", "Age", "Race", "\u2003black", "\u2003hispan", "\u2003white"))
  expect_equal(att$`After weighting_*SMD*`[3], "")
  # Proportions have no leading zero
  expect_match(att$`Before weighting_Treated *M*`[4], "^\\D*[.]84")
  w <- WeightIt::weightit(treat ~ age + race, data = d, method = "ebal")
  expect_equal(sum(grepl("After", colnames(apa_balance(w)))), 3)
  expect_equal(colnames(apa_balance(w, means = FALSE, unadjusted = FALSE)), c("Variable", "After weighting_*SMD*"))
  # Without a "before" part, every group has its means
  expect_equal(
    ncol(apa_balance(WeightIt::weightit(treat ~ age, data = d, estimand = "ATT"), unadjusted = FALSE)),
    4
  )
  expect_equal(apa_balance(w, labels = c(age = "Age in years"))$Variable[1], "Age in years")
})

test_that("raw differences, variance ratios, and KS statistics are those of cobalt", {
  skip_if_no_balance()
  d <- balance_data()
  w <- WeightIt::weightit(treat ~ age + married, data = d)
  b <- suppressMessages(cobalt::bal.tab(w, un = TRUE, stats = c("m", "v", "ks")))$Balance
  v <- balance_values(w, c("smd", "vr", "ks"), "raw")$values
  expect_equal(v$`SMD Adj`, b$Diff.Adj)
  expect_equal(v$`V_ratio Un`, b$V.Ratio.Un)
  expect_equal(v$`KS Adj`, b$KS.Adj)
  tbl <- apa_balance(w, statistics = c("smd", "vr", "ks"), binary = "raw", means = FALSE)
  expect_equal(ncol(tbl), 7)
  # Binary covariates have no variance ratio
  expect_equal(trimws(tbl$`Before weighting_*VR*`[3]), "")
  note <- apa_note(tbl)
  expect_match(note, "differences in proportions, which are not standardized", fixed = TRUE)
  expect_match(note, "the variance of Treated divided by that of Control", fixed = TRUE)
  expect_equal(v$`V_ratio Un`[2], stats::var(d$age[d$treat == 1]) / stats::var(d$age[d$treat == 0]))
  expect_no_match(apa_note(apa_balance(w)), "not standardized")
})

test_that("effects in a focal group are divided by its standard deviation", {
  skip_if_no_balance()
  d <- balance_data()
  d$program <- factor(ifelse(d$treat == 1, "job_training", "none"))
  # The first level of the factor is the treated group
  w <- WeightIt::weightit(program ~ age, data = d, estimand = "ATT", focal = "job_training")
  v <- balance_values(w, "smd", "std")
  age <- split(d$age, d$program)
  expect_equal(
    abs(v$values$`SMD Un`[v$values$name == "age"]),
    abs(mean(age$none) - mean(age$job_training)) / stats::sd(age$job_training)
  )
  tbl <- apa_balance(w)
  # Underscores in names of groups do not make header levels (TAB-1)
  expect_true("Before weighting_job training *M*" %in% colnames(tbl))
  expect_match(apa_note(tbl), "(none minus job training)", fixed = TRUE)
  expect_match(apa_note(tbl), "standard deviation of the job training group", fixed = TRUE)
})

test_that("several groups have the largest difference between any two", {
  skip_if_no_balance()
  d <- balance_data()
  w <- WeightIt::weightit(race ~ age + married, data = d)
  b <- cobalt_values(w)$Balance.Across.Pairs
  v <- balance_values(w, "smd", "std")
  expect_equal(v$values$`SMD Un`, b$Max.Diff.Un)
  expect_equal(v$values$`SMD Adj`, b$Max.Diff.Adj)
  for (g in levels(d$race)) {
    expect_equal(v$values[[paste("M", g, "Un")]][1], mean(d$age[d$race == g]))
    expect_equal(
      v$values[[paste("M", g, "Adj")]][1],
      stats::weighted.mean(d$age[d$race == g], w$weights[d$race == g])
    )
  }
  tbl <- apa_balance(w)
  expect_true("After weighting_Largest *SMD*" %in% colnames(tbl))
  expect_match(apa_note(tbl), "between any two groups", fixed = TRUE)
  focal <- WeightIt::weightit(race ~ age, data = d, estimand = "ATT", focal = "white")
  expect_match(apa_note(apa_balance(focal)), "standard deviation of the white group", fixed = TRUE)
})

test_that("continuous treatments have correlations", {
  skip_if_no_balance()
  d <- balance_data()
  w <- WeightIt::weightit(educ ~ age + married, data = d, method = "ebal")
  v <- balance_values(w, "smd", "std")
  expect_equal(v$values$`r Un`[1], stats::cor(d$age, d$educ))
  # (cobalt divides by the population SD of binary covariates)
  expect_equal(v$values$`r Un`, cobalt_values(w)$Balance$Corr.Un)
  expect_equal(v$values$`r Adj`, cobalt_values(w)$Balance$Corr.Adj)
  tbl <- apa_balance(w)
  expect_true("Before weighting_*r*" %in% colnames(tbl))
  expect_match(apa_note(tbl), "Correlations are those of the covariates with the treatment", fixed = TRUE)
  expect_error(apa_balance(w, statistics = "ks"), "continuous treatments")
})

test_that("balance of matches is that of cobalt, and the note describes the match", {
  skip_if_no_balance("MatchIt")
  d <- balance_data()
  m <- MatchIt::matchit(treat ~ age + race, data = d)
  b <- cobalt_values(m)$Balance
  v <- balance_values(m, "smd", "std")
  expect_equal(v$values$`SMD Adj`, b$Diff.Adj)
  tbl <- apa_balance(m)
  expect_true("After matching_*SMD*" %in% colnames(tbl))
  note <- apa_note(tbl, citations = "none")
  expect_match(note, "1:1 nearest neighbor matching without replacement on propensity scores", fixed = TRUE)
  expect_match(note, "370 cases remain", fixed = TRUE)
  expect_no_match(note, "effective")
  # With replacement, the controls have different weights
  m2 <- MatchIt::matchit(treat ~ age + race, data = d, replace = TRUE)
  obs <- cobalt_values(m2)$Observations
  expect_equal(balance_values(m2, "smd", "std")$effective, c(obs["Matched (ESS)", "Treated"], obs["Matched (ESS)", "Control"]))
  expect_match(apa_note(apa_balance(m2)), "effective sample sizes after matching", fixed = TRUE)
  # Subclasses
  m3 <- MatchIt::matchit(treat ~ age, data = d, method = "subclass")
  b3 <- cobalt_values(m3)$Balance.Across.Subclass
  expect_equal(balance_values(m3, "smd", "std")$values$`SMD Adj`, b3$Diff.Adj)
  expect_match(apa_note(apa_balance(m3)), "subclassification", fixed = TRUE)
  # Other distances, and no matching yet
  expect_match(
    apa_note(apa_balance(MatchIt::matchit(treat ~ age, data = d, distance = "mahalanobis"))),
    "Mahalanobis distances",
    fixed = TRUE
  )
  m0 <- MatchIt::matchit(treat ~ age, data = d, method = NULL)
  expect_false(any(grepl("After", colnames(apa_balance(m0)))))
})

test_that("missing values of covariates are labeled", {
  skip_if_no_balance()
  d <- balance_data()
  d$age[1:5] <- NA
  w <- suppressWarnings(WeightIt::weightit(treat ~ age + educ, data = d, missing = "ind"))
  tbl <- apa_balance(w)
  expect_true("Age (missing)" %in% tbl$Variable)
  expect_match(apa_note(tbl), "missing values are from the other cases", fixed = TRUE)
})

test_that("unsupported input of apa_balance() gives errors", {
  expect_error(apa_balance(lm(mpg ~ wt, data = mtcars)), "must be the output of")
  expect_error(apa_balance(structure(list(), class = c("weightitMSM", "weightit"))), "longitudinal weights")
  expect_error(apa_balance(structure(list(), class = "mimids")), "multiply imputed")
  skip_if_no_balance()
  w <- WeightIt::weightit(treat ~ age, data = balance_data())
  expect_error(apa_balance(w, statistics = "t"), "must contain only")
  expect_error(apa_balance(w, means = NA), "must be")
})

test_that("a focal group can have the name of a kind of standard deviation", {
  skip_on_cran()
  skip_if_not_installed("WeightIt")
  skip_if_not_installed("cobalt")
  data("lalonde", package = "cobalt", envir = environment())
  lalonde$arm <- factor(rep(c("control", "drug A", "pooled"), length.out = nrow(lalonde)))
  for (group in levels(lalonde$arm)) {
    w <- WeightIt::weightit(arm ~ age + educ, lalonde, method = "glm", estimand = "ATT", focal = group)
    expect_match(apa_note(apa_balance(w)), paste("standard deviation of the", group, "group"), fixed = TRUE)
  }
})

test_that("mahvars and negative means are handled", {
  skip_on_cran()
  skip_if_not_installed("MatchIt")
  skip_if_not_installed("cobalt")
  data("lalonde", package = "cobalt", envir = environment())
  m <- MatchIt::matchit(treat ~ age + educ, lalonde, mahvars = ~age)
  note <- apa_note(apa_balance(m))
  expect_match(note, "on Mahalanobis distances in MatchIt", fixed = TRUE)
  expect_no_match(note, "propensity scores", fixed = TRUE)
  # Proportions have no leading zero in a column with negative means (FMT-3)
  lalonde$z <- as.numeric(scale(lalonde$age))
  tbl <- apa_balance(MatchIt::matchit(treat ~ z + married, lalonde))
  married <- unlist(tbl[tbl$Variable == "Married", grepl("\\*M\\*", names(tbl))])
  expect_no_match(married, "0[.]")
})

test_that("the note gives the calipers and the cases left unmatched", {
  skip_if_no_balance("MatchIt")
  lalonde <- balance_data()
  note <- apa_note(apa_balance(MatchIt::matchit(treat ~ age + educ, lalonde, caliper = .001)))
  m <- MatchIt::matchit(treat ~ age + educ, lalonde, caliper = .001)
  left <- sum(m$weights[lalonde$treat == 1] == 0)
  expect_match(note, "Matched cases differ by no more than 0.001 standard deviations in propensity scores.", fixed = TRUE)
  expect_match(note, paste0("Of the 185 cases in the Treated group, ", left, " are unmatched, so effects"), fixed = TRUE)

  several <- MatchIt::matchit(
    treat ~ age + educ, lalonde,
    caliper = c(.2, age = 2), std.caliper = c(TRUE, FALSE), link = "linear.logit"
  )
  expect_match(
    apa_note(apa_balance(several)),
    "no more than 0.2 standard deviations in the logit of the propensity score and 2 in Age.",
    fixed = TRUE
  )
  # A caliper whose units are not in the call is in the units of the distance
  size <- .2
  named <- MatchIt::matchit(treat ~ age + educ, lalonde, caliper = size)
  expect_match(
    apa_note(apa_balance(named)),
    paste0("no more than ", signif(named$caliper, 3), " in propensity scores."),
    fixed = TRUE
  )
  plain <- apa_note(apa_balance(MatchIt::matchit(treat ~ age + educ, lalonde)))
  expect_no_match(plain, "no more than|unmatched")
})

test_that("groups have the names of the treatment's levels or group_names", {
  # (With ordinary spaces)
  note <- \(...) gsub("\u00a0", " ", apa_note(...))
  skip_if_no_balance("MatchIt")
  data("lalonde", package = "cobalt", envir = environment())
  d <- lalonde
  d$program <- factor(d$treat, labels = c("Waitlist", "Training"))
  coded <- MatchIt::matchit(treat ~ age + educ, data = d)
  plain <- apa_balance(coded)
  rename <- \(x) gsub("Control", "Waitlist", gsub("Treated", "Training", x))
  given <- apa_balance(coded, group_names = c("Waitlist", "Training"))
  expect_identical(colnames(given), rename(colnames(plain)))
  expect_identical(unname(lapply(given, as.character)), unname(lapply(plain, as.character)))
  expect_identical(note(given), rename(note(plain)))
  # Matched by a factor, with and without a propensity score model
  for (distance in c("glm", "mahalanobis")) {
    by_factor <- apa_balance(MatchIt::matchit(program ~ age + educ, data = d, distance = distance))
    expect_match(paste(colnames(by_factor), collapse = " "), "Training \\*M\\*.*Waitlist \\*M\\*")
    expect_match(note(by_factor), "(Training: *n* = 185; Waitlist: *n* = 429)", fixed = TRUE)
  }
  subclasses <- apa_balance(MatchIt::matchit(program ~ age + educ, data = d, method = "subclass"))
  expect_match(note(subclasses), "(Training: *n* = 185; Waitlist: *n* = 429)", fixed = TRUE)
  expect_error(apa_balance(coded, group_names = "A"), "2 different names")

  skip_if_no_balance("WeightIt")
  focal <- WeightIt::weightit(race ~ age + educ, data = d, estimand = "ATT", focal = "black")
  shown <- apa_balance(focal, group_names = c("B", "H", "W"))
  expect_match(note(shown), "standard deviation of the B group", fixed = TRUE)
  expect_match(note(shown), "B: *n* = 243", fixed = TRUE)
  dose <- WeightIt::weightit(re74 ~ age + educ, data = d)
  expect_error(apa_balance(dose, group_names = c("A", "B")), "not continuous")
})

test_that("the estimand names the focal group as the rest of the note does", {
  skip_if_no_balance("WeightIt")
  d <- balance_data()
  w <- WeightIt::weightit(race ~ age + educ, data = d, estimand = "ATT", focal = "hispan")
  note <- apa_note(apa_balance(w, group_names = c("Black", "Hispanic", "White")))
  expect_match(note, "treatment effect in the Hispanic group (ATT)", fixed = TRUE)
  expect_no_match(note, "hispan ", fixed = TRUE)
  expect_match(apa_note(apa_balance(w)), "treatment effect in the hispan group (ATT)", fixed = TRUE)
})
