library(apa7)
library(testthat)

hs_model <- "visual =~ x1 + x2 + x3
             textual =~ x4 + x5 + x6
             speed =~ x7 + x8 + x9"

test_that("apa_performance.lavaan shows the standard fit indices", {
  skip_if_not_installed("lavaan")
  fit <- lavaan::cfa(hs_model, data = lavaan::HolzingerSwineford1939)
  result <- apa_performance(fit)
  expect_equal(
    colnames(result),
    c("*&chi;*^2^", "*df*", "*p*", "CFI", "TLI", "RMSEA", "90% CI", "SRMR")
  )
  fm <- lavaan::fitMeasures(fit)
  expect_equal(as_num(result$`*&chi;*^2^`), round(unname(fm["chisq"]), 2))
  expect_equal(as_num(result$CFI), round(unname(fm["cfi"]), 2))
  expect_equal(
    unname(ci_bounds(result$`90% CI`)[1, ]),
    round(unname(fm[c("rmsea.ci.lower", "rmsea.ci.upper")]), 2)
  )
  note <- apa_note(result)
  expect_match(note, "*N*\u00A0=\u00A0301. Estimation used maximum likelihood (ML).", fixed = TRUE)
  expect_match(note, "TLI\u00A0=\u00A0Tucker–Lewis index", fixed = TRUE)
  expect_match(note, "CI\u00A0=\u00A0confidence interval for RMSEA", fixed = TRUE)
  expect_no_match(note, "scaled", fixed = TRUE)
})

test_that("robust estimators use scaled tests and robust indices", {
  skip_on_cran()
  skip_if_not_installed("lavaan")
  fit <- lavaan::cfa(
    hs_model,
    data = lavaan::HolzingerSwineford1939,
    estimator = "MLR",
    missing = "fiml"
  )
  result <- apa_performance(fit)
  fm <- lavaan::fitMeasures(fit)
  expect_equal(as_num(result$`*&chi;*^2^`), round(unname(fm["chisq.scaled"]), 2))
  expect_equal(as_num(result$CFI), round(unname(fm["cfi.robust"]), 2))
  note <- apa_note(result)
  expect_match(note, "robust maximum likelihood (MLR)", fixed = TRUE)
  expect_match(note, "CFI, TLI, and RMSEA are the robust versions", fixed = TRUE)
  expect_match(note, "full information maximum likelihood", fixed = TRUE)
})

test_that("WLSMV uses scaled indices when robust ones are unavailable", {
  skip_if_not_installed("lavaan")
  d <- lavaan::HolzingerSwineford1939
  for (v in c("x1", "x2", "x3")) d[[v]] <- cut(d[[v]], 3)
  fit <- lavaan::cfa(hs_model, data = d, ordered = c("x1", "x2", "x3"))
  result <- apa_performance(fit)
  fm <- lavaan::fitMeasures(fit)
  expect_equal(as_num(result$CFI), round(unname(fm["cfi.scaled"]), 2))
  note <- apa_note(result)
  expect_match(note, "(WLSMV)", fixed = TRUE)
  expect_match(note, "are the scaled versions", fixed = TRUE)
})

test_that("lists of lavaan models keep the note; metrics can be chosen", {
  skip_on_cran()
  skip_if_not_installed("lavaan")
  fit3 <- lavaan::cfa(hs_model, data = lavaan::HolzingerSwineford1939)
  fit1 <- lavaan::cfa(
    "g =~ x1 + x2 + x3 + x4 + x5 + x6 + x7 + x8 + x9",
    data = lavaan::HolzingerSwineford1939
  )
  result <- apa_performance(list(`One factor` = fit1, `Three factors` = fit3))
  expect_equal(result$Model, c("One factor", "Three factors"))
  expect_true(is_ci_md(result$`90% CI`))
  expect_match(apa_note(result), "*N*\u00A0=\u00A0301.", fixed = TRUE)

  expect_equal(
    colnames(apa_performance(fit3, metrics = c("CFI", "AIC"))),
    c("CFI", "*AIC*")
  )
  expect_equal(ncol(apa_performance(fit3, metrics = "all")), 10)
  expect_error(apa_performance(fit3, metrics = "GFI"), "Choose from")
})

sem_model <- paste(
  sep = "\n",
  hs_model,
  "textual ~ a * visual
   speed ~ b * textual + c * visual
   indirect := a * b"
)

test_that("apa_parameters.lavaan shows standardized estimates under headings", {
  skip_on_cran()
  skip_if_not_installed("lavaan")
  fit <- lavaan::sem(sem_model, data = lavaan::HolzingerSwineford1939)
  result <- apa_parameters(fit)
  expect_equal(colnames(result), c("Parameter", "&beta;", "*SE*", "*p*"))
  expect_equal(
    result$Parameter[c(1, 11, 15)],
    c("Factor loadings", "Regressions", "Defined parameters")
  )
  expect_true(all(c(
    " Visual → X1", " Textual ← Visual", " Indirect"
  ) %in% result$Parameter))
  ss <- lavaan::standardizedSolution(fit)
  expect_equal(
    as_num(result$`&beta;`[2]),
    round(ss$est.std[ss$lhs == "visual" & ss$rhs == "x1"], 2)
  )
  note <- apa_note(result)
  expect_match(note, "Estimates are fully standardized", fixed = TRUE)
  expect_match(note, "*N*\u00A0=\u00A0301.", fixed = TRUE)
  # Labels and headings survive flextables
  expect_equal(apa_flextable(result)$body$dataset[[1]], result$Parameter)
})

test_that("CFA correlations and unstandardized estimates with fixed markers", {
  skip_if_not_installed("lavaan")
  fit <- lavaan::cfa(hs_model, data = lavaan::HolzingerSwineford1939)
  result <- apa_parameters(fit)
  expect_true("Correlations" %in% result$Parameter)
  expect_true(" Visual ↔ Textual" %in% result$Parameter)

  result_b <- apa_parameters(fit, standardize = FALSE)
  expect_equal(colnames(result_b), c("Parameter", "*B*", "*SE*", "*p*"))
  expect_true("Covariances" %in% result_b$Parameter)
  marker <- result_b$Parameter == " Visual → X1"
  expect_equal(trimws(result_b$`*SE*`[marker]), "")
  expect_match(
    apa_note(result_b),
    "the loadings Visual → X1, Textual → X4, and Speed → X7 were fixed at 1",
    fixed = TRUE
  )
})

test_that("variances and CIs can be added; fixed standardized values are not tested", {
  skip_if_not_installed("lavaan")
  fit <- lavaan::cfa("visual =~ x1 + x2 + x3", data = lavaan::HolzingerSwineford1939)
  result <- apa_parameters(
    fit,
    variances = TRUE,
    predictor_parameters = c("Parameter", "Std_Coefficient", "SE", "CI", "p")
  )
  expect_true(all(c("Variances", " X1 (residual)") %in% result$Parameter))
  expect_true(is_ci_md(result$`95% CI`))
  expect_false(any(grepl("0.", result$`95% CI`, fixed = TRUE)))
  latent <- result$Parameter == " Visual"
  expect_equal(trimws(result$`*SE*`[latent]), "")
})

test_that("robust and bootstrap standard errors are named", {
  skip_on_cran()
  skip_if_not_installed("lavaan")
  fit_r <- lavaan::cfa(hs_model, data = lavaan::HolzingerSwineford1939, estimator = "MLR")
  expect_match(apa_note(apa_parameters(fit_r)), "Standard errors are robust.", fixed = TRUE)
  set.seed(1)
  fit_b <- lavaan::cfa(
    "visual =~ x1 + x2 + x3",
    data = lavaan::HolzingerSwineford1939,
    se = "bootstrap",
    bootstrap = 20
  )
  # Few bootstrap samples (for speed) give warnings about interval endpoints
  note_b <- suppressWarnings(apa_note(apa_parameters(fit_b)))
  expect_match(note_b, "20 bootstrap samples", fixed = TRUE)
})

test_that("RMSEA intervals keep decimals at 0; bootstrap CIs are named percentile", {
  skip_on_cran()
  skip_if_not_installed("lavaan")
  pd_model <- "ind60 =~ x1 + x2 + x3
               dem60 =~ y1 + y2 + y3 + y4
               dem65 =~ y5 + y6 + y7 + y8
               dem60 ~ ind60
               dem65 ~ ind60 + dem60
               y1 ~~ y5
               y2 ~~ y4 + y6
               y3 ~~ y7
               y4 ~~ y8
               y6 ~~ y8"
  fit <- lavaan::sem(pd_model, data = lavaan::PoliticalDemocracy)
  expect_equal(apa_performance(fit)$`90% CI`, "[.00, .09]")

  set.seed(1)
  fit_b <- suppressWarnings(lavaan::cfa(
    "visual =~ x1 + x2 + x3",
    data = lavaan::HolzingerSwineford1939,
    se = "bootstrap",
    bootstrap = 20
  ))
  note <- suppressWarnings(apa_note(apa_parameters(
    fit_b,
    standardize = FALSE,
    predictor_parameters = c("Parameter", "Coefficient", "SE", "CI")
  )))
  expect_match(note, "confidence intervals are bootstrap percentile intervals", fixed = TRUE)
})

cross_model <- "visual =~ x1 + x2 + x3 + x9
                textual =~ x4 + x5 + x6
                speed =~ x7 + x8 + x9"

test_that("apa_loadings() shows standardized CFA loadings sorted as in EFA", {
  skip_on_cran()
  skip_if_not_installed("lavaan")
  fit <- lavaan::cfa(cross_model, data = lavaan::HolzingerSwineford1939)
  result <- apa_loadings(fit, communality = TRUE)
  expect_equal(colnames(result), c("Variable", "Visual", "Textual", "Speed", "*h*^2^"))
  # Grouped by the factor with the largest loading, largest first; X9 loads
  # more on Speed than on Visual
  expect_equal(result$Variable, paste0("X", c(1, 3, 2, 5, 4, 6, 8, 7, 9)))
  std <- lavaan::lavInspect(fit, "std")
  row <- \(v) result$Variable == v
  expect_equal(as_num(result$Visual[row("X1")]), round(std$lambda["x1", "visual"], 2))
  # The cross-loading is shown; loadings fixed at 0 are blank
  expect_equal(as_num(result$Visual[row("X9")]), round(std$lambda["x9", "visual"], 2))
  expect_equal(as_num(result$Speed[row("X9")]), round(std$lambda["x9", "speed"], 2))
  expect_equal(trimws(result$Textual[row("X1")]), "")
  expect_equal(
    as_num(result$`*h*^2^`[row("X1")]),
    round(1 - diag(std$theta)[["x1"]], 2)
  )
  note <- apa_note(result)
  expect_match(note, "*N*\u00A0=\u00A0301. Estimation used maximum likelihood (ML).", fixed = TRUE)
  expect_match(note, "fully standardized estimates from a confirmatory factor analysis", fixed = TRUE)
  expect_match(note, "Blank cells are loadings fixed at 0.", fixed = TRUE)
  expect_no_match(note, "omitted", fixed = TRUE)
  expect_no_match(note, "pattern coefficients", fixed = TRUE)
  expect_equal(apa_flextable(result)$body$dataset[[1]], result$Variable)

  # Syntax order, cutoffs, and names can be chosen
  unsorted <- apa_loadings(
    fit,
    sort_loading = FALSE,
    min_loading = .5,
    factor_names = c(speed = "Processing speed")
  )
  expect_equal(unsorted$Variable, paste0("X", c(1, 2, 3, 9, 4:8)))
  expect_equal(colnames(unsorted)[4], "Processing speed")
  expect_equal(trimws(unsorted$Visual[unsorted$Variable == "X9"]), "")
  expect_match(apa_note(unsorted), "smaller than .50", fixed = TRUE)
})

test_that("apa_factor_cor() shows latent correlations for lavaan models", {
  skip_if_not_installed("lavaan")
  fit <- lavaan::cfa(hs_model, data = lavaan::HolzingerSwineford1939)
  result <- apa_factor_cor(fit)
  expect_equal(result$Factor, c("1. Visual", "2. Textual", "3. Speed"))
  cor_lv <- lavaan::lavInspect(fit, "cor.lv")
  expect_equal(as_num(result$`1`[2]), round(cor_lv["textual", "visual"], 2))
  expect_match(apa_note(result), "from the fully standardized solution.", fixed = TRUE)
  expect_no_match(apa_note(result), "implied", fixed = TRUE)

  fit_sem <- lavaan::sem(sem_model, data = lavaan::HolzingerSwineford1939)
  expect_match(apa_note(apa_factor_cor(fit_sem)), "implied by the model", fixed = TRUE)

  fit_1 <- lavaan::cfa("visual =~ x1 + x2 + x3", data = lavaan::HolzingerSwineford1939)
  expect_error(apa_factor_cor(fit_1), "one-factor")
  expect_no_match(apa_note(apa_loadings(fit_1)), "Blank cells", fixed = TRUE)
})

test_that("higher-order factors are left out of the loadings", {
  skip_if_not_installed("lavaan")
  fit <- lavaan::cfa(
    paste(sep = "\n", hs_model, "g =~ visual + textual + speed"),
    data = lavaan::HolzingerSwineford1939
  )
  expect_equal(colnames(apa_loadings(fit))[-1], c("Visual", "Textual", "Speed"))
})

test_that("apa_loadings() shows the groups side by side", {
  skip_on_cran()
  skip_if_not_installed("lavaan")
  fit <- lavaan::cfa(
    cross_model,
    data = lavaan::HolzingerSwineford1939,
    group = "school",
    group.equal = "loadings",
    group.partial = "visual=~x9"
  )
  result <- apa_loadings(fit, communality = TRUE)
  expect_equal(
    colnames(result),
    c("Variable", paste0(
      rep(c("Pasteur_", "Grant-White_"), each = 3),
      c("&lambda;", "*SE*", "*h*^2^")
    ))
  )
  # Under a heading for each factor, in the order of the model syntax. X9
  # loads on two factors, so it is under both.
  item <- \(x) paste0("\u2003X", x)
  expect_equal(
    result$Variable,
    c("Visual", item(c(1:3, 9)), "Textual", item(4:6), "Speed", item(7:9))
  )
  # Every number is lavaan's
  ss <- lavaan::standardizedSolution(fit)
  ss <- ss[ss$op == "=~", ]
  ss <- ss[order(match(ss$lhs, c("visual", "textual", "speed"))), ]
  r2 <- lavaan::lavInspect(fit, "rsquare")
  cells <- result[startsWith(result$Variable, "\u2003"), ]
  for (g in 1:2) {
    s <- ss[ss$group == g, ]
    shown <- cells[startsWith(colnames(cells), c("Pasteur", "Grant-White")[g])]
    expect_equal(as_num(shown[[1]]), round(s$est.std, 2))
    expect_equal(as_num(shown[[2]]), round(s$se, 2))
    expect_equal(as_num(shown[[3]]), round(unname(r2[[g]][s$rhs]), 2))
  }

  note <- apa_note(result)
  expect_match(note, "*N*\u00A0=\u00A0301 (Pasteur: *n*\u00A0=\u00A0156; Grant-White: *n*\u00A0=\u00A0145).", fixed = TRUE)
  expect_match(note, "from a multiple-group confirmatory factor analysis, and their standard errors are for the standardized estimates.", fixed = TRUE)
  expect_match(note, "Loadings were constrained to be equal across groups, except Visual \u2192 X9.", fixed = TRUE)
  expect_match(note, "Standardized estimates of equal parameters can differ", fixed = TRUE)
  expect_match(note, "&lambda;\u00A0=\u00A0standardized factor loading", fixed = TRUE)
  # Both groups have every loading that is in the table
  expect_no_match(note, "Blank cells", fixed = TRUE)

  ft <- apa_flextable(result)
  expect_equal(ft$body$dataset[[1]], result$Variable)
  expect_true(all(c("Pasteur", "Grant-White") %in% unlist(ft$header$dataset[1, ])))
})

test_that("the options of apa_loadings() work with several groups", {
  skip_on_cran()
  skip_if_not_installed("lavaan")
  fit <- lavaan::cfa(
    cross_model,
    data = lavaan::HolzingerSwineford1939,
    group = "school"
  )
  item <- \(x) paste0("\u2003X", x)
  L <- purrr::map(lavaan::lavInspect(fit, "std"), "lambda")

  # Sorted by the average size of the loadings
  size <- (abs(L[[1]]) + abs(L[[2]]))[c("x4", "x5", "x6"), "textual"]
  sorted <- apa_loadings(fit, sort_loading = TRUE)
  expect_equal(
    sorted$Variable[match("Textual", sorted$Variable) + 1:3],
    item(sub("x", "", names(sort(size, decreasing = TRUE))))
  )

  # Small loadings are blank with their standard errors, and rows without a
  # loading are left out
  cut <- apa_loadings(fit, min_loading = .45)
  x2 <- cut$Variable == item(2)
  expect_equal(trimws(cut$`Pasteur_&lambda;`[x2]), "")
  expect_equal(trimws(cut$`Pasteur_*SE*`[x2]), "")
  expect_equal(as_num(cut$`Grant-White_&lambda;`[x2]), round(L[[2]]["x2", "visual"], 2))
  expect_equal(sum(cut$Variable == item(9)), sum(pmax(abs(L[[1]]), abs(L[[2]]))["x9", ] >= .45))
  expect_match(apa_note(cut), "smaller than .45", fixed = TRUE)

  # The largest loading in each group is bold
  bold <- apa_loadings(fit, bold_max = TRUE)
  is_bold <- grepl("**", bold$`Pasteur_&lambda;`, fixed = TRUE)
  x9 <- bold$Variable == item(9)
  expect_equal(is_bold[x9], unname(L[[1]]["x9", c("visual", "speed")] == max(L[[1]]["x9", ])))
  expect_true(all(is_bold[startsWith(bold$Variable, "\u2003") & !x9]))
  expect_match(apa_note(bold), "in each group is in bold", fixed = TRUE)

  named <- apa_loadings(
    fit,
    factor_names = c(speed = "Processing speed"),
    labels = c(x1 = "Visual perception"),
    uniqueness = TRUE,
    complexity = TRUE,
    digits = 3
  )
  expect_true(all(c("Processing speed", "\u2003Visual perception") %in% named$Variable))
  expect_equal(
    as_num(named$`Pasteur_&lambda;`[2]),
    round(L[[1]]["x1", "visual"], 3)
  )
  x9 <- which(named$Variable == item(9))[1]
  l9 <- L[[1]]["x9", ]
  expect_equal(as_num(named$Pasteur_Complexity[x9]), round(sum(l9^2)^2 / sum(l9^4), 3))

  expect_error(apa_loadings(fit, variance = TRUE), "not available for multiple-group")
  expect_error(apa_loadings(fit, factor_names = "a"), "3 factors")
  expect_error(apa_factor_cor(fit), "multiple-group")
})

test_that("the groups can have different loadings, and no standard errors", {
  skip_on_cran()
  skip_if_not_installed("lavaan")
  d <- lavaan::HolzingerSwineford1939
  fit <- lavaan::cfa(
    "group: 1
     visual =~ x1 + x2 + x3
     group: 2
     visual =~ x1 + x2 + x3 + x4
     speed =~ x7 + x8 + x9",
    data = d,
    group = "school",
    estimator = "MLR"
  )
  result <- apa_loadings(fit, uniqueness = TRUE)
  x4 <- result$Variable == "\u2003X4"
  pasteur <- startsWith(colnames(result), "Pasteur")
  expect_equal(unlist(result[x4, pasteur], use.names = FALSE), rep("", 3))
  L <- lavaan::lavInspect(fit, "std")[[2]]$lambda
  expect_equal(as_num(result$`Grant-White_&lambda;`[x4]), round(L["x4", "visual"], 2))
  expect_equal(tail(result$Variable, 4), c("Speed", paste0("\u2003X", 7:9)))
  note <- apa_note(result)
  expect_match(note, "Blank cells are loadings that are not in the group's model.", fixed = TRUE)
  expect_match(note, "Standard errors are robust.", fixed = TRUE)
  expect_no_match(note, "constrained", fixed = TRUE)

  # Higher-order factors are left out
  fit_none <- lavaan::cfa(
    paste(sep = "\n", hs_model, "g =~ visual + textual + speed"),
    data = d,
    group = "school",
    se = "none"
  )
  result <- apa_loadings(fit_none)
  expect_equal(
    colnames(result),
    c("Variable", "Pasteur_&lambda;", "Grant-White_&lambda;")
  )
  expect_false("G" %in% result$Variable)
  expect_no_match(apa_note(result), "standard errors", ignore.case = TRUE)
})

invariance_fits <- function(...) {
  d <- lavaan::HolzingerSwineford1939
  list(
    Configural = lavaan::cfa(hs_model, d, group = "school", ...),
    Metric = lavaan::cfa(hs_model, d, group = "school", group.equal = "loadings", ...),
    Scalar = lavaan::cfa(
      hs_model, d,
      group = "school",
      group.equal = c("loadings", "intercepts"),
      ...
    )
  )
}

test_that("apa_performance_comparison() compares each lavaan model with the previous one", {
  skip_on_cran()
  skip_if_not_installed("lavaan")
  fits <- invariance_fits()
  result <- apa_performance_comparison(fits)
  spanner <- "Change from previous model_"
  expect_equal(
    colnames(result),
    c(
      "Model", "*&chi;*^2^", "*df*", "CFI", "RMSEA", "90% CI", "SRMR",
      paste0(spanner, c("&Delta;*&chi;*^2^", "&Delta;*df*", "*p*", "&Delta;CFI", "&Delta;RMSEA"))
    )
  )
  expect_equal(result$Model, c("Configural", "Metric", "Scalar"))
  # The first model has nothing to be compared with
  expect_true(all(trimws(unlist(result[1, -(1:7)])) == ""))

  lrt <- lavaan::lavTestLRT(fits$Metric, fits$Scalar)
  expect_equal(
    as_num(result[[paste0(spanner, "&Delta;*&chi;*^2^")]][3]),
    round(lrt$`Chisq diff`[2], 2)
  )
  expect_equal(trimws(result[[paste0(spanner, "&Delta;*df*")]][3]), "6")
  cfi <- purrr::map_dbl(fits, \(f) lavaan::fitMeasures(f, "cfi"))
  expect_equal(
    as_num(result[[paste0(spanner, "&Delta;CFI")]][3]),
    round(cfi[[3]] - cfi[[2]], 3)
  )
  note <- apa_note(result)
  expect_match(note, "&Delta;\u00A0=\u00A0change from the previous model.", fixed = TRUE)
  expect_match(note, "is a likelihood ratio (*&chi;*^2^ difference) test.", fixed = TRUE)
  expect_equal(apa_flextable(result)$body$dataset$Model, result$Model)
})

test_that("robust lavaan comparisons name the scaled difference test", {
  skip_on_cran()
  skip_if_not_installed("lavaan")
  fits <- invariance_fits(estimator = "MLR")
  result <- apa_performance_comparison(
    fits[1:2],
    metrics = c("CFI", "deltaChi2", "deltaChi2_df", "p_deltaChi2", "deltaSRMR")
  )
  expect_equal(ncol(result), 6)
  lrt <- lavaan::lavTestLRT(fits$Configural, fits$Metric)
  expect_equal(
    as_num(result$`Change from previous model_&Delta;*&chi;*^2^`[2]),
    round(lrt$`Chisq diff`[2], 2)
  )
  expect_match(
    apa_note(result),
    "the scaled *&chi;*^2^ difference test of Satorra and Bentler (2001)",
    fixed = TRUE
  )
  expect_match(
    apa_note(result, citations = "keys"),
    "the scaled *&chi;*^2^ difference test of @satorraScaledDifferenceChisquare2001",
    fixed = TRUE
  )
  # Changes in fit indices alone have no difference test
  only_delta <- apa_performance_comparison(fits[1:2], metrics = "deltaCFI")
  expect_equal(colnames(only_delta), c("Model", "Change from previous model_&Delta;CFI"))
  expect_no_match(apa_note(only_delta), "difference test", fixed = TRUE)

  expect_error(apa_performance_comparison(fits[1:2], metrics = "GFI"), "Choose from")
  expect_error(apa_performance_comparison(fits[1]), "at least two")
  expect_equal(ncol(apa_performance_comparison(fits, metrics = "all")), 18)
})

mg_model <- paste(
  sep = "\n",
  hs_model,
  "speed ~ c(a1, a2) * visual
   ind1 := a1 * 2
   diff := a1 - a2"
)

test_that("multiple-group models show groups side by side by default", {
  skip_on_cran()
  skip_if_not_installed("lavaan")
  fit <- lavaan::sem(
    mg_model,
    data = lavaan::HolzingerSwineford1939,
    group = "school",
    group.equal = "loadings",
    group.partial = "visual=~x3"
  )
  result <- apa_parameters(fit)
  expect_equal(
    colnames(result),
    c(
      "Parameter",
      paste0("Pasteur_", c("&beta;", "*SE*", "*p*")),
      paste0("Grant-White_", c("&beta;", "*SE*", "*p*"))
    )
  )
  ss <- lavaan::standardizedSolution(fit)
  x1 <- result$Parameter == " Visual → X1"
  expect_equal(
    as_num(result$`Grant-White_&beta;`[x1]),
    round(ss$est.std[ss$lhs == "visual" & ss$rhs == "x1" & ss$group == 2], 2)
  )
  # ind1 uses a group-1 label; diff combines groups, so both are in the
  # first group's columns
  defined <- result$Parameter %in% c(" Ind1", " Diff")
  expect_true(all(trimws(result$`Pasteur_&beta;`[defined]) != ""))
  expect_true(all(trimws(result$`Grant-White_&beta;`[defined]) == ""))

  note <- apa_note(result)
  expect_match(note, "*N*\u00A0=\u00A0301 (Pasteur: *n*\u00A0=\u00A0156; Grant-White: *n*\u00A0=\u00A0145).", fixed = TRUE)
  expect_match(
    note,
    "Loadings were constrained to be equal across groups, except Visual → X3.",
    fixed = TRUE
  )
  expect_match(note, "Standardized estimates of equal parameters can differ", fixed = TRUE)
  expect_match(note, "shown in the Pasteur columns", fixed = TRUE)

  ft <- apa_flextable(result)
  expect_equal(ft$body$dataset[[1]], result$Parameter)
  expect_true(all(c("Pasteur", "Grant-White") %in% unlist(ft$header$dataset[1, ])))
})

test_that("multiple-group models can be stacked with group headings", {
  skip_if_not_installed("lavaan")
  fit <- lavaan::sem(
    mg_model,
    data = lavaan::HolzingerSwineford1939,
    group = "school",
    group.equal = c("loadings", "intercepts")
  )
  result <- apa_parameters(fit, groups = "rows", standardize = FALSE)
  expect_equal(colnames(result), c("Parameter", "*B*", "*SE*", "*p*"))
  headings <- c("Pasteur", "Grant-White", "Across groups")
  expect_true(all(headings %in% result$Parameter))
  expect_true(all(diff(match(headings, result$Parameter)) > 0))
  expect_true("  Visual → X1" %in% result$Parameter)
  # diff combines groups, so it is under its own heading
  expect_gt(
    match("  Diff", result$Parameter),
    match("Across groups", result$Parameter)
  )
  note <- apa_note(result)
  expect_match(note, "Loadings and intercepts were constrained", fixed = TRUE)
  expect_no_match(note, "Standardized estimates of equal", fixed = TRUE)
  expect_no_match(note, "columns", fixed = TRUE)
  expect_match(note, "were fixed at 1", fixed = TRUE)
})

test_that("partial invariance labels name the freed parameters", {
  expect_equal(
    lavaan_partial_label(c("visual =~ x3", "x1 ~ 1", "speed ~ visual", "x1 ~~ x2", "u1|t1")),
    c(
      "Visual → X3",
      "the intercept of X1",
      "Speed ← Visual",
      "X1 ↔ X2",
      "U1 | t1"
    )
  )
})

# Outcomes in columns ----

test_that("path models can have predictors in rows and outcomes in columns", {
  skip_on_cran()
  d <- lavaan::HolzingerSwineford1939
  # The mediator (x4) is the second outcome, and the last predictor
  fit <- lavaan::sem("x7 ~ x4 + ageyr\n x4 ~ x1 + ageyr", data = d)
  tbl <- apa_parameters(fit, outcomes = "columns", labels = c(ageyr = "Age", x7 = "Speed"))
  expect_equal(tbl$Variable, c("Age", "X1", "X4", "*R*^2^"))
  expect_equal(
    colnames(tbl)[-1],
    paste0(rep(c("Speed_", "X4_"), each = 3), c("&beta;", "*SE*", "*p*"))
  )
  # The estimates and R2 are lavaan's, and absent paths are blank
  numbers <- \(x) as.numeric(gsub("\u2212", "-", trimws(x, whitespace = "[\\h\\v]"), fixed = TRUE))
  std <- lavaan::standardizedSolution(fit)
  est <- \(lhs, rhs) round(std$est.std[std$lhs == lhs & std$op == "~" & std$rhs == rhs], 2)
  r2 <- round(lavaan::lavInspect(fit, "r2"), 2)
  expect_equal(numbers(tbl[["Speed_&beta;"]]), c(est("x7", "ageyr"), NA, est("x7", "x4"), r2[["x7"]]))
  expect_equal(numbers(tbl[["X4_&beta;"]]), c(est("x4", "ageyr"), est("x4", "x1"), NA, r2[["x4"]]))
  expect_match(apa_note(tbl), "Paths without an estimate are not in the model.", fixed = TRUE)
  expect_s3_class(apa_flextable(tbl), "flextable")
})

test_that("only the regressions are shown with outcomes in columns", {
  skip_on_cran()
  model <- "visual =~ x1 + x2 + x3\n textual =~ x4 + x5 + x6\n visual ~ ageyr\n textual ~ ageyr"
  fit <- lavaan::sem(model, data = lavaan::HolzingerSwineford1939)
  tbl <- apa_parameters(fit, outcomes = "columns", standardize = FALSE)
  expect_equal(tbl$Variable, c("Ageyr", "*R*^2^"))
  note <- apa_note(tbl)
  # No loadings, so nothing about those fixed at 1, and every path is there
  expect_no_match(note, "fixed at 1")
  expect_no_match(note, "Paths without an estimate")
  # An interval in the first column is left as it is
  tbl_ci <- apa_parameters(fit, outcomes = "columns", predictor_parameters = c("Parameter", "CI"))
  expect_match(tbl_ci[["Visual_95% CI"]][1], "[", fixed = TRUE)
})

test_that("models that cannot have outcomes in columns give clear errors", {
  skip_on_cran()
  d <- lavaan::HolzingerSwineford1939
  expect_error(
    apa_parameters(lavaan::cfa("visual =~ x1 + x2 + x3", data = d), outcomes = "columns"),
    "this model has none"
  )
  expect_error(
    apa_parameters(lavaan::sem("x4 ~ x1", data = d, group = "school"), outcomes = "columns"),
    "one group and one level"
  )
})

test_that("unstandardized estimates with the tests of standardized ones give a warning", {
  skip_if_not_installed("lavaan")
  fit <- lavaan::sem("mpg ~ wt + hp", mtcars)
  expect_warning(
    apa_parameters(fit, predictor_parameters = c("Coefficient", "SE", "p")),
    "\"SE\" and \"p\" are for the standardized estimates"
  )
  expect_no_warning(apa_parameters(fit, predictor_parameters = c("Coefficient", "SE"), standardize = FALSE))
  expect_no_warning(apa_parameters(fit, predictor_parameters = c("Coefficient", "Std_Coefficient", "SE")))
  expect_no_warning(apa_parameters(fit, predictor_parameters = "Coefficient"))
  expect_no_warning(apa_parameters(fit))
})

test_that("lavaan models that are not nested have no difference test", {
  skip_on_cran()
  skip_if_not_installed("lavaan")
  hs <- lavaan::HolzingerSwineford1939
  fits <- list(
    One = lavaan::cfa("v =~ x1 + x2 + x3 + x4 + x5 + x6", data = hs),
    Wrong = lavaan::cfa("v =~ x1 + x2 + x3 + x4\nt =~ x5 + x6", data = hs),
    Right = lavaan::cfa("v =~ x1 + x2 + x3\nt =~ x4 + x5 + x6", data = hs)
  )
  expect_no_warning(result <- apa_performance_comparison(fits))
  column <- \(x) result[[paste0("Change from previous model_", x)]]
  expect_equal(nzchar(column("&Delta;*&chi;*^2^")), c(FALSE, TRUE, FALSE))
  expect_equal(nzchar(column("&Delta;*df*")), c(FALSE, TRUE, FALSE))
  expect_equal(nzchar(column("*p*")), c(FALSE, TRUE, FALSE))
  expect_equal(nzchar(column("&Delta;CFI")), c(FALSE, TRUE, TRUE))
  note <- gsub("\u00A0", " ", apa_note(result))
  expect_match(note, "Right has no test of the change in fit, because it has the same degrees of freedom as the model before it.", fixed = TRUE)
  expect_match(note, "difference) test", fixed = TRUE)

  # Without any test, there are no columns for it
  untested <- apa_performance_comparison(fits[2:3])
  expect_false(any(grepl("chi;*^2^", grep("Change", colnames(untested), value = TRUE), fixed = TRUE)))
  expect_no_match(apa_note(untested), "difference) test", fixed = TRUE)
  expect_match(apa_note(untested), "Right has no test", fixed = TRUE)
  # Nothing to explain if no test was asked for
  expect_no_match(apa_note(apa_performance_comparison(fits, metrics = "deltaCFI")), "no test", fixed = TRUE)

  # Not nested, with different degrees of freedom (lavaan's check)
  fits$Other <- lavaan::cfa("v =~ x1 + x2 + x3\nt =~ x4 + x5 + x6\nx1 ~~ x4", data = hs)
  lavaan_warned <- FALSE
  withCallingHandlers(
    lavaan::lavTestLRT(fits$Wrong, fits$Other),
    warning = \(w) {
      lavaan_warned <<- lavaan_warned || grepl("NET check", conditionMessage(w), fixed = TRUE)
      invokeRestart("muffleWarning")
    }
  )
  skip_if_not(lavaan_warned, "This version of lavaan does not check whether models are nested")
  note <- gsub("\u00A0", " ", apa_note(apa_performance_comparison(fits[c("Wrong", "Other")])))
  expect_match(note, "Other has no test of the change in fit, because it is not nested with the model before it.", fixed = TRUE)
})

test_that("component chooses the kinds of parameters of a lavaan model", {
  skip_on_cran()
  skip_if_not_installed("lavaan")
  fit <- lavaan::sem(
    "hp ~ a * wt\nmpg ~ b * hp + cp * wt\nindirect := a * b\ntotal := cp + a * b",
    data = transform(mtcars, hp = hp / 100)
  )
  usual <- apa_parameters(fit)
  defined <- apa_parameters(fit, component = "defined")
  # One kind has no heading, and the values are those of the usual table
  expect_equal(defined$Parameter, c("Indirect", "Total"))
  expect_equal(defined$`*p*`, utils::tail(usual$`*p*`, 2))
  expect_match(apa_note(defined), "standardized coefficient", fixed = TRUE)
  two <- apa_parameters(fit, component = c("regression", "defined"))
  expect_equal(two$Parameter, usual$Parameter)
  expect_true("Variances" %in% apa_parameters(fit, component = "all")$Parameter)
  expect_match(apa_parameters(fit, component = "variance")$Parameter[1], "Hp")
  expect_true("Variances" %in% apa_parameters(fit, component = "defined", variances = TRUE)$Parameter)

  expect_error(apa_parameters(fit, component = "loading"), "no parameters of the kind")
  expect_error(apa_parameters(fit, component = "indirect"), "component")
  expect_error(apa_parameters(fit, component = "defined", outcomes = "columns"), "only the regressions")
  expect_equal(
    apa_parameters(fit, component = "regression", outcomes = "columns"),
    apa_parameters(fit, outcomes = "columns")
  )
})

test_that("intervals of standardized estimates are those of lavaan", {
  skip_if_not_installed("lavaan")
  hs <- lavaan::HolzingerSwineford1939
  # (The scale of an outcome changes the unstandardized estimates alone)
  hs$x4s <- hs$x4 * 10
  fit <- lavaan::sem("x4s ~ ageyr\n x7 ~ x4s", data = hs)
  ss <- lavaan::standardizedSolution(fit, level = .90)
  expected <- unname(round(as.matrix(ss[ss$op == "~", c("ci.lower", "ci.upper")]), 2))
  for (standardize in c(TRUE, FALSE)) {
    tbl <- apa_parameters(
      fit,
      standardize = standardize, ci = .90,
      predictor_parameters = c("Parameter", "Std_Coefficient", "Std_Coefficient_CI")
    )
    expect_equal(ci_bounds(tbl[["90% CI for &beta;"]][-1]), expected, ignore_attr = TRUE)
  }
})

test_that("residual variances are named so without the rows of the regressions", {
  skip_if_not_installed("lavaan")
  fit <- lavaan::sem("disp ~ hp\n mpg ~ disp", data = mtcars)
  shown <- c("Disp (residual)", "Mpg (residual)", "Hp")
  expect_equal(apa_parameters(fit, component = "variance")$Parameter, shown)
  factors <- lavaan::cfa("visual =~ x1 + x2 + x3", data = lavaan::HolzingerSwineford1939, group = "school")
  expect_equal(
    apa_parameters(factors, component = "variance", groups = "columns")$Parameter,
    c("X1 (residual)", "X2 (residual)", "X3 (residual)", "Visual")
  )
})

test_that("models of different samples or variables have no changes in fit", {
  skip_on_cran()
  skip_if_not_installed("lavaan")
  hs <- lavaan::HolzingerSwineford1939
  path <- function(model, data) lavaan::sem(model, data = data, fixed.x = FALSE)
  full <- "x7 ~ x4 + x5"
  constrained <- "x7 ~ x4 + 0 * x5"
  boys <- hs[hs$sex == 1, ]
  girls <- hs[hs$sex == 2, ]
  note_of <- function(tbl) gsub("\u00a0", " ", apa_note(tbl))
  has_changes <- function(tbl) any(grepl("Change from", colnames(tbl)))
  of_samples <- "Changes in fit are not shown, because the models are of different samples."

  expect_no_warning(
    tbl <- apa_performance_comparison(list(Boys = path(full, boys), Girls = path(constrained, girls)))
  )
  expect_false(has_changes(tbl))
  expect_match(note_of(tbl), of_samples, fixed = TRUE)
  expect_match(note_of(tbl), "*N* = 146 (Boys) and 155 (Girls).", fixed = TRUE)
  # Samples of the same size
  tbl <- apa_performance_comparison(list(path(full, boys[1:140, ]), path(constrained, girls[1:140, ])))
  expect_false(has_changes(tbl))
  expect_match(note_of(tbl), of_samples, fixed = TRUE)

  tbl <- apa_performance_comparison(
    list(path(full, hs), path("x9 ~ x4 + 0 * x5", hs)),
    compare_with = "first"
  )
  expect_false(has_changes(tbl))
  expect_match(
    note_of(tbl),
    "Changes in fit are not shown, because the models have different observed variables.",
    fixed = TRUE
  )
  # Nothing is left out if no changes were asked for
  tbl <- apa_performance_comparison(list(path(full, boys), path(full, girls)), metrics = "CFI")
  expect_no_match(note_of(tbl), "Changes in fit")

  # The same cases in another order are compared
  expect_true(has_changes(apa_performance_comparison(list(path(full, hs), path(constrained, hs[rev(seq_len(nrow(hs))), ])))))
  # Each sequence has its own reason
  tbl <- apa_performance_comparison(list(
    A = list(path(full, boys), path(constrained, boys)),
    B = list(path(full, boys), path(constrained, girls))
  ))
  expect_true(has_changes(tbl))
  expect_match(note_of(tbl), paste0("B: ", of_samples), fixed = TRUE)
})
