# Fit-index tables ----

#' Fit indices of lavaan models
#'
#' @details
#' For structural equation models and confirmatory factor analyses fit with
#' `lavaan` (e.g., `lavaan::cfa()` or `lavaan::sem()`), the default metrics
#' are the model \eqn{\chi^2}{chi^2} test (`"Chi2"`, `"Chi2_df"`, `"p_Chi2"`), the
#' comparative fit index (`"CFI"`), the Tucker-Lewis index (`"TLI"`), the root
#' mean square error of approximation with its confidence interval
#' (`"RMSEA"`, `"RMSEA_CI"`), and the standardized root mean square residual
#' (`"SRMR"`). `"AIC"` and `"BIC"` are also available, and `"all"` selects
#' every metric. Values come from [lavaan::fitMeasures()]. When the model was
#' fit with a robust estimator (e.g., `estimator = "MLR"` or `"WLSMV"`), the
#' scaled \eqn{\chi^2}{chi^2} test and the robust (or, if unavailable, scaled) CFI,
#' TLI, and RMSEA are displayed. [apa_note()] gives the sample size, the
#' estimator, and how missing data were handled, and defines the
#' abbreviations.
#' @export
#' @rdname apa_performance
#' @examples
#' \donttest{
#' if (requireNamespace("lavaan", quietly = TRUE)) {
#'   model <- "visual =~ x1 + x2 + x3
#'             textual =~ x4 + x5 + x6
#'             speed =~ x7 + x8 + x9"
#'   fit_cfa <- lavaan::cfa(model, data = lavaan::HolzingerSwineford1939)
#'   apa_performance(fit_cfa)
#' }
#' }
apa_performance.lavaan <- function(
  fit,
  metrics = c("Chi2", "Chi2_df", "p_Chi2", "CFI", "TLI", "RMSEA", "RMSEA_CI", "SRMR"),
  column_formats = NULL,
  labels = NULL
) {
  local_call_labels(labels, column_formats, fit)
  check_model_class(fit, "apa_performance", "lavaan")
  rlang::check_installed("lavaan", reason = "for lavaan models.")
  if (is.null(column_formats)) {
    column_formats <- the$column_formats
  }
  names(metrics) <- NULL
  if (any(metrics == "all")) {
    metrics <- lavaan_fit_metrics
  }
  unknown <- setdiff(metrics, lavaan_fit_metrics)
  if (length(unknown) > 0) {
    cli::cli_abort(c(
      "Unknown fit metric{?s} for lavaan models: {.val {unknown}}.",
      i = "Choose from {.val {lavaan_fit_metrics}}."
    ))
  }

  info <- lavaan_fit_info(fit)
  d <- info$values

  # Format each metric
  out <- list()
  for (m in metrics) {
    if (m == "RMSEA_CI") {
      low <- column_formats$RMSEA@formatter(d$RMSEA_CI_low, format_integers = TRUE)
      high <- column_formats$RMSEA@formatter(d$RMSEA_CI_high, format_integers = TRUE)
      out[[m]] <- ci_md(low, high, missing = is.na(d$RMSEA_CI_low))
    } else if (!is.null(column_formats[[m]])) {
      out[[m]] <- column_formats[[m]]@formatter(d[[m]])
    } else {
      out[[m]] <- the$number_formatter(d[[m]]) # nocov
    }
  }

  # Headers
  ci_level <- round(info$rmsea_ci_level * 100, 2)
  cf <- column_formats
  cf$RMSEA_CI <- column_format(
    name = "RMSEA_CI",
    header = paste0(ci_level, "% CI"),
    latex = paste0(ci_level, "\\% CI"),
    formatter = \(x, ...) x,
    abbreviation = c(CI = "confidence interval for RMSEA")
  )
  headers <- purrr::map_chr(metrics, \(m) {
    if (is.null(cf[[m]])) m else cf[[m]]@header
  })
  d_new <- tibble::as_tibble(stats::setNames(out, headers))

  attr(d_new, "apa_note") <- fit_note_record(
    n = info$n,
    estimator = info$estimator,
    scaled = info$scaled,
    robust_indices = if (info$scaled) intersect(c("CFI", "TLI", "RMSEA"), metrics),
    robust_kind = info$robust_kind,
    missing = info$missing,
    abbreviations = column_abbreviations(metrics, cf)
  )
  attr(d_new, "apa7_text") <- lavaan_fit_text(d, metrics, cf)
  as_apa7_tbl(d_new)
}

#' Values of the fit of a lavaan model, for `apa_text()`
#'
#' Every metric can be asked for, and those of the table are the default. The
#' degrees of freedom are part of the test statistic.
#' @param d fit values from `lavaan_fit_info()`
#' @param metrics metrics in the table
#' @param cf column formats, with that of `RMSEA_CI`
#' @keywords internal
#' @noRd
lavaan_fit_text <- function(d, metrics, cf) {
  has <- \(m) length(d[[m]]) == 1 && !is.na(d[[m]])
  known <- setdiff(lavaan_fit_metrics, c("Chi2_df", "RMSEA_CI"))
  known <- known[vapply(known, \(m) has(m) && !is.null(cf[[m]]), logical(1))]
  values <- vapply(known, \(m) as.character(cf[[m]]@formatter(d[[m]])), character(1))
  headers <- vapply(known, \(m) cf[[m]]@header, character(1))
  if (has("RMSEA_CI_low") && !is.null(cf$RMSEA)) {
    limits <- vapply(c("RMSEA_CI_low", "RMSEA_CI_high"), \(m) {
      as.character(cf$RMSEA@formatter(d[[m]], format_integers = TRUE))
    }, character(1))
    values[["RMSEA_CI"]] <- ci_md(limits[[1]], limits[[2]])
    headers[["RMSEA_CI"]] <- cf$RMSEA_CI@header
  }
  text <- fit_values_text(values, headers, default = setdiff(metrics, "Chi2_df"), df = d[["Chi2_df"]])
  text$n_rows <- 1L
  text
}

# Parameter tables ----

#' @param standardize for `lavaan` models, if `TRUE` (default), fully standardized estimates (\eqn{\beta}{beta}) are displayed with their standard errors and *p*-values. If `FALSE`, unstandardized estimates (*B*) are displayed.
#' @param variances,intercepts for `lavaan` models, if `TRUE`, sections for (residual) variances or intercepts are added. Both are `FALSE` by default. (The `variance` argument of [apa_loadings()] is different: it adds rows for the variance explained by each factor.)
#' @param component for `lavaan` models, the kinds of parameters to show, as in
#'   [parameters::model_parameters()]: any of `"loading"`, `"regression"`,
#'   `"correlation"`, `"defined"` (e.g., indirect effects), `"variance"`, and
#'   `"mean"` (intercepts), or `"all"` (with thresholds, too). `NULL` (default) shows the first four, and the
#'   sections added with `variances`, `intercepts`, and `thresholds`. One kind
#'   alone has no heading row.
#' @param groups for multiple-group `lavaan` models, `"columns"` (default) shows the groups side by side, each under a column spanner, and `"rows"` stacks them, each under a heading row.
#'   For path models, `outcomes = "columns"` shows only the regressions, with a
#'   row for each predictor and a column spanner for each outcome.
#' @details
#' For structural equation models and confirmatory factor analyses fit with `lavaan`, estimates come from [lavaan::standardizedSolution()] (`standardize = TRUE`, default) or [lavaan::parameterEstimates()] (`standardize = FALSE`). Each kind of parameter is introduced by a heading row: "Factor loadings" (e.g., Visual \eqn{\rightarrow}{->} x1), "Regressions" (e.g., Speed \eqn{\leftarrow}{<-} Visual), "Correlations" (or "Covariances", if unstandardized; e.g., Visual \eqn{\leftrightarrow}{<->} Textual), and "Defined parameters" (e.g., indirect effects defined with `:=`), followed, if requested, by variances, intercepts, and thresholds. The default columns are the estimate, its standard error, and its *p*-value; `"z"`, `"CI"`, and (with `standardize = TRUE`) `"Coefficient"` for unstandardized estimates can be added to `predictor_parameters`. The standard errors, tests, and intervals are of the standardized estimates, so a warning is given if only the unstandardized estimates are shown with them. Unstandardized parameters fixed to set the scale of a factor (e.g., marker loadings fixed at 1) are not tested. Variable names are shown as written in the model, with the first letter capitalized and underscores replaced by spaces.
#'
#' For multiple-group models (e.g., `group = "school"`), the groups are shown side by side by default, with one row for each parameter and a column spanner for each group, so that the groups can be compared row by row. With `groups = "rows"`, each group has a heading row, with the kinds of parameters indented below it. A defined parameter that uses the labels of one group is shown with that group. One that combines groups (e.g., the difference between two groups' paths) is shown in the first group's columns, or under an "Across groups" heading. [apa_note()] gives the size of each group and names the parameters constrained to be equal across groups (`group.equal`), and any exceptions (`group.partial`). Standardized estimates of equal parameters can still differ across groups, because standardization uses each group's variances.
#'
#' For path models with several outcomes, `outcomes = "columns"` makes a table
#' like those of several regressions side by side: a row for each predictor, a
#' column spanner for each outcome, and a row with each outcome's
#' \eqn{R^2}{R^2}. Outcomes that predict other outcomes (e.g., mediators) are
#' the last predictors. Only the regressions are shown, not the other
#' parameters (e.g., loadings, correlations, and indirect effects), which are
#' in the usual table (`outcomes = "rows"`). The \eqn{R^2}{R^2} of an ordered outcome is that of
#' the continuous variable assumed to underlie it. This layout is for models of
#' one group.
#' @export
#' @rdname apa_parameters
#' @examples
#' \donttest{
#' if (requireNamespace("lavaan", quietly = TRUE)) {
#'   model <- "visual =~ x1 + x2 + x3
#'             textual =~ x4 + x5 + x6
#'             speed =~ x7 + x8 + x9
#'             speed ~ visual + textual"
#'   lavaan::sem(model, data = lavaan::HolzingerSwineford1939) |>
#'     apa_parameters()
#'
#'   # Multiple groups, side by side
#'   lavaan::cfa(
#'     "visual =~ x1 + x2 + x3",
#'     data = lavaan::HolzingerSwineford1939,
#'     group = "school",
#'     group.equal = "loadings"
#'   ) |>
#'     apa_parameters()
#'
#'   # A path model, with the outcomes side by side
#'   lavaan::sem(
#'     "speed ~ age + textual
#'      textual ~ age + visual",
#'     data = with(
#'       lavaan::HolzingerSwineford1939,
#'       data.frame(age = ageyr, visual = x1, textual = x4, speed = x7)
#'     )
#'   ) |>
#'     apa_parameters(outcomes = "columns")
#' }
#' }
apa_parameters.lavaan <- function(
  fit,
  predictor_parameters = NULL,
  starred = NA,
  bolded = NA,
  column_formats = NULL,
  t_with_df = TRUE,
  standardize = TRUE,
  variances = FALSE,
  intercepts = FALSE,
  thresholds = FALSE,
  ci = getOption("apa7.ci", .95),
  groups = c("columns", "rows"),
  outcomes = c("rows", "columns"),
  component = NULL,
  ...,
  labels = NULL
) {
  local_call_labels(labels, column_formats, fit)
  check_model_class(fit, "apa_parameters", "lavaan")
  rlang::check_installed("lavaan", reason = "for lavaan models.")
  groups <- match.arg(groups)
  outcomes <- match.arg(outcomes)
  component <- lavaan_components(component)
  if (outcomes == "columns") {
    check_outcome_columns(fit)
    if (!is.null(component) && !identical(component, "regression")) {
      cli::cli_abort("{.code outcomes = \"columns\"} shows only the regressions, so {.arg component} must be {.val regression} or {.code NULL}.")
    }
  }
  if (is.null(column_formats)) {
    column_formats <- the$column_formats
  }
  if (is.null(predictor_parameters)) {
    predictor_parameters <- if (standardize) {
      c("Parameter", "Std_Coefficient", "SE", "p")
    } else {
      c("Parameter", "Coefficient", "SE", "p")
    }
  }
  names(predictor_parameters) <- NULL
  if (standardize) {
    warn_raw_estimates(predictor_parameters)
  }

  pe <- lavaan::parameterEstimates(fit, level = ci)
  ss <- lavaan::standardizedSolution(fit, level = ci)
  multigroup <- lavaan::lavInspect(fit, "ngroups") > 1
  if (!multigroup) {
    pe$group <- 1L
    ss$group <- 1L
  }
  key <- c("lhs", "op", "rhs", "group")
  # Tests, standard errors, and intervals come from the solution displayed
  if (standardize) {
    src <- dplyr::left_join(
      pe[c(key, "est")],
      ss[c(key, "est.std", "se", "z", "pvalue", "ci.lower", "ci.upper")],
      by = key
    )
  } else {
    src <- dplyr::left_join(pe, ss[c(key, "est.std")], by = key)
  }
  d <- tibble::tibble(
    lhs = src$lhs,
    op = src$op,
    rhs = src$rhs,
    group = src$group,
    Coefficient = src$est,
    Std_Coefficient = src$est.std,
    SE = src$se,
    z = src$z,
    p = src$pvalue,
    CI_low = src$ci.lower,
    CI_high = src$ci.upper
  )
  # Standardized estimates have standard errors, and so intervals, of their own
  own <- ss[match(do.call(paste, d[key]), do.call(paste, ss[key])), ]
  has_interval <- !is.na(own$se) & own$se > 0
  d$Std_Coefficient_CI_low <- ifelse(has_interval, own$ci.lower, NA)
  d$Std_Coefficient_CI_high <- ifelse(has_interval, own$ci.upper, NA)
  # Variances of indicators and outcomes are residual variances (whether or
  # not the table shows their loadings and regressions)
  explained <- c(
    paste(d$group, d$rhs)[d$op == "=~"],
    paste(d$group, d$lhs)[d$op == "~"]
  )
  d$endogenous <- paste(d$group, d$lhs) %in% explained

  # Parameters fixed to set the scale (e.g., marker loadings fixed at 1, or
  # standardized variances of 1) are not tested
  pt <- lavaan::parTable(fit)
  if (!multigroup) {
    pt$group <- 1L
  }
  free <- pt$free[match(
    paste(d$lhs, d$op, d$rhs, d$group),
    paste(pt$lhs, pt$op, pt$rhs, pt$group)
  )]
  fixed <- !is.na(free) & free == 0 & d$op != ":="
  untested <- (fixed & !standardize) | (!is.na(d$SE) & d$SE == 0)
  for (col in c("SE", "z", "p", "CI_low", "CI_high")) {
    d[[col]][untested] <- NA
  }
  if (shows_ci(predictor_parameters)) {
    d$CI <- ci
  }
  # Only the kinds of parameters asked for
  headings <- TRUE
  if (!is.null(component) && outcomes == "rows") {
    component <- union(
      component,
      c("variance", "mean", "threshold")[c(variances, intercepts, thresholds)]
    )
    variances <- "variance" %in% component
    intercepts <- "mean" %in% component
    thresholds <- "threshold" %in% component
    kinds <- lavaan_parameter_kind(d)
    shown <- kinds %in% component
    # One kind of parameter needs no heading
    headings <- length(unique(kinds[shown])) > 1
    if (!any(shown)) {
      cli::cli_abort("The model has no parameters of the kind in {.arg component}: {.or {.val {component}}}.")
    }
    d <- d[shown, ]
    fixed <- fixed[shown]
  }

  # Labels were made by lavaan_section_rows()
  column_formats$Parameter@formatter <- \(x, ...) x
  # Standardized intervals, like the estimates, have no leading zero
  if (standardize) {
    column_formats <- es_ci_format(column_formats)
  }
  # (With outcomes in columns, the rows are variables)
  if (outcomes == "rows" && column_formats$Parameter@header == "Variable") {
    column_formats$Parameter@header <- "Parameter"
    column_formats$Parameter@latex <- "Parameter"
  }
  format_rows <- function(rows) {
    format_apa_parameters(
      rows[setdiff(colnames(rows), ".key")],
      predictor_parameters = predictor_parameters,
      starred = starred,
      bolded = bolded,
      column_formats = column_formats,
      t_with_df = FALSE,
      # (The standard errors and intervals are of the estimates displayed)
      estimate = if (standardize) "Std_Coefficient" else "Coefficient"
    )
  }
  include <- c(
    variances = variances, intercepts = intercepts, thresholds = thresholds,
    headings = headings
  )

  group_labels <- NULL
  cross_group_defined <- FALSE
  if (outcomes == "columns") {
    d_new <- lavaan_outcome_columns(d, fit, format_rows, column_formats)
  } else if (!multigroup) {
    d_new <- format_rows(lavaan_section_rows(d, standardize, include))
  } else {
    group_labels <- lavaan::lavInspect(fit, "group.label")
    # Defined parameters belong to a group when all the labels they use do
    defined <- d$op == ":="
    d$group[defined] <- lavaan_defined_group(d$rhs[defined], pt)
    cross_group_defined <- any(d$group == 0)
    by_group <- purrr::map(seq_along(group_labels), \(g) {
      lavaan_section_rows(d[d$group == g, ], standardize, include)
    })
    across <- lavaan_section_rows(d[d$group == 0, ], standardize, include)

    if (groups == "columns") {
      # One row for each parameter in any group, in the order they first
      # appear. Defined parameters that combine groups come last, in the
      # first group's columns.
      all_rows <- dplyr::bind_rows(c(by_group, list(across)))
      keys <- unique(all_rows$.key)
      labels <- all_rows$Parameter[match(keys, all_rows$.key)]
      formatted <- purrr::map(seq_along(by_group), \(g) {
        rows <- dplyr::bind_rows(by_group[[g]], if (g == 1) across)
        rows <- rows[match(keys, rows$.key), ]
        rows$Parameter <- labels
        format_rows(rows)
      })
      spanners <- gsub("_", " ", group_labels, fixed = TRUE)
      d_new <- formatted[[1]]["Parameter"]
      for (g in seq_along(formatted)) {
        values <- formatted[[g]][setdiff(colnames(formatted[[g]]), "Parameter")]
        colnames(values) <- paste0(spanners[g], "_", colnames(values))
        d_new <- dplyr::bind_cols(d_new, values)
      }
      attr(d_new, "apa_note") <- attr(formatted[[1]], "apa_note", exact = TRUE)
    } else {
      # Group headings, with the sections indented below them
      # Defined parameters that combine groups get a heading of their own
      blocks <- by_group
      block_labels <- group_labels
      if (nrow(across) > 0) {
        blocks <- c(blocks, list(across))
        block_labels <- c(block_labels, "Across groups")
      }
      pieces <- purrr::map(seq_along(blocks), \(g) {
        rows <- blocks[[g]]
        rows$Parameter <- paste0("\u2003", rows$Parameter)
        dplyr::bind_rows(tibble::tibble(Parameter = block_labels[g]), rows)
      })
      d_new <- format_rows(dplyr::bind_rows(pieces))
    }
  }

  options <- lavaan::lavInspect(fit, "options")
  tests <- lavaan_scaled_tests(options)
  fixed_loadings <- unique(d[fixed & d$op == "=~", c("lhs", "rhs")])
  nobs <- lavaan::lavInspect(fit, "nobs")

  record <- sem_note_record(
    standardize = standardize,
    n = sum(nobs),
    estimator = lavaan_estimator_name(options, tests),
    se = options$se,
    bootstrap = if (identical(options$se, "bootstrap")) lavaan_boot_count(fit, options),
    percentile_ci = identical(options$se, "bootstrap") && !standardize &&
      shows_ci(predictor_parameters),
    missing = options$missing,
    fixed = if (!standardize && nrow(fixed_loadings) > 0 && outcomes == "rows") {
      paste0(lavaan_label(fixed_loadings$lhs), " \u2192 ", lavaan_label(fixed_loadings$rhs))
    },
    abbreviations = attr(d_new, "apa_note", exact = TRUE)$abbreviations,
    starred = parameters_marked(starred, predictor_parameters),
    bolded = parameters_marked(bolded, predictor_parameters)
  )
  record$absent_paths <- isTRUE(attr(d_new, "absent_paths", exact = TRUE))
  attr(d_new, "absent_paths") <- NULL
  if (multigroup) {
    record$group_n <- stats::setNames(nobs, group_labels)
    record$group_equal <- options$group.equal
    # Labeled now, while the call's labels are in effect (FMT-9)
    record$group_partial <- lavaan_partial_label(options$group.partial)
    record$cross_group_defined <- cross_group_defined && groups == "columns"
    record$first_group <- group_labels[1]
  }
  attr(d_new, "apa_note") <- record
  as_apa7_tbl(labels_formatted(d_new))
}

# Fit indices of lavaan models ----

#' Fit metrics available for lavaan models
#' @keywords internal
#' @noRd
lavaan_fit_metrics <- c(
  "Chi2", "Chi2_df", "p_Chi2", "CFI", "TLI", "RMSEA", "RMSEA_CI", "SRMR",
  "AIC", "BIC"
)

#' Fit measures, estimator, and missing-data method of a lavaan model
#'
#' Scaled tests and robust (or scaled) indices are used when the model has a
#' scaled test statistic.
#' @keywords internal
#' @noRd
lavaan_fit_info <- function(fit) {
  fm <- lavaan::fitMeasures(fit)
  get <- function(name) if (name %in% names(fm)) unname(fm[[name]]) else NA_real_
  # Robust versions where available, otherwise scaled versions
  pick <- function(name) {
    robust <- get(paste0(name, ".robust"))
    if (!is.na(robust)) {
      return(list(value = robust, kind = "robust"))
    }
    scaled <- get(paste0(name, ".scaled"))
    if (!is.na(scaled)) {
      return(list(value = scaled, kind = "scaled"))
    }
    list(value = get(name), kind = NA_character_)
  }

  options <- lavaan::lavInspect(fit, "options")
  tests <- lavaan_scaled_tests(options)
  scaled <- length(tests) > 0 && !is.na(get("chisq.scaled"))

  if (scaled) {
    cfi <- pick("cfi")
    tli <- pick("tli")
    rmsea <- pick("rmsea")
    suffix <- if (identical(rmsea$kind, "robust")) ".robust" else ".scaled"
    values <- tibble::tibble(
      Chi2 = get("chisq.scaled"),
      Chi2_df = get("df.scaled"),
      p_Chi2 = get("pvalue.scaled"),
      CFI = cfi$value,
      TLI = tli$value,
      RMSEA = rmsea$value,
      RMSEA_CI_low = get(paste0("rmsea.ci.lower", suffix)),
      RMSEA_CI_high = get(paste0("rmsea.ci.upper", suffix))
    )
    robust_kind <- if (identical(rmsea$kind, "robust")) "robust" else "scaled"
  } else {
    values <- tibble::tibble(
      Chi2 = get("chisq"),
      Chi2_df = get("df"),
      p_Chi2 = get("pvalue"),
      CFI = get("cfi"),
      TLI = get("tli"),
      RMSEA = get("rmsea"),
      RMSEA_CI_low = get("rmsea.ci.lower"),
      RMSEA_CI_high = get("rmsea.ci.upper")
    )
    robust_kind <- NA_character_
  }
  values$SRMR <- get("srmr")
  values$AIC <- get("aic")
  values$BIC <- get("bic")

  ci_level <- get("rmsea.ci.level")
  list(
    values = values,
    n = sum(lavaan::lavInspect(fit, "nobs")),
    estimator = lavaan_estimator_name(options, tests),
    scaled = scaled,
    robust_kind = robust_kind,
    missing = options$missing,
    rmsea_ci_level = if (is.na(ci_level)) 0.90 else ci_level
  )
}

#' Scaled test statistics in use (e.g., "satorra.bentler")
#' @param options lavInspect(fit, "options")
#' @keywords internal
#' @noRd
lavaan_scaled_tests <- function(options) {
  setdiff(
    options$test,
    c("standard", "none", "browne.residual.nt", "browne.residual.adf",
      "browne.residual.nt.model", "browne.residual.adf.model")
  )
}

#' Describe a lavaan estimator in words (e.g., "robust maximum likelihood
#' (MLR)")
#' @param options lavInspect(fit, "options")
#' @param tests scaled test statistics in use
#' @keywords internal
#' @noRd
lavaan_estimator_name <- function(options, tests) {
  est <- toupper(options$estimator)
  se <- options$se
  if (est == "ML") {
    if ("yuan.bentler.mplus" %in% tests || "yuan.bentler" %in% tests) {
      return(paste0("robust maximum likelihood (MLR)", cite("yuanThreeLikelihoodbasedMethods2000", narrative = TRUE, before = ", as described by ")))
    }
    if ("satorra.bentler" %in% tests) {
      return(paste0(
        "maximum likelihood with a Satorra", intToUtf8(8211),
        "Bentler scaled test statistic (MLM)",
        cite("satorraCorrectionsTestStatistics1994", narrative = TRUE, before = ", as described by ")
      ))
    }
    if (any(c("scaled.shifted", "mean.var.adjusted") %in% tests)) {
      return("maximum likelihood with a mean- and variance-adjusted test statistic (MLMV)") # nocov
    }
    if (identical(se, "robust.huber.white")) {
      return("maximum likelihood with robust standard errors") # nocov
    }
    return("maximum likelihood (ML)")
  }
  if (est %in% c("DWLS", "ULS")) {
    base <- if (est == "DWLS") "diagonally weighted least squares" else "unweighted least squares"
    if (any(c("scaled.shifted", "mean.var.adjusted") %in% tests)) {
      return(paste0(
        base,
        " with a mean- and variance-adjusted test statistic (",
        if (est == "DWLS") "WLSMV" else "ULSMV",
        ")"
      ))
    }
    if ("satorra.bentler" %in% tests) {
      return(paste0(base, " with a mean-adjusted test statistic (", if (est == "DWLS") "WLSM" else "ULSM", ")"))
    }
    return(paste0(base, " (", est, ")"))
  }
  names <- c(
    WLS = "weighted least squares (WLS)",
    GLS = "generalized least squares (GLS)",
    MML = "marginal maximum likelihood (MML)",
    PML = "pairwise maximum likelihood (PML)"
  )
  if (est %in% names(names)) names[[est]] else est
}

# Fit-index table notes ----

#' Record what a fit-index table's note needs
#' @keywords internal
#' @noRd
fit_note_record <- function(
  n = NA,
  estimator = NULL,
  scaled = FALSE,
  robust_indices = character(0),
  robust_kind = NA,
  missing = NULL,
  abbreviations = character(0)
) {
  note_record(
    "fit",
    n = n,
    estimator = estimator,
    scaled = scaled,
    robust_indices = robust_indices,
    robust_kind = robust_kind,
    missing = missing,
    abbreviations = abbreviations
  )
}

#' Combine the fit records of a list of models
#' @keywords internal
#' @noRd
merge_fit_note_records <- function(records) {
  pick <- function(field) unique(unlist(purrr::map(records, field)))
  note_record(
    "fit",
    n = pick("n"),
    estimator = pick("estimator"),
    scaled = any(purrr::map_lgl(records, \(r) isTRUE(r$scaled))),
    robust_indices = pick("robust_indices"),
    robust_kind = pick("robust_kind"),
    missing = pick("missing"),
    abbreviations = combine_abbreviations(unlist(unname(purrr::map(records, "abbreviations"))))
  )
}

#' @keywords internal
#' @noRd
fit_note_sentences <- function(record) {
  sentences <- character(0)

  # Sample size (only when all models share it, or, in comparisons of models,
  # a sentence that names each model's)
  n <- record$n[!is.na(record$n)]
  if (length(record$n_text) > 0) {
    sentences <- c(sentences, record$n_text)
  } else if (length(n) == 1) {
    sentences <- c(sentences, n_sentence(n))
  }

  # Estimator
  if (length(record$estimator) > 0) {
    sentences <- c(
      sentences,
      paste0("Estimation used ", or_list(record$estimator), ".")
    )
  }

  # Scaled test and robust indices
  if (isTRUE(record$scaled)) {
    kind <- record$robust_kind[!is.na(record$robust_kind)]
    indices <- record$robust_indices
    sentence <- paste0("*&chi;*^2^ is a scaled test statistic")
    if (length(indices) > 0 && length(kind) > 0) {
      sentence <- paste0(
        sentence,
        ", and ",
        and_list(indices),
        if (length(indices) == 1) " is the " else " are the ",
        or_list(kind),
        if (length(indices) == 1) " version" else " versions"
      )
    }
    sentences <- c(sentences, paste0(sentence, "."))
  }

  # Missing data
  if (any(record$missing %in% c("ml", "ml.x", "fiml", "direct"))) {
    sentences <- c(
      sentences,
      "Missing data were handled with full information maximum likelihood."
    )
  }

  sentences <- c(sentences, abbreviation_sentence(record$abbreviations))

  # Comparisons of nested models
  # ([[ ]], because `$` would also match `changes_left_out`)
  if (isTRUE(record[["change"]])) {
    sentences <- c(
      sentences,
      mark_note_kind("abbreviations", paste0("&Delta; = change from ", record$change_from %||% "the previous model", "."))
    )
  }
  if (length(record$difference_test) > 0) {
    sentences <- c(
      sentences,
      paste0(
        "&Delta;*&chi;*^2^ is ",
        or_list(lavaan_lrt_description(record$difference_test)),
        "."
      )
    )
  }
  # Models that were refit for the tests and information criteria
  sentences <- c(sentences, refit_sentence(record$refit), changes_left_out_sentence(record))
  # Stars on the tests of comparisons of models
  c(sentences, probability_note_sentences(starred = isTRUE(record$starred)))
}

# Lists in text ----

#' "A", "A and B", "A, B, and C"
#' @keywords internal
#' @noRd
and_list <- function(x) {
  n <- length(x)
  if (n <= 1) {
    return(paste(x, collapse = ""))
  }
  if (n == 2) {
    return(paste(x, collapse = " and "))
  }
  paste0(paste(x[-n], collapse = ", "), ", and ", x[n])
}

# Rows of parameter tables ----

#' Warn if unstandardized estimates are shown with the standard errors, tests, or
#' intervals of the standardized estimates, without the latter
#' @keywords internal
#' @noRd
warn_raw_estimates <- function(predictor_parameters, call = rlang::caller_env()) {
  belong <- intersect(c("SE", "z", "p", "CI"), predictor_parameters)
  standardized <- c("Std_Coefficient", "Coefficient_SE", "Coefficient_CI")
  if ("Coefficient" %in% predictor_parameters && length(belong) > 0 &&
    !any(standardized %in% predictor_parameters)) {
    cli::cli_warn(
      c(
        "{.val Coefficient} is the unstandardized estimate, but {.val {belong}} {?is/are} for the standardized estimates.",
        i = "For standardized estimates, use {.val Std_Coefficient}.",
        i = "For unstandardized estimates, use {.code standardize = FALSE}."
      ),
      call = call
    )
  }
  invisible(NULL)
}

#' Rows of a lavaan parameter table, under a heading for each kind of
#' parameter
#'
#' @param d parameter estimates of one group, with whether the variable on the
#'   left is explained by others (`endogenous`)
#' @param include whether to add variances, intercepts, thresholds, and headings
#' @returns tibble with `.key` (section and parameter, to match rows across
#'   groups), `Parameter` (labels, indented below the headings), and the
#'   estimates
#' @keywords internal
#' @noRd
lavaan_section_rows <- function(d, standardize, include) {
  name <- lavaan_label
  sections <- list(
    loadings = d$op == "=~",
    regressions = d$op == "~",
    correlations = d$op == "~~" & d$lhs != d$rhs,
    defined = d$op == ":=",
    variances = d$op == "~~" & d$lhs == d$rhs & include[["variances"]],
    intercepts = d$op == "~1" & include[["intercepts"]],
    thresholds = d$op == "|" & include[["thresholds"]]
  )
  headings <- c(
    loadings = "Factor loadings",
    regressions = "Regressions",
    correlations = if (standardize) "Correlations" else "Covariances",
    defined = "Defined parameters",
    variances = "Variances",
    intercepts = "Intercepts",
    thresholds = "Thresholds"
  )

  pieces <- list()
  for (section in names(sections)) {
    rows <- d[sections[[section]], ]
    if (nrow(rows) == 0) {
      next
    }
    rows$Parameter <- switch(
      section,
      loadings = paste0(name(rows$lhs), " \u2192 ", name(rows$rhs)),
      regressions = paste0(name(rows$lhs), " \u2190 ", name(rows$rhs)),
      correlations = paste0(name(rows$lhs), " \u2194 ", name(rows$rhs)),
      defined = name(rows$lhs),
      variances = paste0(
        name(rows$lhs),
        ifelse(rows$endogenous, " (residual)", "")
      ),
      intercepts = name(rows$lhs),
      thresholds = paste0(name(rows$lhs), " | ", rows$rhs)
    )
    rows$.key <- paste(section, rows$lhs, rows$op, rows$rhs)
    if (!include[["headings"]]) {
      pieces[[section]] <- rows
      next
    }
    rows$Parameter <- paste0("\u2003", rows$Parameter)
    pieces[[section]] <- dplyr::bind_rows(
      tibble::tibble(.key = section, Parameter = headings[[section]]),
      rows
    )
  }
  out <- dplyr::bind_rows(pieces)
  if (nrow(out) == 0) {
    return(tibble::tibble(.key = character(0), Parameter = character(0)))
  }
  out[setdiff(colnames(out), c("lhs", "op", "rhs", "group", "endogenous"))]
}

#' Kinds of parameters of lavaan models, named as in parameters
#' @param component the `component` argument of `apa_parameters()`
#' @returns the kinds to show, or `NULL` for the default
#' @keywords internal
#' @noRd
lavaan_components <- function(component, call = rlang::caller_env()) {
  if (is.null(component)) {
    return(NULL)
  }
  kinds <- c("loading", "regression", "correlation", "defined", "variance", "mean")
  if (identical(component, "all")) {
    return(c(kinds, "threshold"))
  }
  rlang::arg_match(component, c(kinds, "all"), multiple = TRUE, error_call = call)
}

#' @param d data frame with `lhs`, `op`, and `rhs`
#' @returns the kind of each parameter, or `NA` for others (e.g., scales)
#' @keywords internal
#' @noRd
lavaan_parameter_kind <- function(d) {
  dplyr::case_when(
    d$op == "=~" ~ "loading",
    d$op == "~" ~ "regression",
    d$op == "~~" & d$lhs != d$rhs ~ "correlation",
    d$op == "~~" ~ "variance",
    d$op == ":=" ~ "defined",
    d$op == "~1" ~ "mean",
    d$op == "|" ~ "threshold"
  )
}

#' Stop if a lavaan model cannot have its outcomes in columns
#' @keywords internal
#' @noRd
check_outcome_columns <- function(fit, call = rlang::caller_env()) {
  if (!any(lavaan::parTable(fit)$op == "~")) {
    cli::cli_abort(c(
      "{.code outcomes = \"columns\"} shows the regressions of a model, and this model has none.",
      i = "Leave out {.arg outcomes} to see its parameters."
    ), call = call)
  }
  if (lavaan::lavInspect(fit, "ngroups") > 1 || lavaan::lavInspect(fit, "nlevels") > 1) {
    cli::cli_abort(c(
      "{.code outcomes = \"columns\"} is only for models of one group and one level.",
      i = "Leave out {.arg outcomes} to see the parameters of each group."
    ), call = call)
  }
}

#' Regressions of a lavaan model, with predictors in rows and outcomes in
#' columns
#' @param d parameter estimates
#' @param format_rows function that formats rows of estimates
#' @returns tibble with a column spanner for each outcome, and an
#'   `absent_paths` attribute: whether a predictor of one outcome is not a
#'   predictor of another
#' @keywords internal
#' @noRd
lavaan_outcome_columns <- function(d, fit, format_rows, column_formats) {
  d <- d[d$op == "~", ]
  outcomes <- unique(d$lhs)
  predictors <- unique(d$rhs)
  # Predictors that are outcomes themselves (e.g., mediators) go last
  predictors <- c(setdiff(predictors, outcomes), intersect(outcomes, predictors))
  r2 <- column_formats$R2@formatter(unname(unclass(lavaan::lavInspect(fit, "r2"))[outcomes]))

  absent <- FALSE
  pieces <- purrr::map(seq_along(outcomes), \(i) {
    rows <- d[d$lhs == outcomes[i], ]
    rows <- rows[match(predictors, rows$rhs), ]
    absent <<- absent || anyNA(rows$rhs)
    rows$Parameter <- lavaan_label(predictors)
    formatted <- format_rows(rows[setdiff(colnames(rows), c("lhs", "op", "rhs", "group", "endogenous"))])
    record <- attr(formatted, "apa_note", exact = TRUE)
    values <- tibble::as_tibble(formatted)[-1]
    values[] <- lapply(values, as.character)
    # R2 goes below the estimates, in line with them
    values <- dplyr::bind_rows(values, stats::setNames(tibble::tibble(r2[i]), colnames(values)[1]))
    values[] <- lapply(values, \(x) dplyr::coalesce(x, ""))
    first <- values[[1]]
    if (!is_ci_md(first[seq_along(predictors)])) {
      shown <- nzchar(trimws(first))
      first[shown] <- realign_values(first[shown])
      values[[1]] <- first
    }
    colnames(values) <- paste0(lavaan_label(outcomes[i]), "_", colnames(values))
    list(
      labels = stats::setNames(
        tibble::tibble(c(formatted[[1]], column_formats$R2@header)),
        colnames(formatted)[1]
      ),
      values = values,
      record = record
    )
  })
  out <- dplyr::bind_cols(pieces[[1]]$labels, purrr::map(pieces, "values"))
  record <- pieces[[1]]$record
  record$abbreviations <- combine_abbreviations(
    record$abbreviations,
    column_abbreviations("R2", column_formats)
  )
  attr(out, "apa_note") <- record
  attr(out, "absent_paths") <- absent
  out
}

#' The group of each defined parameter: the group of the labels it uses, or 0
#' when it uses labels of several groups
#' @keywords internal
#' @noRd
lavaan_defined_group <- function(rhs, pt) {
  labelled <- pt[pt$label != "" & pt$group > 0, c("label", "group")]
  purrr::map_int(rhs, \(x) {
    names_used <- regmatches(x, gregexpr("[A-Za-z.][A-Za-z0-9._]*", x))[[1]]
    g <- unique(labelled$group[labelled$label %in% names_used])
    if (length(g) == 1) as.integer(g) else 0L
  })
}

#' Number of bootstrap draws lavaan used (failed draws are dropped)
#' @keywords internal
#' @noRd
lavaan_boot_count <- function(fit, options) {
  draws <- tryCatch(lavaan::lavInspect(fit, "boot"), error = function(e) NULL)
  if (is.null(draws) || length(dim(draws)) != 2) {
    return(options$bootstrap) # nocov
  }
  sum(stats::complete.cases(draws))
}

#' Display names of lavaan variables: their labels (FMT-9), or names
#' formatted like other variable names (FMT-8; e.g., "visual" to "Visual",
#' "x1" to "X1")
#' @keywords internal
#' @noRd
lavaan_label <- function(x) {
  if (length(x) == 0) {
    return(character(0))
  }
  variable_name_formatter(x)
}

# Parameter table notes ----

#' Record what a lavaan parameter table's note needs
#' @keywords internal
#' @noRd
sem_note_record <- function(
  standardize = TRUE,
  n = NA,
  estimator = NULL,
  se = NULL,
  bootstrap = NULL,
  missing = NULL,
  fixed = NULL,
  percentile_ci = FALSE,
  abbreviations = character(0),
  starred = FALSE,
  bolded = FALSE
) {
  note_record(
    "sem",
    percentile_ci = percentile_ci,
    standardize = standardize,
    n = n,
    estimator = estimator,
    se = se,
    bootstrap = bootstrap,
    missing = missing,
    fixed = fixed,
    abbreviations = abbreviations,
    starred = starred,
    bolded = bolded
  )
}

#' Sample size of a lavaan model, with the size of each group
#' @keywords internal
#' @noRd
lavaan_n_sentence <- function(record) {
  if (length(record$group_n) > 1) {
    group_n <- paste0(
      names(record$group_n), ": *n* = ", format(record$group_n, big.mark = ",", trim = TRUE)
    )
    return(n_sentence(record$n, paste0(" (", paste(group_n, collapse = "; "), ")")))
  }
  if (length(record$n) == 1 && !is.na(record$n)) {
    return(n_sentence(record$n))
  }
  character(0)
}

#' Sentence about bootstrapped or robust standard errors of a lavaan model
#' @keywords internal
#' @noRd
lavaan_se_sentence <- function(record, percentile_ci = FALSE) {
  if (identical(record$se, "bootstrap")) {
    return(paste0(
      "Standard errors are based on ",
      format(record$bootstrap, big.mark = ","),
      " bootstrap samples",
      if (percentile_ci) ", and confidence intervals are bootstrap percentile intervals",
      "."
    ))
  }
  if (isTRUE(record$se %in% c("robust.huber.white", "robust.sem", "robust.mlr"))) {
    return("Standard errors are robust.")
  }
  character(0)
}

#' @keywords internal
#' @noRd
sem_note_sentences <- function(record) {
  sentences <- lavaan_n_sentence(record)
  if (length(record$estimator) > 0) {
    sentences <- c(sentences, paste0("Estimation used ", record$estimator, "."))
  }
  if (isTRUE(record$standardize)) {
    sentences <- c(
      sentences,
      "Estimates are fully standardized, and their standard errors and *p*-values are for the standardized estimates."
    )
  }
  sentences <- c(sentences, group_equal_sentences(record))
  sentences <- c(sentences, lavaan_se_sentence(record, isTRUE(record$percentile_ci)))
  if (any(record$missing %in% c("ml", "ml.x", "fiml", "direct"))) {
    sentences <- c(
      sentences,
      "Missing data were handled with full information maximum likelihood."
    )
  }
  if (length(record$fixed) > 0) {
    sentences <- c(
      sentences,
      paste0(
        "To set the scale of ",
        if (length(record$fixed) == 1) "the factor, the loading " else "each factor, the loadings ",
        and_list(record$fixed),
        if (length(record$fixed) == 1) " was" else " were",
        " fixed at 1."
      )
    )
  }
  if (isTRUE(record$cross_group_defined)) {
    sentences <- c(
      sentences,
      paste0(
        "Defined parameters that combine groups are shown in the ",
        record$first_group,
        " columns."
      )
    )
  }
  if (isTRUE(record$absent_paths)) {
    sentences <- c(sentences, "Paths without an estimate are not in the model.")
  }
  sentences <- c(sentences, abbreviation_sentence(record$abbreviations))
  c(sentences, probability_note_sentences(record$starred, record$bolded))
}

#' Sentences about parameters constrained to be equal across groups
#' @keywords internal
#' @noRd
group_equal_sentences <- function(record) {
  kinds <- record$group_equal
  if (length(record$group_n) < 2 || length(kinds) == 0) {
    return(character(0))
  }
  words <- c(
    loadings = "loadings",
    composite.loadings = "composite loadings",
    intercepts = "intercepts",
    means = "latent means",
    thresholds = "thresholds",
    regressions = "regressions",
    residuals = "residual variances",
    residual.covariances = "residual covariances",
    lv.variances = "latent variances",
    lv.covariances = "latent covariances"
  )
  kinds <- ifelse(kinds %in% names(words), words[kinds], kinds)
  sentence <- paste0(and_list(kinds), " were constrained to be equal across groups")
  sentence <- paste0(toupper(substring(sentence, 1, 1)), substring(sentence, 2))
  if (length(record$group_partial) > 0) {
    sentence <- paste0(
      sentence,
      ", except ",
      and_list(record$group_partial)
    )
  }
  sentences <- paste0(sentence, ".")
  if (isTRUE(record$standardize)) {
    sentences <- c(
      sentences,
      "Standardized estimates of equal parameters can differ across groups because the groups' variances differ."
    )
  }
  sentences
}

#' Label group.partial entries (e.g., "visual=~x3" as "Visual \u2192 X3")
#' @keywords internal
#' @noRd
lavaan_partial_label <- function(x) {
  x <- gsub(" ", "", x, fixed = TRUE)
  ops <- c("=~" = " \u2192 ", "~~" = " \u2194 ", "~1" = "", "|" = " | ", "~" = " \u2190 ")
  purrr::map_chr(x, \(item) {
    for (op in names(ops)) {
      parts <- strsplit(item, op, fixed = TRUE)[[1]]
      if (length(parts) == 2 || (op == "~1" && endsWith(item, "~1"))) {
        lhs <- lavaan_label(parts[1])
        if (op == "~1") {
          return(paste0("the intercept of ", lhs))
        }
        rhs <- if (op == "|") parts[2] else lavaan_label(parts[2])
        return(paste0(lhs, ops[[op]], rhs))
      }
    }
    item
  })
}

# Factor loadings from lavaan models ----

#' What apa_loadings() and apa_factor_cor() need from a lavaan model
#'
#' Loadings, residual variances, and latent correlations come from the fully
#' standardized solution. Loadings that are fixed at 0 (not part of the model)
#' are marked in `estimated` so that they are left blank.
#' @param by_group return the parts of each group of a multiple-group model
#'   (see `lavaan_group_parts()`) instead of an error
#' @keywords internal
#' @noRd
lavaan_fa_parts <- function(fit, by_group = FALSE, call = rlang::caller_env()) {
  if (lavaan::lavInspect(fit, "ngroups") > 1) {
    if (by_group) {
      return(lavaan_group_parts(fit, call = call))
    }
    cli::cli_abort(c(
      "{.fn apa_factor_cor} does not yet support multiple-group lavaan models.",
      i = "{.fn apa_parameters} shows the correlations among the latent variables of each group."
    ), call = call)
  }
  std <- lavaan::lavInspect(fit, "std")
  if (is.null(std$lambda) || ncol(std$lambda) == 0) {
    cli::cli_abort("{.arg fit} has no latent variables with indicators.", call = call)
  }
  est <- lavaan::lavInspect(fit, "est")$lambda
  free <- lavaan::lavInspect(fit, "free")$lambda
  L <- unclass(std$lambda)
  estimated <- unclass(free) != 0 | unclass(est) != 0
  # Higher-order factors have no indicators in lambda (their loadings are
  # regressions among latent variables), so they have no column here
  keep_factors <- colSums(estimated) > 0
  keep_items <- rowSums(estimated) > 0
  L <- L[keep_items, keep_factors, drop = FALSE]
  estimated <- estimated[keep_items, keep_factors, drop = FALSE]
  attr(L, "class") <- NULL

  uniqueness <- diag(unclass(std$theta))[rownames(L)]
  Phi <- NULL
  if (ncol(L) > 1) {
    Phi <- unclass(lavaan::lavInspect(fit, "cor.lv"))[colnames(L), colnames(L), drop = FALSE]
    attr(Phi, "class") <- NULL
  }
  beta <- std$beta
  structural <- !is.null(beta) && any(unclass(beta) != 0)

  # Products of pattern and structure coefficients, as psych computes the
  # variance of correlated factors. Without cross-loadings, these are the sums
  # of squared loadings.
  ss <- if (is.null(Phi)) colSums(L^2) else colSums(L * (L %*% Phi))
  options <- lavaan::lavInspect(fit, "options")
  tests <- lavaan_scaled_tests(options)
  list(
    loadings = L,
    estimated = estimated,
    uniqueness = uniqueness,
    ss = ss,
    prop = ss / nrow(L),
    Phi = Phi,
    rotation = "none",
    method = "lavaan",
    n = sum(lavaan::lavInspect(fit, "nobs")),
    estimator = lavaan_estimator_name(options, tests),
    missing = options$missing,
    structural = structural
  )
}

#' What apa_loadings() needs from a multiple-group lavaan model
#'
#' The groups can have different indicators and factors. Every matrix has the
#' indicators and factors of all the groups, in the order they first appear,
#' and `estimated` marks the loadings that are part of each group's model.
#' @returns list with `groups`, a list with the `loadings`, `estimated`, `se`
#'   (`NULL` without standard errors), and `uniqueness` of each group, and
#'   `place`, a matrix of the order of the loadings in the model syntax
#' @keywords internal
#' @noRd
lavaan_group_parts <- function(fit, call = rlang::caller_env()) {
  if (lavaan::lavInspect(fit, "nlevels") > 1) {
    cli::cli_abort(
      "{.fn apa_loadings} does not support multilevel lavaan models with several groups.",
      call = call
    )
  }
  std <- lavaan::lavInspect(fit, "std")
  est <- lavaan::lavInspect(fit, "est")
  free <- lavaan::lavInspect(fit, "free")
  estimated <- purrr::map(seq_along(std), \(g) {
    unclass(free[[g]]$lambda) != 0 | unclass(est[[g]]$lambda) != 0
  })
  # Higher-order factors have no indicators in lambda
  items <- unique(unlist(purrr::map(estimated, \(e) rownames(e)[rowSums(e) > 0])))
  factors <- unique(unlist(purrr::map(estimated, \(e) colnames(e)[colSums(e) > 0])))
  if (length(items) == 0) {
    cli::cli_abort("{.arg fit} has no latent variables with indicators.", call = call)
  }
  ss <- lavaan::standardizedSolution(fit)
  ss <- ss[ss$op == "=~" & ss$rhs %in% items & ss$lhs %in% factors, ]

  all_groups <- function(x, value) {
    m <- matrix(value, length(items), length(factors), dimnames = list(items, factors))
    i <- intersect(items, rownames(x))
    j <- intersect(factors, colnames(x))
    m[i, j] <- unclass(x)[i, j]
    m
  }
  groups <- purrr::map(seq_along(std), \(g) {
    se <- NULL
    if (!is.null(ss$se)) {
      in_group <- ss[ss$group == g, ]
      se <- all_groups(matrix(0, 0, 0), NA_real_)
      se[cbind(in_group$rhs, in_group$lhs)] <- in_group$se
      # A loading that was not estimated has no standard error (FMT-10)
      se[!is.na(se) & se == 0] <- NA
    }
    list(
      loadings = all_groups(std[[g]]$lambda, 0),
      estimated = all_groups(estimated[[g]], FALSE),
      se = se,
      uniqueness = diag(unclass(std[[g]]$theta))[items]
    )
  })
  group_labels <- lavaan::lavInspect(fit, "group.label")
  names(groups) <- group_labels

  options <- lavaan::lavInspect(fit, "options")
  tests <- lavaan_scaled_tests(options)
  nobs <- lavaan::lavInspect(fit, "nobs")
  # Where each loading comes in the model syntax
  at <- unique(ss[c("rhs", "lhs")])
  place <- all_groups(matrix(0, 0, 0), NA_real_)
  place[cbind(at$rhs, at$lhs)] <- seq_len(nrow(at))
  list(
    groups = groups,
    place = place,
    method = "lavaan",
    n = sum(nobs),
    group_n = stats::setNames(nobs, group_labels),
    group_equal = options$group.equal,
    group_partial = options$group.partial,
    se = if (!is.null(ss$se)) options$se,
    bootstrap = if (identical(options$se, "bootstrap")) lavaan_boot_count(fit, options),
    estimator = lavaan_estimator_name(options, tests),
    missing = options$missing
  )
}

# Comparisons of nested models ----

#' Change metrics available for lists of lavaan models
#' @keywords internal
#' @noRd
lavaan_change_metrics <- c(
  "deltaChi2", "deltaChi2_df", "p_deltaChi2",
  "deltaCFI", "deltaTLI", "deltaRMSEA", "deltaSRMR"
)

#' Compare nested lavaan models, each with the one before it
#'
#' @param models named list of lavaan models, from least to most constrained
#' @param references from `resolve_compare_with()`
#' @keywords internal
#' @noRd
lavaan_performance_comparison <- function(models, metrics = NULL, column_formats = NULL, references = NULL, call = rlang::caller_env()) {
  rlang::check_installed("lavaan", reason = "for lavaan models.")
  if (is.null(column_formats)) {
    column_formats <- the$column_formats
  }
  if (length(models) < 2) {
    cli::cli_abort("Comparing lavaan models needs at least two models.", call = call)
  }
  if (is.null(metrics)) {
    metrics <- c(
      "Chi2", "Chi2_df", "CFI", "RMSEA", "RMSEA_CI", "SRMR",
      "deltaChi2", "deltaChi2_df", "p_deltaChi2", "deltaCFI", "deltaRMSEA"
    )
  }
  names(metrics) <- NULL
  if (any(metrics == "all")) {
    metrics <- c(lavaan_fit_metrics, lavaan_change_metrics)
  }
  unknown <- setdiff(metrics, c(lavaan_fit_metrics, lavaan_change_metrics))
  if (length(unknown) > 0) {
    cli::cli_abort(c(
      "Unknown metric{?s} for comparing lavaan models: {.val {unknown}}.",
      i = "Choose from {.val {c(lavaan_fit_metrics, lavaan_change_metrics)}}."
    ), call = call)
  }
  fit_metrics <- intersect(metrics, lavaan_fit_metrics)
  change_metrics <- intersect(metrics, lavaan_change_metrics)
  names(models) <- model_names(models)
  # Models of different samples or variables have no changes in fit (TAB-7)
  unlike <- lavaan_different_data(models)
  changes_left_out <- if (length(change_metrics) > 0) unlike
  if (!is.null(unlike)) {
    change_metrics <- character(0)
    references <- NULL
  }

  # Fit of each model
  if (length(fit_metrics) > 0) {
    d <- apa_performance(models, metrics = fit_metrics, column_formats = column_formats)
    record <- attr(d, "apa_note", exact = TRUE)
  } else {
    d <- apa_performance(models, metrics = "CFI", column_formats = column_formats)
    record <- attr(d, "apa_note", exact = TRUE)
    record$abbreviations <- character(0)
    d <- d["Model"]
  }
  d <- tibble::as_tibble(d)

  # Each model compared with the one before it, or with the one chosen
  k <- length(models)
  compared_with <- references$rows %||% c(NA, seq_len(k - 1))
  info <- purrr::map(models, \(m) lavaan_fit_info(m)$values)
  lrt <- purrr::map(if (is.null(unlike)) seq_len(k - 1), \(i) {
    lavaan_change_test(models[[compared_with[i + 1]]], models[[i + 1]])
  })
  reasons <- c(NA, purrr::map_chr(lrt, "reason"))
  lrt_value <- function(column) {
    c(NA, purrr::map_dbl(lrt, \(x) if (is.na(x$reason)) x$test[[column]][2] else NA_real_))
  }
  change <- function(index) {
    v <- purrr::map_dbl(info, \(x) x[[index]])
    v - v[compared_with]
  }
  values <- if (is.null(unlike)) list(
    deltaChi2 = lrt_value("Chisq diff"),
    deltaChi2_df = lrt_value("Df diff"),
    p_deltaChi2 = lrt_value("Pr(>Chisq)"),
    deltaCFI = change("CFI"),
    deltaTLI = change("TLI"),
    deltaRMSEA = change("RMSEA"),
    deltaSRMR = change("SRMR")
  )
  headers <- c(
    deltaChi2 = "&Delta;*&chi;*^2^",
    deltaChi2_df = "&Delta;*df*",
    p_deltaChi2 = "*p*",
    deltaCFI = "&Delta;CFI",
    deltaTLI = "&Delta;TLI",
    deltaRMSEA = "&Delta;RMSEA",
    deltaSRMR = "&Delta;SRMR"
  )
  from <- references$from %||% "the previous model"
  spanner <- paste("Change from", sub("^the ", "", from))
  # Without any test, its columns would be empty
  test_metrics <- c("deltaChi2", "deltaChi2_df", "p_deltaChi2")
  tests_asked <- any(test_metrics %in% change_metrics)
  if (is.null(unlike) && all(!is.na(reasons[-1]))) {
    change_metrics <- setdiff(change_metrics, test_metrics)
  }
  for (m in change_metrics) {
    v <- values[[m]]
    out <- switch(
      m,
      deltaChi2 = column_formats$Chi2@formatter(v),
      deltaChi2_df = column_formats$Chi2_df@formatter(v),
      p_deltaChi2 = column_formats$p_Chi2@formatter(v),
      align_chr(v, accuracy = .001, trim_leading_zeros = TRUE)
    )
    out[is.na(v)] <- ""
    d[[paste0(spanner, "_", headers[[m]])]] <- out
  }

  methods <- unique(purrr::map_chr(Filter(\(x) is.na(x$reason), lrt), \(x) lavaan_lrt_method(x$test)))
  record$change <- length(change_metrics) > 0
  record$change_from <- from
  record$difference_test <- if (any(c("deltaChi2", "p_deltaChi2") %in% change_metrics)) methods
  record$untested <- if (tests_asked) {
    lavaan_untested_sentences(reasons, names(models), previous = is.null(references))
  }
  record$changes_left_out <- changes_left_out
  n <- purrr::map_chr(models, \(m) n_sentence(lavaan::lavInspect(m, "ntotal")))
  if (length(unique(n)) > 1) {
    record$n_text <- combined_n_sentence(n, names(models))
  }
  if (length(change_metrics) > 0) {
    d <- add_compared_with(d, references, names(models))
  }
  attr(d, "apa_note") <- record
  attr(d, "no_format_columns") <- "Model"
  as_apa7_tbl(d)
}

#' Do lavaan models have different observed variables or samples?
#'
#' As `different_data()` does for other models. Models of the same variables
#' are of different samples if they have other numbers of cases, or other values
#' (which are not known for models fit to a covariance matrix).
#' @returns `"variables"`, `"samples"`, or `NULL`
#' @keywords internal
#' @noRd
lavaan_different_data <- function(models) {
  models <- unname(models)
  variables <- purrr::map(models, \(m) sort(unique(unlist(lavaan::lavNames(m, "ov")))))
  if (length(unique(variables)) > 1) {
    return("variables")
  }
  if (length(unique(purrr::map_dbl(models, \(m) lavaan::lavInspect(m, "ntotal")))) > 1) {
    return("samples")
  }
  # (The same cases may be in another order, or in groups)
  values <- purrr::map(models, \(m) {
    d <- tryCatch(lavaan::lavInspect(m, "data"), error = \(e) NULL)
    if (is.list(d)) d <- do.call(rbind, d)
    if (is.null(d) || !all(variables[[1]] %in% colnames(d))) {
      return(NULL)
    }
    d <- unname(unclass(d)[, variables[[1]], drop = FALSE])
    attributes(d) <- list(dim = dim(d))
    apply(d, 2, sort, na.last = TRUE)
  })
  values <- purrr::compact(values)
  same <- purrr::map_lgl(values[-1], \(x) isTRUE(all.equal(x, values[[1]])))
  if (all(same)) NULL else "samples"
}

#' Chi-square difference test of two lavaan models, and why it is not valid
#'
#' lavaan warns about models that are not nested, but gives the test anyway.
#' Models with the same degrees of freedom cannot be nested unless they are
#' equivalent, so they have nothing to test. For others, lavaan checks whether
#' one model can reproduce what the other implies (its "NET check").
#' @returns list with the `test` and the `reason` that it is left out: `"df"`,
#'   `"nested"`, or `NA`
#' @keywords internal
#' @noRd
lavaan_change_test <- function(fit1, fit2) {
  not_nested <- FALSE
  problems <- list()
  test <- withCallingHandlers(
    lavaan::lavTestLRT(fit1, fit2),
    warning = \(w) {
      if (grepl("NET check", conditionMessage(w), fixed = TRUE)) {
        not_nested <<- TRUE
      } else {
        problems <<- c(problems, list(w))
      }
      invokeRestart("muffleWarning")
    }
  )
  reason <- if (isTRUE(test[["Df diff"]][2] == 0)) "df" else if (not_nested) "nested" else NA_character_
  # Other warnings are about the test, so they matter only if it is shown
  if (is.na(reason)) {
    purrr::walk(problems, warning)
  }
  list(test = test, reason = reason)
}

#' Note sentences for lavaan models without a test of the change in fit
#' @param reasons from `lavaan_change_test()`, one for each model
#' @param models names of the models
#' @param previous whether models are compared with the one before
#' @keywords internal
#' @noRd
lavaan_untested_sentences <- function(reasons, models, previous = TRUE) {
  sentences <- purrr::map(c("df", "nested"), \(reason) {
    untested <- models[reasons %in% reason]
    if (length(untested) == 0) {
      return(NULL)
    }
    several <- length(untested) > 1
    other <- if (previous) {
      paste("the model before", if (several) "them" else "it")
    } else if (several) {
      "the models that they are compared with"
    } else {
      "the model that it is compared with"
    }
    paste0(
      and_list(untested), if (several) " have" else " has",
      " no test of the change in fit, because ", if (several) "they" else "it",
      if (reason == "df") {
        paste0(if (several) " have" else " has", " the same degrees of freedom as ", other)
      } else {
        paste0(if (several) " are" else " is", " not nested with ", other)
      },
      "."
    )
  })
  unlist(sentences)
}

#' The chi-square difference method lavTestLRT() used
#' @keywords internal
#' @noRd
lavaan_lrt_method <- function(x) {
  heading <- paste(attr(x, "heading"), collapse = " ")
  # The method name may be in straight or curly quotes
  m <- regmatches(heading, regexpr("method = .[a-z0-9.]+", heading))
  if (length(m) == 0) {
    return("standard")
  }
  sub("method = .", "", m)
}

#' Describe chi-square difference tests in words
#' @keywords internal
#' @noRd
lavaan_lrt_description <- function(method) {
  labels <- c(
    standard = "a likelihood ratio (*&chi;*^2^ difference) test",
    satorra.bentler.2001 = paste0(
      "the scaled *&chi;*^2^ difference test",
      cite("satorraScaledDifferenceChisquare2001", narrative = TRUE, before = " of ")
    ),
    satorra.bentler.2010 = paste0(
      "the strictly positive scaled *&chi;*^2^ difference test",
      cite("satorraEnsuringPositivenessScaled2010", narrative = TRUE, before = " of ")
    ),
    satorra.2000 = paste0(
      "the scaled and shifted *&chi;*^2^ difference test",
      cite("satorraScaledAdjustedRestricted2000", narrative = TRUE, before = " of ")
    )
  )
  out <- labels[method]
  out[is.na(out)] <- "a scaled *&chi;*^2^ difference test"
  unname(out)
}
