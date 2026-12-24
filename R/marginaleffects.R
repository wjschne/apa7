# Reading marginaleffects objects ----

#' Is an object output of the marginaleffects package?
#'
#' modelbased output, which is computed with marginaleffects, has other
#' classes.
#' @keywords internal
#' @noRd
is_marginaleffects_output <- function(x) {
  is.data.frame(x) &&
    !is.null(attr(x, "marginaleffects", exact = TRUE)) &&
    !any(startsWith(class(x), "estimate_"))
}

#' Adjustment for multiple comparisons in `marginaleffects::hypotheses()`
#' @returns name of the method, `"unknown"` when it was given as a variable
#'   and the tests are adjusted, or `NULL` when they are not
#' @keywords internal
#' @noRd
marginaleffects_multcomp <- function(parts, s, call = rlang::caller_env()) {
  method <- parts$multcomp
  if (is.null(method) || is.logical(method) || is.character(method)) {
    return(if (is.character(method)) method)
  }
  if (is.null(s$std.error) || is.null(s$p.value)) {
    return(NULL)
  }
  df <- if (is.null(s$df)) rep(Inf, nrow(s)) else s$df
  p <- 2 * stats::pt(-abs(s$statistic), df)
  limits <- data.frame(apa7_estimate = s$estimate, SE = s$std.error, CI_low = s$conf.low, CI_high = s$conf.high, df = df)
  ci <- if (is.null(parts$conf_level)) 0.95 else parts$conf_level
  if (isTRUE(all.equal(p, s$p.value, tolerance = 1e-4)) &&
    identical(contrast_ci_adjustment(limits, "apa7_estimate", ci, "multcomp"), "none")) {
    return(NULL)
  }
  cli::cli_warn(
    c(
      "The note cannot name the adjustment for multiple comparisons, because {.arg fit} does not have it.",
      i = "Write the method in the call (e.g., {.code hypotheses(x, multcomp = \"holm\")}), not a variable with its name."
    ),
    call = call
  )
  "unknown"
}

#' Kind of marginaleffects output
#'
#' `marginaleffects::hypotheses(x, multcomp = )` removes the class of `x`
#' itself (it makes it a data.table by reference), so the kind is then read
#' from how `x` was computed.
#' @returns `"slopes"`, `"comparisons"`, `"predictions"`, or `"hypotheses"`
#' @keywords internal
#' @noRd
marginaleffects_class <- function(x, parts) {
  cls <- intersect(class(x), c("slopes", "comparisons", "predictions", "hypotheses"))
  if (length(cls) > 0) {
    return(cls[1])
  }
  if (isTRUE(parts$comparison %in% c("dydx", "dydxavg", "eyex", "eyexavg", "eydx", "eydxavg", "dyex", "dyexavg"))) {
    return("slopes")
  }
  if (is.null(parts$comparison)) "predictions" else "comparisons"
}

#' How marginaleffects output was computed
#'
#' The only function that reads the internal part of marginaleffects objects.
#' A component that a version of marginaleffects does not have is `NULL`, so
#' that the note leaves out what is not known.
#' @returns list of components
#' @keywords internal
#' @noRd
marginaleffects_components <- function(x) {
  if (!inherits(x, c("slopes", "comparisons", "predictions", "hypotheses"))) {
    # components() needs a class of marginaleffects (see marginaleffects_class())
    class(x) <- c("comparisons", "data.frame")
  }
  get <- function(component) {
    tryCatch(marginaleffects::components(x, component), error = function(e) NULL)
  }
  call <- as.list(get("call"))
  # Predictions get rows, numbered -1, for factor levels that the cases lack
  newdata <- get("newdata")
  if (is.numeric(newdata[["rowid"]]) && any(newdata[["rowid"]] < 0)) {
    newdata <- as.data.frame(newdata)[newdata[["rowid"]] > 0, , drop = FALSE]
  }
  list(
    model = get("model"),
    newdata = newdata,
    modeldata = get("modeldata"),
    # These arguments are as the user wrote them, so they can be the name of
    # a variable with the value: the results show what the value was
    newdata_arg = call[["newdata"]],
    counterfactual = call[["variables"]],
    multcomp = call[["multcomp"]],
    transform = call[["transform"]],
    # Covariance matrix, name of an estimator, or formula with the clusters
    vcov = call[["vcov"]],
    by = get("by"),
    comparison = get("comparison"),
    conf_level = get("conf_level"),
    cross = isTRUE(get("cross")),
    df = get("df"),
    draws = get("draws"),
    grid_variables = get("variable_names_datagrid"),
    hypothesis = get("hypothesis"),
    null = get("hypothesis_null"),
    direction = get("hypothesis_direction"),
    predictors = get("variable_names_predictors"),
    response = get("variable_names_response"),
    type = get("type"),
    variables = get("variables"),
    wts = get("wts")
  )
}

#' The estimates and how they were computed, from marginaleffects output
#'
#' `hypotheses()` keeps the object that it tests but not the labels of its
#' rows. When it only adjusts the tests for multiple comparisons, the rows are
#' those of the original object, so they are returned with the new tests.
#' Otherwise the original object is the `source` of the labels.
#' @returns list with `s` (data frame of estimates), `parts` (components of
#'   the object with the estimates that are shown or tested), `class`
#'   (`"slopes"`, `"comparisons"`, `"predictions"`, or `"model"` for tests of
#'   coefficients), `hypothesis` (or `NULL`), `source` (data frame, or `NULL`),
#'   `null`, `direction`, `df`, `vcov`, and `multcomp` (adjustment method)
#' @keywords internal
#' @noRd
marginaleffects_read <- function(x, call = rlang::caller_env()) {
  parts <- marginaleffects_components(x)
  cls <- marginaleffects_class(x, parts)
  s <- as.data.frame(x)
  # Adjusted tests are named vectors, which are not equal to unnamed ones
  numbers <- vapply(s, is.numeric, logical(1))
  s[numbers] <- lapply(s[numbers], as.vector)
  s[numbers] <- lapply(s[numbers], unname)
  if (is.null(s$estimate)) {
    cli::cli_abort(
      c(
        "Joint tests from {.fn marginaleffects::hypotheses} are not supported.",
        i = "{.fn apa_anova} makes tables of tests of all levels of a variable."
      ),
      call = call
    )
  }
  out <- list(
    s = s, parts = parts, class = cls, hypothesis = parts$hypothesis, source = NULL,
    null = parts$null, direction = parts$direction, df = parts$df, vcov = parts$vcov,
    multcomp = NULL
  )
  if (cls != "hypotheses") {
    return(out)
  }
  out$multcomp <- marginaleffects_multcomp(parts, s, call = call)
  tested <- parts$model
  if (!is_marginaleffects_output(tested)) {
    out$class <- "model"
    return(out)
  }
  inner <- marginaleffects_read(tested, call = call)
  out$parts <- inner$parts
  out$class <- inner$class
  # Unless hypotheses() was given a matrix of its own
  if (is.null(out$vcov) || is.logical(out$vcov)) {
    out$vcov <- inner$vcov
  }
  if (is.null(out$hypothesis)) {
    statistics <- c("std.error", "statistic", "p.value", "conf.low", "conf.high", "df")
    rows <- inner$s
    if (nrow(rows) != nrow(s) || !isTRUE(all.equal(rows$estimate, s$estimate))) {
      cli::cli_abort("Cannot match the tests in {.arg fit} to the estimates they are for.", call = call) # nocov
    }
    rows[statistics] <- NULL
    for (statistic in intersect(statistics, colnames(s))) {
      rows[[statistic]] <- s[[statistic]]
    }
    out$s <- rows
    out$hypothesis <- inner$hypothesis
    out$source <- inner$source
  } else {
    out$source <- inner$s
  }
  out
}

#' marginaleffects output in the form of modelbased output
#'
#' `modelbased_table()` makes the table, so this function returns what it reads
#' from modelbased output: a data frame of estimates with the attributes that
#' describe them. What only marginaleffects output has is in the
#' `apa7_marginaleffects` attribute.
#' @param x a `slopes`, `comparisons`, `predictions`, or `hypotheses` object
#' @param fun name of the modelbased function that `x` stands in for
#' @returns data frame with attributes
#' @keywords internal
#' @noRd
marginaleffects_estimates <- function(x, fun, call = rlang::caller_env()) {
  rlang::check_installed("marginaleffects", reason = "to read its output.", call = call)
  read <- marginaleffects_read(x, call = call)
  check_marginaleffects_kind(read, fun, call = call)
  kind <- c(
    estimate_means = "means",
    estimate_contrasts = "contrasts",
    estimate_slopes = "slopes"
  )[[fun]]
  s <- read$s
  parts <- read$parts
  tested <- !is.null(read$hypothesis) || read$class == "model"
  info <- if (is.null(parts$model)) {
    list()
  } else {
    tryCatch(insight::model_info(parts$model, verbose = FALSE), error = function(e) list())
  }
  category <- marginaleffects_category(read, info)
  if (!is.null(category)) {
    # The categories of the outcome, which marginaleffects calls "group"
    name_category <- function(rows) {
      if ("group" %in% colnames(rows)) {
        rows[[category]] <- as.character(rows$group)
        rows$group <- NULL
      }
      rows
    }
    s <- name_category(s)
    read$s <- s
    if (!is.null(read$source)) {
      read$source <- name_category(read$source)
    }
  }
  ratio <- marginaleffects_ratio(read, info, call = call)
  check_marginaleffects(read, ratio, info, call = call)

  # Variables whose values define the rows
  averaged <- !isFALSE(parts$by)
  variables <- if (is.character(parts$by)) {
    parts$by
  } else if (!averaged) {
    parts$grid_variables
  }
  variables <- if (is.null(variables)) character(0) else variables
  if (!is.null(category)) {
    variables <- setdiff(variables, "group")
  }
  focal <- intersect(variables, colnames(s))
  cases <- marginaleffects_cases(parts, read$class)
  # One case with typical values (e.g., newdata = "mean")
  at_typical <- cases$kind != "sample" && identical(cases$n, 1L)
  average_fun <- paste0("marginaleffects::avg_", read$class)
  if (!averaged && length(focal) == 0 && !at_typical && !tested) {
    cli::cli_abort(
      c(
        "{.arg fit} has an estimate for each case, which is too many for a table.",
        i = "Use {.fn {average_fun}} to average them, or {.code newdata = datagrid()} to choose the values of the predictors."
      ),
      call = call
    )
  }

  # Categories are values of the outcome, so they do not say what the values
  # of the predictors are
  focal <- c(intersect(category, colnames(s)), focal)
  if (tested) {
    contrasts <- list(terms = names(parts$variables), numeric = logical(0), crossed = parts$cross, levels = FALSE)
    rows <- marginaleffects_hypotheses(read, setdiff(c(category, variables), focal), ratio, category, call = call)
    key <- rows$label
  } else if (kind == "means") {
    contrasts <- list(terms = character(0), numeric = logical(0), crossed = FALSE, levels = FALSE)
    rows <- NULL
    key <- rep("", nrow(s))
  } else {
    contrasts <- marginaleffects_contrasts(s, parts, ratio)
    rows <- NULL
    key <- contrasts$key
  }
  key <- do.call(paste, c(list(key), s[focal], sep = "\r"))
  if (anyDuplicated(key) > 0 && !tested) {
    cli::cli_abort(
      c(
        "{.arg fit} has several estimates for the same values of the predictors.",
        i = "Average them with {.arg by} in {.fn {average_fun}}."
      ),
      call = call
    )
  }

  # Ratios computed on the link scale are ratios of what is on the response scale
  on_link <- (identical(parts$type, "link") && is.null(ratio)) || read$class == "model"
  coef_name <- if (!is.null(ratio)) {
    ratio$name
  } else if (kind == "means") {
    if (on_link) "Estimate" else if (is_probability_model(info)) "Probability" else "Mean"
  } else if (tested) {
    if (rows$pairs) "Difference" else "Estimate"
  } else if (kind == "contrasts") {
    "Difference"
  } else if (all(contrasts$slope)) {
    "Slope"
  } else {
    "Estimate"
  }
  d <- s[focal]
  d$apa7_estimate <- s$estimate
  if (kind == "contrasts" && is.null(ratio)) {
    # contrast_effect_sizes() reads this column
    d$Difference <- s$estimate
  }
  d$SE <- s$std.error
  d$CI_low <- s$conf.low
  d$CI_high <- s$conf.high
  if (!is.null(s$statistic)) {
    d$t <- s$statistic
    df <- if (is.null(s$df)) read$df else s$df
    d$df <- if (is.numeric(df)) as.numeric(df) else Inf
    d$p <- s$p.value
  } else if (!is.null(ratio) && !is.null(s$p.value)) {
    # Exponentiated estimates have no test statistics
    df <- if (is.null(s$df)) read$df else s$df
    d$df <- if (is.numeric(df)) as.numeric(df) else Inf
    d$p <- s$p.value
  }
  if (!is.null(ratio) && !ratio$tests_1) {
    d[c("t", "df", "p")] <- NULL
  }
  ci <- if (is.null(parts$conf_level)) 0.95 else parts$conf_level

  structure(
    d,
    coef_name = coef_name,
    focal_terms = focal,
    ci = ci,
    response = if (is.null(category)) marginaleffects_response(parts) else category,
    predict = if (on_link) "link" else "response",
    p_adjust = if (is.null(read$multcomp)) "none" else read$multcomp,
    model = parts$model,
    model_info = info,
    apa7_marginaleffects = list(
      class = read$class,
      contrasts = contrasts,
      rows = rows,
      ratio = ratio,
      category = category,
      variables = variables,
      averaged = averaged,
      cases = cases,
      weighted = !is.null(parts$wts) && !isFALSE(parts$wts),
      held = if (cases$kind != "sample") marginaleffects_held(parts, variables, contrasts),
      vcov = read$vcov,
      type = parts$type,
      # Differences between slopes, and coefficients, can exceed 1
      unbounded = !is.null(ratio) || (tested && read$class %in% c("slopes", "model")),
      ci_adjust = marginaleffects_ci_adjustment(d, ci, read$multcomp),
      # Models whose own tests are t tests
      normal = isTRUE(info$is_linear) && !isTRUE(info$is_mixed) &&
        !is.null(d$df) && all(is.infinite(d$df))
    )
  )
}

#' Are estimates on the response scale of a model probabilities?
#' @keywords internal
#' @noRd
is_probability_model <- function(info) {
  isTRUE(info$is_binomial) || isTRUE(info$is_bernoulli) || has_outcome_categories(info)
}

#' Does a model have probabilities of several outcome categories?
#' @keywords internal
#' @noRd
has_outcome_categories <- function(info) {
  isTRUE(info$is_ordinal) || isTRUE(info$is_multinomial) || isTRUE(info$is_categorical)
}

#' The outcome whose categories have estimates of their own
#' @param read output of `marginaleffects_read()`
#' @param info model information
#' @returns name of the outcome of an ordinal or multinomial model, or `NULL`
#'   for other models
#' @keywords internal
#' @noRd
marginaleffects_category <- function(read, info) {
  if (read$class == "model" || !has_outcome_categories(info)) {
    return(NULL)
  }
  if (is.null(read$hypothesis) && !("group" %in% colnames(read$s))) {
    return(NULL)
  }
  response <- read$parts$response
  if (length(response) == 1) response else "Outcome"
}

#' Which kind of ratio marginaleffects estimates are
#'
#' marginaleffects tests ratios against 0 rather than 1 by default, so
#' `tests_1` says whether the tests are of no difference. Exponentiated log
#' ratios are tested before they are exponentiated.
#' @param read output of `marginaleffects_read()`
#' @param info model information
#' @returns `NULL` when the estimates are not ratios; otherwise a list with
#'   the `name` of the estimate, whether it was exponentiated (`log`) from a
#'   difference on the link scale (`link`), and `tests_1`
#' @keywords internal
#' @noRd
marginaleffects_ratio <- function(read, info, call = rlang::caller_env()) {
  parts <- read$parts
  comparison <- if (is.null(parts$comparison)) "" else parts$comparison
  probability <- is_probability_model(info)
  on_response <- isTRUE(parts$type %in% c("response", "probs", "prob", "invlink(link)"))
  risk <- probability && on_response && !has_outcome_categories(info)
  null <- if (is.null(read$null)) 0 else as.numeric(read$null)

  out <- NULL
  if (is_ratio_formula(read$hypothesis)) {
    if (comparison %in% c("", "difference", "differenceavg", "dydx", "dydxavg") && is.null(parts$transform)) {
      name <- if (risk && read$class == "predictions") "Risk ratio" else "Ratio"
      out <- list(name = name, log = FALSE, link = FALSE)
    }
  } else if (is.null(read$hypothesis) && read$class == "comparisons") {
    odds <- comparison %in% c("lnor", "lnoravg")
    if (comparison %in% c("ratio", "ratioavg") && is.null(parts$transform) && on_response) {
      out <- list(name = if (risk) "Risk ratio" else "Ratio", log = FALSE, link = FALSE)
    } else if (!is.null(parts$transform)) {
      if ((comparison %in% c("lnratio", "lnratioavg") || (odds && probability)) && on_response) {
        out <- list(
          name = if (odds) "Odds ratio" else if (risk) "Risk ratio" else "Ratio",
          log = TRUE,
          link = FALSE
        )
      } else if (comparison %in% c("difference", "differenceavg") && identical(parts$type, "link") &&
        isTRUE(info$link_function %in% c("log", "logit"))) {
        logit <- identical(info$link_function, "logit")
        out <- list(
          name = if (logit) "Odds ratio" else if (probability) "Risk ratio" else "Ratio",
          log = TRUE,
          link = TRUE
        )
      }
    }
  }
  if (is.null(out)) {
    return(NULL)
  }
  if (!is.null(read$multcomp) && !identical(null, 1)) {
    cli::cli_abort(
      c(
        "The adjusted tests in {.arg fit} compare the ratios with 0 rather than with 1, so they do not test whether the values differ.",
        i = "For ratios of predictions, give both arguments at once (e.g., {.code hypotheses(predictions, ratio ~ pairwise, multcomp = \"holm\")})."
      ),
      call = call
    )
  }
  if (out$log) {
    if (!identical(null, 0)) {
      cli::cli_abort(
        c(
          "The tests in {.arg fit} compare the logarithms of the ratios with {null}.",
          i = "Leave out {.arg hypothesis} to test whether the ratios differ from 1."
        ),
        call = call
      )
    }
    if (!is_exponentiated(read)) {
      if (is.symbol(parts$transform) && !identical(parts$transform, quote(exp))) {
        cli::cli_abort(
          c(
            "Cannot tell how the estimates were transformed, because {.arg fit} has only the name {.val {as.character(parts$transform)}}.",
            i = "Write {.code transform = \"exp\"} in the call for ratios."
          ),
          call = call
        )
      }
      return(NULL)
    }
    out$tests_1 <- TRUE
    return(out)
  }
  out$tests_1 <- identical(null, 1)
  if (identical(null, 0) && !is.null(read$s$p.value)) {
    cli::cli_warn(
      c(
        "Tests are not shown, because those in {.arg fit} compare the ratios with 0 rather than with 1.",
        i = "Use {.code comparison = \"lnratioavg\", transform = \"exp\"} for tests of whether the ratios differ from 1."
      ),
      call = call
    )
  }
  out
}

#' Is a hypothesis a formula for ratios (e.g., `ratio ~ pairwise`)?
#' @keywords internal
#' @noRd
is_ratio_formula <- function(hypothesis) {
  inherits(hypothesis, "formula") && length(hypothesis) == 3 && identical(hypothesis[[2]], quote(ratio))
}

#' Were the estimates exponentiated?
#'
#' The transformation is stored as the user wrote it: `exp`, its name, or a
#' function that is tried here. Because `exp` could be the name of another
#' function, the *p*-values are also compared with those that the estimates
#' and confidence limits have if they were exponentiated.
#' @keywords internal
#' @noRd
is_exponentiated <- function(read) {
  s <- read$s
  transform <- read$parts$transform
  if (is.call(transform)) {
    # Only a function written in the call, not one that a call returns
    transform <- if (identical(transform[[1]], quote(`function`))) {
      tryCatch(eval(transform, baseenv()), error = function(e) NULL)
    } else if (identical(transform, quote(base::exp))) {
      exp
    }
  }
  values <- c(-2, -0.5, 0, 1, 3)
  exponentiates <- identical(transform, "exp") || identical(transform, quote(exp)) ||
    (is.function(transform) && isTRUE(tryCatch(all.equal(transform(values), exp(values)), error = function(e) FALSE)))
  if (!exponentiates || is.null(s$p.value) || is.null(s$conf.low)) {
    return(exponentiates)
  }
  limits <- c(s$estimate, s$conf.low, s$conf.high)
  if (any(limits < 0, na.rm = TRUE)) {
    return(FALSE)
  }
  ci <- if (is.null(read$parts$conf_level)) 0.95 else read$parts$conf_level
  df <- if (is.null(s$df)) read$df else s$df
  df <- if (is.numeric(df)) df else Inf
  se <- (log(s$conf.high) - log(s$conf.low)) / (2 * stats::qt((1 + ci) / 2, df))
  expected <- abs(log(s$estimate)) / se
  observed <- stats::qt(s$p.value / 2, df, lower.tail = FALSE)
  # p-values can be too small to have an exact test statistic
  usable <- is.finite(expected) & is.finite(observed)
  all(abs(expected[usable] - observed[usable]) < 0.001 * (1 + expected[usable]))
}

#' How the confidence intervals of adjusted tests were adjusted
#'
#' marginaleffects uses the Bonferroni correction for that method, and
#' simultaneous (single-step) intervals for all of the others.
#' @returns `"bonferroni"`, `"simultaneous"`, or `NULL` when they are not
#'   adjusted
#' @keywords internal
#' @noRd
marginaleffects_ci_adjustment <- function(d, ci, multcomp) {
  if (is.null(multcomp) || is.null(d$SE) || is.null(d$CI_high)) {
    return(NULL)
  }
  adjustment <- contrast_ci_adjustment(d, "apa7_estimate", ci, "multcomp")
  if (identical(adjustment, "none")) {
    NULL
  } else if (identical(adjustment, "bonferroni")) {
    "bonferroni"
  } else {
    "simultaneous"
  }
}

#' Stop when a function cannot take a kind of marginaleffects output
#' @param read output of `marginaleffects_read()`
#' @keywords internal
#' @noRd
check_marginaleffects_kind <- function(read, fun, call = rlang::caller_env()) {
  if (!is.null(read$hypothesis) || read$class == "model") {
    if (fun != "estimate_contrasts") {
      cli::cli_abort(
        "{.arg fit} has tests of hypotheses from {.pkg marginaleffects}. Use {.fn apa_contrasts} instead.",
        call = call
      )
    }
    return(invisible(read))
  }
  functions <- c(
    predictions = "estimate_means",
    comparisons = "estimate_contrasts",
    slopes = "estimate_slopes"
  )
  if (functions[[read$class]] != fun) {
    use <- c(predictions = "apa_means", comparisons = "apa_contrasts", slopes = "apa_slopes")[[read$class]]
    cli::cli_abort(
      "{.arg fit} is output of {.fn marginaleffects::{read$class}}. Use {.fn {use}} instead.",
      call = call
    )
  }
  if (read$class == "predictions" && !is.null(read$multcomp)) {
    cli::cli_abort(
      c(
        "Adjusted tests of predictions against 0 are not supported.",
        i = "Compare the predictions with {.arg hypothesis} (e.g., {.code hypothesis = ~pairwise}) and use {.fn apa_contrasts}."
      ),
      call = call
    )
  }
  invisible(read)
}

#' Stop when marginaleffects output has no table (yet), or wrong standard
#' errors
#' @param read output of `marginaleffects_read()`
#' @param ratio output of `marginaleffects_ratio()`
#' @param info model information
#' @keywords internal
#' @noRd
check_marginaleffects <- function(read, ratio, info, call = rlang::caller_env()) {
  s <- read$s
  parts <- read$parts
  if (isTRUE(info$is_bayesian)) {
    cli::cli_abort("Estimates from Bayesian models are not yet supported.", call = call)
  }
  # inferences() replaces the standard errors and tests. Predictions that are
  # back-transformed from the link scale have intervals without them.
  back_transformed <- read$class == "predictions" && identical(parts$type, "invlink(link)")
  no_tests <- is.null(s$statistic) && !is.null(s$conf.low) && is.null(parts$transform) && !back_transformed
  if (length(parts$draws) > 0 || no_tests) {
    cli::cli_abort(
      "Bootstrap and simulation intervals from {.fn marginaleffects::inferences} are not supported.",
      call = call
    )
  }
  not_supported <- "Only differences, slopes, ratios, and odds ratios are supported, not elasticities or other transformed estimates."
  if (is.null(ratio) && is_ratio_formula(read$hypothesis)) {
    cli::cli_abort(not_supported, call = call)
  }
  null <- if (is.null(read$null)) 0 else as.numeric(read$null)
  known_null <- identical(null, 0) || (!is.null(ratio) && identical(null, 1))
  if ("p.value.equiv" %in% colnames(s) || !known_null ||
    !(is.null(read$direction) || identical(read$direction, "="))) {
    cli::cli_abort(
      c(
        "One-sided tests, equivalence tests, and tests against values other than 0 are not supported for {.pkg marginaleffects} output.",
        i = "For equivalence tests, use {.arg equivalence} in {.fn apa_contrasts} instead."
      ),
      call = call
    )
  }
  if ("group" %in% colnames(s) && !("group" %in% parts$predictors)) {
    cli::cli_abort(
      "Models with several outcomes are not yet supported for {.pkg marginaleffects} output.",
      call = call
    )
  }
  differences <- c("difference", "differenceavg", "dydx", "dydxavg")
  if (isTRUE(parts$comparison %in% c("lnratio", "lnratioavg", "lnor", "lnoravg")) && is.null(parts$transform)) {
    cli::cli_abort(
      c(
        "Logarithms of ratios are not supported.",
        i = "Use {.code transform = \"exp\"} for ratios."
      ),
      call = call
    )
  }
  # Transformed estimates have no standard errors
  if (is.null(ratio) && ((!is.null(parts$transform) && is.null(s$std.error)) ||
    (read$class %in% c("slopes", "comparisons") && !isTRUE(parts$comparison %in% differences)))) {
    cli::cli_abort(not_supported, call = call)
  }
  # Quantities that the note cannot describe (e.g., survival probabilities)
  known_types <- c("response", "link", "probs", "prob", "invlink(link)")
  if (!is.null(parts$type) && !isTRUE(parts$type %in% known_types)) {
    cli::cli_abort(
      "Estimates with {.code type = {.str {parts$type}}} are not yet supported for {.pkg marginaleffects} output.",
      call = call
    )
  }
  # marginaleffects computes wrong standard errors when variable names are not
  # syntactic, with a warning that does not say so
  predictors <- if (is.null(parts$predictors) || length(parts$predictors) == 0) {
    tryCatch(insight::find_predictors(parts$model, flatten = TRUE), error = function(e) NULL)
  } else {
    parts$predictors
  }
  invalid <- predictors[predictors != make.names(predictors)]
  has_intervals <- !is.null(s$std.error) || !is.null(s$conf.low)
  if (length(invalid) > 0 && has_intervals && read$class != "model") {
    cli::cli_abort(
      c(
        "{.pkg marginaleffects} computes wrong standard errors for models with variable names that are not syntactic ({.val {invalid}}).",
        i = "Rename the {cli::qty(length(invalid))}variable{?s} (e.g., {.val {make.names(invalid[1])}}), fit the model again, and give the original {cli::qty(length(invalid))}name{?s} with {.arg labels}."
      ),
      call = call
    )
  }
  invisible(s)
}

#' What each row of a test of hypotheses is
#'
#' @param read output of `marginaleffects_read()`
#' @param compared variables whose values are compared
#' @param ratio output of `marginaleffects_ratio()`
#' @param category output of `marginaleffects_category()`
#' @returns list with, for each row, the `label` as marginaleffects writes
#'   it (or the user, with a name), and `pairs`, whether all rows are
#'   differences between two estimates, or ratios of them; `first` and `second` are the two
#'   sides of pairs. `equations` is whether rows are equations, and
#'   `contrast` whether there is a hypothesis (not only coefficients). `source`
#'   has the values of `variables` for each estimate that labels such as
#'   `b1` count, if they are known.
#' @keywords internal
#' @noRd
marginaleffects_hypotheses <- function(read, compared, ratio = NULL, category = NULL, call = rlang::caller_env()) {
  s <- read$s
  label <- unname(as.character(if (is.null(s$hypothesis)) s$term else s$hypothesis))
  # Equations as written, with their spaces, unless they were named
  written <- attr(read$hypothesis, "label", exact = TRUE)
  squash <- function(v) gsub("[[:space:]]", "", v)
  if (is.character(read$hypothesis) && length(written) == length(label)) {
    label <- unname(ifelse(squash(written) == squash(label), written, label))
  }
  # The number of an estimate is enough, without its outcome category
  categories <- if (!is.null(category) && !is.null(read$source)) read$source[[category]]
  for (i in seq_along(categories)) {
    counts <- paste0("b", i)
    for (known in paste(categories[i], c(counts, categories[i]))) {
      label <- gsub(paste0("(", known, ")"), paste0("(", counts, ")"), label, fixed = TRUE)
    }
  }
  # So that comparisons are labeled as in other tables
  if (all(c("term", "contrast") %in% colnames(read$source))) {
    known <- paste(read$source$term, read$source$contrast)
    for (i in which(!duplicated(known))) {
      label <- gsub(paste0("(", known[i], ")"), paste0("(b", i, ")"), label, fixed = TRUE)
    }
  }
  pattern <- if (is.null(ratio)) "^\\((.*)\\) - \\((.*)\\)$" else "^\\((.*)\\) / \\((.*)\\)$"
  pairs <- inherits(read$hypothesis, "formula") && all(grepl(pattern, label))
  counted <- grepl("\\bb[0-9]+\\b", label)
  if (is.null(read$source) && read$class != "model" && any(counted)) {
    cli::cli_warn(
      c(
        "Labels such as {.val {label[counted][1]}} count estimates that are not in {.arg fit}.",
        i = "Name the hypotheses (e.g., {.code hypothesis = c(\"Low vs. high\" = \"b1 = b2\")}), or test the estimates with {.fn marginaleffects::hypotheses}, which keeps them."
      ),
      call = call
    )
  }
  list(
    label = label,
    pairs = pairs,
    ratio = !is.null(ratio),
    # Slopes and comparisons are named by their variables
    terms = if (read$class %in% c("slopes", "comparisons")) names(read$parts$variables),
    first = if (pairs) sub(pattern, "\\1", label),
    second = if (pairs) sub(pattern, "\\2", label),
    equations = is.character(read$hypothesis) && any(grepl("=", label, fixed = TRUE)),
    contrast = !is.null(read$hypothesis),
    compared = compared,
    source = if (!is.null(read$source)) {
      list(
        values = read$source[intersect(compared, colnames(read$source))],
        contrasts = if (read$class != "predictions") marginaleffects_contrasts(read$source, read$parts)
      )
    }
  )
}

#' The outcome of the model, with its transformation (e.g., `log(y)`)
#' @keywords internal
#' @noRd
marginaleffects_response <- function(parts) {
  transformation <- tryCatch(
    insight::find_transformation(parts$model),
    error = function(e) NULL
  )
  if (length(unlist(transformation)) > 0 && !all(unlist(transformation) == "identity")) {
    term <- tryCatch(insight::find_terms(parts$model)$response, error = function(e) NULL)
    if (length(term) == 1 && !grepl("^cbind\\(", term)) {
      return(term)
    }
  }
  # Counts of successes and failures have no single name
  if (length(parts$response) == 1 && !grepl("^cbind\\(", parts$response)) parts$response
}

#' What each row compares
#' @param ratio output of `marginaleffects_ratio()`
#' @returns list with, for each row, the variables (`term`), the labels of
#'   the comparisons (`label`, `NA` for slopes), whether it is a slope
#'   (`slope`), whether all rows compare two values (`pairs`) or levels of
#'   categorical variables (`levels`), and a `key`; for
#'   crossed comparisons, `term` and `label` are lists of the variables'
#'   comparisons. `changes` has the kinds of changes in numeric variables.
#' @keywords internal
#' @noRd
marginaleffects_contrasts <- function(s, parts, ratio = NULL) {
  between <- if (is.null(ratio)) " \u2212 " else " / "
  if (parts$cross) {
    columns <- grep("^contrast_", colnames(s), value = TRUE)
    terms <- sub("^contrast_", "", columns)
  } else {
    columns <- "contrast"
    terms <- NULL
  }
  values_of <- function(v) {
    values <- parts$modeldata[[v]]
    if (is.null(values)) parts$newdata[[v]] else values
  }
  # A 0/1 variable has levels
  is_number <- function(v) {
    values <- values_of(v)
    is.numeric(values) && length(unique(stats::na.omit(values))) > 2
  }
  parsed <- lapply(seq_along(columns), \(i) {
    term <- if (is.null(terms)) s$term else rep(terms[i], nrow(s))
    contrast <- as.character(s[[columns[i]]])
    if (!is.null(ratio) && !ratio$link) {
      contrast <- marginaleffects_ratio_contrast(contrast)
    }
    slope <- contrast == "dY/dX"
    labels <- vapply(
      seq_along(contrast),
      \(j) marginaleffects_contrast_label(contrast[j], values_of(term[j]), ratio),
      character(1)
    )
    labels[slope] <- NA
    change <- ifelse(grepl("^\\(x|^\\+", contrast) & vapply(term, is_number, logical(1)), contrast, NA)
    list(term = term, label = labels, slope = slope, change = change)
  })
  names(parsed) <- terms
  all_of <- function(what) do.call(cbind, lapply(parsed, `[[`, what))
  changes <- as.character(unique(stats::na.omit(as.vector(all_of("change")))))
  numeric_terms <- vapply(unique(as.vector(all_of("term"))), is_number, logical(1))
  list(
    parsed = parsed,
    terms = names(numeric_terms),
    numeric = numeric_terms,
    crossed = parts$cross,
    slope = parsed[[1]]$slope,
    changes = changes,
    pairs = all(grepl(between, all_of("label"), fixed = TRUE)),
    levels = all(!parsed[[1]]$slope) && !any(numeric_terms),
    key = do.call(paste, c(as.data.frame(all_of("term")), as.data.frame(all_of("label")), sep = "\r"))
  )
}

#' Comparison without the functions that marginaleffects writes for ratios
#'
#' For example, "ln(mean(6) / mean(4))" becomes "mean(6) / mean(4)" (see
#' `marginaleffects_contrast_label()` for the rest), and an increase has the
#' same name as in differences.
#' @keywords internal
#' @noRd
marginaleffects_ratio_contrast <- function(contrast) {
  contrast <- sub("^ln\\((.*)\\)$", "\\1", contrast)
  contrast <- sub("^(mean|odds)\\((\\+[^ ]*)\\)$", "\\2", contrast)
  value <- "(?:mean|odds)?\\(*x %s sd%s\\)*"
  for (width in c("/2", "")) {
    pattern <- paste0("^", sprintf(value, "\\+", width), " / ", sprintf(value, "-", width), "$")
    contrast[grepl(pattern, contrast, perl = TRUE)] <- paste0("(x + sd", width, ") - (x - sd", width, ")")
  }
  contrast
}

#' Label of a comparison (e.g., "6 \u2212 4", "6 / 4", "+1*SD*")
#' @param contrast label in marginaleffects (e.g., `"6 - 4"`)
#' @param values values of the variable, which tell the minus sign from
#'   hyphens in the names of the levels
#' @keywords internal
#' @noRd
marginaleffects_contrast_label <- function(contrast, values, ratio = NULL) {
  known <- c(
    "(x + sd/2) - (x - sd/2)" = "+1*SD*",
    "(x + sd) - (x - sd)" = "+2*SD*",
    "Q3 - Q1" = "*Q*~3~ \u2212 *Q*~1~"
  )
  if (is.numeric(values) && contrast %in% names(known)) {
    return(known[[contrast]])
  }
  divided <- !is.null(ratio) && !ratio$link
  separator <- if (divided) " / " else " - "
  # The averages (or odds) that are divided are named in the note
  value <- function(side) if (divided) sub("^(mean|odds)\\((.*)\\)$", "\\2", side) else side
  positions <- gregexpr(separator, contrast, fixed = TRUE)[[1]]
  if (positions[1] == -1) {
    return(contrast)
  }
  if (length(positions) > 1) {
    # The separator that has a level on both sides
    levels <- unique(c(as.character(values), levels(values)))
    both <- vapply(
      positions,
      \(p) value(substring(contrast, 1, p - 1)) %in% levels && value(substring(contrast, p + 3)) %in% levels,
      logical(1)
    )
    if (sum(both) != 1) {
      return(contrast)
    }
    positions <- positions[both]
  }
  sides <- c(value(substring(contrast, 1, positions - 1)), value(substring(contrast, positions + 3)))
  if (is.numeric(values)) {
    sides <- sub("^Q([13])$", "*Q*~\\1~", sides)
  }
  if (is.null(ratio)) {
    return(paste(sides, collapse = " \u2212 "))
  }
  # A slash in the name of a level is not a division
  slash <- grepl("/", sides, fixed = TRUE)
  sides[slash] <- paste0("(", sides[slash], ")")
  paste(sides, collapse = " / ")
}

#' The cases that estimates are averaged over
#' @returns list with their number (`n`), `kind`: `"sample"` (the model's
#'   data), `"grid"`, or `"selected"` (other data), and the variables that
#'   were set to each value for every case (`counterfactual`)
#' @keywords internal
#' @noRd
marginaleffects_cases <- function(parts, class) {
  newdata <- as.data.frame(parts$newdata)
  counterfactual <- NULL
  if ("rowidcf" %in% colnames(newdata)) {
    # A copy of the cases for each combination of the values of some variables
    counterfactual <- if (class == "predictions" && !is.null(parts$counterfactual)) {
      names(parts$variables)
    } else {
      parts$grid_variables
    }
    newdata <- newdata[!duplicated(newdata$rowidcf), , drop = FALSE]
  }
  n <- nrow(newdata)
  grid <- is.null(counterfactual) && (
    length(parts$grid_variables) > 0 ||
      !is.null(attr(parts$newdata, "marginaleffects_variable_class", exact = TRUE))
  )
  # The model's data can also be given as newdata
  same_cases <- function() {
    compared <- setdiff(intersect(parts$predictors, colnames(parts$modeldata)), counterfactual)
    compared <- intersect(compared, colnames(newdata))
    n == NROW(parts$modeldata) && isTRUE(all.equal(
      newdata[compared],
      as.data.frame(parts$modeldata)[compared],
      check.attributes = FALSE
    ))
  }
  kind <- if (is.null(parts$newdata_arg)) {
    "sample"
  } else if (grid) {
    "grid"
  } else if (same_cases()) {
    "sample"
  } else {
    "selected"
  }
  list(n = if (n > 0) n, kind = kind, counterfactual = counterfactual)
}

#' Predictors with a single value in the cases that were chosen
#' @returns named list of values
#' @keywords internal
#' @noRd
marginaleffects_held <- function(parts, focal, contrasts) {
  # The value of a variable whose levels are compared does not matter
  compared <- if (length(contrasts$terms) == 1 || contrasts$crossed) {
    names(contrasts$numeric)[!contrasts$numeric]
  }
  variables <- setdiff(intersect(parts$predictors, colnames(parts$newdata)), c(focal, compared))
  values <- lapply(stats::setNames(variables, variables), \(v) unique(parts$newdata[[v]]))
  Filter(\(v) length(v) == 1, values)
}

# Table layout ----

#' Row labels and headings of a table of marginaleffects output
#' @param d data frame of estimates
#' @param me `apa7_marginaleffects` attribute
#' @param focal variables whose values define the rows
#' @param label function that labels variables
#' @returns list with `row_label`, `first_header`, and `heading_vars`
#' @keywords internal
#' @noRd
marginaleffects_layout <- function(d, me, focal, label) {
  if (!is.null(me$rows)) {
    return(marginaleffects_hypothesis_layout(me$rows, me$variables, focal, label))
  }
  if (me$class == "predictions") {
    if (length(focal) == 0) {
      return(list(row_label = rep("Overall", nrow(d)), first_header = "Prediction", heading_vars = character(0)))
    }
    row_var <- focal[length(focal)]
    return(list(
      row_label = modelbased_values(d[[row_var]]),
      first_header = label(row_var),
      heading_vars = focal[-length(focal)]
    ))
  }
  contrasts <- me$contrasts
  parsed <- contrasts$parsed
  with_variable <- function(p) {
    ifelse(is.na(p$label), label(p$term), paste0(label(p$term), " (", p$label, ")"))
  }
  if (contrasts$crossed) {
    row_label <- do.call(paste, c(unname(lapply(parsed, with_variable)), sep = ", "))
    return(list(row_label = row_label, first_header = "Contrast", heading_vars = focal))
  }
  p <- parsed[[1]]
  one_term <- length(contrasts$terms) == 1
  if (one_term && all(p$slope) && length(focal) > 0) {
    # Simple slopes: a row for each value of the last variable
    row_var <- focal[length(focal)]
    return(list(
      row_label = modelbased_values(d[[row_var]]),
      first_header = label(row_var),
      heading_vars = focal[-length(focal)]
    ))
  }
  if (one_term && !any(p$slope)) {
    return(list(row_label = p$label, first_header = label(contrasts$terms), heading_vars = focal))
  }
  list(row_label = with_variable(p), first_header = "Predictor", heading_vars = focal)
}

#' Row labels and headings of tests of hypotheses
#' @param rows output of `marginaleffects_hypotheses()`
#' @param variables variables whose values define the estimates compared
#' @keywords internal
#' @noRd
marginaleffects_hypothesis_layout <- function(rows, variables, focal, label) {
  compared <- rows$compared
  source <- rows$source
  # What each counted estimate (b1, b2, ...) is
  values <- if (length(source$values) > 0) {
    do.call(paste, c(lapply(source$values, modelbased_values), sep = ", "))
  }
  terms <- if (!is.null(source$contrasts) && (is.null(values) || length(source$contrasts$terms) > 1)) {
    p <- source$contrasts$parsed[[1]]
    if (!source$contrasts$crossed) {
      ifelse(is.na(p$label), label(p$term), paste0(label(p$term), " (", p$label, ")"))
    }
  }
  one_variable <- length(compared) == 1 && is.null(terms)
  names_of <- function(x, with_variable) {
    known <- if (is.null(values) && is.null(terms)) {
      NULL
    } else if (is.null(values)) {
      terms
    } else {
      named <- if (with_variable) {
        do.call(paste, c(
          unname(Map(\(v, name) paste(label(name), modelbased_values(v)), source$values, names(source$values))),
          sep = ", "
        ))
      } else {
        values
      }
      if (is.null(terms)) named else paste0(terms, ", ", named)
    }
    # Estimates that marginaleffects names itself (e.g., "wt dY/dX", "am 1 - 0")
    for (term in rows$terms) {
      own <- startsWith(x, paste0(term, " "))
      rest <- substring(x[own], nchar(term) + 2)
      x[own] <- ifelse(
        startsWith(rest, "dY/dX"),
        paste0(label(term), substring(rest, 6)),
        paste0(label(term), " (", gsub(" - ", " \u2212 ", rest, fixed = TRUE), ")")
      )
    }
    # From the last, so that b1 is not replaced in b10
    for (i in rev(seq_along(known))) {
      x <- gsub(paste0("\\bb", i, "\\b"), gsub("\\", "\\\\", known[i], fixed = TRUE), x)
    }
    x
  }
  minus <- function(x) gsub(" - ", " \u2212 ", x, fixed = TRUE)
  if (rows$pairs) {
    first <- names_of(rows$first, FALSE)
    second <- names_of(rows$second, FALSE)
    parentheses <- !one_variable && any(grepl("[ ,]", c(first, second)))
    if (parentheses) {
      first <- paste0("(", first, ")")
      second <- paste0("(", second, ")")
    }
    row_label <- paste0(first, if (rows$ratio) " / " else " \u2212 ", second)
  } else {
    # "(4) - Mean" has no need of parentheses
    row_label <- names_of(minus(sub("^\\(([^()]*)\\)( [-/] Mean.*)$", "\\1\\2", rows$label)), TRUE)
  }
  list(
    row_label = row_label,
    first_header = if (one_variable && rows$pairs) label(compared) else if (rows$pairs) "Contrast" else "Hypothesis",
    heading_vars = focal
  )
}

# Note sentences ----

#' Note sentences for tables of marginaleffects output
#' @keywords internal
#' @noRd
marginaleffects_note_sentences <- function(record) {
  me <- record$marginaleffects
  contrasts <- me$contrasts
  probability <- isTRUE(record$probability_outcome)
  average <- if (me$averaged) "average " else ""
  response <- if (is.null(record$response)) "the outcome" else record$response
  outcome <- if (!is.null(me$category)) {
    paste0("the predicted probability of each category of ", response)
  } else if (probability) {
    paste0("the predicted probability of ", response)
  } else if (!identical(record$link, "identity") && identical(record$predict, "link")) {
    paste0("the ", link_name(record$link), " of ", response)
  } else {
    response
  }
  # Averages name the variables where they say what was averaged
  if (!is.null(me$rows)) {
    return(marginaleffects_hypothesis_sentences(record, outcome))
  }
  groups <- if (length(me$focal) > 0 && !me$averaged) paste0(" at each value of ", and_list(me$focal)) else ""
  one_term <- length(contrasts$terms) == 1
  slopes <- contrasts$slope

  # What the values are
  rate <- paste0(
    "(the rate of change in ", outcome, " per unit of ",
    if (one_term) me$terms else "the predictor", ")"
  )
  sentences <- if (!is.null(me$ratio)) {
    paste0("Values are ", marginaleffects_ratio_quantity(record, response, outcome), groups, ".")
  } else if (me$class == "predictions") {
    paste0("Values are ", marginaleffects_quantity(record, outcome), groups, ".")
  } else if (all(slopes)) {
    paste0("Values are ", average, "slopes", if (one_term) paste0(" of ", me$terms), " ", rate, groups, ".")
  } else if (any(slopes)) {
    paste0(
      "Values are ", average, "slopes ", rate, " and, for comparisons in parentheses, ", average,
      "differences in ", outcome, " (the first value minus the second)", groups, "."
    )
  } else {
    first <- if (contrasts$pairs) " (the first value minus the second)" else ""
    paste0("Values are ", average, "differences in ", outcome, first, groups, ".")
  }
  changes <- as.character(contrasts$changes)
  if (any(startsWith(changes, "+"))) {
    steps <- sort(unique(changes[startsWith(changes, "+")]))
    units <- sub("^\\+", "", steps)
    sentences <- c(sentences, mark_note_kind("abbreviations", paste0(
      steps, " = ", units, "-unit increase in the predictor."
    )))
  }
  sds <- c(if ("(x + sd/2) - (x - sd/2)" %in% changes) 1, if ("(x + sd) - (x - sd)" %in% changes) 2)
  if (length(sds) > 0) {
    sentences <- c(sentences, mark_note_kind("abbreviations", paste0(
      "+", sds, "*SD* = increase of ", sds, " standard deviation", ifelse(sds == 1, "", "s"),
      " in the predictor, centered at its value for each case."
    )))
  }
  labels <- unlist(lapply(contrasts$parsed, `[[`, "label"))
  if (any(grepl("*Q*~3~", labels, fixed = TRUE))) {
    sentences <- c(sentences, mark_note_kind(
      "abbreviations",
      "*Q*~1~ and *Q*~3~ = first and third quartiles of the predictor."
    ))
  }

  c(sentences, marginaleffects_method_sentences(record, probability))
}

#' Name of the ratios that are shown
#' @keywords internal
#' @noRd
marginaleffects_ratio_quantity <- function(record, response, outcome) {
  me <- record$marginaleffects
  average <- if (me$averaged) "average " else ""
  divided <- if (me$contrasts$pairs) " (the first value divided by the second)" else ""
  odds <- record$coef_name == "Odds ratio"
  if (me$ratio$link) {
    return(paste0(
      if (odds) "odds ratios for " else "ratios of predicted values of ", response, divided,
      ", computed from ", average, "differences in the ", link_name(record$link)
    ))
  }
  predicted <- if (isTRUE(record$probability_outcome)) {
    paste0(average, sub("^the predicted probability", "predicted probabilities", outcome))
  } else {
    paste0(average, "predicted values of ", outcome)
  }
  if (odds) {
    paste0("odds ratios", divided, ", computed from ", predicted)
  } else {
    paste0("ratios of ", predicted, divided)
  }
}

#' Name of the quantity that is shown or tested (e.g., "average predicted
#' probabilities of Am")
#' @keywords internal
#' @noRd
marginaleffects_quantity <- function(record, outcome) {
  me <- record$marginaleffects
  average <- if (me$averaged) "average " else ""
  terms <- if (length(me$terms) == 1) paste0(" of ", me$terms) else ""
  switch(
    me$class,
    predictions = if (isTRUE(record$probability_outcome)) {
      paste0(average, sub("^the predicted probability", "predicted probabilities", outcome))
    } else {
      paste0(average, "predicted values of ", outcome)
    },
    slopes = paste0(average, "slopes", terms, " (rates of change in ", outcome, ")"),
    comparisons = paste0(
      average, "differences in ", outcome,
      if (length(me$terms) == 1) paste0(" for ", me$terms)
    ),
    model = "the model's coefficients"
  )
}

#' Note sentences for tests of hypotheses about marginaleffects estimates
#' @keywords internal
#' @noRd
marginaleffects_hypothesis_sentences <- function(record, outcome) {
  me <- record$marginaleffects
  rows <- me$rows
  quantity <- marginaleffects_quantity(record, outcome)
  sentences <- if (rows$ratio) {
    paste0("Values are ratios ", if (rows$pairs) "(the first divided by the second) ", "of ", quantity, ".")
  } else if (rows$pairs) {
    paste0("Values are differences (the first minus the second) between ", quantity, ".")
  } else if (rows$equations) {
    paste0("Values are the left side of each equation minus the right side, computed from ", quantity, ".")
  } else if (me$class == "model" && !rows$contrast) {
    paste0("Values are ", quantity, ".")
  } else {
    paste0("Values are contrasts of ", quantity, ".")
  }
  if (rows$pairs && length(me$compared) > 1) {
    sentences <- c(sentences, paste0(
      "The values compared are those of ", and_list(me$compared), ", in that order."
    ))
  }
  c(sentences, marginaleffects_method_sentences(record, isTRUE(record$probability_outcome)))
}

#' Note sentences on how marginaleffects estimates were computed and tested
#' @keywords internal
#' @noRd
marginaleffects_method_sentences <- function(record, probability) {
  me <- record$marginaleffects
  sentences <- character(0)
  # Which cases, and at which values
  if (me$averaged) {
    n <- me$cases$n
    count <- if (is.null(n)) "" else paste0(format(n, big.mark = ","), " ")
    over <- switch(
      me$cases$kind,
      sample = paste0("the ", count, "observations in the sample"),
      grid = "a grid of predictor values",
      selected = paste0("the ", count, "selected cases")
    )
    # Averages over one row are not averages
    counterfactual <- length(me$cases$counterfactual) > 0
    if (!identical(n, 1L)) {
      sentences <- c(sentences, paste0(
        if (counterfactual) {
          paste0(
            "Each case was given each value of ", and_list(me$cases$counterfactual),
            ", and predictions were averaged over "
          )
        } else if (!is.null(me$ratio) && is.null(me$rows)) {
          paste0(
            if (me$ratio$link) "Differences" else "Predictions",
            " were computed for each case and then averaged over "
          )
        } else if (is.null(me$rows)) {
          "Estimates were computed for each case and then averaged over "
        } else {
          "Averages are over "
        },
        over,
        if (length(me$variables) > 0 && !counterfactual) {
          paste0(", separately for each value of ", and_list(me$variables))
        },
        if (me$weighted) ", with weights",
        if (!is.null(me$ratio) && is.null(me$rows)) {
          if (me$ratio$link) ", before they were exponentiated" else ", before the ratios were computed"
        },
        "."
      ))
    }
  }
  if (length(me$held) > 0) {
    sentences <- c(sentences, paste0(
      "Predictors held constant: ",
      and_list(paste0(names(me$held), " = ", me$held)), "."
    ))
  }

  # Scale
  if (!is.null(me$ratio)) {
    sentences <- c(sentences, if (me$ratio$log) {
      paste0(
        "Ratios and their confidence intervals are back-transformed from the log scale",
        if (!is.null(record$p_adjust)) ", on which the tests were done",
        "."
      )
    } else if (!is.null(record$p_adjust)) {
      "Tests are of whether the ratios differ from 1."
    })
  } else if (me$class == "predictions" && identical(me$type, "invlink(link)") && !identical(record$link, "identity")) {
    sentences <- c(sentences, paste0(
      "Estimates and confidence intervals are back-transformed from the ", link_name(record$link), " scale."
    ))
  } else if (!identical(record$link, "identity") && !probability) {
    sentences <- c(sentences, if (identical(record$predict, "link")) {
      paste0("Estimates are on the ", link_name(record$link), " scale.")
    } else {
      "Estimates are on the response scale."
    })
  }

  sentences <- c(
    sentences,
    marginaleffects_vcov_sentence(me),
    if (me$normal) {
      paste0(if (record$kind == "means" || is.null(record$p_adjust)) "Confidence" else "Tests and confidence", " intervals are based on the normal distribution.")
    },
    effect_size_sentence(record$effect_size),
    if (!is.null(record$p_adjust) && !identical(record$p_adjust, "none")) {
      c(
        paste0(
          "*p*-values are adjusted for multiple comparisons",
          if (record$p_adjust != "unknown") paste0(" with ", p_adjust_name(record$p_adjust)),
          "."
        ),
        switch(
          if (is.null(me$ci_adjust)) "none" else me$ci_adjust,
          none = if (!is.null(record$equivalence)) "Confidence intervals are not adjusted.",
          bonferroni = if (record$p_adjust == "bonferroni") {
            "Confidence intervals are adjusted with the same method."
          } else {
            "Confidence intervals are adjusted with the Bonferroni correction."
          },
          simultaneous = "Confidence intervals are simultaneous (adjusted with the single-step method)."
        ),
        if (!is.null(me$ci_adjust) && length(record$effect_size) > 0) {
          "Confidence intervals for *d* are not adjusted."
        }
      )
    } else if (record$kind == "contrasts" && !is.null(record$p_adjust) && me$n > 1) {
      "*p*-values are not adjusted for multiple comparisons."
    }
  )
  c(sentences, parameters_note_sentences(record))
}

#' Note sentence about robust standard errors
#' @keywords internal
#' @noRd
marginaleffects_vcov_sentence <- function(me) {
  vcov <- me$vcov
  if (is.null(vcov) || is.logical(vcov)) {
    return(NULL)
  }
  if (!is.null(me$clusters)) {
    return(paste0("Standard errors are cluster-robust (clustered by ", and_list(me$clusters), ")."))
  }
  if (is.character(vcov) && tolower(vcov[1]) %in% c("satterthwaite", "kenward-roger")) {
    method <- c(satterthwaite = "Satterthwaite", "kenward-roger" = "Kenward\u2013Roger")[[tolower(vcov[1])]]
    return(paste0("Degrees of freedom are from the ", method, " approximation."))
  }
  describe_vcov(vcov)
}
