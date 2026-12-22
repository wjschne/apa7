# Reading marginaleffects objects ----

#' Is an object output of the marginaleffects package?
#'
#' modelbased output, which is computed with marginaleffects, has other
#' classes.
#' @keywords internal
#' @noRd
is_marginaleffects_output <- function(x) {
  inherits(x, c("slopes", "comparisons", "predictions", "hypotheses")) &&
    !is.null(attr(x, "marginaleffects", exact = TRUE))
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
  get <- function(component) {
    tryCatch(marginaleffects::components(x, component), error = function(e) NULL)
  }
  call <- as.list(get("call"))
  list(
    model = get("model"),
    newdata = get("newdata"),
    modeldata = get("modeldata"),
    # As written by the user (e.g., "mean"), or NULL for the model's data
    newdata_arg = call[["newdata"]],
    # Covariance matrix, name of an estimator, or formula with the clusters
    vcov = call[["vcov"]],
    transform = call[["transform"]],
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
    wts = get("wts")
  )
}

#' marginaleffects output in the form of modelbased output
#'
#' `modelbased_table()` makes the table, so this function returns what it reads
#' from modelbased output: a data frame of estimates with the attributes that
#' describe them. What only marginaleffects output has is in the
#' `apa7_marginaleffects` attribute.
#' @param x a `slopes` or `comparisons` object
#' @param fun name of the modelbased function that `x` stands in for
#' @returns data frame with attributes
#' @keywords internal
#' @noRd
marginaleffects_estimates <- function(x, fun, call = rlang::caller_env()) {
  rlang::check_installed("marginaleffects", reason = "to read its output.", call = call)
  check_marginaleffects_kind(x, fun, call = call)
  kind <- if (fun == "estimate_slopes") "slopes" else "contrasts"
  parts <- marginaleffects_components(x)
  info <- if (is.null(parts$model)) {
    list()
  } else {
    tryCatch(insight::model_info(parts$model, verbose = FALSE), error = function(e) list())
  }
  s <- as.data.frame(x)
  check_marginaleffects(s, parts, info, call = call)

  # Variables whose values define the rows
  averaged <- !isFALSE(parts$by)
  focal <- if (is.character(parts$by)) {
    parts$by
  } else if (!averaged) {
    parts$grid_variables
  }
  focal <- intersect(focal, colnames(s))
  at_typical <- identical(parts$newdata_arg, "mean") || identical(parts$newdata_arg, "median")
  if (!averaged && length(focal) == 0 && !at_typical) {
    cli::cli_abort(
      c(
        "{.arg fit} has an estimate for each case, which is too many for a table.",
        i = "Use {.fn marginaleffects::avg_{class(x)[1]}} to average them, or {.code newdata = datagrid()} to choose the values of the predictors."
      ),
      call = call
    )
  }

  contrasts <- marginaleffects_contrasts(s, parts)
  key <- do.call(paste, c(list(contrasts$key), s[focal], sep = "\r"))
  if (anyDuplicated(key) > 0) {
    cli::cli_abort(
      c(
        "{.arg fit} has several estimates for the same values of the predictors.",
        i = "Average them with {.arg by} in {.fn marginaleffects::avg_{class(x)[1]}}."
      ),
      call = call
    )
  }

  coef_name <- if (kind == "contrasts") {
    "Difference"
  } else if (all(contrasts$slope)) {
    "Slope"
  } else {
    "Estimate"
  }
  d <- s[focal]
  d$apa7_estimate <- s$estimate
  if (kind == "contrasts") {
    # contrast_effect_sizes() reads this column
    d$Difference <- s$estimate
  }
  d$SE <- s$std.error
  d$CI_low <- s$conf.low
  d$CI_high <- s$conf.high
  if (!is.null(s$statistic)) {
    d$t <- s$statistic
    df <- if (is.null(s$df)) parts$df else s$df
    d$df <- if (is.numeric(df)) as.numeric(df) else Inf
    d$p <- s$p.value
  }

  structure(
    d,
    coef_name = coef_name,
    focal_terms = focal,
    ci = if (is.null(parts$conf_level)) 0.95 else parts$conf_level,
    response = marginaleffects_response(parts),
    predict = if (identical(parts$type, "link")) "link" else "response",
    p_adjust = "none",
    model = parts$model,
    model_info = info,
    apa7_marginaleffects = list(
      contrasts = contrasts,
      averaged = averaged,
      cases = marginaleffects_cases(parts),
      weighted = !is.null(parts$wts) && !isFALSE(parts$wts),
      held = marginaleffects_held(parts, focal, contrasts),
      vcov = parts$vcov,
      # Models whose own tests are t tests
      normal = isTRUE(info$is_linear) && !isTRUE(info$is_mixed) &&
        !is.null(d$df) && all(is.infinite(d$df))
    )
  )
}

#' Stop when a function cannot take a kind of marginaleffects output
#' @keywords internal
#' @noRd
check_marginaleffects_kind <- function(x, fun, call = rlang::caller_env()) {
  cls <- intersect(class(x), c("slopes", "comparisons", "predictions", "hypotheses"))[1]
  if (cls %in% c("predictions", "hypotheses")) {
    cli::cli_abort(
      "Output of {.fn marginaleffects::{cls}} is not yet supported.",
      call = call
    )
  }
  if (cls == "slopes" && fun != "estimate_slopes") {
    cli::cli_abort(
      "{.arg fit} is output of {.fn marginaleffects::slopes}. Use {.fn apa_slopes} instead.",
      call = call
    )
  }
  if (cls == "comparisons" && fun != "estimate_contrasts") {
    cli::cli_abort(
      "{.arg fit} is output of {.fn marginaleffects::comparisons}. Use {.fn apa_contrasts} instead.",
      call = call
    )
  }
  invisible(x)
}

#' Stop when marginaleffects output has no table (yet), or wrong standard
#' errors
#' @param s data frame of the estimates
#' @param parts output of `marginaleffects_components()`
#' @param info model information
#' @keywords internal
#' @noRd
check_marginaleffects <- function(s, parts, info, call = rlang::caller_env()) {
  if (isTRUE(info$is_bayesian)) {
    cli::cli_abort("Estimates from Bayesian models are not yet supported.", call = call)
  }
  # inferences() replaces the standard errors and tests
  if (length(parts$draws) > 0 || (is.null(s$statistic) && !is.null(s$conf.low) && is.null(parts$transform))) {
    cli::cli_abort(
      "Bootstrap and simulation intervals from {.fn marginaleffects::inferences} are not supported.",
      call = call
    )
  }
  if ("p.value.equiv" %in% colnames(s) || !(is.null(parts$null) || identical(as.numeric(parts$null), 0)) ||
    !(is.null(parts$direction) || identical(parts$direction, "="))) {
    cli::cli_abort(
      "One-sided tests, equivalence tests, and tests against values other than 0 are not supported for {.pkg marginaleffects} output.",
      call = call
    )
  }
  if (!is.null(parts$hypothesis)) {
    cli::cli_abort("Estimates with a {.arg hypothesis} are not yet supported.", call = call)
  }
  if ("group" %in% colnames(s) && !("group" %in% parts$predictors)) {
    cli::cli_abort(
      "Models with estimates for each outcome category (e.g., ordinal and multinomial models) are not yet supported for {.pkg marginaleffects} output.",
      call = call
    )
  }
  differences <- c("difference", "differenceavg", "dydx", "dydxavg")
  if (!is.null(parts$transform) || !isTRUE(parts$comparison %in% differences)) {
    cli::cli_abort(
      "Only differences and slopes are supported so far, not ratios, elasticities, or transformed estimates.",
      call = call
    )
  }
  # Quantities that the note cannot describe (e.g., survival probabilities)
  known_types <- c("response", "link", "probs", "invlink(link)")
  if (!is.null(parts$type) && !isTRUE(parts$type %in% known_types)) {
    cli::cli_abort(
      "Estimates with {.code type = {.str {parts$type}}} are not yet supported for {.pkg marginaleffects} output.",
      call = call
    )
  }
  # marginaleffects computes wrong standard errors when variable names are not
  # syntactic, with a warning that does not say so
  invalid <- parts$predictors[parts$predictors != make.names(parts$predictors)]
  if (length(invalid) > 0 && !is.null(s$std.error)) {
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
#' @returns list with, for each row, the variables (`term`), the labels of
#'   the comparisons (`label`, `NA` for slopes), whether it is a slope
#'   (`slope`), whether all rows compare two values (`pairs`) or levels of
#'   categorical variables (`levels`), and a `key`; for
#'   crossed comparisons, `term` and `label` are lists of the variables'
#'   comparisons. `changes` has the kinds of changes in numeric variables.
#' @keywords internal
#' @noRd
marginaleffects_contrasts <- function(s, parts) {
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
    slope <- contrast == "dY/dX"
    labels <- vapply(
      seq_along(contrast),
      \(j) marginaleffects_contrast_label(contrast[j], values_of(term[j])),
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
    pairs = all(grepl(" \u2212 ", all_of("label"), fixed = TRUE)),
    levels = all(!parsed[[1]]$slope) && !any(numeric_terms),
    key = do.call(paste, c(as.data.frame(all_of("term")), as.data.frame(all_of("label")), sep = "\r"))
  )
}

#' Label of a comparison (e.g., "6 \u2212 4", "+1*SD*")
#' @param contrast label in marginaleffects (e.g., `"6 - 4"`)
#' @param values values of the variable, which tell the minus sign from
#'   hyphens in the names of the levels
#' @keywords internal
#' @noRd
marginaleffects_contrast_label <- function(contrast, values) {
  known <- c(
    "(x + sd/2) - (x - sd/2)" = "+1*SD*",
    "(x + sd) - (x - sd)" = "+2*SD*",
    "Q3 - Q1" = "*Q*~3~ \u2212 *Q*~1~"
  )
  if (is.numeric(values) && contrast %in% names(known)) {
    return(known[[contrast]])
  }
  positions <- gregexpr(" - ", contrast, fixed = TRUE)[[1]]
  if (positions[1] == -1) {
    return(contrast)
  }
  if (length(positions) > 1) {
    # The hyphen that has a level on both sides
    levels <- unique(c(as.character(values), levels(values)))
    both <- vapply(
      positions,
      \(p) substring(contrast, 1, p - 1) %in% levels && substring(contrast, p + 3) %in% levels,
      logical(1)
    )
    if (sum(both) != 1) {
      return(contrast)
    }
    positions <- positions[both]
  }
  paste0(substring(contrast, 1, positions - 1), " \u2212 ", substring(contrast, positions + 3))
}

#' The cases that estimates are averaged over
#' @returns list with their number (`n`) and `kind`: `"sample"` (the model's
#'   data), `"grid"`, or `"selected"` (other data)
#' @keywords internal
#' @noRd
marginaleffects_cases <- function(parts) {
  kind <- if (is.null(parts$newdata_arg)) {
    "sample"
  } else if (!is.null(attr(parts$newdata, "marginaleffects_variable_class", exact = TRUE))) {
    "grid"
  } else {
    "selected"
  }
  list(n = nrow(parts$newdata), kind = kind)
}

#' Predictors with a single value in the cases that were chosen
#' @returns named list of values
#' @keywords internal
#' @noRd
marginaleffects_held <- function(parts, focal, contrasts) {
  if (is.null(parts$newdata_arg)) {
    return(list())
  }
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
  outcome <- if (probability) {
    paste0("the predicted probability of ", response)
  } else if (!identical(record$link, "identity") && identical(record$predict, "link")) {
    paste0("the ", link_name(record$link), " of ", response)
  } else {
    response
  }
  # Averages name the variables where they say what was averaged
  groups <- if (length(me$focal) > 0 && !me$averaged) paste0(" at each value of ", and_list(me$focal)) else ""
  one_term <- length(contrasts$terms) == 1
  slopes <- contrasts$slope

  # What the values are
  rate <- paste0(
    "(the rate of change in ", outcome, " per unit of ",
    if (one_term) me$terms else "the predictor", ")"
  )
  sentences <- if (all(slopes)) {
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
  changes <- contrasts$changes
  if (any(startsWith(changes, "+"))) {
    steps <- sort(unique(changes[startsWith(changes, "+")]))
    units <- sub("^\\+", "", steps)
    sentences <- c(sentences, paste0(
      steps, " = ", units, "-unit increase in the predictor."
    ))
  }
  sds <- c(if ("(x + sd/2) - (x - sd/2)" %in% changes) 1, if ("(x + sd) - (x - sd)" %in% changes) 2)
  if (length(sds) > 0) {
    sentences <- c(sentences, paste0(
      "+", sds, "*SD* = increase of ", sds, " standard deviation", ifelse(sds == 1, "", "s"),
      " in the predictor, centered at its value for each case."
    ))
  }
  labels <- unlist(lapply(contrasts$parsed, `[[`, "label"))
  if (any(grepl("*Q*~3~", labels, fixed = TRUE))) {
    sentences <- c(sentences, "*Q*~1~ and *Q*~3~ = first and third quartiles of the predictor.")
  }

  # Which cases, and at which values
  if (me$averaged) {
    n <- me$cases$n
    count <- if (is.null(n)) "" else paste0(n, " ")
    over <- switch(
      me$cases$kind,
      sample = paste0("the ", count, "observations in the sample"),
      grid = "a grid of predictor values",
      selected = paste0("the ", count, "selected cases")
    )
    # Averages over one row are not averages
    if (!identical(n, 1L)) {
      sentences <- c(sentences, paste0(
        "Estimates were computed for each case and then averaged over ", over,
        if (length(me$focal) > 0) paste0(", separately for each value of ", and_list(me$focal)),
        if (me$weighted) ", with weights",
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
  if (!identical(record$link, "identity") && !probability) {
    sentences <- c(sentences, if (identical(record$predict, "link")) {
      paste0("Estimates are on the ", link_name(record$link), " scale.")
    } else {
      "Estimates are on the response scale."
    })
  }

  sentences <- c(
    sentences,
    marginaleffects_vcov_sentence(me),
    if (me$normal) "Tests and confidence intervals are based on the normal distribution.",
    effect_size_sentence(record$effect_size),
    if (record$kind == "contrasts" && !is.null(record$p_adjust)) {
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
    method <- c(satterthwaite = "Satterthwaite", "kenward-roger" = "Kenward-Roger")[[tolower(vcov[1])]]
    return(paste0("Degrees of freedom are from the ", method, " approximation."))
  }
  describe_vcov(vcov)
}
