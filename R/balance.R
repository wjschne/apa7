# Covariate balance ----

#' APA-style table of covariate balance
#'
#' Shows how similar groups are on their covariates before and after weighting
#' (WeightIt) or matching (MatchIt), with means and standardized mean
#' differences from [cobalt::bal.tab()].
#'
#' @details
#' With two groups, the table has each group's mean and the standardized mean
#' difference (*SMD*) of each covariate, before and after weighting or
#' matching. The groups are in the order in which they are subtracted, and
#' [apa_note()] says by which standard deviation differences are divided:
#' that of the treated group for the average treatment effect in the treated,
#' and the pooled one for the average treatment effect. It is the one before
#' weighting or matching, so that a difference can only shrink because the
#' means are closer. The means of a group whose cases all have the same weight
#' (e.g., the treated group for the average treatment effect in the treated)
#' are shown once.
#'
#' With several groups, *SMD* is the largest absolute difference between any
#' two of them. With a continuous treatment, the table has correlations of
#' the covariates with the treatment instead.
#'
#' Factors with more than two levels have a row for each level under a
#' heading. The means of binary covariates are proportions. Their differences
#' are standardized, too, so that all the differences in the table are on one
#' scale. cobalt shows raw differences in proportions by default
#' (`binary = "raw"`).
#'
#' The table does not say which differences are small enough. Absolute
#' differences below 0.10 are often taken as balanced (Austin, 2009), but
#' stricter and more lenient values are also used. Balance is not tested for
#' significance, because *p*-values depend on the sample size, which
#' weighting and matching change.
#'
#' [apa_note()] names the method and the estimand, and gives the size of each
#' group and its effective sample size (or the number of matched cases). The
#' effective sample size is the number of unweighted cases that would give
#' about the same precision.
#'
#' Longitudinal weights (`WeightIt::weightitMSM()`) and weights or matches in
#' multiply imputed data are not supported.
#'
#' @param fit output of [WeightIt::weightit()] or [MatchIt::matchit()]
#' @param statistics statistics to show: `"smd"` (standardized mean differences,
#'   the default), `"vr"` (ratios of the groups' variances, for covariates that
#'   are not binary), and `"ks"` (Kolmogorov–Smirnov statistics, the largest
#'   difference between the cumulative distributions). For several groups, the
#'   largest between any two groups. Continuous treatments have only
#'   correlations.
#' @param binary differences of binary covariates: `"std"` (default) for
#'   standardized differences or `"raw"` for differences in proportions
#' @param means if `TRUE` (default), the means of each group are shown
#' @param unadjusted if `TRUE` (default), balance before weighting or matching is
#'   shown, too
#' @param group_names names of the groups to show, in the order of the
#'   treatment's values or levels: the control group and then the treated group
#'   for a treatment coded 0 and 1 (e.g., `c("Waitlist", "Training")`). If
#'   `NULL` (default), the levels of the treatment, or "Control" and "Treated"
#'   for a treatment coded 0 and 1.
#' @param format_variable_names if `TRUE` (default), names of covariates are
#'   formatted for display
#' @param column_formats a [column_formats()] object. If `NULL`, the current
#'   default formatter set with [apa7_defaults()] will be used.
#' @param labels named character vector of labels for the covariates, such as
#'   `c(educ = "Years of education")`, added to the default labels set with
#'   [apa7_defaults()]
#' @returns `apa7_tbl` (tibble)
#' @references
#' Austin, P. C. (2009). Balance diagnostics for comparing the distribution of
#' baseline covariates between treatment groups in propensity-score matched
#' samples. *Statistics in Medicine, 28*(25), 3083--3107.
#' \doi{10.1002/sim.3697}
#'
#' Greifer, N. (2026). *cobalt: Covariate balance tables and plots*
#' (R package). \doi{10.32614/CRAN.package.cobalt}
#'
#' Greifer, N. (2026). *WeightIt: Weighting for covariate balance in
#' observational studies* (R package).
#' \doi{10.32614/CRAN.package.WeightIt}
#'
#' Hainmueller, J. (2012). Entropy balancing for causal effects: A
#' multivariate reweighting method to produce balanced samples in
#' observational studies. *Political Analysis, 20*(1), 25--46.
#' \doi{10.1093/pan/mpr025}
#'
#' Ho, D. E., Imai, K., King, G., & Stuart, E. A. (2011). MatchIt:
#' Nonparametric preprocessing for parametric causal inference. *Journal of
#' Statistical Software, 42*(8), 1--28. \doi{10.18637/jss.v042.i08}
#'
#' Imai, K., & Ratkovic, M. (2014). Covariate balancing propensity score.
#' *Journal of the Royal Statistical Society Series B: Statistical
#' Methodology, 76*(1), 243--263. \doi{10.1111/rssb.12027}
#'
#' Rosenbaum, P. R., & Rubin, D. B. (1983). The central role of the
#' propensity score in observational studies for causal effects.
#' *Biometrika, 70*(1), 41--55. \doi{10.1093/biomet/70.1.41}
#' @export
#' @examples
#' \donttest{
#' if (requireNamespace("cobalt", quietly = TRUE)) {
#'   data("lalonde", package = "cobalt")
#'
#'   if (requireNamespace("WeightIt", quietly = TRUE)) {
#'     w <- WeightIt::weightit(
#'       treat ~ age + educ + race + re74,
#'       data = lalonde,
#'       estimand = "ATT"
#'     )
#'     apa_balance(w)
#'   }
#'
#'   if (requireNamespace("MatchIt", quietly = TRUE)) {
#'     m <- MatchIt::matchit(treat ~ age + educ + race + re74, data = lalonde)
#'     # Only the differences, with variance ratios
#'     apa_balance(m, statistics = c("smd", "vr"), means = FALSE) |>
#'       apa_note()
#'   }
#' }
#' }
apa_balance <- function(
  fit,
  statistics = "smd",
  binary = c("std", "raw"),
  means = TRUE,
  unadjusted = TRUE,
  group_names = NULL,
  format_variable_names = TRUE,
  column_formats = NULL,
  labels = NULL
) {
  binary <- match.arg(binary)
  check_balance_input(fit)
  unknown <- setdiff(statistics, c("smd", "vr", "ks"))
  if (length(statistics) == 0 || length(unknown) > 0) {
    cli::cli_abort(
      "{.arg statistics} must contain only {.or {.val {c('smd', 'vr', 'ks')}}}{if (length(unknown) > 0) paste0(', not ', paste0('\"', unknown, '\"', collapse = ', ')) else ''}."
    )
  }
  for (arg in c("means", "unadjusted", "format_variable_names")) {
    value <- get(arg)
    if (!(is.logical(value) && length(value) == 1 && !is.na(value))) {
      cli::cli_abort("{.arg {arg}} must be {.code TRUE} or {.code FALSE}.")
    }
  }
  rlang::check_installed("cobalt", reason = "to compute covariate balance.")
  covariates <- balance_covariates(fit)
  labels <- resolve_labels(labels, column_formats, data = covariates)
  column_formats <- column_formats %||% the$column_formats

  b <- balance_values(fit, statistics, binary)
  b <- name_balance_groups(b, group_names %||% matchit_group_names(fit), given = !is.null(group_names))
  if (b$type == "continuous" && !identical(statistics, "smd")) {
    cli::cli_abort(c(
      "{.arg statistics} must be {.val smd} for continuous treatments.",
      i = "Their balance is measured by correlations of the covariates with the treatment."
    ))
  }
  process <- if (inherits(fit, "matchit")) "matching" else "weighting"

  # A matchit object made with `method = NULL` has only the original sample
  phases <- c(if (unadjusted || !b$adjusted) "Un", if (b$adjusted) "Adj")
  d <- tibble::tibble(Variable = character(nrow(b$values)))
  for (phase in phases) {
    prefix <- paste0(if (phase == "Un") "Before " else "After ", process, "_")
    shown <- if (!means) {
      character(0)
    } else if (phase == "Adj" && "Un" %in% phases) {
      b$groups[b$reweighted]
    } else {
      b$groups
    }
    for (g in shown) {
      header <- paste(c(if (b$type != "continuous") balance_group(g), column_formats$M@header), collapse = " ")
      d[[paste0(prefix, header)]] <- balance_means(
        b$values[[paste("M", g, phase)]],
        bounded = b$bounded,
        formatter = column_formats$M@formatter
      )
    }
    for (s in balance_columns(statistics, b$type)) {
      cf <- column_formats[[s]]
      header <- paste0(if (b$type == "multinomial") "Largest ", cf@header)
      value <- b$values[[paste(s, phase)]]
      # Differences of 0 have decimals, and no minus sign, too
      value[!is.na(value) & abs(value) < 1e-10] <- 1e-10
      d[[paste0(prefix, header)]] <- cf@formatter(value)
    }
  }

  rows <- balance_rows(b$values$name, covariates, balance_score_label(fit), labels, format_variable_names)
  d <- balance_headings(d, rows)
  attr(d, "apa_note") <- note_record(
    "balance",
    process = process,
    method = if (process == "matching") {
      c(matching_sentence(fit), caliper_sentence(fit, labels))
    } else {
      weightit_weights_sentence(
        fit,
        weighted = b$adjusted,
        focal = if (b$focal) balance_group(balance_denominator_name(b))
      )
    },
    type = b$type,
    groups = balance_group(b$groups),
    denominator = b$denominator,
    focal = b$focal,
    stats = statistics,
    raw = binary == "raw" && any(b$binary) && b$type != "continuous",
    proportions = means && any(b$binary),
    missing = any(rows$missing),
    same_means = if (means && unadjusted && b$adjusted) balance_group(b$groups[!b$reweighted]),
    n = b$n,
    effective = if (b$adjusted) b$effective,
    matched = if (process == "matching" && b$adjusted) b$matched,
    # The group whose effect is estimated
    target = if (process == "matching" && length(b$groups) == 2) {
      switch(fit$estimand %||% "", ATT = 1, ATC = 2)
    },
    abbreviations = column_abbreviations(balance_columns(statistics, b$type), column_formats)
  )
  as_apa7_tbl(labels_formatted(d))
}

#' Stop for objects that `apa_balance()` has no table for
#' @keywords internal
#' @noRd
check_balance_input <- function(fit, call = rlang::caller_env()) {
  if (inherits(fit, c("weightitMSM", "wimids", "mimids"))) {
    what <- if (inherits(fit, "weightitMSM")) {
      "longitudinal weights ({.cls weightitMSM})"
    } else {
      "multiply imputed data ({.cls {class(fit)[1]}})"
    }
    cli::cli_abort(
      c(
        paste0("{.fn apa_balance} does not support ", what, "."),
        i = "{.fn cobalt::bal.tab} computes their balance, and its values can be passed to {.fn apa_flextable}."
      ),
      call = call
    )
  }
  if (!inherits(fit, c("weightit", "matchit"))) {
    cli::cli_abort(
      "{.arg fit} must be the output of {.fn WeightIt::weightit} or {.fn MatchIt::matchit}, not {.obj_type_friendly {fit}}.",
      call = call
    )
  }
  if (is.null(fit$treat) || is.null(balance_covariates(fit)) || ncol(balance_covariates(fit)) == 0) {
    cli::cli_abort(
      "{.arg fit} has no covariates, so there is no balance to show.",
      call = call
    )
  }
  invisible(fit)
}

#' The covariates of a weightit or matchit object
#' @keywords internal
#' @noRd
balance_covariates <- function(fit) {
  x <- if (inherits(fit, "matchit")) fit$X else fit$covs
  if (is.null(x)) NULL else as.data.frame(x, optional = TRUE)
}

# Values from cobalt ----

#' Column formats of the balance statistics
#' @keywords internal
#' @noRd
balance_columns <- function(stats, type) {
  if (type == "continuous") {
    return("r")
  }
  unname(c(smd = "SMD", vr = "V_ratio", ks = "KS")[stats])
}

#' Balance statistics of weights or matches
#'
#' @returns list with `values` (data frame with a row per covariate or level,
#'   its `name`, and columns such as `"M treated Un"` and `"SMD Adj"`),
#'   the names of the `groups` in the order in which they are subtracted, which
#'   of them have cases with different weights (`reweighted`), which rows are
#'   `binary` and which cannot exceed 1 (`bounded`), and sample sizes
#' @keywords internal
#' @noRd
balance_values <- function(fit, stats, binary) {
  treat <- fit$treat
  type <- balance_type(fit)
  denominator <- if (type == "continuous") NULL else balance_denominator(fit)
  requested <- c("mean.diffs", if ("vr" %in% stats) "variance.ratios", if ("ks" %in% stats) "ks.statistics")
  args <- list(
    fit,
    un = TRUE,
    disp = "means",
    binary = binary,
    continuous = "std",
    # Separates the names of factors from their levels
    factor_sep = balance_separator,
    abs = FALSE
  )
  if (type != "continuous") {
    args$stats <- requested
    args$s.d.denom <- denominator
  }
  b <- suppressMessages(suppressWarnings(do.call(cobalt::bal.tab, args)))

  if (type == "multinomial") {
    groups <- levels(as.factor(treat))
    first <- b$Pair.Balance[[1]]$Balance
    values <- data.frame(name = rownames(first), check.names = FALSE)
    row_type <- first$Type
    for (pair in names(b$Pair.Balance)) {
      # "hispan vs. black": the second group is cobalt's control group
      shown <- attr(b$Pair.Balance[[pair]], "print.options", exact = TRUE)$treat_names
      x <- b$Pair.Balance[[pair]]$Balance
      for (phase in c("Un", "Adj")) {
        values[[paste("M", shown[["control"]], phase)]] <- x[[paste0("M.0.", phase)]]
        values[[paste("M", shown[["treated"]], phase)]] <- x[[paste0("M.1.", phase)]]
      }
    }
    across <- b$Balance.Across.Pairs
    across <- across[match(values$name, rownames(across)), , drop = FALSE]
    source <- c(SMD = "Max.Diff.", V_ratio = "Max.V.Ratio.", KS = "Max.KS.")
  } else {
    across <- if (inherits(b, "bal.tab.subclass")) b$Balance.Across.Subclass else b$Balance
    values <- data.frame(name = rownames(across), check.names = FALSE)
    row_type <- across$Type
    if (type == "continuous") {
      groups <- "all"
      source <- c(r = "Corr.")
      for (phase in c("Un", "Adj")) {
        values[[paste("M all", phase)]] <- across[[paste0("M.", phase)]]
      }
    } else {
      shown <- attr(b, "print.options", exact = TRUE)$treat_names
      # (Those of subclasses are not named; MatchIt codes the groups 0 and 1)
      if (!all(c("treated", "control") %in% names(shown))) {
        shown <- c(control = "Control", treated = "Treated")
      }
      # In the order in which cobalt subtracts them
      groups <- unname(shown[c("treated", "control")])
      for (phase in c("Un", "Adj")) {
        values[[paste("M", groups[1], phase)]] <- across[[paste0("M.1.", phase)]]
        values[[paste("M", groups[2], phase)]] <- across[[paste0("M.0.", phase)]]
      }
      source <- c(SMD = "Diff.", V_ratio = "V.Ratio.", KS = "KS.")
    }
  }
  for (s in names(source)) {
    for (phase in c("Un", "Adj")) {
      column <- across[[paste0(source[[s]], phase)]]
      values[[paste(s, phase)]] <- if (is.null(column)) NA_real_ else as.numeric(column)
    }
  }

  # Sample sizes, and the effective ones: the number of unweighted cases with
  # the same precision
  in_group <- if (type == "continuous") {
    list(all = rep(TRUE, length(treat)))
  } else {
    membership <- balance_membership(treat, groups, type)
    stats::setNames(lapply(groups, \(g) membership == g), groups)
  }
  w <- as.numeric(fit$weights %||% rep(1, length(treat)))
  if (!is.null(fit$s.weights)) {
    base <- as.numeric(fit$s.weights)
  } else {
    base <- rep(1, length(treat))
  }
  list(
    values = values,
    type = type,
    groups = groups,
    adjusted = !all(is.na(values[[paste(names(source)[1], "Adj")]])) &&
      !(inherits(fit, "weightit") && is.null(fit$method) && length(unique(w)) == 1),
    reweighted = vapply(in_group, \(i) diff(range(w[i])) > 1e-8, logical(1), USE.NAMES = FALSE),
    binary = row_type == "Binary",
    bounded = row_type == "Binary" | (row_type == "Distance" & !balance_linear_score(fit)),
    denominator = denominator,
    focal = length(fit$focal) == 1,
    n = vapply(in_group, sum, numeric(1), USE.NAMES = FALSE),
    matched = vapply(in_group, \(i) sum(w[i] > 0), numeric(1), USE.NAMES = FALSE),
    effective = vapply(in_group, \(i) {
      x <- w[i] * base[i]
      sum(x)^2 / sum(x^2)
    }, numeric(1), USE.NAMES = FALSE)
  )
}

#' Separates the name of a factor from its levels in cobalt's row names
#' @keywords internal
#' @noRd
balance_separator <- "\u001f"

#' @keywords internal
#' @noRd
balance_type <- function(fit) {
  type <- attr(fit$treat, "treat.type", exact = TRUE)
  if (is.null(type)) "binary" else if (type %in% c("multinomial", "multi-category")) "multinomial" else type
}

#' The group of each case, named as cobalt names the groups
#' @keywords internal
#' @noRd
balance_membership <- function(treat, groups, type) {
  g <- as.character(treat)
  if (type == "binary" && setequal(groups, c("Treated", "Control")) && !all(g %in% groups)) {
    g <- ifelse(g %in% c("1", "TRUE"), "Treated", "Control")
  }
  g
}

#' The names of a matched treatment's levels
#'
#' MatchIt codes the groups 0 and 1, so the levels come from the data.
#' @returns character vector (control first), or `NULL` if the treatment was
#'   not a factor or a character vector, or cannot be found
#' @keywords internal
#' @noRd
matchit_group_names <- function(fit) {
  if (!inherits(fit, "matchit")) {
    return(NULL)
  }
  coded <- as.character(fit$treat)
  original <- function(find) {
    treat <- tryCatch(suppressWarnings(find()), error = function(e) NULL)
    if ((is.factor(treat) || is.character(treat)) && length(treat) == length(coded)) as.character(treat)
  }
  treat <- original(\() stats::model.response(stats::model.frame(fit$model))) %||%
    original(\() {
      data <- MatchIt::match.data(fit, drop.unmatched = FALSE)
      data[[all.vars(fit$formula)[1]]]
    })
  if (is.null(treat)) {
    return(NULL)
  }
  # The data can have changed since the cases were matched
  names <- lapply(c("0", "1"), \(g) unique(treat[coded == g]))
  if (any(lengths(names) != 1) || anyNA(unlist(names)) || names[[1]] == names[[2]]) {
    return(NULL)
  }
  names <- unlist(names)
  if (all(names %in% c("0", "1", "TRUE", "FALSE"))) NULL else names
}

#' Rename the groups of balance values
#' @param b list from `balance_values()`
#' @param names names in the order of the treatment's levels, or `NULL`
#' @param given whether the user gave them
#' @keywords internal
#' @noRd
name_balance_groups <- function(b, names, given = TRUE, call = rlang::caller_env()) {
  if (is.null(names)) {
    return(b)
  }
  if (given) {
    if (b$type == "continuous") {
      cli::cli_abort("{.arg group_names} is only for treatments with groups, not continuous ones.", call = call)
    }
    if (!is.character(names) || length(names) != length(b$groups) || anyNA(names) || anyDuplicated(names) > 0) {
      cli::cli_abort(
        "{.arg group_names} must be a character vector of {length(b$groups)} different names, one for each group.",
        call = call
      )
    }
  }
  old <- b$groups
  # (With two groups, the treated group is first)
  new <- if (b$type == "binary") rev(unname(names)) else unname(names)
  for (phase in c("Un", "Adj")) {
    place <- match(paste("M", old, phase), colnames(b$values))
    found <- !is.na(place)
    colnames(b$values)[place[found]] <- paste("M", new, phase)[found]
  }
  if (b$focal) {
    focal <- match(balance_denominator_name(list(denominator = b$denominator, groups = old)), old)
    if (!is.na(focal)) b$denominator <- new[focal]
  }
  b$groups <- new
  b
}

#' The group (or kind) of standard deviation that differences are divided by
#'
#' cobalt chooses it from the estimand, but (5.1.0) uses the second level of a
#' two-level factor for effects in the treated even when `focal` is the first
#' one, so it is given explicitly.
#' @returns the `s.d.denom` argument of `cobalt::bal.tab()`
#' @keywords internal
#' @noRd
balance_denominator <- function(fit) {
  if (length(fit$focal) == 1) {
    return(as.character(fit$focal))
  }
  switch(
    fit$estimand %||% "ATE",
    ATT = "treated",
    ATC = "control",
    ATO = ,
    ATM = "weighted",
    "pooled"
  )
}

#' Is the distance a propensity score on the scale of its link?
#' @keywords internal
#' @noRd
balance_linear_score <- function(fit) {
  if (!inherits(fit, "matchit")) {
    return(FALSE)
  }
  distance <- fit$distance
  is.null(distance) || any(distance < 0 | distance > 1, na.rm = TRUE)
}

# Row labels and cells ----

#' Means, without a leading zero for proportions (FMT-3)
#' @keywords internal
#' @noRd
balance_means <- function(x, bounded, formatter) {
  text <- gsub("[\\s\u2007\u2008\u2002\u2003\u200a]", "", formatter(x), perl = TRUE)
  # (A rounded proportion of 1 keeps its 1)
  text[bounded] <- sub("^(\u2212?)0[.]", "\\1.", text[bounded])
  text[is.na(x)] <- NA
  align_chr(text)
}

#' Display name of a group (underscores would make header levels, TAB-1)
#' @keywords internal
#' @noRd
balance_group <- function(x) gsub("_", " ", x, fixed = TRUE)

#' Label of the row of the propensity score
#' @keywords internal
#' @noRd
balance_score_label <- function(fit) {
  if (inherits(fit, "weightit") || is_propensity_distance(fit$info$distance)) {
    if (balance_linear_score(fit)) "Propensity score (linear)" else "Propensity score"
  } else {
    "Distance"
  }
}

#' Rows of a balance table
#' @param name cobalt's row names
#' @returns data frame with `heading` (`NA` for rows without one), `label`, and
#'   whether the row is an indicator of `missing` values
#' @keywords internal
#' @noRd
balance_rows <- function(name, covariates, score_label, labels, format) {
  missing <- endsWith(name, ":<NA>")
  name <- sub(":<NA>$", "", name)
  parts <- strsplit(name, balance_separator, fixed = TRUE)
  variable <- vapply(parts, \(p) p[[1]], character(1))
  level <- vapply(parts, \(p) if (length(p) > 1) paste(p[-1], collapse = " ") else NA_character_, character(1))
  score <- variable %in% c("prop.score", "distance") & !(variable %in% names(covariates))
  shown <- display_names(gsub("`", "", variable, fixed = TRUE), labels, format = format)
  shown[score] <- score_label
  # Factors with one row (two levels) do not need a heading
  several <- !is.na(level) & variable %in% names(which(table(variable[!is.na(level)]) > 1))
  label <- ifelse(several, level, ifelse(is.na(level), shown, paste0(shown, "\u2013", level)))
  data.frame(
    heading = ifelse(several, shown, NA_character_),
    label = paste0(label, ifelse(missing, " (missing)", "")),
    missing = missing
  )
}

#' Put heading rows above the levels of factors
#' @keywords internal
#' @noRd
balance_headings <- function(d, rows) {
  d$Variable <- ifelse(is.na(rows$heading), rows$label, paste0("\u2003", rows$label))
  previous <- c(NA_character_, rows$heading[-nrow(rows)])
  starts <- !is.na(rows$heading) & (is.na(previous) | previous != rows$heading)
  pieces <- lapply(seq_len(nrow(d)), \(i) {
    if (starts[i]) {
      dplyr::bind_rows(tibble::tibble(Variable = rows$heading[i]), d[i, ])
    } else {
      d[i, ]
    }
  })
  dplyr::bind_rows(pieces) |>
    dplyr::mutate(dplyr::across(dplyr::everything(), \(v) ifelse(is.na(v), "", v)))
}

# Notes ----

#' @keywords internal
#' @noRd
is_propensity_distance <- function(distance) {
  is.character(distance) && length(distance) == 1 &&
    distance %in% c(
      "glm", "gam", "gbm", "lasso", "ridge", "elasticnet", "rpart",
      "randomforest", "nnet", "cbps", "bart"
    )
}

#' "Cases were matched by 1:1 nearest neighbor matching ..."
#' @param m a matchit object
#' @keywords internal
#' @noRd
matching_sentence <- function(m) {
  if (is.null(m$info$method)) {
    return(NULL)
  }
  # MatchIt writes the method in words when it prints the object
  line <- grep("^ *- method: ", utils::capture.output(print(m)), value = TRUE)
  method <- if (length(line) == 1) {
    sub("^ *- method: ", "", line)
  } else {
    paste(m$info$method, "matching")
  }
  method <- paste0(tolower(substring(method, 1, 1)), substring(method, 2))
  distance <- m$info$distance
  on <- if (isTRUE(m$info$mahalanobis) && is_propensity_distance(distance)) {
    # `mahvars`: propensity scores are used only for calipers
    "Mahalanobis distances"
  } else if (is_propensity_distance(distance)) {
    if (distance == "glm") {
      weightit_method_text("glm")
    } else {
      paste("propensity scores", cite("rosenbaumCentralRolePropensity1983"))
    }
  } else if (is.character(distance) && length(distance) == 1) {
    switch(
      distance,
      mahalanobis = "Mahalanobis distances",
      robust_mahalanobis = "robust Mahalanobis distances",
      euclidean = "Euclidean distances",
      scaled_euclidean = "scaled Euclidean distances",
      "distances"
    )
  }
  paste0(
    "Cases were matched by ", method,
    if (!is.null(on)) paste0(" on ", on),
    " in MatchIt ", cite("hoMatchItNonparametricPreprocessing2011"),
    if (!is.null(weightit_estimand(m))) paste0(" to estimate the ", weightit_estimand(m)),
    "."
  )
}

#' "Matched cases differ by no more than 0.2 standard deviations in propensity
#' scores."
#' @param m a matchit object
#' @param labels labels of variables
#' @keywords internal
#' @noRd
caliper_sentence <- function(m, labels = NULL) {
  caliper <- m$caliper
  # (A negative caliper is a least difference)
  if (length(caliper) == 0 || !is.numeric(caliper) || anyNA(caliper) || any(caliper < 0)) {
    return(NULL)
  }
  # The object has calipers in the units of the variables. What the user gave
  # is known if it is written in the call.
  written <- function(arg) tryCatch(eval(m$call[[arg]], baseenv()), error = function(e) NULL)
  given <- written("caliper")
  std <- if (is.null(m$call[["std.caliper"]])) TRUE else written("std.caliper")
  standardized <- is.numeric(given) && length(given) == length(caliper) && is.logical(std) &&
    length(std) %in% c(1, length(caliper)) && !anyNA(std)
  std <- if (standardized) rep_len(std, length(caliper)) else rep(FALSE, length(caliper))
  names <- names(caliper) %||% rep("", length(caliper))
  names[is.na(names)] <- ""
  distance <- if (!is_propensity_distance(m$info$distance)) {
    "distance"
  } else if (identical(m$info$link, "linear.logit")) {
    "the logit of the propensity score"
  } else {
    "propensity scores"
  }
  sizes <- vapply(seq_along(caliper), \(i) {
    if (std[i]) {
      paste0(format(given[[i]]), if (isTRUE(given[[i]] == 1)) " standard deviation" else " standard deviations")
    } else {
      format(signif(caliper[[i]], 3), scientific = FALSE)
    }
  }, character(1))
  variables <- ifelse(names == "", distance, display_names(names, labels))
  paste0("Matched cases differ by no more than ", and_list(paste(sizes, "in", variables)), ".")
}

#' "Treated: *n* = 185; Control: *n* = 429" (NOTE-6)
#' @keywords internal
#' @noRd
balance_group_n <- function(n, groups) {
  paste0(groups, ": *n* = ", format(n, big.mark = ",", trim = TRUE), collapse = "; ")
}

#' "185.0 (Treated) and 103.9 (Control)"
#' @keywords internal
#' @noRd
balance_sizes <- function(n, groups, digits) {
  text <- trimws(format(round(n, digits), nsmall = digits, big.mark = ",", trim = TRUE))
  and_list(paste0(text, " (", groups, ")"))
}

#' @keywords internal
#' @noRd
balance_note_sentences <- function(record) {
  continuous <- record$type == "continuous"
  several <- record$type == "multinomial"
  groups <- record$groups
  sd_text <- if (!continuous) {
    # A group can have the name of a kind (e.g., "control")
    kind <- if (record$focal) "focal" else record$denominator
    switch(
      kind,
      pooled = paste0("the pooled standard deviation of the groups before ", record$process),
      weighted = "the standard deviation of the weighted sample",
      treated = paste0("the standard deviation of the ", groups[1], " group before ", record$process),
      control = paste0("the standard deviation of the ", groups[2], " group before ", record$process),
      paste0("the standard deviation of the ", balance_group(balance_denominator_name(record)), " group before ", record$process)
    )
  }
  sentences <- c(
    record$method,
    if (!continuous && "smd" %in% record$stats) {
      paste0(
        "Mean differences",
        if (!several) paste0(" (", groups[1], " minus ", groups[2], ")"),
        " are divided by ", sd_text, "."
      )
    },
    if (!continuous && !several && "vr" %in% record$stats) {
      paste0("Variance ratios are the variance of ", groups[1], " divided by that of ", groups[2], ".")
    },
    if (several) {
      "The largest values are those between any two groups, whatever their sign."
    },
    if (continuous) "Correlations are those of the covariates with the treatment.",
    if (isTRUE(record$raw)) {
      "Differences of binary variables are differences in proportions, which are not standardized."
    },
    if (isTRUE(record$proportions)) "Means of binary variables are proportions.",
    if (length(record$same_means) > 0) {
      paste0(
        "The means of the ", and_list(record$same_means), " group",
        if (length(record$same_means) > 1) "s",
        " are the same before and after ", record$process, "."
      )
    },
    if (isTRUE(record$missing)) "Statistics of variables with missing values are from the other cases."
  )

  # Sample sizes (NOTE-6)
  sizes <- n_sentence(
    sum(record$n),
    if (!continuous) paste0(" (", balance_group_n(record$n, groups), ")") else ""
  )
  matched <- if (!is.null(record$matched) && sum(record$matched) < sum(record$n)) {
    paste0(
      "After matching, ", format(sum(record$matched), big.mark = ","), " cases remain (",
      balance_group_n(record$matched, groups), ")."
    )
  }
  # Cases of the group whose effect is estimated that have no match
  target <- record$target
  left_out <- if (!is.null(target) && !is.null(record$matched)) record$n[target] - record$matched[target] else 0
  unmatched <- if (left_out > 0) {
    paste0(
      "Of the ", format(record$n[target], big.mark = ","), " cases in the ", groups[target], " group, ",
      format(left_out, big.mark = ","), if (left_out == 1) " is" else " are",
      " unmatched, so effects estimated from this sample are those for the matched cases of that group."
    )
  }
  # Effective sizes say nothing new when the cases have equal weights
  whole <- record$matched %||% record$n
  effective <- if (!is.null(record$effective) && any(abs(record$effective - whole) > .05)) {
    paste0(
      "The effective sample size", if (!continuous) "s", " after ", record$process,
      if (continuous) " is " else " are ",
      if (continuous) {
        format(round(record$effective, 1), nsmall = 1, big.mark = ",")
      } else {
        balance_sizes(record$effective, groups, digits = 1)
      },
      "."
    )
  }
  c(
    sentences,
    mark_note_kind("n", c(sizes, matched, unmatched, effective)),
    abbreviation_sentence(record$abbreviations)
  )
}

#' Name of the focal group, as the table names it
#' @keywords internal
#' @noRd
balance_denominator_name <- function(record) {
  name <- record$denominator
  # Treatments coded 0 and 1 are named Control and Treated
  if (setequal(record$groups, c("Treated", "Control"))) {
    if (name %in% c("1", "TRUE")) {
      return("Treated")
    }
    if (name %in% c("0", "FALSE")) {
      return("Control")
    }
  }
  name
}
