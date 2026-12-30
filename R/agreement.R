# Tables of agreement between raters ----

#' Table of agreement between raters
#'
#' Makes an APA-style table of how well raters (or coders, observers, or
#' judges) agreed, with one row per rated variable: \eqn{\kappa}{kappa} for
#' categories and the intraclass correlation (ICC) for numeric ratings, each
#' with its confidence interval. The note says which kind of each statistic
#' was used.
#'
#' The data have one row per rated case and one column per rater of each
#' variable. If your data have one row per rating, reshape them first (e.g.,
#' `tidyr::pivot_wider(d, names_from = rater, values_from = rating)`).
#'
#' With `statistic = "auto"`, the statistic of each variable depends on its
#' columns:
#'
#' * Numbers: the ICC.
#' * Factors, text, and `TRUE` or `FALSE`: Cohen's \eqn{\kappa}{kappa} for two
#'   raters and Fleiss' \eqn{\kappa}{kappa} for three or more.
#'
#' **Categories that are coded as numbers** (e.g., 1 = on task, 2 = off task)
#' are taken for numeric ratings unless `statistic = "kappa"` or they are
#' converted to factors.
#'
#' Weighted \eqn{\kappa}{kappa} counts disagreements between distant
#' categories as worse than disagreements between neighbors, so it needs
#' categories with an order: ordered factors, or whole numbers with
#' `statistic = "kappa"`. Fleiss' \eqn{\kappa}{kappa} has no weights and
#' ignores the order.
#'
#' The three kinds of ICC (`icc`) are, in the notation of Shrout and Fleiss
#' (1979), which ends in 1 for `unit = "single"` and in *k* for
#' `unit = "average"`:
#'
#' * `"agreement"`: ICC(2,1) or ICC(2,*k*), a two-way random-effects model.
#'   Differences between raters' means lower it. Use it when the ratings
#'   themselves matter and the raters stand for others like them.
#' * `"consistency"`: ICC(3,1) or ICC(3,*k*), a two-way mixed-effects model.
#'   Differences between raters' means do not count, so use it when only the
#'   order of the cases matters.
#' * `"oneway"`: ICC(1,1) or ICC(1,*k*), a one-way random-effects model, for
#'   cases that were each rated by different raters.
#'
#' Use `unit = "average"` only if the study's analyses use the mean of the
#' raters' ratings.
#'
#' ICCs come from [psych::ICC()], computed from mean squares, and Cohen's
#' \eqn{\kappa}{kappa} from [psych::cohen.kappa()]. The confidence interval of
#' Cohen's \eqn{\kappa}{kappa} uses the standard error of Fleiss et al. (1969),
#' and that of Fleiss' \eqn{\kappa}{kappa} the standard error of Gwet (2008)
#' for a sample of cases and the *t* distribution. No interval is shown when
#' the standard error is 0 (e.g., with perfect agreement) or when that of an ICC
#' cannot be computed. Agreement that is not perfect is never rounded to 100%.
#'
#' Each variable uses the cases that all of its raters rated. The note gives
#' their number.
#'
#' @param data data frame with one row per case and one column per rater of
#'   each variable
#' @param ratings named list of the columns with each variable's ratings,
#'   given as unquoted or quoted names or tidyselect helpers (e.g.,
#'   `list(Engagement = c(engage_1, engage_2), Behavior =
#'   starts_with("behavior"))`). A named list of character vectors stored in a
#'   variable works too. If `NULL` (default), all columns of `data` are ratings
#'   of one variable.
#' @param statistic `"auto"` (default, see Details), `"kappa"`, or `"icc"`
#' @param weights weights of Cohen's \eqn{\kappa}{kappa}: `"auto"` (default:
#'   quadratic for ordered factors, and none for others), `"none"`,
#'   `"linear"`, or `"quadratic"`
#' @param icc kind of ICC: `"agreement"` (default), `"consistency"`, or
#'   `"oneway"` (see Details)
#' @param unit `"single"` (default) for the ICC of one rater's ratings, or
#'   `"average"` for that of the mean of all raters' ratings
#' @param percent if `TRUE` (default), the percentage of agreement is shown
#'   for categories. With three or more raters, it is the percentage of pairs
#'   of raters who agreed, averaged across cases.
#' @param ci confidence level of the intervals
#' @param format_variable_names if `TRUE` (default), code-like names of
#'   variables are formatted with the `Variable` column format (e.g.,
#'   `off_task` becomes "Off task"). Set to `FALSE` to keep names exactly as
#'   they are.
#' @param labels named character vector of labels for the variables, named by
#'   the names of `ratings` (e.g., `c(engage = "Engagement")`), used as
#'   written. They are added to the default labels set with
#'   [apa7_defaults()] (`labels`), and replace them for the names they name.
#' @param digits number of decimal places of \eqn{\kappa}{kappa} and the ICC
#'   (unaffected by `apa7_defaults(accuracy = )`)
#'
#' @references
#' Cohen, J. (1960). A coefficient of agreement for nominal scales.
#' *Educational and Psychological Measurement, 20*(1), 37--46.
#' \doi{10.1177/001316446002000104}
#'
#' Cohen, J. (1968). Weighted kappa: Nominal scale agreement provision for
#' scaled disagreement or partial credit. *Psychological Bulletin, 70*(4),
#' 213--220. \doi{10.1037/h0026256}
#'
#' Fleiss, J. L. (1971). Measuring nominal scale agreement among many raters.
#' *Psychological Bulletin, 76*(5), 378--382. \doi{10.1037/h0031619}
#'
#' Fleiss, J. L., Cohen, J., & Everitt, B. S. (1969). Large sample standard
#' errors of kappa and weighted kappa. *Psychological Bulletin, 72*(5),
#' 323--327. \doi{10.1037/h0028106}
#'
#' Gwet, K. L. (2008). Variance estimation of nominal-scale inter-rater
#' reliability with random selection of raters. *Psychometrika, 73*(3),
#' 407--430. \doi{10.1007/s11336-007-9054-8}
#'
#' McGraw, K. O., & Wong, S. P. (1996). Forming inferences about some
#' intraclass correlation coefficients. *Psychological Methods, 1*(1), 30--46.
#' \doi{10.1037/1082-989X.1.1.30}
#'
#' Shrout, P. E., & Fleiss, J. L. (1979). Intraclass correlations: Uses in
#' assessing rater reliability. *Psychological Bulletin, 86*(2), 420--428.
#' \doi{10.1037/0033-2909.86.2.420}
#' @returns `apa7_tbl` (tibble)
#' @export
#' @examples
#' # Two observers rated the same 8 lessons
#' lessons <- data.frame(
#'   engagement_1 = c(4, 6, 7, 3, 5, 8, 6, 2),
#'   engagement_2 = c(5, 6, 8, 3, 4, 8, 7, 3),
#'   format_1 = c("Group", "Group", "Lecture", "Seatwork", "Lecture", "Group",
#'     "Seatwork", "Lecture"),
#'   format_2 = c("Group", "Group", "Lecture", "Seatwork", "Group", "Group",
#'     "Seatwork", "Lecture")
#' )
#' tbl <- apa_agreement(
#'   lessons,
#'   ratings = list(
#'     Engagement = c(engagement_1, engagement_2),
#'     Format = starts_with("format")
#'   )
#' )
#' tbl
#'
#' # In a sentence
#' apa_text(tbl, "Engagement")
#'
#' # The reliability of the mean of the observers' ratings
#' apa_agreement(
#'   lessons,
#'   ratings = list(Engagement = starts_with("engagement")),
#'   unit = "average"
#' )
apa_agreement <- function(
  data,
  ratings = NULL,
  statistic = c("auto", "kappa", "icc"),
  weights = c("auto", "none", "linear", "quadratic"),
  icc = c("agreement", "consistency", "oneway"),
  unit = c("single", "average"),
  percent = TRUE,
  ci = getOption("apa7.ci", .95),
  format_variable_names = TRUE,
  digits = 2,
  labels = NULL
) {
  statistic <- match.arg(statistic)
  weights <- match.arg(weights)
  icc <- match.arg(icc)
  unit <- match.arg(unit)
  if (!is.data.frame(data)) {
    cli::cli_abort("{.arg data} must be a data frame, not {.obj_type_friendly {data}}.")
  }
  if (!is.numeric(ci) || length(ci) != 1 || is.na(ci) || ci <= 0 || ci >= 1) {
    cli::cli_abort("{.arg ci} must be a number between 0 and 1.")
  }
  ratings <- reliability_scales(
    rlang::enquo(ratings),
    data,
    message = "{.arg ratings} must be a named list of columns, e.g., {.code list(Engagement = c(rater_1, rater_2))} or {.code list(Engagement = starts_with(\"rater\"))}."
  )
  if (is.null(ratings)) {
    ratings <- list(Ratings = colnames(data))
  }
  too_few <- names(ratings)[lengths(ratings) < 2]
  if (length(too_few) > 0) {
    cli::cli_abort("Agreement needs the ratings of at least 2 raters: {.val {too_few}} {?has/have} fewer.")
  }

  # Errors name apa_agreement() (CODE-2); purrr would wrap them
  user_call <- rlang::current_env()
  results <- lapply(names(ratings), \(name) {
    x <- agreement_ratings(data[ratings[[name]]], name, statistic = statistic, weights = weights, call = user_call)
    if (x$statistic == "icc") {
      agreement_icc(x, icc = icc, unit = unit, ci = ci)
    } else if (x$raters == 2) {
      agreement_cohen(x, ci = ci)
    } else {
      agreement_fleiss(x, ci = ci)
    }
  })
  get <- function(what, type) unname(vapply(results, \(r) r[[what]], type))

  labels <- resolve_labels(labels, data = data)
  variables <- display_names(names(ratings), labels, format_variable_names)
  method <- get("method", character(1))
  is_icc <- method == "icc"
  estimate <- get("estimate", numeric(1))
  low <- get("low", numeric(1))
  high <- get("high", numeric(1))
  agree <- get("percent", numeric(1))

  bounded <- function(x) {
    align_chr(x, accuracy = .1^digits, trim_leading_zeros = TRUE, format_integers = TRUE)
  }
  # Rows without the statistic are empty, and undefined values are dashes
  column <- function(applies) {
    out <- rep("", length(estimate))
    known <- applies & !is.na(estimate)
    out[known] <- bounded(estimate[known])
    out[applies & is.na(estimate)] <- "\u2014"
    out
  }
  d <- tibble::tibble(Variable = variables)
  if (percent && any(!is_icc)) {
    d$Agreement <- ""
    d$Agreement[!is_icc] <- agreement_percent(agree[!is_icc], align_chr(100 * agree[!is_icc], accuracy = 1))
  }
  if (any(!is_icc)) {
    d[[the$column_formats$kappa@header]] <- column(!is_icc)
  }
  if (any(is_icc)) {
    d[[the$column_formats$ICC@header]] <- column(is_icc)
  }
  has_ci <- !is.na(low)
  intervals <- rep("", length(low))
  if (any(has_ci)) {
    intervals[has_ci] <- ci_md(bounded(low[has_ci]), bounded(high[has_ci]))
  }
  d[[paste0(round(ci * 100, 2), "% CI")]] <- intervals

  attr(d, "no_format_columns") <- "Variable"
  attr(d, "apa_note") <- note_record(
    "agreement",
    variables = variables,
    method = method,
    weights = get("weights", character(1)),
    ordered = get("ordered", logical(1)),
    icc = icc,
    unit = unit,
    percent = percent && any(!is_icc),
    n = get("n", numeric(1)),
    raters = get("raters", numeric(1)),
    incomplete = any(get("incomplete", logical(1))),
    undefined = is.na(estimate),
    no_ci = !has_ci & !is.na(estimate)
  )
  attr(d, "apa7_text") <- agreement_text(
    names = names(ratings),
    labels = variables,
    estimate = estimate,
    low = low,
    high = high,
    agree = agree,
    is_icc = is_icc,
    ci = ci,
    formatter = bounded
  )
  as_apa7_tbl(d)
}

# Ratings of one variable ----

#' The ratings of one variable, checked, with their statistic and weights
#' @param x data frame with one column per rater
#' @param name name of the variable, for messages
#' @returns list with `x` (complete ratings: a numeric matrix for the ICC, or a
#'   data frame of factors with the same levels), `statistic`, `weights`,
#'   `ordered`, `n`, `raters`, and `incomplete` (were cases left out?)
#' @keywords internal
#' @noRd
agreement_ratings <- function(x, name, statistic, weights, call = rlang::caller_env()) {
  x <- as.data.frame(x)
  numeric <- vapply(x, is.numeric, logical(1))
  known <- numeric | vapply(x, \(v) is.factor(v) || is.character(v) || is.logical(v), logical(1))
  if (!all(known)) {
    cli::cli_abort("Ratings must be numbers, factors, text, or logical values: {.val {colnames(x)[!known]}} {?is/are} not.", call = call)
  }
  if (any(numeric) && !all(numeric)) {
    cli::cli_abort(c(
      "The ratings of {.val {name}} must all be of the same type.",
      i = "Numeric: {.val {colnames(x)[numeric]}}. Not numeric: {.val {colnames(x)[!numeric]}}."
    ), call = call)
  }
  if (statistic == "auto") {
    statistic <- if (all(numeric)) "icc" else "kappa"
  }
  if (statistic == "icc" && !all(numeric)) {
    cli::cli_abort(c(
      "An ICC needs numeric ratings, and those of {.val {name}} are not.",
      i = "Convert them to numbers, or use {.code statistic = \"kappa\"}."
    ), call = call)
  }

  complete <- stats::complete.cases(x)
  x <- x[complete, , drop = FALSE]
  if (nrow(x) < 2) {
    cli::cli_abort("{.val {name}} needs at least 2 cases with ratings from every rater, not {nrow(x)}.", call = call)
  }
  out <- list(
    statistic = statistic,
    weights = "none",
    ordered = FALSE,
    n = nrow(x),
    raters = ncol(x),
    incomplete = !all(complete)
  )
  if (statistic == "icc") {
    out$x <- as.matrix(x)
    return(out)
  }

  # Whether the categories have an order, which the weights need
  ordered <- vapply(x, is.ordered, logical(1))
  out$ordered <- all(ordered)
  if (any(ordered)) {
    first <- levels(x[[which(ordered)[1]]])
    same <- vapply(x, \(v) identical(levels(v), first), logical(1))
    if (!all(ordered) || !all(same)) {
      cli::cli_abort("The ordered factors of {.val {name}} must have the same levels in the same order for every rater.", call = call)
    }
  }
  whole <- all(numeric) && all(unlist(x) == round(unlist(x)))
  if (ncol(x) > 2 && !(weights %in% c("auto", "none"))) {
    cli::cli_abort(c(
      "{.arg weights} cannot be used for {.val {name}}, which has {ncol(x)} raters.",
      i = "Fleiss' kappa, for three or more raters, has no weights."
    ), call = call)
  }
  if (weights %in% c("linear", "quadratic") && !out$ordered && !whole) {
    cli::cli_abort(c(
      "{.arg weights} cannot be used for {.val {name}}, whose categories have no order.",
      i = "Convert the ratings to ordered factors, e.g., {.code factor(x, levels = c(\"low\", \"medium\", \"high\"), ordered = TRUE)}."
    ), call = call)
  }
  if (ncol(x) == 2) {
    out$weights <- if (weights != "auto") weights else if (out$ordered) "quadratic" else "none"
  }

  # The same categories, in the same order, for every rater. psych would put
  # them in alphabetical order, which gives weighted kappa wrong weights.
  categories <- if (out$ordered) {
    levels(x[[1]])
  } else if (all(numeric)) {
    # (weights depend on the distance of numbers, so gaps are kept)
    # (as many digits as as.character() writes, so that .1 + .2 is .3)
    if (out$weights == "none") sort(unique(signif(unlist(x), 15))) else seq(min(x), max(x))
  } else {
    sort(unique(unlist(lapply(x, as.character))))
  }
  out$x <- as.data.frame(lapply(x, \(v) factor(as.character(v), levels = as.character(categories))))
  out
}

# Statistics ----

#' One variable's result, with limits that the statistic can have
#'
#' A standard error of 0 gives an interval without width, which would look
#' like certainty, so the interval is missing.
#' @keywords internal
#' @noRd
agreement_result <- function(x, method, estimate, interval, percent = NA_real_) {
  interval <- as.numeric(interval)
  if (is.nan(estimate)) {
    estimate <- NA_real_
  }
  if (is.na(estimate) || anyNA(interval) || diff(interval) < 1e-6) {
    interval <- c(NA_real_, NA_real_)
  }
  interval <- pmin(pmax(interval, if (method == "icc") -Inf else -1), 1)
  c(
    x[c("n", "raters", "incomplete", "weights", "ordered")],
    list(method = method, estimate = estimate, low = interval[1], high = interval[2], percent = percent)
  )
}

#' Intraclass correlation
#'
#' `lmer = FALSE`: estimates from a mixed model cannot be negative, and lme4
#' would be needed.
#' @keywords internal
#' @noRd
agreement_icc <- function(x, icc, unit, ci) {
  ratings <- unname(x$x)
  # Without any differences between ratings, the ICC is undefined
  if (max(ratings) == min(ratings)) {
    return(agreement_result(x, "icc", NA_real_, c(NA_real_, NA_real_)))
  }
  fit <- suppressWarnings(suppressMessages(
    psych::ICC(ratings, lmer = FALSE, alpha = 1 - ci)
  ))
  i <- match(icc, c("oneway", "agreement", "consistency")) + if (unit == "average") 3 else 0
  row <- fit$results[i, ]
  agreement_result(x, "icc", row[["ICC"]], c(row[["lower bound"]], row[["upper bound"]]))
}

#' Cohen's kappa, with or without weights
#' @keywords internal
#' @noRd
agreement_cohen <- function(x, ci) {
  counts <- table(x$x[[1]], x$x[[2]])
  percent <- sum(diag(counts)) / sum(counts)
  if (length(unique(unlist(lapply(x$x, as.character)))) < 2) {
    return(agreement_result(x, "cohen", NA_real_, c(NA_real_, NA_real_), percent))
  }
  fit <- suppressWarnings(suppressMessages(
    psych::cohen.kappa(counts, alpha = 1 - ci, w.exp = if (x$weights == "linear") 1 else 2)
  ))
  row <- if (x$weights == "none") 1 else 2
  agreement_result(
    x,
    "cohen",
    fit$confid[row, "estimate"],
    fit$confid[row, c("lower", "upper")],
    percent
  )
}

#' Fleiss' kappa, with Gwet's (2008) standard error for a sample of cases
#' @keywords internal
#' @noRd
agreement_fleiss <- function(x, ci) {
  categories <- levels(x$x[[1]])
  counts <- vapply(categories, \(l) rowSums(x$x == l), numeric(x$n))
  n <- x$n
  k <- x$raters
  # Agreement within each case, and by chance
  p_case <- rowSums(counts * (counts - 1)) / (k * (k - 1))
  share <- colMeans(counts) / k
  p_agree <- mean(p_case)
  p_chance <- sum(share^2)
  if (sum(share > 0) < 2) {
    return(agreement_result(x, "fleiss", NA_real_, c(NA_real_, NA_real_), p_agree))
  }
  kappa <- (p_agree - p_chance) / (1 - p_chance)
  chance_case <- as.vector(counts %*% share) / k
  kappa_case <- (p_case - p_chance) / (1 - p_chance) -
    2 * (1 - kappa) * (chance_case - p_chance) / (1 - p_chance)
  se <- sqrt(sum((kappa_case - kappa)^2) / (n * (n - 1)))
  half <- stats::qt(1 - (1 - ci) / 2, n - 1) * se
  agreement_result(x, "fleiss", kappa, kappa + c(-half, half), p_agree)
}

# Results in a sentence ----

#' The record that `apa_text()` reads
#' @keywords internal
#' @noRd
agreement_text <- function(names, labels, estimate, low, high, agree, is_icc, ci, formatter) {
  shown <- function(x, use) ifelse(use, x, NA_real_)
  d <- tibble::tibble(
    Parameter = labels,
    kappa = shown(estimate, !is_icc),
    ICC = shown(estimate, is_icc),
    CI = ci,
    CI_low = low,
    CI_high = high
  )
  text <- text_record(
    d,
    the$column_formats,
    list(kind = "agreement", names = names),
    labels = labels,
    formatted = list(
      kappa = formatter(d$kappa),
      ICC = formatter(d$ICC),
      CI = ci_md(formatter(low), formatter(high))
    )
  )
  text$values$Agreement <- ifelse(is_icc, NA_character_, agreement_percent(agree, round(100 * agree)))
  text$headers[["Agreement"]] <- "agreement"
  text$default <- c("kappa", "ICC", "CI")
  text
}

# Note sentences ----

#' @keywords internal
#' @noRd
agreement_note_sentences <- function(record) {
  is_icc <- record$method == "icc"
  among <- function(which) and_list(record$variables[which])
  c(
    if (any(!is_icc)) agreement_kappa_sentences(record),
    if (any(is_icc)) agreement_icc_sentence(record),
    if (record$percent) agreement_percent_sentence(record$raters[!is_icc]),
    if (any(record$undefined)) {
      what <- c(if (any(record$undefined & !is_icc)) "&kappa;", if (any(record$undefined & is_icc)) "the ICC")
      paste0("A dash means that ", paste(what, collapse = " or "), " is undefined, because all of the ratings were the same.")
    },
    if (any(record$no_ci)) {
      c(
        if (any(record$no_ci & !is_icc)) {
          paste0("No confidence interval is shown for ", among(record$no_ci & !is_icc), ", because the standard error is 0.")
        },
        if (any(record$no_ci & is_icc)) {
          paste0("No confidence interval is shown for ", among(record$no_ci & is_icc), ", because the interval of the ICC cannot be computed.")
        }
      )
    },
    agreement_raters_sentence(record),
    agreement_n_sentence(record),
    abbreviation_sentence(c(
      if (any(is_icc)) c(ICC = the$column_formats$ICC@abbreviation),
      if (!all(record$undefined | record$no_ci)) c(CI = "confidence interval")
    ))
  )
}

#' Which kappa the table has, for which variables
#' @keywords internal
#' @noRd
agreement_kappa_sentences <- function(record) {
  is_kappa <- record$method != "icc"
  kind <- ifelse(record$method == "fleiss", "fleiss", record$weights)
  kinds <- c(
    none = paste0("Cohen's &kappa; ", cite("cohenCoefficientAgreementNominal1960")),
    linear = paste0("weighted &kappa; with linear weights ", cite("cohenWeightedKappaNominal1968")),
    quadratic = paste0("weighted &kappa; with quadratic weights ", cite("cohenWeightedKappaNominal1968")),
    fleiss = paste0("Fleiss' &kappa; ", cite("fleissMeasuringNominalScale1971"))
  )
  used <- intersect(names(kinds), kind[is_kappa])
  which_kappa <- if (length(used) == 1) {
    paste0("Agreement on categories is measured by ", kinds[[used]], ".")
  } else {
    parts <- vapply(used, \(u) {
      paste0(kinds[[u]], " for ", and_list(record$variables[is_kappa & kind == u]))
    }, character(1))
    paste0("Agreement on categories is measured by ", paste(parts, collapse = "; "), ".")
  }
  ignored <- is_kappa & record$ordered & kind %in% c("none", "fleiss")
  intervals <- is_kappa & !record$undefined & !record$no_ci
  sources <- c(
    if (any(intervals & record$method == "cohen")) "fleissLargeSampleStandard1969",
    if (any(intervals & record$method == "fleiss")) "gwetVarianceEstimationNominalscale2008"
  )
  c(
    which_kappa,
    if (any(ignored)) {
      paste0("The order of the categories of ", and_list(record$variables[ignored]), " is ignored.")
    },
    if (length(sources) > 0) {
      paste0("Confidence intervals of &kappa; are based on large-sample standard errors ", cite(sources), ".")
    }
  )
}

#' Which ICC the table has
#' @keywords internal
#' @noRd
agreement_icc_sentence <- function(record) {
  model <- c(
    agreement = "two-way random-effects model",
    consistency = "two-way mixed-effects model",
    oneway = "one-way random-effects model"
  )[[record$icc]]
  number <- c(oneway = 1, agreement = 2, consistency = 3)[[record$icc]]
  average <- record$unit == "average"
  paste0(
    "The ICC is for the ",
    if (record$icc == "consistency") "consistency" else "absolute agreement",
    " of ",
    if (average) "the mean of the raters' ratings" else "single ratings",
    " in a ", model, ", ICC(", number, ",", if (average) "*k*" else "1", ") ",
    cite(c("mcgrawFormingInferencesIntraclass1996", "shroutIntraclassCorrelationsUses1979")),
    "."
  )
}

#' Percentages that do not round to 100% (or 0%) unless agreement was complete
#' (or absent)
#' @param agree proportions
#' @param text the rounded percentages
#' @keywords internal
#' @noRd
agreement_percent <- function(agree, text) {
  percent <- round(100 * agree)
  almost <- !is.na(agree) & agree < 1 & percent == 100
  barely <- !is.na(agree) & agree > 0 & percent == 0
  text <- as.character(text)
  text[almost] <- sub("100", "&gt;99", text[almost], fixed = TRUE)
  text[barely] <- sub("0", "&lt;1", text[barely], fixed = TRUE)
  paste0(text, "%")
}

#' What the percentage of agreement is
#' @param raters numbers of raters of the variables with categories
#' @keywords internal
#' @noRd
agreement_percent_sentence <- function(raters) {
  if (all(raters == 2)) {
    return("Agreement is the percentage of cases that both raters put in the same category.")
  }
  if (all(raters > 2)) {
    return("Agreement is the percentage of pairs of raters who chose the same category, averaged across cases.")
  }
  "Agreement is the percentage of cases that both raters put in the same category or, with more raters, the percentage of pairs of raters who did, averaged across cases."
}

#' @keywords internal
#' @noRd
agreement_raters_sentence <- function(record) {
  raters <- record$raters
  if (length(unique(raters)) == 1) {
    return(paste0("Each case was rated by ", raters[1], " raters."))
  }
  paste0(
    "The number of raters of each case varied (",
    paste0(record$variables, ": ", raters, collapse = "; "),
    ")."
  )
}

#' @keywords internal
#' @noRd
agreement_n_sentence <- function(record) {
  n <- record$n
  every <- if (record$incomplete) " with ratings from every rater" else ""
  if (length(unique(n)) == 1) {
    return(paste0("*N* = ", format(n[1], big.mark = ","), " cases", every, "."))
  }
  mark_note_kind("n", paste0(
    "Each variable uses the cases with ratings from every rater (",
    paste0(record$variables, ": *n* = ", format(n, big.mark = ",", trim = TRUE), collapse = "; "),
    ")."
  ))
}
