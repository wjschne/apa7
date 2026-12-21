# Pairwise comparisons ----

#' APA-style table of pairwise comparisons
#'
#' Compares every pair of groups (or of conditions measured in the same
#' blocks) on one outcome and makes a table with one row per pair: the
#' difference, its standard error and confidence interval, the test, and the
#' *p*-value adjusted for multiple comparisons. The comparisons are the
#' robust post hoc tests of trimmed means from the WRS2 package that follow
#' a robust one-way or repeated-measures analysis of variance
#' (`apa_htest(test = "t1way")` or `apa_htest(test = "rmanova")`).
#'
#' @param data data frame with the variables in `formula`
#' @param formula two-sided formula with one numeric outcome on the left:
#'   `outcome ~ group` compares independent groups, and
#'   `outcome ~ condition | id` compares conditions measured in the same
#'   blocks (e.g., participants), with one row per block and condition
#' @param test kind of comparisons. `"yuen"` (the only kind so far): Yuen's
#'   *t* tests of trimmed means. Independent groups are compared as by
#'   [WRS2::lincon()], and conditions in the same blocks as by
#'   [WRS2::rmmcp()].
#' @param trim proportion of each end of the data trimmed, default .2 (20%
#'   trimmed means). It must be from 0 to less than .5.
#' @param p_adjust method that adjusts the *p*-values for multiple
#'   comparisons, one of [stats::p.adjust.methods]. The default, `"hochberg"`,
#'   is the method WRS2 uses. Use `"none"` for unadjusted *p*-values.
#' @param ci confidence level of the intervals, default .95
#' @inheritParams apa_htest
#' @details
#' For independent groups, each difference is the first group's trimmed mean
#' minus the second's, tested with Yuen's *t* test, which does not assume
#' equal variances (Yuen, 1974). The confidence intervals are those of
#' [WRS2::lincon()]: simultaneous intervals from the studentized maximum
#' modulus distribution, which hold for all the pairs at once. WRS2 computes
#' them by simulation when `ci` is not .95 or .99.
#'
#' For conditions measured in the same blocks, each difference is the
#' trimmed mean of the blocks' differences between the two conditions (the
#' first minus the second), tested with a one-sample trimmed-mean *t* test
#' of the differences, as [WRS2::rmmcp()] does. The confidence intervals are
#' those of [WRS2::rmmcp()], Bonferroni-adjusted for the number of pairs.
#' Only the blocks observed once in every condition are used, as in
#' `apa_htest(test = "rmanova")`.
#'
#' The *t* statistics and degrees of freedom, which WRS2 does not return, are
#' computed with the formulas WRS2 uses. *p*-values are adjusted with
#' [stats::p.adjust()] (WRS2 reports Hochberg's critical values for
#' conditions in the same blocks rather than adjusted *p*-values; the
#' decisions are nearly the same). When the degrees of freedom differ across
#' pairs, they are shown in a *df* column.
#' @references
#' Hochberg, Y. (1988). A sharper Bonferroni procedure for multiple tests of
#' significance. *Biometrika, 75*(4), 800--802. \doi{10.1093/biomet/75.4.800}
#'
#' Mair, P., & Wilcox, R. (2020). Robust statistical methods in R using the
#' WRS2 package. *Behavior Research Methods, 52*(2), 464--488.
#' \doi{10.3758/s13428-019-01246-w}
#'
#' Yuen, K. K. (1974). The two-sample trimmed *t* for unequal population
#' variances. *Biometrika, 61*(1), 165--170. \doi{10.1093/biomet/61.1.165}
#' @return An `apa7_tbl` (a tibble) with one row per pair. Use
#'   [apa_note()] for its note and [apa_flextable()] to display it.
#' @export
#' @examples
#' \donttest{
#' if (requireNamespace("WRS2", quietly = TRUE)) {
#'   d_tooth <- ToothGrowth
#'   d_tooth$dose <- factor(d_tooth$dose, labels = c("Low", "Medium", "High"))
#'   # Robust one-way analysis of variance, then pairwise comparisons
#'   apa_htest(d_tooth, len ~ dose, test = "t1way")
#'   apa_pairwise(d_tooth, len ~ dose)
#'
#'   # Conditions measured in the same participants
#'   d_rm <- data.frame(
#'     id = rep(1:8, times = 3),
#'     condition = factor(
#'       rep(c("Quiet", "Music", "Noise"), each = 8),
#'       levels = c("Quiet", "Music", "Noise")
#'     ),
#'     recall = c(
#'       12, 15, 11, 14, 13, 16, 12, 14,
#'       11, 16, 10, 12, 14, 13, 11, 13,
#'       9, 13, 8, 10, 10, 15, 9, 11
#'     )
#'   )
#'   apa_pairwise(d_rm, recall ~ condition | id) |>
#'     apa_note()
#' }
#' }
apa_pairwise <- function(
  data,
  formula,
  test = "yuen",
  trim = 0.2,
  p_adjust = "hochberg",
  ci = 0.95,
  format_variable_names = TRUE,
  labels = NULL,
  starred = NA,
  bolded = NA,
  column_formats = NULL
) {
  test <- rlang::arg_match(test, "yuen")
  if (!is.data.frame(data)) {
    cli::cli_abort("{.arg data} must be a data frame, not {.obj_type_friendly {data}}.")
  }
  if (!inherits(formula, "formula") || length(formula) != 3) {
    cli::cli_abort(c(
      "{.arg formula} must be a two-sided formula.",
      i = "For example, {.code score ~ group} or {.code score ~ condition | id}."
    ))
  }
  if (!is.numeric(trim) || length(trim) != 1 || is.na(trim) || trim < 0 || trim >= 0.5) {
    cli::cli_abort("{.arg trim} must be a proportion from 0 to less than .5.")
  }
  if (!is.numeric(ci) || length(ci) != 1 || is.na(ci) || ci <= 0 || ci >= 1) {
    cli::cli_abort("{.arg ci} must be a number between 0 and 1.")
  }
  if (!is.character(p_adjust) || length(p_adjust) != 1 || !(p_adjust %in% stats::p.adjust.methods)) {
    cli::cli_abort("{.arg p_adjust} must be one of {.or {.val {stats::p.adjust.methods}}}.")
  }
  rlang::check_installed("WRS2", reason = "for robust comparisons of trimmed means.")

  outcome <- all.vars(formula[[2]])
  if (length(outcome) != 1) {
    cli::cli_abort(c(
      "{.arg formula} must have one outcome on the left.",
      i = "Make one table per outcome."
    ))
  }
  rhs <- formula[[3]]
  block <- NULL
  if (is.call(rhs) && identical(rhs[[1]], as.name("|"))) {
    if (length(all.vars(rhs[[2]])) != 1 || length(all.vars(rhs[[3]])) != 1) {
      cli::cli_abort(c(
        "Conditions measured in the same blocks need one variable on each side of {.code |}.",
        i = "For example, {.code score ~ condition | id}."
      ))
    }
    block <- all.vars(rhs[[3]])
    rhs <- rhs[[2]]
  }
  predictor <- all.vars(rhs)
  if (length(predictor) != 1) {
    cli::cli_abort(c(
      "{.arg formula} must have one grouping variable on the right.",
      i = "For example, {.code score ~ group} or {.code score ~ condition | id}."
    ))
  }
  missing_vars <- setdiff(c(outcome, predictor, block), colnames(data))
  if (length(missing_vars) > 0) {
    cli::cli_abort("{.arg data} has no {cli::qty(missing_vars)} column{?s} {.val {missing_vars}}.")
  }
  user_call <- rlang::current_env()
  y <- data[[outcome]]
  check_numeric_outcome(y, outcome, "yuen", call = user_call)
  groups <- htest_groups(data[[predictor]], predictor, several = TRUE, call = user_call)

  if (is.null(column_formats)) {
    column_formats <- the$column_formats
  }
  labels <- resolve_labels(labels, column_formats, data = data)
  name_formatter <- \(v) {
    display_names(v, labels, format = format_variable_names, formatter = column_formats$Parameter@formatter)
  }

  d_b <- if (is.null(block)) {
    pairwise_yuen(y, data[[predictor]], groups, trim, ci)
  } else {
    complete <- htest_complete_blocks(
      y, data[[predictor]], data[[block]], groups, outcome, block,
      "Pairwise comparisons of conditions", user_call
    )
    pairwise_yuen_blocks(complete, groups, trim, ci)
  }
  d_b$p <- stats::p.adjust(d_b$p, method = p_adjust)
  pair <- d_b$pair
  d_b$pair <- NULL
  d_b <- tibble::add_column(d_b, Parameter = pair, .before = 1)

  cf <- column_formats
  if (is.null(cf$Estimate)) {
    est <- cf$M
    est@name <- "Estimate"
    est@header <- "Difference"
    est@latex <- "Difference"
    est@abbreviation <- character(0)
    cf$Estimate <- est
  }
  cf$Parameter@formatter <- \(x, ...) x

  same_df <- length(unique(round(d_b$df_error, 8))) == 1
  tbl <- format_apa_parameters(
    d_b,
    predictor_parameters = c("Parameter", "Estimate", "SE", "CI", "t", "df_error", "p"),
    starred = starred,
    bolded = bolded,
    column_formats = cf,
    t_with_df = same_df,
    note = list(
      # The sample size comes after the method sentences (NOTE-6)
      model_sentences = c(
        pairwise_note_sentences(
          outcome = name_formatter(outcome),
          predictor = name_formatter(predictor),
          block = if (!is.null(block)) name_formatter(block),
          trim = trim,
          p_adjust = p_adjust
        ),
        n_sentence(
          if (is.null(block)) sum(!is.na(y) & data[[predictor]] %in% groups) else length(unique(complete$block))
        )
      )
    )
  )
  colnames(tbl)[1] <- name_formatter(predictor)
  labels_formatted(tbl)
}

# Yuen's comparisons ----

#' Winsorized variance, as WRS2's winvar()
#' @keywords internal
#' @noRd
winsorized_var <- function(x, trim) {
  y <- sort(x)
  n <- length(y)
  g <- floor(trim * n)
  w <- pmin(pmax(x, y[g + 1]), y[n - g])
  stats::var(w)
}

#' Pairwise Yuen's t tests of independent groups, with the simultaneous
#' intervals of WRS2::lincon()
#' @returns tibble with `pair`, `Estimate`, `SE`, `CI`, `CI_low`, `CI_high`,
#'   `t`, `df_error`, and unadjusted `p`
#' @keywords internal
#' @noRd
pairwise_yuen <- function(y, x, groups, trim, ci) {
  ok <- !is.na(y) & !is.na(x) & x %in% groups
  g <- factor(as.character(x[ok]), levels = as.character(groups))
  y <- y[ok]
  xs <- split(y, g)
  stats_of <- function(v) {
    n <- length(v)
    h <- n - 2 * floor(trim * n)
    list(m = mean(v, trim = trim), w = (n - 1) * winsorized_var(v, trim) / (h * (h - 1)), h = h)
  }
  s <- lapply(xs, stats_of)
  pairs <- utils::combn(length(groups), 2)
  rows <- lapply(seq_len(ncol(pairs)), \(i) {
    j <- pairs[1, i]
    k <- pairs[2, i]
    se <- sqrt(s[[j]]$w + s[[k]]$w)
    diff <- s[[j]]$m - s[[k]]$m
    df <- (s[[j]]$w + s[[k]]$w)^2 / (s[[j]]$w^2 / (s[[j]]$h - 1) + s[[k]]$w^2 / (s[[k]]$h - 1))
    t <- diff / se
    tibble::tibble(
      pair = paste0(groups[j], " \u2212 ", groups[k]),
      Estimate = diff,
      SE = se,
      t = t,
      df_error = df,
      p = 2 * stats::pt(abs(t), df, lower.tail = FALSE)
    )
  })
  out <- dplyr::bind_rows(rows)
  # WRS2 uses tabled critical values only when alpha is exactly .05 or .01
  lc <- WRS2::lincon(y ~ g, data = data.frame(y = y, g = g), tr = trim, alpha = round(1 - ci, 10), method = "none")
  out$CI <- ci
  out$CI_low <- unname(lc$comp[, "ci.lower"])
  out$CI_high <- unname(lc$comp[, "ci.upper"])
  out
}

#' Pairwise trimmed-mean t tests of the differences between conditions in
#' the same blocks, with the Bonferroni-adjusted intervals of WRS2::rmmcp()
#' @param complete output of htest_complete_blocks()
#' @keywords internal
#' @noRd
pairwise_yuen_blocks <- function(complete, groups, trim, ci) {
  # Wide data, one column per condition, in the order of the groups
  ord <- order(complete$condition, complete$block)
  y <- complete$y[ord]
  condition <- complete$condition[ord]
  block <- complete$block[ord]
  wide <- vapply(levels(condition), \(cnd) {
    v <- y[condition == cnd]
    v[match(levels(droplevels(block)), as.character(block[condition == cnd]))]
  }, numeric(length(unique(block))))
  pairs <- utils::combn(length(groups), 2)
  rows <- lapply(seq_len(ncol(pairs)), \(i) {
    j <- pairs[1, i]
    k <- pairs[2, i]
    dv <- wide[, j] - wide[, k]
    n <- length(dv)
    se <- sqrt(winsorized_var(dv, trim)) / ((1 - 2 * trim) * sqrt(n))
    est <- mean(dv, trim = trim)
    df <- n - 2 * floor(trim * n) - 1
    t <- est / se
    tibble::tibble(
      pair = paste0(groups[j], " \u2212 ", groups[k]),
      Estimate = est,
      SE = se,
      t = t,
      df_error = df,
      p = 2 * stats::pt(abs(t), df, lower.tail = FALSE)
    )
  })
  out <- dplyr::bind_rows(rows)
  rm <- WRS2::rmmcp(y, condition, block, tr = trim, alpha = round(1 - ci, 10))
  out$CI <- ci
  out$CI_low <- unname(rm$comp[, "ci.lower"])
  out$CI_high <- unname(rm$comp[, "ci.upper"])
  out
}

# Note sentences ----

#' Note sentences of pairwise comparisons
#' @keywords internal
#' @noRd
pairwise_note_sentences <- function(outcome, predictor, block, trim, p_adjust) {
  trimmed <- paste0(trim_text(trim), " trimmed")
  c(
    if (is.null(block)) {
      c(
        paste0(
          "Values are differences between the ", trimmed, " means of ", outcome,
          " in the groups of ", predictor, " (the first group minus the second)."
        ),
        paste0(
          "Each pair of groups is compared with Yuen's *t* test, without assuming equal variances ",
          cite(c("yuenTwosampleTrimmedUnequal1974", "mairRobustStatisticalMethods2020")),
          "."
        ),
        "Confidence intervals are simultaneous intervals from the studentized maximum modulus distribution."
      )
    } else {
      c(
        paste0(
          "Values are ", trimmed, " means of the differences in ", outcome,
          " between the conditions of ", predictor, " within ", block,
          " (the first condition minus the second)."
        ),
        paste0(
          "Each difference is tested with a one-sample trimmed-mean *t* test ",
          cite("mairRobustStatisticalMethods2020"),
          ", using the levels of ", block, " observed in every condition."
        ),
        "Confidence intervals are Bonferroni-adjusted for the number of pairs."
      )
    },
    if (p_adjust == "none") {
      "*p*-values are not adjusted for multiple comparisons."
    } else {
      method <- p_adjust_names()[[p_adjust]]
      if (p_adjust == "hochberg") {
        method <- paste0(method, " ", cite("hochbergSharperBonferroniProcedure1988"))
      }
      paste0("*p*-values are adjusted for multiple comparisons with ", method, ".")
    }
  )
}
