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
#' @param effect_size effect size of each pair. `NULL` (default) or
#'   `"akp"`: the robust standardized difference *d*~R~ of Algina et al.
#'   (2005), with a percentile bootstrap confidence interval. `"none"` for
#'   no effect size.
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
#' The effect size *d*~R~ (Algina et al., 2005) rescales a difference in
#' trimmed means so that, for normal data, it estimates Cohen's *d*. For
#' independent groups, it is the difference in trimmed means divided by the
#' pooled winsorized standard deviation ([WRS2::akp.effect()], 200 bootstrap
#' samples). For conditions in the same blocks, it is the trimmed mean of the
#' differences divided by their winsorized standard deviation, as in
#' [WRS2::dep.effect()] (1,000 bootstrap samples). Its intervals are
#' percentile bootstrap intervals, not adjusted for multiple comparisons, so
#' set a seed (e.g., `set.seed(1)`) for reproducible values.
#'
#' The *t* statistics and degrees of freedom, which WRS2 does not return, are
#' computed with the formulas WRS2 uses. *p*-values are adjusted with
#' [stats::p.adjust()] (WRS2 reports Hochberg's critical values for
#' conditions in the same blocks rather than adjusted *p*-values; the
#' decisions are nearly the same). When the degrees of freedom differ across
#' pairs, they are shown in a *df* column.
#' @references
#' Algina, J., Keselman, H. J., & Penfield, R. D. (2005). An alternative to
#' Cohen's standardized mean difference effect size: A robust parameter and
#' confidence interval in the two independent groups case. *Psychological
#' Methods, 10*(3), 317--328. \doi{10.1037/1082-989X.10.3.317}
#'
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
#'   set.seed(1)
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
  effect_size = NULL,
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
  effect_size <- effect_size %||% "akp"
  if (!is.character(effect_size) || length(effect_size) != 1 || !(effect_size %in% c("akp", "none"))) {
    cli::cli_abort("{.arg effect_size} must be {.code NULL}, {.val akp}, or {.val none}.")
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
    pairwise_yuen(y, data[[predictor]], groups, trim, ci, effect_size)
  } else {
    complete <- htest_complete_blocks(
      y, data[[predictor]], data[[block]], groups, outcome, block,
      "Pairwise comparisons of conditions", user_call
    )
    pairwise_yuen_blocks(complete, groups, trim, ci, effect_size)
  }
  d_b$p <- stats::p.adjust(d_b$p, method = p_adjust)
  pair <- d_b$pair
  d_b$pair <- NULL
  d_b <- tibble::add_column(d_b, Parameter = pair, .before = 1)
  es <- d_b[intersect(c("AKP", "AKP_CI_low", "AKP_CI_high"), colnames(d_b))]
  d_b <- d_b[setdiff(colnames(d_b), colnames(es))]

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
          p_adjust = p_adjust,
          effect_size = effect_size
        ),
        n_sentence(
          if (is.null(block)) sum(!is.na(y) & data[[predictor]] %in% groups) else length(unique(complete$block))
        )
      )
    )
  )
  colnames(tbl)[1] <- name_formatter(predictor)
  if (effect_size == "akp") {
    tbl <- add_pairwise_effect_sizes(tbl, es, ci, cf)
  }
  labels_formatted(tbl)
}

#' Effect-size columns after the confidence interval of the difference, as
#' in apa_contrasts(), with the symbol defined in the note
#' @keywords internal
#' @noRd
add_pairwise_effect_sizes <- function(tbl, es, ci, column_formats) {
  record <- attr(tbl, "apa_note", exact = TRUE)
  akp <- column_formats$AKP
  d_header <- akp@header
  ci_header <- paste0(round(ci * 100), "% CI for ", d_header)
  tbl[[d_header]] <- akp@formatter(es$AKP)
  # A bootstrap sample whose winsorized differences do not vary (e.g., with
  # few blocks) has an infinite effect size, and so may an interval limit
  no_ci <- !is.finite(es$AKP_CI_low) | !is.finite(es$AKP_CI_high)
  finite <- \(x) ifelse(no_ci, NA_real_, x)
  tbl[[ci_header]] <- ci_md(
    align_chr(finite(es$AKP_CI_low), accuracy = the$accuracy),
    align_chr(finite(es$AKP_CI_high), accuracy = the$accuracy),
    missing = no_ci
  )
  if (any(no_ci)) {
    record$model_sentences <- append(
      record$model_sentences,
      paste0(
        if (all(no_ci)) "The intervals of " else "Some intervals of ", d_header,
        " are not shown because bootstrap samples whose winsorized differences did not vary gave infinite values (too few blocks for the trimming)."
      ),
      after = length(record$model_sentences) - 1
    )
  }
  before <- grep("CI$", colnames(tbl), value = TRUE)[1]
  tbl <- dplyr::relocate(tbl, dplyr::all_of(c(d_header, ci_header)), .after = dplyr::all_of(before))
  record$abbreviations <- combine_abbreviations(
    record$abbreviations,
    stats::setNames(akp@abbreviation, d_header)
  )
  attr(tbl, "apa_note") <- record
  tbl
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
pairwise_yuen <- function(y, x, groups, trim, ci, effect_size = "none") {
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
  if (effect_size == "akp") {
    es <- lapply(seq_len(ncol(pairs)), \(i) {
      two <- groups[pairs[, i]]
      keep <- g %in% two
      d <- data.frame(y = y[keep], g = factor(as.character(g[keep]), levels = as.character(two)))
      a <- WRS2::akp.effect(y ~ g, data = d, tr = trim, alpha = round(1 - ci, 10))
      tibble::tibble(AKP = a$AKPeffect, AKP_CI_low = a$AKPci[1], AKP_CI_high = a$AKPci[2])
    })
    out <- dplyr::bind_cols(out, dplyr::bind_rows(es))
  }
  out
}

#' Pairwise trimmed-mean t tests of the differences between conditions in
#' the same blocks, with the Bonferroni-adjusted intervals of WRS2::rmmcp()
#' @param complete output of htest_complete_blocks()
#' @keywords internal
#' @noRd
pairwise_yuen_blocks <- function(complete, groups, trim, ci, effect_size = "none") {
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
    akp <- if (effect_size == "akp") akp_dependent_ci(dv, trim, ci)
    tibble::tibble(
      pair = paste0(groups[j], " \u2212 ", groups[k]),
      AKP = akp$estimate,
      AKP_CI_low = akp$ci[1],
      AKP_CI_high = akp$ci[2],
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

#' AKP's robust standardized difference of paired data: the trimmed mean
#' of the differences divided by their winsorized standard deviation,
#' rescaled to estimate the standard deviation of normal data (WRS2's
#' D.akp.effect(), which is not exported)
#' @keywords internal
#' @noRd
akp_dependent <- function(dv, trim) {
  rescale <- 1
  if (trim > 0) {
    # The variance of a standard normal winsorized at its trim quantiles
    a <- stats::qnorm(trim)
    b <- stats::qnorm(1 - trim)
    inner <- (stats::pnorm(b) - b * stats::dnorm(b)) - (stats::pnorm(a) - a * stats::dnorm(a))
    rescale <- sqrt(inner + 2 * a^2 * trim)
  }
  rescale * mean(dv, trim = trim) / sqrt(winsorized_var(dv, trim))
}

#' AKP's paired effect size with a percentile bootstrap interval (WRS2's
#' D.akp.effect.ci(), 1,000 samples)
#' @keywords internal
#' @noRd
akp_dependent_ci <- function(dv, trim, ci, nboot = 1000) {
  boot <- sort(vapply(seq_len(nboot), \(i) akp_dependent(sample(dv, replace = TRUE), trim), numeric(1)))
  low <- round(((1 - ci) / 2) * nboot)
  list(estimate = akp_dependent(dv, trim), ci = c(boot[low + 1], boot[nboot - low]))
}

# Note sentences ----

#' Note sentences of pairwise comparisons
#' @keywords internal
#' @noRd
pairwise_note_sentences <- function(outcome, predictor, block, trim, p_adjust, effect_size = "none") {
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
    if (effect_size == "akp") {
      paste0(
        "*d*~R~ is the robust standardized difference of ",
        cite("alginaAlternativeCohensStandardized2005", narrative = TRUE),
        if (is.null(block)) {
          ": the difference in trimmed means divided by the pooled winsorized standard deviation"
        } else {
          ": the trimmed mean of the differences divided by their winsorized standard deviation"
        },
        ", rescaled to estimate Cohen's *d* for normal data, with a percentile bootstrap confidence interval that is not adjusted for multiple comparisons."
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
