# Pairwise comparisons ----

#' APA-style table of pairwise comparisons
#'
#' Compares every pair of groups (or of conditions measured in the same
#' blocks) on one or more outcomes and makes a table with one row per pair: the
#' difference and its confidence interval, the test, the *p*-value adjusted
#' for multiple comparisons, and an effect size. These are the post hoc
#' tests that follow an omnibus test of three or more groups in
#' [apa_htest()]: *t* tests after a one-way analysis of variance
#' (`test = "oneway"`), Wilcoxon tests after a Kruskal–Wallis or Friedman
#' test (`test = "kruskal"` or `"friedman"`), Dunn's tests after a
#' Kruskal–Wallis test, and Yuen's tests of trimmed
#' means after a robust analysis of variance (`test = "t1way"` or
#' `"rmanova"`).
#'
#' @param data data frame with the variables in `formula`
#' @param formula two-sided formula with numeric outcomes on the left:
#'   `outcome ~ group` compares independent groups, and
#'   `outcome ~ condition | id` compares conditions measured in the same
#'   blocks (e.g., participants), with one row per block and condition.
#'   Several outcomes (`y1 + y2 ~ group`) each get a heading row with their
#'   pairs below, and their *p*-values are adjusted within each outcome.
#'   Variables can be computed in the formula (e.g., `log(y) ~ group`).
#' @param test kind of comparisons:
#'   * `"t"` (default): *t* tests of means, Welch's tests unless
#'     `var_equal = TRUE`, or paired *t* tests of conditions in the same
#'     blocks
#'   * `"wilcoxon"`: Wilcoxon rank-sum tests, or Wilcoxon signed-rank tests
#'     of conditions in the same blocks
#'   * `"yuen"`: Yuen's *t* tests of trimmed means, as in [WRS2::lincon()]
#'     for independent groups and [WRS2::rmmcp()] for conditions in the same
#'     blocks (requires WRS2)
#'   * `"dunn"`: Dunn's tests of the mean ranks of independent groups,
#'     ranking all the groups together, as the Kruskal–Wallis test does
#'     (Dunn, 1964)
#' @param effect_size effect size of each pair, or `"none"`. `NULL`
#'   (default) gives the first choice for the test:
#'   * `"t"`: `"cohens_d"` or `"hedges_g"` for independent groups; for
#'     conditions in the same blocks, `"d_av"` (default), `"d_z"`, `"d_rm"`,
#'     or their small-sample corrections `"g_av"`, `"g_z"`, `"g_rm"`, as in
#'     [apa_htest()]
#'   * `"wilcoxon"` and `"dunn"`: `"rank_biserial"`, the rank-biserial
#'     correlation
#'   * `"yuen"`: `"akp"`, the robust standardized difference *d*~R~ of
#'     Algina et al. (2005), with a percentile bootstrap confidence interval
#' @param var_equal if `TRUE`, independent groups are compared with
#'   Student's *t* tests, and Cohen's *d* uses the pooled standard deviation.
#'   If `FALSE` (default), Welch's *t* tests are used, and Cohen's *d* uses
#'   the average of the two groups' variances. Used only by `test = "t"`.
#' @param trim proportion of each end of the data trimmed, default .2 (20%
#'   trimmed means). It must be from 0 to less than .5. Used only by
#'   `test = "yuen"`.
#' @param p_adjust method that adjusts the *p*-values for multiple
#'   comparisons, one of [stats::p.adjust.methods]. The default, `"hochberg"`,
#'   is the method WRS2 uses. Use `"none"` for unadjusted *p*-values.
#' @param ci confidence level of the intervals, default .95
#' @inheritParams apa_htest
#' @details
#' Each row compares two groups, and differences are the first group minus
#' the second. With `outcome ~ condition | id`, only the blocks observed once
#' in every condition are used, as in `apa_htest(test = "friedman")`, so
#' every pair is compared on the same blocks.
#'
#' For *t* tests, the confidence intervals of the differences and the effect
#' sizes are not adjusted for multiple comparisons; only the *p*-values are.
#' Wilcoxon tests have no difference column: each row shows the test
#' statistic (*W* for independent groups, *V* for conditions in the same
#' blocks), its *p*-value, and the rank-biserial correlation.
#'
#' Dunn's tests rank all the observations together, once, and compare the
#' mean ranks of each pair of groups with a *z* test whose standard error
#' is corrected for ties (Dunn, 1964). Unlike Wilcoxon rank-sum tests, which
#' rank each pair's observations separately, they use the ranks on which
#' the Kruskal–Wallis test is based. Each row shows *z* (positive when the
#' first group has the higher mean rank), its *p*-value, and the
#' rank-biserial correlation of the two groups. Dunn's tests compare
#' independent groups only; for conditions in the same blocks, use
#' `test = "wilcoxon"`.
#'
#' For Yuen's tests of independent groups, each difference is the first group's trimmed mean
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
#' Dunn, O. J. (1964). Multiple comparisons using rank sums.
#' *Technometrics, 6*(3), 241--252. \doi{10.1080/00401706.1964.10490181}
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
#' if (requireNamespace("WRS2", quietly = TRUE) && requireNamespace("effectsize", quietly = TRUE)) {
#'   d_tooth <- ToothGrowth
#'   d_tooth$dose <- factor(d_tooth$dose, labels = c("Low", "Medium", "High"))
#'   # Welch's one-way analysis of variance, then Welch's t tests
#'   apa_htest(d_tooth, len ~ dose, test = "oneway")
#'   apa_pairwise(d_tooth, len ~ dose)
#'
#'   # Kruskal-Wallis test, then Wilcoxon rank-sum tests
#'   apa_pairwise(d_tooth, len ~ dose, test = "wilcoxon", p_adjust = "holm")
#'
#'   # Kruskal-Wallis test, then Dunn's tests
#'   apa_htest(d_tooth, len ~ dose, test = "kruskal")
#'   apa_pairwise(d_tooth, len ~ dose, test = "dunn")
#'
#'   # Robust one-way analysis of variance, then Yuen's tests
#'   set.seed(1)
#'   apa_htest(d_tooth, len ~ dose, test = "t1way")
#'   apa_pairwise(d_tooth, len ~ dose, test = "yuen")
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
#'   apa_pairwise(d_rm, recall ~ condition | id, test = "wilcoxon")
#' }
#' }
apa_pairwise <- function(
  data,
  formula,
  test = c("t", "wilcoxon", "yuen", "dunn"),
  effect_size = NULL,
  ci = getOption("apa7.ci", .95),
  var_equal = FALSE,
  trim = 0.2,
  p_adjust = "hochberg",
  format_variable_names = TRUE,
  labels = NULL,
  starred = NA,
  bolded = NA,
  column_formats = NULL
) {
  test <- rlang::arg_match(test)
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
  if (!rlang::is_bool(var_equal)) {
    cli::cli_abort("{.arg var_equal} must be {.code TRUE} or {.code FALSE}.")
  }
  if (!is.character(p_adjust) || length(p_adjust) != 1 || !(p_adjust %in% stats::p.adjust.methods)) {
    cli::cli_abort("{.arg p_adjust} must be one of {.or {.val {stats::p.adjust.methods}}}.")
  }

  # Terms such as log(y) become columns
  computed <- formula_columns(data, formula)
  data <- computed$data
  formula <- computed$formula
  outcomes <- htest_outcomes(formula[[2]])
  if (is.list(outcomes)) {
    cli::cli_abort(c(
      "{.fn Pair} terms are not used by {.fn apa_pairwise}.",
      i = "Compare conditions in the same blocks with long data, as in {.code score ~ condition | id}."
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
  missing_vars <- setdiff(c(outcomes, predictor, block), colnames(data))
  if (length(missing_vars) > 0) {
    cli::cli_abort("{.arg data} has no {cli::qty(missing_vars)} column{?s} {.val {missing_vars}}.")
  }
  user_call <- rlang::current_env()
  paired <- !is.null(block)
  if (paired && test == "dunn") {
    cli::cli_abort(c(
      "Dunn's tests compare independent groups, not conditions in the same blocks.",
      i = "Use {.code test = \"wilcoxon\"} for Wilcoxon signed-rank tests of each pair of conditions."
    ))
  }
  effect_size <- pairwise_effect_size(test, effect_size, paired, call = user_call)
  if (test == "yuen") {
    rlang::check_installed("WRS2", reason = "for robust comparisons of trimmed means.")
  }
  if (effect_size != "none" && test != "yuen") {
    rlang::check_installed("effectsize", reason = "for the effect size of each pair.")
  }
  for (outcome in outcomes) {
    check_numeric_outcome(data[[outcome]], outcome, test, call = user_call)
  }
  groups <- htest_groups(data[[predictor]], predictor, several = TRUE, call = user_call)

  if (is.null(column_formats)) {
    column_formats <- the$column_formats
  }
  labels <- resolve_labels(labels, column_formats, data = data)
  name_formatter <- \(v) {
    display_names(
      v,
      labels,
      format = format_variable_names,
      formatter = column_formats$Parameter@formatter,
      terms = computed$terms
    )
  }

  # The comparisons of each outcome, with p-values adjusted within it
  compare <- function(outcome) {
    y <- data[[outcome]]
    if (paired) {
      complete <- htest_complete_blocks(
        y, data[[predictor]], data[[block]], groups, outcome, block,
        "Pairwise comparisons of conditions", user_call
      )
      n <- length(unique(complete$block))
      d <- switch(
        test,
        t = pairwise_t_blocks(complete, groups, ci, effect_size),
        wilcoxon = pairwise_wilcoxon_blocks(complete, groups, ci, effect_size),
        yuen = pairwise_yuen_blocks(complete, groups, trim, ci, effect_size)
      )
    } else {
      n <- sum(!is.na(y) & data[[predictor]] %in% groups)
      d <- switch(
        test,
        t = pairwise_t(y, data[[predictor]], groups, var_equal, ci, effect_size),
        wilcoxon = pairwise_wilcoxon(y, data[[predictor]], groups, ci, effect_size),
        yuen = pairwise_yuen(y, data[[predictor]], groups, trim, ci, effect_size),
        dunn = pairwise_dunn(y, data[[predictor]], groups, ci, effect_size)
      )
    }
    d$p <- stats::p.adjust(d$p, method = p_adjust)
    pair <- d$pair
    d$pair <- NULL
    list(d = tibble::add_column(d, Parameter = pair, .before = 1), n = n)
  }
  results <- lapply(outcomes, \(outcome) {
    with_outcome_name(compare(outcome), outcome, data[[outcome]], data[[predictor]], call = user_call)
  })
  n_by_outcome <- vapply(results, \(r) r$n, numeric(1))
  outcome_labels <- name_formatter(outcomes)
  several <- length(outcomes) > 1
  if (several) {
    # Each outcome under a heading row, with its pairs indented (as mlm)
    d_b <- dplyr::bind_rows(lapply(seq_along(results), \(i) {
      d <- results[[i]]$d
      d$Parameter <- paste0("\u2003", d$Parameter)
      dplyr::bind_rows(tibble::tibble(Parameter = outcome_labels[i]), d)
    }))
    heading <- !startsWith(d_b$Parameter, "\u2003")
  } else {
    d_b <- results[[1]]$d
    heading <- rep(FALSE, nrow(d_b))
  }
  es <- d_b[intersect(c("ES", "ES_CI_low", "ES_CI_high"), colnames(d_b))]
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

  es_col <- pairwise_es_column(effect_size)
  es_header <- if (!is.null(es_col)) {
    if (is.null(cf[[es_col]])) es_col else cf[[es_col]]@header
  }
  stat_col <- intersect(c("t", "W", "V", "z"), colnames(d_b))
  same_df <- "df_error" %in% colnames(d_b) && length(unique(round(stats::na.omit(d_b$df_error), 8))) == 1
  tbl <- format_apa_parameters(
    d_b,
    predictor_parameters = c(
      "Parameter",
      intersect(c("Estimate", "SE", "CI"), colnames(d_b)),
      stat_col,
      intersect("df_error", colnames(d_b)),
      "p"
    ),
    starred = starred,
    bolded = bolded,
    column_formats = cf,
    t_with_df = same_df,
    note = list(
      # The sample size comes after the method sentences (NOTE-6)
      model_sentences = c(
        pairwise_note_sentences(
          test = test,
          outcome = and_list(outcome_labels),
          predictor = name_formatter(predictor),
          block = if (paired) name_formatter(block),
          trim = trim,
          var_equal = var_equal,
          p_adjust = p_adjust,
          es_col = es_col,
          es_header = es_header,
          several = several
        ),
        pairwise_n_sentence(n_by_outcome, outcome_labels)
      )
    ),
    text = list(
      kind = "estimates",
      heading = if (several) outcome_labels[cumsum(heading)],
      heading_names = if (several) outcomes[cumsum(heading)]
    )
  )
  # (An underscore would start another row of headers, TAB-1)
  colnames(tbl)[1] <- gsub("_", " ", name_formatter(predictor), fixed = TRUE)
  if (!is.null(es_col)) {
    tbl <- add_pairwise_effect_sizes(tbl, es, es_col, ci, cf, heading)
  }
  labels_formatted(tbl)
}

#' Check and resolve the effect_size argument of apa_pairwise()
#'
#' The choices of t and Wilcoxon tests are those of apa_htest() (ARG-2);
#' Dunn's tests have those of Wilcoxon tests.
#' @keywords internal
#' @noRd
pairwise_effect_size <- function(test, effect_size, paired, call = rlang::caller_env()) {
  if (test == "dunn") {
    return(htest_effect_size("wilcoxon", effect_size, paired = paired, call = call))
  }
  if (test != "yuen") {
    return(htest_effect_size(test, effect_size, paired = paired, call = call))
  }
  effect_size <- effect_size %||% "akp"
  if (!is.character(effect_size) || length(effect_size) != 1 || !(effect_size %in% c("akp", "none"))) {
    cli::cli_abort(
      "For {.code test = \"yuen\"}, {.arg effect_size} must be {.code NULL}, {.val akp}, or {.val none}.",
      call = call
    )
  }
  effect_size
}

#' Column format name of a resolved effect size, or NULL for none
#' @keywords internal
#' @noRd
pairwise_es_column <- function(effect_size) {
  switch(
    effect_size,
    none = NULL,
    akp = "AKP",
    cohens_d = "Cohens_d",
    hedges_g = "Hedges_g",
    rank_biserial = "r_rank_biserial",
    effect_size
  )
}

#' Effect-size columns after the confidence interval of the difference (or
#' after the p-value of Wilcoxon tests), with the symbol defined in the note
#' @keywords internal
#' @noRd
add_pairwise_effect_sizes <- function(tbl, es, es_col, ci, column_formats, heading = rep(FALSE, nrow(tbl))) {
  record <- attr(tbl, "apa_note", exact = TRUE)
  es_format <- column_formats[[es_col]]
  d_header <- if (is.null(es_format)) es_col else es_format@header
  ci_header <- paste0(round(ci * 100, 2), "% CI for ", d_header)
  bounded <- es_col %in% htest_bounded_es
  number <- \(x) align_chr(x, accuracy = the$accuracy, trim_leading_zeros = bounded, format_integers = bounded)
  tbl[[d_header]] <- if (bounded || is.null(es_format)) number(es$ES) else es_format@formatter(es$ES)
  tbl[[d_header]][heading] <- ""
  # A bootstrap sample whose winsorized differences do not vary (e.g., with
  # few blocks) has an infinite effect size, and so may an interval limit
  no_ci <- !heading & (!is.finite(es$ES_CI_low) | !is.finite(es$ES_CI_high))
  blank <- heading | no_ci
  finite <- \(x) ifelse(blank, NA_real_, x)
  tbl[[ci_header]] <- ci_md(number(finite(es$ES_CI_low)), number(finite(es$ES_CI_high)), missing = blank)
  if (any(no_ci) && es_col == "AKP") {
    record$model_sentences <- append(
      record$model_sentences,
      paste0(
        if (all(no_ci)) "The intervals of " else "Some intervals of ", d_header,
        " are not shown because bootstrap samples whose winsorized differences did not vary gave infinite values (too few blocks for the trimming)."
      ),
      after = length(record$model_sentences) - 1
    )
  }
  attr(tbl, "apa7_text") <- text_effect_size(
    attr(tbl, "apa7_text", exact = TRUE),
    tbl[[d_header]],
    tbl[[ci_header]],
    ci,
    d_header,
    es_col
  )
  before <- grep("CI$", colnames(tbl), value = TRUE)[1]
  if (is.na(before)) {
    before <- colnames(tbl)[ncol(tbl) - 2]
  }
  tbl <- dplyr::relocate(tbl, dplyr::all_of(c(d_header, ci_header)), .after = dplyr::all_of(before))
  if (!is.null(es_format) && length(es_format@abbreviation) > 0) {
    record$abbreviations <- combine_abbreviations(
      record$abbreviations,
      stats::setNames(es_format@abbreviation, d_header)
    )
  }
  attr(tbl, "apa_note") <- record
  tbl
}

#' Sample size of each outcome: one N when they are the same
#' @keywords internal
#' @noRd
pairwise_n_sentence <- function(n, labels) {
  if (length(unique(n)) == 1) {
    return(n_sentence(n[1]))
  }
  paste0("*N* = ", and_list(paste0(format(n, big.mark = ",", trim = TRUE), " for ", labels)), ".")
}

# Comparisons of means and ranks ----

#' Pairs of groups, as columns of indices
#' @keywords internal
#' @noRd
pairwise_pairs <- function(groups) {
  utils::combn(length(groups), 2)
}

#' Label of a pair, first minus second
#' @keywords internal
#' @noRd
pairwise_label <- function(groups, j, k) {
  paste0(groups[j], " \u2212 ", groups[k])
}

#' Observations of each group, in the order of the groups
#' @keywords internal
#' @noRd
pairwise_split <- function(y, x, groups) {
  ok <- !is.na(y) & !is.na(x) & x %in% groups
  split(y[ok], factor(as.character(x[ok]), levels = as.character(groups)))
}

#' One row per condition's values, one column per condition, in the order
#' of the groups, from the output of htest_complete_blocks()
#' @keywords internal
#' @noRd
pairwise_wide <- function(complete) {
  ord <- order(complete$condition, complete$block)
  y <- complete$y[ord]
  condition <- complete$condition[ord]
  block <- complete$block[ord]
  vapply(levels(condition), \(cnd) {
    v <- y[condition == cnd]
    v[match(levels(droplevels(block)), as.character(block[condition == cnd]))]
  }, numeric(length(unique(block))))
}

#' Effect size and its interval as ES columns
#' @keywords internal
#' @noRd
pairwise_es_row <- function(es) {
  tibble::tibble(ES = es[[1]][1], ES_CI_low = es$CI_low[1], ES_CI_high = es$CI_high[1])
}

#' Pairwise t tests of independent groups (Welch's unless var_equal)
#' @keywords internal
#' @noRd
pairwise_t <- function(y, x, groups, var_equal, ci, effect_size) {
  xs <- pairwise_split(y, x, groups)
  pairs <- pairwise_pairs(groups)
  es_fun <- switch(effect_size, cohens_d = effectsize::cohens_d, hedges_g = effectsize::hedges_g, NULL)
  dplyr::bind_rows(lapply(seq_len(ncol(pairs)), \(i) {
    a <- xs[[pairs[1, i]]]
    b <- xs[[pairs[2, i]]]
    tt <- stats::t.test(a, b, var.equal = var_equal, conf.level = ci)
    row <- tibble::tibble(
      pair = pairwise_label(groups, pairs[1, i], pairs[2, i]),
      Estimate = mean(a) - mean(b),
      SE = unname(tt$stderr),
      CI = ci,
      CI_low = tt$conf.int[1],
      CI_high = tt$conf.int[2],
      t = unname(tt$statistic),
      df_error = unname(tt$parameter),
      p = tt$p.value
    )
    if (!is.null(es_fun)) {
      row <- dplyr::bind_cols(row, pairwise_es_row(htest_es(es_fun, a, b, pooled_sd = var_equal, ci = ci)))
    }
    row
  }))
}

#' Pairwise paired t tests of conditions in the same blocks
#' @keywords internal
#' @noRd
pairwise_t_blocks <- function(complete, groups, ci, effect_size) {
  wide <- pairwise_wide(complete)
  pairs <- pairwise_pairs(groups)
  dplyr::bind_rows(lapply(seq_len(ncol(pairs)), \(i) {
    a <- wide[, pairs[1, i]]
    b <- wide[, pairs[2, i]]
    tt <- stats::t.test(a, b, paired = TRUE, conf.level = ci)
    row <- tibble::tibble(
      pair = pairwise_label(groups, pairs[1, i], pairs[2, i]),
      Estimate = mean(a - b),
      SE = unname(tt$stderr),
      CI = ci,
      CI_low = tt$conf.int[1],
      CI_high = tt$conf.int[2],
      t = unname(tt$statistic),
      df_error = unname(tt$parameter),
      p = tt$p.value
    )
    if (effect_size != "none") {
      es <- htest_es(
        effectsize::repeated_measures_d,
        a,
        b,
        method = sub("^[dg]_", "", effect_size),
        adjust = startsWith(effect_size, "g_"),
        ci = ci
      )
      row <- dplyr::bind_cols(row, pairwise_es_row(es))
    }
    row
  }))
}

#' Pairwise Wilcoxon rank-sum tests of independent groups
#' @keywords internal
#' @noRd
pairwise_wilcoxon <- function(y, x, groups, ci, effect_size) {
  xs <- pairwise_split(y, x, groups)
  pairs <- pairwise_pairs(groups)
  dplyr::bind_rows(lapply(seq_len(ncol(pairs)), \(i) {
    a <- xs[[pairs[1, i]]]
    b <- xs[[pairs[2, i]]]
    wt <- stats::wilcox.test(a, b)
    row <- tibble::tibble(
      pair = pairwise_label(groups, pairs[1, i], pairs[2, i]),
      W = unname(wt$statistic),
      p = wt$p.value
    )
    if (effect_size != "none") {
      row <- dplyr::bind_cols(row, pairwise_es_row(htest_es(effectsize::rank_biserial, a, b, ci = ci)))
    }
    row
  }))
}

#' Pairwise Wilcoxon signed-rank tests of conditions in the same blocks
#' @keywords internal
#' @noRd
pairwise_wilcoxon_blocks <- function(complete, groups, ci, effect_size) {
  wide <- pairwise_wide(complete)
  pairs <- pairwise_pairs(groups)
  dplyr::bind_rows(lapply(seq_len(ncol(pairs)), \(i) {
    a <- wide[, pairs[1, i]]
    b <- wide[, pairs[2, i]]
    wt <- stats::wilcox.test(a, b, paired = TRUE)
    row <- tibble::tibble(
      pair = pairwise_label(groups, pairs[1, i], pairs[2, i]),
      V = unname(wt$statistic),
      p = wt$p.value
    )
    if (effect_size != "none") {
      es <- htest_es(effectsize::rank_biserial, a, b, paired = TRUE, ci = ci)
      row <- dplyr::bind_cols(row, pairwise_es_row(es))
    }
    row
  }))
}

#' Dunn's tests of the mean ranks of independent groups, with all the
#' groups ranked together and the standard error corrected for ties
#' @keywords internal
#' @noRd
pairwise_dunn <- function(y, x, groups, ci, effect_size) {
  xs <- pairwise_split(y, x, groups)
  n <- lengths(xs)
  big_n <- sum(n)
  ranks <- split(rank(unlist(xs, use.names = FALSE)), rep(seq_along(xs), n))
  mean_rank <- vapply(ranks, mean, numeric(1))
  ties <- table(unlist(xs, use.names = FALSE))
  variance <- big_n * (big_n + 1) / 12 - sum(ties^3 - ties) / (12 * (big_n - 1))
  pairs <- pairwise_pairs(groups)
  dplyr::bind_rows(lapply(seq_len(ncol(pairs)), \(i) {
    j <- pairs[1, i]
    k <- pairs[2, i]
    z <- (mean_rank[j] - mean_rank[k]) / sqrt(variance * (1 / n[j] + 1 / n[k]))
    row <- tibble::tibble(
      pair = pairwise_label(groups, j, k),
      z = unname(z),
      p = 2 * stats::pnorm(abs(unname(z)), lower.tail = FALSE)
    )
    if (effect_size != "none") {
      row <- dplyr::bind_cols(row, pairwise_es_row(htest_es(effectsize::rank_biserial, xs[[j]], xs[[k]], ci = ci)))
    }
    row
  }))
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
      tibble::tibble(ES = a$AKPeffect, ES_CI_low = a$AKPci[1], ES_CI_high = a$AKPci[2])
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
  wide <- pairwise_wide(complete)
  # rmmcp() takes the long data, sorted by condition and then block
  ord <- order(complete$condition, complete$block)
  y <- complete$y[ord]
  condition <- complete$condition[ord]
  block <- complete$block[ord]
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
      ES = akp$estimate,
      ES_CI_low = akp$ci[1],
      ES_CI_high = akp$ci[2],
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
pairwise_note_sentences <- function(test, outcome, predictor, block, trim, var_equal, p_adjust, es_col = NULL, es_header = NULL, several = FALSE) {
  paired <- !is.null(block)
  using_blocks <- if (paired) paste0(", using the levels of ", block, " observed in every condition")
  trimmed <- paste0(trim_text(trim), " trimmed")
  method <- switch(
    test,
    t = if (!paired) {
      c(
        paste0(
          "Values are differences between the means of ", outcome,
          " in the groups of ", predictor, " (the first group minus the second)."
        ),
        if (var_equal) {
          "Each pair of groups is compared with Student's *t* test."
        } else {
          "Each pair of groups is compared with Welch's *t* test."
        },
        "Confidence intervals are not adjusted for multiple comparisons."
      )
    } else {
      c(
        paste0(
          "Values are mean differences in ", outcome, " between the conditions of ",
          predictor, " within ", block, " (the first condition minus the second)."
        ),
        paste0("Each difference is tested with a paired *t* test", using_blocks, "."),
        "Confidence intervals are not adjusted for multiple comparisons."
      )
    },
    wilcoxon = c(
      if (!paired) {
        paste0("Each pair of groups of ", predictor, " is compared on ", outcome, " with a Wilcoxon rank-sum test.")
      } else {
        paste0(
          "Each pair of conditions of ", predictor, " is compared on ", outcome,
          " with a Wilcoxon signed-rank test", using_blocks, "."
        )
      },
      if (!is.null(es_header)) {
        paste0("Confidence intervals for ", es_header, " are not adjusted for multiple comparisons.")
      }
    ),
    dunn = c(
      paste0(
        "Each pair of groups of ", predictor, " is compared on the mean ranks of ", outcome,
        " with Dunn's test ", cite("dunnMultipleComparisonsUsing1964"),
        ", which ranks all the groups together, with the standard error corrected for ties."
      ),
      "Positive *z* values mean that the first group has the higher mean rank.",
      if (!is.null(es_header)) {
        paste0(es_header, " uses only the two groups' observations, and its confidence intervals are not adjusted for multiple comparisons.")
      }
    ),
    yuen = if (!paired) {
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
          using_blocks, "."
        ),
        "Confidence intervals are Bonferroni-adjusted for the number of pairs."
      )
    }
  )
  es_sentence <- if (is.null(es_col)) {
    NULL
  } else if (es_col == "AKP") {
    paste0(
      es_header, " is the robust standardized difference",
      cite("alginaAlternativeCohensStandardized2005", narrative = TRUE, before = " of "),
      if (!paired) {
        ": the difference in trimmed means divided by the pooled winsorized standard deviation"
      } else {
        ": the trimmed mean of the differences divided by their winsorized standard deviation"
      },
      ", rescaled to estimate Cohen's *d* for normal data, with a percentile bootstrap confidence interval that is not adjusted for multiple comparisons."
    )
  } else if (es_col %in% c("Cohens_d", "Hedges_g")) {
    paste0(
      es_header,
      if (var_equal) " uses the pooled standard deviation." else " uses the average of the two groups' variances."
    )
  } else if (es_col %in% htest_paired_es) {
    how <- switch(
      sub("^[dg]_", "", es_col),
      av = " divides the mean difference by the average of the two conditions' standard deviations",
      z = " divides the mean difference by the standard deviation of the differences",
      rm = " divides the mean difference by the standard deviation of the differences, corrected for the correlation between the conditions"
    )
    paste0(
      es_header, how,
      if (startsWith(es_col, "g_")) ", with a small-sample correction",
      " ", cite("lakensCalculatingReportingEffect2013"), "."
    )
  }
  c(
    method,
    es_sentence,
    if (p_adjust == "none") {
      "*p*-values are not adjusted for multiple comparisons."
    } else {
      adjust <- p_adjust_names()[[p_adjust]]
      if (p_adjust == "hochberg") {
        adjust <- paste0(adjust, " ", cite("hochbergSharperBonferroniProcedure1988"))
      }
      paste0(
        "*p*-values are adjusted for multiple comparisons with ", adjust,
        if (several) " within each outcome",
        "."
      )
    }
  )
}
