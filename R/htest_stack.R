# Tables of different kinds of hypothesis tests ----

#' Short names of the kinds of tests, for the Test column of stacked tables
#' @keywords internal
#' @noRd
htest_stack_test_labels <- c(
  t_welch = "Welch's *t*",
  t_student = "Student's *t*",
  t_one = "One-sample *t*",
  t_paired = "Paired *t*",
  wilcoxon_ranksum = "Wilcoxon *W*",
  wilcoxon_signed = "Wilcoxon *V*",
  cor_pearson = "Pearson's *r*",
  cor_spearman = "Spearman's *&rho;*",
  cor_kendall = "Kendall's *&tau;*",
  chisq_independence = "*&chi;*^2^",
  chisq_gof = "*&chi;*^2^ (goodness of fit)",
  fisher = "Fisher's exact",
  mcnemar = "McNemar *&chi;*^2^",
  kruskal = "Kruskal\u2013Wallis *&chi;*^2^",
  friedman = "Friedman *&chi;*^2^",
  oneway_welch = "Welch's *F*",
  oneway_equal = "*F*",
  yuen = "Yuen's *t*",
  yuen_paired = "Yuen's paired *t*",
  t1way = "Robust *F*",
  rmanova = "Robust repeated-measures *F*"
)

#' The kind of test of a table made from data (as htest_kind() names them)
#' @keywords internal
#' @noRd
htest_formula_kind <- function(test, paired, one_sample, var_equal, method) {
  switch(
    test,
    t = if (paired) {
      "t_paired"
    } else if (one_sample) {
      "t_one"
    } else if (isTRUE(var_equal)) {
      "t_student"
    } else {
      "t_welch"
    },
    wilcoxon = if (paired || one_sample) "wilcoxon_signed" else "wilcoxon_ranksum",
    cor = paste0("cor_", method),
    chisq = "chisq_independence",
    fisher = "fisher",
    mcnemar = "mcnemar",
    kruskal = "kruskal",
    friedman = "friedman",
    oneway = if (isTRUE(var_equal)) "oneway_equal" else "oneway_welch",
    yuen = if (paired) "yuen_paired" else "yuen",
    t1way = "t1way",
    rmanova = "rmanova"
  )
}

#' The unformatted rows of a single-kind table, kept when a stacked table is
#' made (the$htest_keep_raw)
#' @param d one row per test, with `Parameter` first and unformatted values
#' @param kind kind of test (e.g., `"t_welch"`)
#' @param formatted output of htest_format()
#' @param record note record of the single-kind table
#' @keywords internal
#' @noRd
htest_raw <- function(d, kind, formatted, record) {
  list(
    d = d,
    kind = kind,
    es_col = formatted$es_col,
    es_header = formatted$es_header,
    record = record
  )
}

#' Use effect_size for a kind of test only if it applies to it
#'
#' In a table of different kinds of tests, `effect_size` applies to the tests
#' it concerns, and the others get their default effect size.
#' @param effect_size the `effect_size` argument
#' @param applies function of `effect_size` that errors if it does not apply
#' @keywords internal
#' @noRd
htest_stack_effect_size <- function(effect_size, applies) {
  if (is.null(effect_size) || identical(effect_size, "none")) {
    return(effect_size)
  }
  ok <- tryCatch(
    {
      applies(effect_size)
      TRUE
    },
    error = function(e) FALSE
  )
  if (ok) effect_size else NULL
}

#' Stacked table of htest objects of different kinds
#' @keywords internal
#' @noRd
htest_stack_objects <- function(
  tests,
  kinds,
  effect_size,
  ci,
  starred,
  bolded,
  column_formats,
  call = rlang::caller_env()
) {
  old <- the$htest_keep_raw
  the$htest_keep_raw <- TRUE
  on.exit(the$htest_keep_raw <- old, add = TRUE)

  used <- logical(0)
  blocks <- lapply(unique(kinds), \(k) {
    idx <- which(kinds == k)
    es <- htest_stack_effect_size(effect_size, \(e) htest_object_effect_size(k, e))
    used[[k]] <<- !is.null(es) && !identical(es, "none")
    tbl <- htest_from_objects(
      tests[idx],
      effect_size = es,
      ci = ci,
      column_formats = column_formats,
      call = call
    )
    raw <- attr(tbl, "apa7_htest_raw", exact = TRUE)
    raw$order <- idx
    raw$text <- attr(tbl, "apa7_text", exact = TRUE)
    raw
  })
  htest_check_effect_size_used(effect_size, used)
  htest_stack(blocks, ci = ci, starred = starred, bolded = bolded, column_formats = column_formats)
}

#' Stacked table of tests run on data, one formula per kind of test
#' @param formulas list of two-sided formulas, named by test (or unnamed, for
#'   `test`)
#' @param args other arguments of apa_htest()
#' @keywords internal
#' @noRd
htest_stack_formulas <- function(data, formulas, test, effect_size, args, call = rlang::caller_env()) {
  tests_allowed <- c("t", "wilcoxon", "cor", "chisq", "fisher", "mcnemar", "kruskal", "oneway", "friedman", "yuen", "t1way", "rmanova")
  if (length(formulas) == 0 || !all(purrr::map_lgl(formulas, \(f) inherits(f, "formula")))) {
    cli::cli_abort(
      c(
        "{.arg formula} must be a formula or a list of formulas.",
        i = "For example, {.code list(t = y1 + y2 ~ group, chisq = z ~ group)}."
      ),
      call = call
    )
  }
  tests_each <- names(formulas) %||% rep("", length(formulas))
  tests_each[is.na(tests_each) | tests_each == ""] <- test
  unknown <- setdiff(tests_each, tests_allowed)
  if (length(unknown) > 0) {
    cli::cli_abort(
      c(
        "The names of {.arg formula} must be tests: {.or {.val {tests_allowed}}}, not {.val {unknown}}.",
        i = "Unnamed formulas use {.arg test} ({.val {test}})."
      ),
      call = call
    )
  }

  old <- the$htest_keep_raw
  the$htest_keep_raw <- TRUE
  on.exit(the$htest_keep_raw <- old, add = TRUE)

  used <- logical(0)
  offset <- 0
  blocks <- lapply(seq_along(formulas), \(i) {
    f <- formulas[[i]]
    paired <- length(f) == 3 && is.list(htest_outcomes(formula_columns(data, f, call = call)$formula[[2]], call = call))
    es <- htest_stack_effect_size(effect_size, \(e) htest_effect_size(tests_each[i], e, paired))
    used[[as.character(i)]] <<- !is.null(es) && !identical(es, "none")
    tbl <- do.call(
      apa_htest,
      c(list(data = data, formula = f, test = tests_each[i], effect_size = es), args)
    )
    raw <- attr(tbl, "apa7_htest_raw", exact = TRUE)
    raw$order <- offset + seq_len(nrow(raw$d))
    raw$text <- attr(tbl, "apa7_text", exact = TRUE)
    offset <<- offset + nrow(raw$d)
    raw
  })
  htest_check_effect_size_used(effect_size, used, call = call)
  htest_stack(
    blocks,
    ci = args$ci,
    starred = args$starred,
    bolded = args$bolded,
    column_formats = args$column_formats
  )
}

#' An effect_size that applies to none of the tests is an error
#' @keywords internal
#' @noRd
htest_check_effect_size_used <- function(effect_size, used, call = rlang::caller_env()) {
  if (!is.null(effect_size) && !identical(effect_size, "none") && !any(used)) {
    cli::cli_abort(
      "{.code effect_size = \"{effect_size}\"} does not apply to any of the tests.",
      call = call
    )
  }
}

#' Combine single-kind blocks into one table, one row per test
#'
#' Columns: the variable, the test (which names its statistic), the
#' statistic, its *df*, *p*, the effect size (named in each row, since the
#' kinds differ), its value, and its confidence interval. Correlations show
#' *r* (with *df*) rather than their *t* statistic. Descriptive statistics
#' are left out, since they differ by kind.
#' @param blocks list of htest_raw() lists, each with `order` (row
#'   positions) and `text` (values for `apa_text()`)
#' @keywords internal
#' @noRd
htest_stack <- function(blocks, ci, starred = NA, bolded = NA, column_formats = NULL) {
  if (is.null(column_formats)) {
    column_formats <- the$column_formats
  }
  rows <- purrr::map(blocks, \(b) {
    d <- b$d
    n <- nrow(d)
    stat_col <- intersect(c("t", "W", "V", "Chi2", "F"), colnames(d))[1]
    # F tests have two degrees of freedom
    two_df <- startsWith(b$kind, "oneway_") || b$kind %in% c("t1way", "rmanova")
    df_col <- if (two_df) "df" else intersect(c("df_error", "df"), colnames(d))[1]
    is_cor <- startsWith(b$kind, "cor_")
    es <- b$es_col
    has_ci <- !is.null(es) && all(c("CI_low", "CI_high") %in% colnames(d))
    tibble::tibble(
      Parameter = d$Parameter,
      Test = rep(unname(htest_stack_test_labels[[b$kind]]), n),
      Statistic = if (!is_cor && !is.na(stat_col)) d[[stat_col]] else rep(NA_real_, n),
      df = if (!is.na(df_col)) d[[df_col]] else rep(NA_real_, n),
      df2 = if (two_df) d$df_error else rep(NA_real_, n),
      p = d$p,
      Effect_size = rep(if (is.null(es)) "" else b$es_header %||% es, n),
      ES_value = if (is.null(es)) rep(NA_real_, n) else d[[es]],
      CI_low = if (has_ci) d$CI_low else rep(NA_real_, n),
      CI_high = if (has_ci) d$CI_high else rep(NA_real_, n),
      bounded = rep(!is.null(es) && es %in% htest_bounded_es, n),
      .order = b$order
    )
  })
  d <- dplyr::bind_rows(rows)
  d <- d[order(d$.order), , drop = FALSE]

  # Each value is formatted for its row (bounded effect sizes have no leading
  # zero, FMT-3), and then the column is lined up on the decimal point
  one <- function(v, bounded) {
    if (is.na(v)) {
      return("")
    }
    if (bounded) {
      align_chr(v, trim_leading_zeros = TRUE, format_integers = TRUE)
    } else {
      align_chr(v, format_integers = TRUE)
    }
  }
  values <- function(v, bounded) {
    align_chr(unname(purrr::map2_chr(v, bounded, one)), format_numeric_character = FALSE)
  }
  # Whole degrees of freedom have no decimals (FMT-6); Welch's keep two. F
  # tests show both (e.g., "2, 37.74").
  df_one <- function(v) {
    ifelse(
      is.na(v),
      "",
      ifelse(
        abs(v - round(v)) < 1e-8,
        formatC(round(v), format = "d", big.mark = ","),
        formatC(v, format = "f", digits = 2, big.mark = ",")
      )
    )
  }
  df_chr <- ifelse(is.na(d$df2), df_one(d$df), paste0(df_one(d$df), ", ", df_one(d$df2)))
  ci_missing <- is.na(d$CI_low) | is.na(d$CI_high)
  # The interval's header and definition come from its column format (TAB-5)
  ci_header <- as.character(glue::glue(column_formats$CI@header, ci = ci))

  out <- tibble::tibble(
    Variable = d$Parameter,
    Test = d$Test,
    Statistic = align_chr(d$Statistic),
    `*df*` = align_chr(df_chr, format_numeric_character = FALSE),
    `*p*` = column_formats$p@formatter(d$p),
    `Effect size` = d$Effect_size,
    Value = values(d$ES_value, d$bounded),
    CI = ci_md(values(d$CI_low, d$bounded), values(d$CI_high, d$bounded), missing = ci_missing)
  )
  names(out)[names(out) == "CI"] <- ci_header
  if (all(ci_missing)) {
    out[[ci_header]] <- NULL
  }
  if (all(d$Effect_size == "")) {
    out[["Effect size"]] <- NULL
    out$Value <- NULL
  }

  # Stars and bold, keyed by the p-values (as in the single-kind tables)
  stack_cols <- c(
    t = "Statistic", W = "Statistic", V = "Statistic", Chi2 = "Statistic", F = "Statistic",
    Statistic = "Statistic", p = "*p*", Value = "Value"
  )
  starred <- unname(stack_cols[intersect(starred, names(stack_cols))])
  starred <- intersect(starred, colnames(out))
  is_starred <- length(starred) > 0
  if (is_starred) {
    pstar <- p2stars(d$p, superscript = TRUE)
    pstar[is.na(pstar)] <- ""
    for (col in starred) {
      out[[col]] <- align_chr(paste0(out[[col]], pstar))
    }
  }
  bolded <- unname(stack_cols[intersect(bolded, names(stack_cols))])
  bolded <- intersect(bolded, colnames(out))
  is_bolded <- length(bolded) > 0
  if (is_bolded) {
    my_bold <- ifelse(!is.na(d$p) & d$p <= 0.05, "**", "")
    for (col in bolded) {
      out[[col]] <- tagger(out[[col]], my_bold)
    }
  }

  # The note record (RET-2): each kind's record, which holds its formatted
  # names (FMT-9), and the definitions of the effect sizes; apa_note() writes
  # the sentences
  abbreviations <- unlist(purrr::map(blocks, \(b) b$record$abbreviations))
  # Tests without effect sizes may have no abbreviations at all
  abbreviations <- abbreviations[!startsWith(names(abbreviations) %||% character(0), "CI")]
  abbreviations <- abbreviations[!duplicated(names(abbreviations))]
  if (!all(ci_missing)) {
    ci_abbreviation <- column_abbreviations("CI", column_formats)
    if (identical(unname(ci_abbreviation), "confidence interval")) {
      ci_abbreviation[[1]] <- "confidence interval for the effect size"
    }
    abbreviations <- c(abbreviations, ci_abbreviation)
  }
  attr(out, "apa_note") <- note_record(
    "htest_stack",
    records = purrr::map(blocks, "record"),
    abbreviations = abbreviations,
    starred = is_starred,
    bolded = is_bolded
  )
  # Every column is already formatted
  attr(out, "no_format_columns") <- colnames(out)
  out <- as_apa7_tbl(labels_formatted(out))
  test_labels <- purrr::map_chr(blocks, \(b) unname(htest_stack_test_labels[[b$kind]]))
  attr(out, "apa7_text") <- text_parts(
    test_labels,
    purrr::map(blocks, "text"),
    n_rows = nrow(out),
    # As in `apa_htest(test = )` (e.g., "chisq")
    names = purrr::map_chr(blocks, \(b) sub("_.*$", "", b$kind))
  )
  out
}

#' Note sentences of a stacked table of hypothesis tests
#'
#' Each kind's sentences (repeats dropped), then the definitions of the
#' effect sizes, and the stars or bold. The sample size is given once if it is
#' the same for every test, and otherwise after the sentence of each test.
#' @param record note record of a stacked table (`table = "htest_stack"`)
#' @keywords internal
#' @noRd
htest_stack_note_sentences <- function(record) {
  records <- purrr::map(record$records, \(r) {
    r$abbreviations <- character(0)
    r$starred <- FALSE
    r$bolded <- FALSE
    r
  })
  # Formulas whose tests have the same description are described together
  alike <- vapply(records, \(r) {
    r["n"] <- list(NULL)
    r$n_tests <- 2L
    paste(htest_note_sentences(r), collapse = " ")
  }, character(1))
  records <- lapply(unique(alike), \(a) {
    same <- records[alike == a]
    out <- same[[1]]
    out$n_tests <- sum(vapply(same, \(r) as.numeric(r$n_tests), numeric(1)))
    out["n"] <- list(unlist(purrr::map(same, "n")))
    out
  })
  same_n <- length(unique(unlist(purrr::map(records, "n")))) == 1
  if (same_n) {
    records[-1] <- lapply(records[-1], \(r) {
      r["n"] <- list(NULL)
      r
    })
  }
  sentences <- unlist(purrr::map(records, htest_note_sentences))
  # (Two tests can have the same sample size)
  sentences <- sentences[!duplicated(sentences) | note_kinds(sentences) == "n"]
  c(
    sentences,
    abbreviation_sentence(record$abbreviations),
    probability_note_sentences(record$starred, record$bolded)
  )
}
