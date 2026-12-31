# Writing table notes ----

#' Write a table note
#'
#' Makes the text of an APA-style table note from what a table function
#' recorded about how the table was made. The text is a starting point:
#' edit it or add to it as needed.
#'
#' For [apa_anova()] tables, the note can say
#'
#' * which type of sums of squares was used,
#' * which effects have sphericity-corrected degrees of freedom (for `afex`
#'   models, only effects involving a within-subjects factor with more than
#'   two levels are corrected),
#' * what the effect size (and *MSE*, for `afex` models) stands for, and
#' * what stars or bold values mean.
#'
#' For [apa_loadings()] tables, the note can say
#'
#' * how the factors were extracted and rotated (e.g., "Principal axis
#'   factoring with oblimin rotation"), and that loadings after an oblique
#'   rotation are pattern coefficients,
#' * which loadings are omitted (`min_loading`) or bolded (`bold_max`),
#' * what the *h*^2^, *u*^2^, and Complexity columns stand for, and
#' * how the variance that each factor explains is computed when the factors
#'   are correlated.
#'
#' For confirmatory factor analyses fit with `lavaan`, the note instead gives
#' the sample size and estimator, says that the loadings are standardized, and
#' says that blank cells are loadings fixed at 0.
#'
#' For [apa_descriptives()] tables, the note says which statistics are
#' shown, lists missing values, and names the tests of group differences.
#'
#' For [apa_means()], [apa_contrasts()], and [apa_slopes()] tables, the note
#' says what the values are, how the other predictors were held constant, on
#' which scale the estimates are, which level was subtracted from which, and
#' how *p*-values were adjusted for multiple comparisons.
#'
#' For [apa_collinearity()] tables, the note names terms with generalized
#' *VIF*s, explains the *VIF*s of interaction terms, defines tolerance, and
#' says which *VIF*s are bolded.
#'
#' For [apa_agreement()] tables, the note says which kinds of
#' \eqn{\kappa}{kappa} and ICC the table has, how agreement and the confidence
#' intervals were computed, and the numbers of raters and cases.
#'
#' For [apa_balance()] tables, the note names the weighting or matching method
#' and the estimand, says how mean differences were standardized, and gives the
#' size and effective sample size of each group.
#'
#' For [apa_reliability()] tables, the note gives the number of respondents,
#' says which items were reverse-scored and how scale scores were computed,
#' and defines the statistics.
#'
#' For [apa_factor_cor()] tables, the note says how the factors were
#' extracted and rotated (for `lavaan` models, the sample size, the
#' estimator, and that the correlations are standardized).
#'
#' For [apa_htest()] tables, the note can say
#'
#' * which tests were done (e.g., Welch's *t* tests) and what the groups were
#'   compared with or the variables were correlated with,
#' * that *p*-values are one-sided, if they are,
#' * how Cohen's *d* (or Hedges' *g*) was standardized,
#' * what the effect size and its confidence interval stand for, and
#' * what stars or bold values mean.
#'
#' For [apa_parameters()] tables of regression models (`lm`, `glm`, `polr`,
#' `clm`, `multinom`, `zeroinfl`, `hurdle`, `lme4`, `glmmTMB`, and `nlme` models, or a list of models), the note can say
#'
#' * which robust standard errors were used (e.g., `vcov = "HC3"`),
#' * how the degrees of freedom of mixed-model *t* tests were approximated
#'   (Kenward-Roger or Satterthwaite),
#' * that ordinal-model thresholds are not tested,
#' * the scale of the zero-inflation and dispersion coefficients of `glmmTMB`
#'   models,
#' * the residual correlation structure and variance function of `nlme::lme`
#'   models,
#' * the reference category of multinomial models (`nnet::multinom`),
#' * the count distribution and the meaning of the zero model of zero-inflated and hurdle models (`pscl`),
#' * the effect-size measure and model of meta-analyses (`metafor::rma`) and, for tables of studies, the test of the pooled estimate, its prediction interval, and the test of heterogeneity,
#' * what the standardized coefficient (\eqn{\beta}{beta}), exponentiated coefficient
#'   (e.g., *OR*), confidence interval, and model-comparison (e.g.,
#'   \eqn{\Delta R^2}{Delta R^2}) columns stand for, and
#' * what stars or bold values mean.
#'
#' Abbreviations are defined from the `abbreviation` slot of each column's
#' [column_format()], so a note defines every abbreviated header that has a
#' definition. To define another header, or to change a definition, set the
#' slot in the `column_formats` passed to the table function (or set the
#' default with [apa7_defaults()]):
#'
#' ```r
#' cf <- column_formats()
#' cf$Sum_Squares@abbreviation <- "sum of squares"
#' apa_anova(fit, anova_parameters = c("Parameter", "Sum_Squares", "df", "F", "p"),
#'           column_formats = cf)
#' ```
#'
#' The sentences are in APA order: general notes first, then probability notes.
#' The text does not start with "*Note*." because apaquarto adds it. With
#' [apaquarto](https://wjschne.github.io/apaquarto/), make the table in one
#' chunk and display it in another, using the note as the `apa-note` chunk
#' option. Write `apa7::apa_note()` there, because in documents with cached
#' chunks, chunk options can be evaluated before `library(apa7)` takes effect:
#'
#' ````
#' ```{r}
#' #| label: anova-fit
#' tbl <- apa_anova(fit, type = 3)
#' ```
#'
#' ```{r}
#' #| label: tbl-anova
#' #| tbl-cap: Analysis of Variance
#' #| apa-note: !expr apa7::apa_note(tbl)
#' tbl
#' ```
#' ````
#'
#' The information is stored in an `"apa_note"` attribute of the table. dplyr
#' functions such as `mutate()` and `filter()` keep it, but some operations
#' (e.g., `bind_rows()` and joins) drop it, so call `apa_note()` on the
#' table that the table function returned.
#'
#' # Adding sentences to a note
#'
#' `add` adds sentences of your own, such as how variables were centered or
#' where the data are from. They follow the general notes and come before the
#' definitions of abbreviations and the meaning of stars, which APA style puts
#' at the end. `apa_flextable(add_note = )` does the same.
#'
#' # Leaving out parts of a note
#'
#' Notes are complete unless `exclude` names what to leave out:
#'
#' * `"n"`: the sample size (or number of studies) and what describes it (e.g.,
#'   events or clusters). Sample sizes that are part of another sentence, such
#'   as the number of cases with missing values, stay.
#' * `"abbreviations"`: definitions of the symbols and abbreviations in the
#'   headers.
#' * `"probability"`: what stars, and bold for statistical significance, mean.
#' * `"methods"`: all other sentences, such as those about the estimator, the
#'   standard errors, corrections, and what the values are. Readers need some
#'   of these to interpret the table (e.g., that standard errors are robust),
#'   so say them elsewhere if you leave them out.
#' * `"citations"`: the citations in the sentences that remain, the same as
#'   `citations = "none"`.
#'
#' `apa7_defaults(note_exclude = )` sets what is left out of every note,
#' including those of `apa_flextable(note = TRUE)`. The arguments of
#' `apa_note()` replace the defaults. If `exclude` and `citations` disagree in
#' the same call, `exclude` is followed.
#'
#' @param x a table made by an apa7 table function: [apa_anova()],
#'   [apa_parameters()], [apa_performance()] (for `lavaan`, `metafor`, and
#'   instrumental-variable models), [apa_performance_comparison()], [apa_htest()], [apa_chisq()], [apa_cor()], [apa_descriptives()], [apa_means()],
#'   [apa_contrasts()], [apa_slopes()], [apa_pairwise()], [apa_loadings()], [apa_factor_cor()],
#'   [apa_n_factors()], [apa_clusters()], [apa_reliability()], [apa_agreement()], [apa_collinearity()], [apa_balance()],
#'   [apa_publication_bias()], or [apa_subgroups()], or a data frame given a note with [as_apa7_tbl()]. Call `apa_note()` before
#'   changing the table, because some operations (e.g., [dplyr::bind_rows()])
#'   drop the information it needs.
#' @param collapse string that joins the sentences. Use `NULL` to get a character vector with one sentence per element.
#' @param citations how articles cited in the note are written: `"auto"`,
#'   `"keys"` (Pandoc citation keys, e.g., `[@duvalTrimFillSimple2000]`), or
#'   `"text"` (e.g., "(Duval & Tweedie, 2000)"), or `"none"` to leave them
#'   out. If `NULL` (default), the
#'   `apa7.citations` option is used, which is `"auto"` unless set. See
#'   [apa7_write_bib()].
#' @param exclude kinds of information to leave out of the note (see Leaving
#'   out parts of a note): any of `"n"`, `"abbreviations"`, `"probability"`,
#'   `"methods"`, and `"citations"`. `NA` leaves nothing out. If `NULL`
#'   (default), the `apa7.note_exclude` option is used, which leaves nothing
#'   out unless set (see [apa7_defaults()]).
#' @param add character vector of sentences to add to the note (markdown is
#'   allowed). They are never left out by `exclude`. If `NULL` (default), none
#'   are added.
#'
#' @returns character. Comparison signs (e.g., "=" in "*N* = 32") have
#'   non-breaking spaces (U+00A0) on both sides, so that a statistic is
#'   never split across lines.
#' @export
#' @examples
#' d <- mtcars
#' d$cyl <- factor(d$cyl)
#' d$am <- factor(d$am)
#' fit <- aov(mpg ~ cyl * am, data = d)
#' tbl <- apa_anova(fit, starred = "F")
#' apa_note(tbl)
#'
#' # Leave out the sample size and the definitions of abbreviations
#' apa_note(tbl, exclude = c("n", "abbreviations"))
#'
#' # Add a sentence
#' apa_note(tbl, add = "Data are from *Motor Trend* magazine.")
#'
#' # Descriptive statistics with tests of group differences
#' d$Transmission <- factor(d$am, labels = c("Automatic", "Manual"))
#' apa_descriptives(d, variables = c(mpg, hp), by = Transmission, test = "auto") |>
#'   apa_note()
#'
#' # Factor analysis
#' fit_fa <- psych::fa(Harman74.cor$cov, 4, fm = "pa", rotate = "varimax")
#' apa_loadings(fit_fa, min_loading = .3, communality = TRUE) |>
#'   apa_note()
#'
#' # Regression
#' lm(mpg ~ cyl + wt, data = mtcars) |>
#'   apa_parameters(starred = "p") |>
#'   apa_note()
apa_note <- function(x, collapse = " ", citations = NULL, exclude = NULL, add = NULL) {
  parts <- note_parts(citations, exclude)
  add <- added_sentences(add)
  record <- attr(x, "apa_note", exact = TRUE)
  if (is.null(record)) {
    cli::cli_abort(c(
      "{.arg x} has no table note information.",
      i = "{.fn apa_note} works with tables made by {.fn {note_functions()}} (for lavaan, metafor, and instrumental-variable models).",
      i = "The information is stored in an attribute that some operations (e.g., {.fn dplyr::bind_rows} and joins) drop. Call {.fn apa_note} on the table before changing it."
    ))
  }

  sentences <- switch(
    record$table,
    anova = anova_note_sentences(record),
    loadings = loadings_note_sentences(record),
    factor_cor = factor_cor_note_sentences(record),
    reliability = reliability_note_sentences(record),
    collinearity = collinearity_note_sentences(record),
    balance = balance_note_sentences(record),
    agreement = agreement_note_sentences(record),
    n_factors = n_factors_note_sentences(record),
    meta = meta_note_sentences(record),
    meta_fit = meta_fit_note_sentences(record),
    publication_bias = publication_bias_note_sentences(record),
    meta_subgroups = meta_subgroups_note_sentences(record),
    descriptives = descriptives_note_sentences(record),
    chisq = chisq_note_sentences(record),
    cor = cor_note_sentences(record),
    custom = record$sentences,
    modelbased = modelbased_note_sentences(record),
    modelbased_outcomes = modelbased_outcomes_note_sentences(record),
    parameters = parameters_note_sentences(record),
    htest = htest_note_sentences(record),
    htest_stack = htest_stack_note_sentences(record),
    clusters = clusters_note_sentences(record),
    medsens = medsens_note_sentences(record),
    fit = fit_note_sentences(record),
    iv_tests = iv_tests_note_sentences(record),
    sem = sem_note_sentences(record),
    cli::cli_abort("Unknown table type {.val {record$table}}.") # nocov
  )

  sentences <- as.character(sentences)
  sentences <- sentences[!(note_kinds(sentences) %in% parts$exclude)] |>
    insert_sentences(add) |>
    strip_note_kinds() |>
    resolve_citations(parts$citations) |>
    nbsp_comparisons() |>
    latex_hats()

  if (is.null(collapse)) {
    return(sentences)
  }
  paste(sentences, collapse = collapse)
}

# Kinds of note sentences (NOTE-8) ----

#' What `apa_note()` can leave out
#' @keywords internal
#' @noRd
note_exclude_choices <- c("n", "abbreviations", "probability", "methods", "citations")

#' Check `exclude`, or take it from the `apa7.note_exclude` option
#' @param exclude `NULL` (the option), `NA` (nothing), or kinds
#' @returns character vector of kinds, empty for none
#' @keywords internal
#' @noRd
note_exclude_kinds <- function(exclude = NULL, call = rlang::caller_env()) {
  exclude <- exclude %||% getOption("apa7.note_exclude", NA)
  if (length(exclude) == 0 || (length(exclude) == 1 && is.na(exclude))) {
    return(character(0))
  }
  unknown <- if (is.character(exclude)) setdiff(exclude, note_exclude_choices) else exclude
  if (length(unknown) > 0) {
    cli::cli_abort(c(
      "{.arg exclude} (or the {.code apa7.note_exclude} option) must be {.code NA} or one or more of {.val {note_exclude_choices}}.",
      x = "Not recognized: {.val {unknown}}."
    ), call = call)
  }
  unique(exclude)
}

#' What to leave out of a note, and how to write its citations
#'
#' `exclude = "citations"` is the same as `citations = "none"`. What the call
#' says comes before the defaults, and within a call `exclude` comes before
#' `citations`.
#' @param citations,exclude the arguments of `apa_note()`
#' @returns list with `citations` (a mode) and `exclude` (kinds of sentences)
#' @keywords internal
#' @noRd
note_parts <- function(citations = NULL, exclude = NULL, call = rlang::caller_env()) {
  mode <- citations_mode(citations, call = call)
  kinds <- note_exclude_kinds(exclude, call = call)
  if ("citations" %in% kinds) {
    # (a default is overridden by the `citations` of the call)
    if (!is.null(exclude) || is.null(citations)) {
      mode <- "none"
    }
  } else if (!is.null(exclude) && length(kinds) == 0 && is.null(citations) && mode == "none") {
    # exclude = NA asks for a complete note
    mode <- "auto"
  }
  list(citations = mode, exclude = setdiff(kinds, "citations"))
}

#' Check sentences to add to a note
#' @param add `NULL` or character vector
#' @param arg name of the argument, for the error
#' @returns character vector without missing and empty sentences
#' @keywords internal
#' @noRd
added_sentences <- function(add, arg = "add", call = rlang::caller_env()) {
  if (!is.null(add) && !is.character(add)) {
    cli::cli_abort(
      "{.arg {arg}} must be {.code NULL} or a character vector of sentences, not {.obj_type_friendly {add}}.",
      call = call
    )
  }
  add <- as.character(add)
  add[!is.na(add) & nzchar(trimws(add))]
}

#' Put added sentences at the end of the general notes
#'
#' APA style ends general notes with the abbreviations, and probability notes
#' follow them, so added sentences go before the first of either.
#' @param sentences sentences with their kinds still marked
#' @param add output of `added_sentences()`
#' @keywords internal
#' @noRd
insert_sentences <- function(sentences, add) {
  last <- which(note_kinds(sentences) %in% c("abbreviations", "probability"))
  append(sentences, add, after = if (length(last) > 0) last[1] - 1 else length(sentences))
}

#' Mark the kind of a note sentence
#'
#' Only sentences that `note_kinds()` cannot recognize by their form need a
#' marker, which `apa_note()` removes.
#' @param kind `"n"`, `"abbreviations"`, or `"probability"`
#' @param sentences character vector of sentences (or NULL)
#' @keywords internal
#' @noRd
mark_note_kind <- function(kind, sentences) {
  if (length(sentences) == 0) {
    return(sentences)
  }
  paste0("<<kind:", kind, ">>", sentences)
}

#' Remove the markers of `mark_note_kind()`
#' @keywords internal
#' @noRd
strip_note_kinds <- function(sentences) {
  sub("^<<kind:[a-z]+>>", "", sentences)
}

#' The kind of each sentence of a note
#'
#' Marked sentences are what their marker says. Sentences that start with a
#' sample size (NOTE-6) are `"n"`, and all others are `"methods"`.
#' @keywords internal
#' @noRd
note_kinds <- function(sentences) {
  marker <- "^<<kind:([a-z]+)>>.*$"
  dplyr::case_when(
    grepl(marker, sentences) ~ sub(marker, "\\1", sentences),
    grepl("^[*][Nk][*] = [0-9]", sentences) ~ "n",
    .default = "methods"
  )
}

#' Table functions whose tables have notes, for error messages
#'
#' `apa_performance()` is last, because only its tables of some models do.
#' @keywords internal
#' @noRd
note_functions <- function() {
  functions <- c(
    "apa_anova",
    "apa_htest",
    "apa_pairwise",
    "apa_parameters",
    "apa_loadings",
    "apa_factor_cor",
    "apa_n_factors",
    "apa_clusters",
    "apa_reliability",
    "apa_agreement",
    "apa_collinearity",
    "apa_balance",
    "apa_publication_bias",
    "apa_subgroups",
    "apa_descriptives",
    "apa_chisq",
    "apa_cor",
    "apa_means",
    "apa_contrasts",
    "apa_slopes",
    "apa_performance_comparison",
    "apa_performance"
  )
  # cli shortens long lists
  cli::cli_vec(functions, list("vec-trunc" = Inf))
}

# ANOVA table note records ----

#' Record what an ANOVA table's note needs
#'
#' @param ss_type 1, 2, 3, or NA
#' @param contrasts_sentence sentence about the contrasts of Type III tests, from
#'   `type3_contrasts_sentence()`
#' @param es_column effect size column shown in the table (or NULL)
#' @param column_formats column_formats used for the table
#' @param starred,bolded whether stars or bolding were applied
#' @param correction sphericity correction for afex models ("GG", "HF", "none")
#' @param corrected_factors formatted names of within-subjects factors with
#'   more than two levels
#' @param abbreviations definitions of the abbreviated headers shown (from
#'   column_abbreviations())
#' @keywords internal
#' @noRd
anova_note_record <- function(
  ss_type = NA,
  abbreviations = character(0),
  starred = FALSE,
  bolded = FALSE,
  correction = NULL,
  corrected_factors = character(0),
  mixed = FALSE,
  df_method = NA,
  effect_size_header = NULL,
  model_sentences = NULL,
  n = NULL,
  contrasts_sentence = NULL
) {
  note_record(
    "anova",
    model_sentences = model_sentences,
    n = n,
    ss_type = ss_type,
    contrasts_sentence = contrasts_sentence,
    correction = correction,
    corrected_factors = corrected_factors,
    mixed = mixed,
    df_method = df_method,
    effect_size_header = effect_size_header,
    abbreviations = abbreviations,
    starred = starred,
    bolded = bolded
  )
}

# Abbreviations ----

#' Definitions of the abbreviated headers of columns
#'
#' @param columns column format names of the columns shown, in table order
#' @param column_formats column_formats (or a named list of column_format
#'   objects) used for the table
#' @returns character vector of definitions named by the term defined (the
#'   header, unless the abbreviation is named), without duplicate terms
#' @keywords internal
#' @noRd
column_abbreviations <- function(columns, column_formats) {
  out <- character(0)
  for (name in columns) {
    cf <- column_formats[[name]]
    if (is.null(cf)) {
      next
    }
    abbreviation <- cf@abbreviation
    if (length(abbreviation) == 0 || is.na(abbreviation) || !nzchar(abbreviation)) {
      next
    }
    term <- names(abbreviation)
    if (is.null(term) || is.na(term) || !nzchar(term)) {
      term <- cf@header
    }
    if (!(term %in% names(out))) {
      out[[term]] <- unname(abbreviation)
    }
  }
  out
}

#' Combine definitions, keeping the first definition of each term
#' @keywords internal
#' @noRd
combine_abbreviations <- function(...) {
  out <- c(...)
  if (length(out) == 0) {
    return(character(0))
  }
  out[!duplicated(names(out))]
}

#' "*MSE* = mean square error; CI = confidence interval."
#' @keywords internal
#' @noRd
abbreviation_sentence <- function(abbreviations) {
  if (length(abbreviations) == 0) {
    return(NULL)
  }
  mark_note_kind("abbreviations", paste0(
    paste(names(abbreviations), abbreviations, sep = " = ", collapse = "; "),
    "."
  ))
}

# ANOVA table note sentences ----

#' @keywords internal
#' @noRd
anova_note_sentences <- function(record) {
  # Sentences about the model (e.g., multivariate tests)
  sentences <- as.character(record$model_sentences)

  # Sums of squares (mixed models: type of tests)
  if (isTRUE(record$mixed) && !is.null(record$ss_type) && !is.na(record$ss_type)) {
    sentences <- c(
      sentences,
      paste0(
        "*F* tests of fixed effects are Type ",
        c("I", "II", "III")[record$ss_type],
        "."
      )
    )
  } else if (!is.null(record$ss_type) && !is.na(record$ss_type)) {
    sentences <- c(
      sentences,
      switch(
        as.character(record$ss_type),
        `1` = "Sums of squares are sequential (Type I).",
        `2` = "Type II sums of squares.",
        `3` = "Type III sums of squares."
      )
    )
  }
  sentences <- c(sentences, record$contrasts_sentence)

  # Denominator degrees of freedom of mixed models
  if (isTRUE(record$mixed) && isTRUE(record$df_method %in% c("kenward", "satterthwaite"))) {
    sentences <- c(
      sentences,
      paste0(
        "Denominator degrees of freedom are ",
        switch(
          record$df_method,
          kenward = paste0("Kenward", intToUtf8(8211), "Roger"),
          satterthwaite = "Satterthwaite"
        ),
        " approximations ",
        df_method_citation(record$df_method),
        "."
      )
    )
  }
  if (isTRUE(record$mixed) && !is.null(record$effect_size_header)) {
    sentences <- c(
      sentences,
      paste0(
        record$effect_size_header,
        " is computed from *F* and its degrees of freedom, which only approximates it in mixed models."
      )
    )
  }

  # Sphericity
  if (length(record$corrected_factors) > 0 && !is.null(record$correction)) {
    correction_name <- switch(
      record$correction,
      GG = paste0("Greenhouse", intToUtf8(8211), "Geisser"),
      HF = paste0("Huynh", intToUtf8(8211), "Feldt"),
      NA_character_
    )
    if (is.na(correction_name)) {
      sentences <- c(
        sentences,
        "Degrees of freedom are not corrected for violations of sphericity."
      )
    } else {
      sentences <- c(
        sentences,
        paste0(
          "Degrees of freedom and *p*-values for effects involving ",
          or_list(record$corrected_factors),
          " are ",
          correction_name,
          " corrected ",
          cite(switch(
            record$correction,
            GG = "greenhouseMethodsAnalysisProfile1959",
            HF = "huynhEstimationBoxCorrection1976"
          )),
          "."
        )
      )
    }
  }

  # Sample size, after the sentences about the method (NOTE-6)
  sentences <- c(sentences, record$n)

  # Abbreviations
  sentences <- c(sentences, abbreviation_sentence(record$abbreviations))

  # Probability notes
  c(sentences, probability_note_sentences(record$starred, record$bolded))
}

#' "A", "A or B", "A, B, or C"
#' @keywords internal
#' @noRd
or_list <- function(x) {
  n <- length(x)
  if (n <= 2) {
    return(paste(x, collapse = " or "))
  }
  paste0(paste(x[-n], collapse = ", "), ", or ", x[n])
}

#' Type of sums of squares from the heading of an ANOVA table
#' @keywords internal
#' @noRd
anova_heading_type <- function(tab) {
  heading <- paste(attr(tab, "heading", exact = TRUE), collapse = " ")
  if (grepl("Type III", heading, fixed = TRUE)) {
    return(3L)
  }
  if (grepl("Type II", heading, fixed = TRUE)) {
    return(2L)
  }
  if (grepl("Analysis of Variance Table", heading, fixed = TRUE)) {
    return(1L)
  }
  NA_integer_
}

#' Whether stars or bolding were applied to columns in the table
#' @keywords internal
#' @noRd
anova_marked <- function(marked, anova_parameters) {
  marked <- marked[!is.na(marked) & marked != ""]
  length(intersect(marked, anova_parameters)) > 0
}

# Factor analysis notes ----

#' "Principal axis factoring with oblimin rotation."
#' @keywords internal
#' @noRd
fa_method_sentence <- function(record) {
  method <- if (is.null(record$method)) NULL else fa_method_labels[[record$method]]
  if (is.null(method)) {
    # Methods without a known name are given as psych calls them
    method <- paste0("Factor analysis (", record$method, " extraction)")
  }
  rotation <- if (is.null(record$rotation)) "none" else record$rotation
  # A single factor cannot be rotated, so rotation is not worth mentioning
  if (identical(record$nfactors, 1L)) {
    return(paste0(method, "."))
  }
  if (identical(rotation, "none")) {
    return(paste0(method, " without rotation."))
  }
  rotation_label <- fa_rotation_labels[[rotation]]
  if (is.null(rotation_label)) {
    rotation_label <- rotation
  }
  paste0(method, " with ", rotation_label, " rotation.")
}

#' @keywords internal
#' @noRd
fa_method_labels <- list(
  pca = "Principal components analysis",
  pa = "Principal axis factoring",
  minres = "Minimum residual factor analysis",
  uls = "Unweighted least squares factor analysis",
  ols = "Ordinary least squares factor analysis",
  wls = "Weighted least squares factor analysis",
  gls = "Generalized least squares factor analysis",
  ml = "Maximum likelihood factor analysis",
  minchi = "Minimum chi-square factor analysis",
  minrank = "Minimum rank factor analysis",
  alpha = "Alpha factor analysis"
)

#' @keywords internal
#' @noRd
fa_rotation_labels <- list(
  geominT = "geomin (orthogonal)",
  geominQ = "geomin (oblique)",
  bentlerT = "Bentler (orthogonal)",
  bentlerQ = "Bentler (oblique)",
  targetT = "target (orthogonal)",
  targetQ = "target (oblique)",
  TargetT = "target (orthogonal)",
  TargetQ = "target (oblique)",
  Promax = "promax",
  cluster = "cluster",
  biquartimin = "biquartimin"
)

#' @keywords internal
#' @noRd
loadings_note_sentences <- function(record) {
  is_cfa <- identical(record$method, "lavaan")
  is_pca <- identical(record$method, "pca")
  if (is_cfa) {
    sentences <- c(
      cfa_intro_sentences(record),
      paste0(
        "Loadings are fully standardized estimates from a ",
        if (length(record$group_n) > 1) "multiple-group ",
        "confirmatory factor analysis",
        if (length(record$se) > 0) ", and their standard errors are for the standardized estimates",
        "."
      ),
      group_equal_sentences(record),
      lavaan_se_sentence(record)
    )
    if (isTRUE(record$fixed_zero)) {
      sentences <- c(
        sentences,
        if (length(record$group_n) > 1) {
          "Blank cells are loadings that are not in the group's model."
        } else {
          "Blank cells are loadings fixed at 0."
        }
      )
    }
  } else {
    sentences <- fa_method_sentence(record)
  }

  if (isTRUE(record$oblique) && !is_cfa) {
    sentences <- c(sentences, "Loadings are pattern coefficients.")
  }

  if (!is.null(record$min_loading) && !is.na(record$min_loading)) {
    cutoff <- sub("^0", "", format(record$min_loading, nsmall = 2))
    sentences <- c(
      sentences,
      paste0("Loadings smaller than ", cutoff, " in absolute value are omitted.")
    )
  }

  if (isTRUE(record$bold_max)) {
    sentences <- c(
      sentences,
      if (length(record$group_n) > 1) {
        "The largest loading for each variable in each group is in bold."
      } else {
        "The largest loading for each variable is in bold."
      }
    )
  }

  if (!is_cfa && !is.null(record$n)) {
    sentences <- c(sentences, n_sentence(record$n))
  }

  sentences <- c(sentences, abbreviation_sentence(record$abbreviations))

  if (isTRUE(record$variance)) {
    sentences <- c(
      sentences,
      paste0(
        "Because the ",
        if (is_pca) "components" else "factors",
        " are correlated, the variance that each explains is the sum of the products of its pattern and structure coefficients."
      )
    )
  }

  sentences
}

#' @keywords internal
#' @noRd
factor_cor_note_sentences <- function(record) {
  if (!identical(record$method, "lavaan")) {
    return(c(fa_method_sentence(record), if (!is.null(record$n)) n_sentence(record$n)))
  }
  c(
    cfa_intro_sentences(record),
    "Correlations among the latent variables are from the fully standardized solution.",
    if (isTRUE(record$structural)) {
      "Correlations between latent variables linked by regression paths are implied by the model."
    }
  )
}

#' Sample size, estimator, and missing-data sentences for lavaan models
#' @keywords internal
#' @noRd
cfa_intro_sentences <- function(record) {
  sentences <- lavaan_n_sentence(record)
  if (length(record$estimator) > 0) {
    sentences <- c(sentences, paste0("Estimation used ", record$estimator, "."))
  }
  if (any(record$missing %in% c("ml", "ml.x", "fiml", "direct"))) {
    sentences <- c(
      sentences,
      "Missing data were handled with full information maximum likelihood."
    )
  }
  sentences
}

# Regression table notes ----

#' Sentence about the covariance matrix behind the standard errors
#' @param vcov,vcov_args the arguments passed to
#'   parameters::model_parameters()
#' @keywords internal
#' @noRd
describe_vcov <- function(vcov, vcov_args = NULL) {
  if (is.null(vcov)) {
    return(NULL)
  }
  if (!is.character(vcov)) {
    return("Standard errors are from a user-supplied covariance matrix.")
  }
  v <- vcov[1]
  type <- if (grepl("^HC[0-9]", v)) {
    paste0("heteroskedasticity-consistent (", v, ")")
  } else if (v %in% c("vcovHC", "HC")) {
    "heteroskedasticity-consistent"
  } else if (grepl("^CR[0-9]", v)) {
    paste0("cluster-robust (", v, ")")
  } else if (v %in% c("vcovCL", "vcovCR", "CR")) {
    clusters <- if (v == "vcovCL") cluster_names(vcov_args)
    paste0("cluster-robust", if (!is.null(clusters)) paste0(", clustered by ", clusters))
  } else if (v %in% c("vcovHAC", "HAC", "NeweyWest", "vcovPL", "kernHAC")) {
    "heteroskedasticity- and autocorrelation-consistent"
  } else if (v %in% c("vcovBS", "BS", "bootstrap")) {
    "bootstrapped"
  } else {
    paste0("robust (", v, ")")
  }
  paste0("Standard errors are ", type, ".")
}

#' Sentence about `vcov`, for models that may ignore it
#'
#' parameters (0.31.0) ignores `vcov`, with a warning, for some models (e.g.,
#' `coxph`, `multinom`, and `betareg`), or for some of its values (e.g., names
#' of sandwich estimators for `tobit`). The note must not name standard errors
#' that the table does not have.
#' @param fit the model
#' @param ... arguments of the apa_parameters() method
#' @returns the sentence of `describe_vcov()`, or `NULL` if the standard errors
#'   are the model's own
#' @keywords internal
#' @noRd
used_vcov_sentence <- function(fit, ...) {
  dots <- list(...)
  if (!standard_errors_use_vcov(fit, dots)) {
    return(NULL)
  }
  describe_vcov(dots[["vcov"]], dots[["vcov_args"]])
}

#' Replace the sentence about a model's own standard errors, if the table has
#' those of `vcov`
#' @param sentences note sentences of the model
#' @param se output of `used_vcov_sentence()`
#' @keywords internal
#' @noRd
replace_se_sentence <- function(sentences, se) {
  if (!is.null(se)) {
    sentences[startsWith(sentences, "Standard errors are ")] <- se
  }
  sentences
}

#' Does parameters::model_parameters() use the `vcov` it is given?
#' @param dots list of its arguments, including `vcov`
#' @keywords internal
#' @noRd
standard_errors_use_vcov <- function(fit, dots) {
  if (is.null(dots[["vcov"]])) {
    return(FALSE)
  }
  if (inherits(fit, c("merMod", "glmmTMB", "lme"))) {
    # Only the fixed effects have tests, and their standard errors do not
    # depend on how the degrees of freedom are computed
    dots$effects <- "fixed"
    if (inherits(fit, "lmerMod")) {
      dots$ci_method <- "wald"
    }
  }
  standard_errors <- function(args) {
    # The table has given any warnings
    suppressWarnings(suppressMessages(
      do.call(parameters::model_parameters, c(list(fit), args))$SE
    ))
  }
  given <- standard_errors(dots)
  own <- standard_errors(dots[setdiff(names(dots), c("vcov", "vcov_args"))])
  !isTRUE(all.equal(given, own, tolerance = 1e-10))
}

#' Record what a regression table's note needs
#' @param note list from an apa_parameters method (vcov, df_method,
#'   thresholds)
#' @param headers headers of the columns shown, named by column format name
#' @param abbreviations definitions of the abbreviated headers shown
#' @param starred,bolded whether stars or bolding were applied
#' @keywords internal
#' @noRd
parameters_note_record <- function(
  note,
  headers,
  abbreviations = character(0),
  starred = FALSE,
  bolded = FALSE
) {
  note <- note_record("model", !!!note)
  note_record(
    "parameters",
    headers = headers,
    # Symbols of random effects (e.g., *SD* and *r*) are defined, too
    abbreviations = combine_abbreviations(abbreviations, note$random_abbreviations),
    vcov = note$vcov,
    df_method = note$df_method,
    thresholds = note$thresholds,
    components = note$components,
    residual = note$residual,
    multinomial = note$multinomial,
    count_zero = note$count_zero,
    meta = note$meta,
    gam = note$gam,
    n = note$n,
    # Sentences written by the method for its kind of model
    model_sentences = note$model_sentences,
    weighting = note$weighting,
    robust_low = note$robust_low,
    robust_low_clusters = note$robust_low_clusters,
    equivalence = note$equivalence,
    starred = isTRUE(starred),
    bolded = isTRUE(bolded),
    performance_starred = FALSE
  )
}

#' Combine the note records of the models in a list of models
#' @keywords internal
#' @noRd
merge_parameters_note_records <- function(
  records,
  performance = NULL,
  performance_starred = FALSE,
  column_formats = NULL
) {
  if (is.null(column_formats)) {
    column_formats <- the$column_formats
  }
  records <- purrr::compact(records)
  headers <- unlist(unname(purrr::map(records, "headers")))
  headers <- headers[!duplicated(names(headers))]

  pick <- function(field) {
    unique(unlist(purrr::map(records, field)))
  }
  n_parts <- merge_n_sentences(records, pick("n"), pick("model_sentences"))

  performance_headers <- NULL
  performance_abbreviations <- character(0)
  if (length(performance) > 0) {
    performance <- performance[!is.na(performance)]
    performance_headers <- purrr::map_chr(
      performance,
      \(m) if (is.null(column_formats[[m]])) m else column_formats[[m]]@header
    )
    names(performance_headers) <- performance
    performance_abbreviations <- column_abbreviations(performance, column_formats)
    # In mixed models, R2 is the marginal R2, so it needs a definition
    if (
      all(c("R2", "R2_conditional") %in% performance) &&
        !(performance_headers[["R2"]] %in% names(performance_abbreviations))
    ) {
      performance_abbreviations <- combine_abbreviations(
        stats::setNames(
          marginal_r2_definition(),
          performance_headers[["R2"]]
        ),
        performance_abbreviations
      )
    }
  }

  note_record(
    "parameters",
    headers = headers,
    abbreviations = combine_abbreviations(
      unlist(unname(purrr::map(records, "abbreviations"))),
      performance_abbreviations
    ),
    vcov = pick("vcov"),
    df_method = pick("df_method"),
    thresholds = pick("thresholds"),
    components = pick("components"),
    residual = pick("residual"),
    multinomial = purrr::compact(purrr::map(records, "multinomial"))[1][[1]],
    count_zero = merge_count_zero_records(purrr::compact(purrr::map(records, "count_zero"))),
    meta = merge_meta_records(purrr::map(records, "meta"), model_names(records)),
    gam = purrr::compact(purrr::map(records, "gam"))[1][[1]],
    n = n_parts$n,
    model_sentences = n_parts$model_sentences,
    weighting = merge_weighting_records(purrr::map(records, "weighting")),
    robust_low = unlist(purrr::map(records, "robust_low")),
    robust_low_clusters = unlist(purrr::map(records, "robust_low_clusters")),
    starred = any(purrr::map_lgl(records, "starred")),
    bolded = any(purrr::map_lgl(records, "bolded")),
    performance_starred = isTRUE(performance_starred)
  )
}

#' The sample-size sentence of a list of models
#'
#' Models that share *N* keep their sentence. When *N* differs, one
#' sentence gives each model's: "*N* = 2,963 (Gender: Male) and 2,803
#' (Gender: Female)." It takes the place of the first model's sentence,
#' whether that was the record's `n` or one of its model sentences.
#' @param records note records of the models, named by model
#' @param n,model_sentences the merged `n` and `model_sentences` fields
#' @returns list with `n` and `model_sentences`
#' @keywords internal
#' @noRd
merge_n_sentences <- function(records, n, model_sentences) {
  is_n <- function(x) grepl("^[*]N[*] = ", x)
  by_model <- purrr::map_chr(records, \(r) {
    s <- c(r$n, r$model_sentences[is_n(r$model_sentences)])
    if (length(s) > 0) s[[1]] else NA_character_
  })
  if (length(unique(stats::na.omit(by_model))) <= 1) {
    # Once, where a method's sentences give it (after those that name the
    # method), if any do
    in_sentences <- any(is_n(model_sentences))
    return(list(
      n = if (length(n) == 1 && !in_sentences) n,
      model_sentences = model_sentences
    ))
  }
  combined <- combined_n_sentence(by_model, model_names(records))
  at <- which(is_n(model_sentences))
  if (length(at) == 0) {
    return(list(n = combined, model_sentences = model_sentences))
  }
  model_sentences[at[1]] <- combined
  # x[-integer(0)] would drop every sentence
  if (length(at) > 1) {
    model_sentences <- model_sentences[-at[-1]]
  }
  list(n = NULL, model_sentences = model_sentences)
}

#' "*N* = 2,963 (Gender: Male) and 2,803 (Gender: Female)."
#'
#' Models with the same *N* are named together ("*N* = 32 (Models 1 and 2)
#' and 27 (Model 3)."). A sample size whose details have parentheses names
#' its models with "for" ("*N* = 180 observations (Subject: 18 clusters)
#' for Model 1 and ..."), and details with commas separate the sample sizes
#' with semicolons.
#' @param sentences each model's sample-size sentence (NA if none)
#' @param model_names names of the models
#' @keywords internal
#' @noRd
combined_n_sentence <- function(sentences, model_names) {
  keep <- !is.na(sentences)
  sentences <- sentences[keep]
  model_names <- model_names[keep]
  # (*k* for meta-analyses)
  symbol <- if (all(startsWith(sentences, "*k* = "))) "*k*" else "*N*"
  values <- sub("[.]$", "", sub("^[*][Nk][*] = ", "", sentences))
  groups <- unique(values)
  who <- purrr::map_chr(groups, \(v) model_series(model_names[values == v]))
  items <- ifelse(
    grepl("(", groups, fixed = TRUE),
    paste(groups, "for", who),
    paste0(groups, " (", who, ")")
  )
  details <- sub("^[0-9]{1,3}(,[0-9]{3})*", "", groups)
  k <- length(items)
  joined <- if (k > 2 && any(grepl(",", details, fixed = TRUE))) {
    paste0(paste(items[-k], collapse = "; "), "; and ", items[k])
  } else {
    and_list(items)
  }
  paste0(symbol, " = ", joined, ".")
}

#' "Model 1", "Models 1 and 2", or "A and B"
#' @keywords internal
#' @noRd
model_series <- function(x) {
  if (length(x) > 1 && all(grepl("^Model [0-9]+$", x))) {
    return(paste("Models", and_list(sub("^Model ", "", x))))
  }
  and_list(x)
}

#' "Thresholds (cutpoints) are on the logit scale and are not tested."
#' @param link link of an ordinal model, as link_name() takes it
#' @keywords internal
#' @noRd
threshold_sentence <- function(link) {
  paste0(
    "Thresholds (cutpoints) are on the ",
    link_name(link),
    " scale and are not tested."
  )
}

#' Why a list of models that cannot be compared has no changes in fit (TAB-7)
#' @param record `changes_left_out` is from `why_not_comparable()`
#' @keywords internal
#' @noRd
changes_left_out_sentence <- function(record) {
  c(
    if (!is.null(record$changes_left_out)) {
      paste0(
        "Changes in fit are not shown, because the models ",
        switch(
          record$changes_left_out,
          kinds = "are of different kinds",
          outcomes = "have different outcomes",
          samples = "are of different samples",
          cases = "were fit to different cases"
        ),
        "."
      )
    },
    # Pooled mixed models with other random effects, and WeightIt models with
    # other weights (see `random_effects_differ_sentence()` and
    # `weights_differ_sentence()`)
    record$untested
  )
}

#' Which statistics are from models refit by maximum likelihood
#'
#' @param refit `"Chi2"` for the likelihood ratio tests, `"Chi2_first"` if only
#'   the first model's test (against its null model) is from refits, and the
#'   names of the information criteria
#' @keywords internal
#' @noRd
refit_sentence <- function(refit) {
  what <- c(
    if ("Chi2" %in% refit) {
      "likelihood ratio tests"
    } else if ("Chi2_first" %in% refit) {
      "likelihood ratio tests of the first model"
    },
    if (any(c("AIC", "AICc", "BIC") %in% refit)) "information criteria"
  )
  if (length(what) == 0) {
    return(NULL)
  }
  if (identical(refit, "Chi2_first")) {
    return("The likelihood ratio test of the first model is from the models refit by maximum likelihood.")
  }
  paste0(
    toupper(substring(what[1], 1, 1)), substring(and_list(what), 2),
    " are from the models refit by maximum likelihood."
  )
}

#' @keywords internal
#' @noRd
parameters_note_sentences <- function(record) {
  sentences <- character(0)
  headers <- record$headers

  # Standard errors
  sentences <- c(sentences, record$vcov)

  # Degrees of freedom of mixed-model t tests
  if ("t" %in% names(headers) && length(record$df_method) > 0) {
    df_names <- c(
      kenward = paste0("Kenward", intToUtf8(8211), "Roger"),
      satterthwaite = "Satterthwaite"
    )
    known <- intersect(record$df_method, names(df_names))
    if ("nlme" %in% record$df_method) {
      sentences <- c(
        sentences,
        "Degrees of freedom are computed by nlme from the grouping levels at which each effect varies."
      )
    }
    if (length(known) > 0) {
      sentences <- c(
        sentences,
        paste0(
          "Degrees of freedom are ",
          paste(df_names[known], collapse = " and "),
          " approximations ",
          paste(vapply(known, df_method_citation, character(1)), collapse = " "),
          "."
        )
      )
    }
  }

  if (!is.null(record$equivalence)) {
    sentences <- c(sentences, equivalence_sentences(record$equivalence, one = !record$equivalence$several))
  }

  # Ordinal thresholds
  if (length(record$thresholds) > 0) {
    sentences <- c(sentences, threshold_sentence(record$thresholds[1]))
  }

  # Residual correlation structures and variance functions of nlme models
  sentences <- c(sentences, record$residual)

  # Reference category of multinomial models
  sentences <- c(sentences, multinomial_note_sentence(record$multinomial))

  # Count and zero models of zero-inflated and hurdle models (pscl)
  sentences <- c(sentences, count_zero_note_sentences(record$count_zero))

  # Smoothing parameters and smooth-term tests of GAMs (mgcv)
  sentences <- c(sentences, gam_note_sentences(record$gam))

  # Models weighted for covariate balance (WeightIt)
  sentences <- c(sentences, unlist(record$weighting, use.names = FALSE))

  # Sample size (NOTE-6), after the sentences that describe the model
  sentences <- c(sentences, record$n)

  # Sentences written by the method (e.g., Cox and quantile regression)
  sentences <- c(sentences, record$model_sentences)
  sentences <- c(sentences, robust_low_sentence(record$robust_low, clusters = record$robust_low_clusters))

  # Measure and model of meta-regressions (metafor)
  sentences <- c(sentences, meta_note_sentences(record$meta))

  # Zero-inflation and dispersion parts of glmmTMB models
  if ("zero_inflated" %in% record$components) {
    sentences <- c(
      sentences,
      "Zero-inflation coefficients are log odds of an excess zero (a zero not produced by the conditional model)."
    )
  }
  if ("dispersion" %in% record$components) {
    sentences <- c(
      sentences,
      "Dispersion coefficients are on the log scale."
    )
  }

  # Models of a list that were refit for the tests and information criteria
  sentences <- c(sentences, refit_sentence(record$refit), changes_left_out_sentence(record))

  # Abbreviations, in column order
  sentences <- c(sentences, abbreviation_sentence(record$abbreviations))

  # Probability notes
  c(
    sentences,
    probability_note_sentences(
      starred = isTRUE(record$starred) || isTRUE(record$performance_starred),
      bolded = record$bolded
    )
  )
}

# Adding notes to flextables ----

#' Note text for apa_flextable(note = ...)
#' @param data the data passed to apa_flextable()
#' @param note `NULL`, `FALSE`, `TRUE`, or a character string
#' @param add_note sentences to add to the automatic note, or `NULL`
#' @returns note text, or NULL for no note
#' @keywords internal
#' @noRd
note_text <- function(data, note, add_note = NULL, call = rlang::caller_env()) {
  add_note <- added_sentences(add_note, arg = "add_note", call = call)
  if (length(add_note) > 0) {
    if (!is.null(note) && !isTRUE(note)) {
      cli::cli_abort(c(
        "{.arg add_note} adds to the automatic note, so {.arg note} must be {.code TRUE} or left out.",
        i = "To write the whole note yourself, use only {.arg note}."
      ), call = call)
    }
    note <- TRUE
  }
  if (is.null(note) || isFALSE(note)) {
    return(NULL)
  }
  if (isTRUE(note)) {
    if (is.null(attr(data, "apa_note", exact = TRUE))) {
      cli::cli_abort(c(
        "{.code {if (length(add_note) > 0) 'add_note' else 'note = TRUE'}} needs a table with a note, which are those made by {.fn {note_functions()}} (for lavaan, metafor, and instrumental-variable models).",
        i = "The information for the note is stored in an attribute that some operations (e.g., {.fn dplyr::bind_rows} and joins) drop.",
        i = "To write your own note, pass it as text (e.g., {.code note = \"Data are from ...\"})."
      ), call = call)
    }
    text <- apa_note(data, add = add_note)
  } else if (is.character(note)) {
    text <- paste(note[!is.na(note)], collapse = " ")
  } else {
    cli::cli_abort(
      "{.arg note} must be {.code TRUE}, {.code FALSE}, {.code NULL}, or a character string, not {.obj_type_friendly {note}}.",
      call = call
    )
  }
  if (length(text) == 0 || !nzchar(trimws(text))) {
    return(NULL)
  }
  text
}

#' Add a table note below a flextable, styled like apa_style() footers but
#' single-spaced
#' @keywords internal
#' @noRd
add_note_footer <- function(
  ft,
  text,
  font_family = NULL,
  font_size = NULL,
  text_color = "black",
  horizontal_padding = 3
) {
  if (is.null(font_size)) {
    font_size <- the$font_size
  }
  if (is.null(text)) {
    return(ft)
  }
  if (is.null(font_family)) {
    font_family <- the$font_family
  }
  # Before flextable 0.10.6, Typst puts nothing above the capitals of a line,
  # so stars would touch the table's last line (see `apa_style()`)
  low_lines <- isTRUE(knitr::pandoc_to("typst")) && typst_line_height() < 1
  padding_top <- if (low_lines) 2 + font_size / 3 else 2
  n_before <- flextable::nrow_part(ft, "footer")
  ft <- flextable::add_footer_lines(
    ft,
    values = note_paragraph(text)
  )
  i <- n_before + 1
  n_body <- flextable::nrow_part(ft, "body")
  if (n_body > 0) {
    own <- identical(ft$apa7_kept_rows, kept_rows(ft))
    ft <- flextable::keep_with_next(ft, i = n_body, value = TRUE, part = "body")
    if (own) {
      ft$apa7_kept_rows <- kept_rows(ft)
    }
  }
  ft |>
    flextable::font(i = i, part = "footer", fontname = font_family) |>
    flextable::fontsize(i = i, part = "footer", size = font_size) |>
    flextable::color(i = i, part = "footer", color = text_color) |>
    flextable::line_spacing(i = i, part = "footer", space = 1) |>
    flextable::align(i = i, part = "footer", align = "left") |>
    flextable::valign(i = i, part = "footer", valign = "top") |>
    flextable::padding(
      i = i,
      part = "footer",
      padding.top = padding_top,
      padding.bottom = 0,
      padding.left = horizontal_padding,
      padding.right = horizontal_padding
    )
}

# Shared note wording ----

#' Text after "a" or "an" (e.g., "an identity")
#' @keywords internal
#' @noRd
with_article <- function(x) {
  paste(ifelse(grepl("^[aeio]", x), "an", "a"), x)
}

#' Link names as written in notes (e.g., "cloglog" becomes "complementary
#' log-log"); names not listed are kept as R gives them
#' @param link character vector of R's link names
#' @keywords internal
#' @noRd
link_name <- function(link) {
  names_written <- c(
    logit = "logit",
    probit = "probit",
    cloglog = "complementary log-log",
    loglog = "log-log",
    cauchit = "Cauchit",
    log = "log",
    identity = "identity",
    inverse = "inverse",
    sqrt = "square root",
    "1/mu^2" = "inverse squared"
  )
  ifelse(link %in% names(names_written), names_written[link], link) |>
    unname()
}

#' Put non-breaking spaces around comparison signs (NOTE-7), so that
#' "*N* = 32" or "*p* < .05" is never split across lines
#' @param x character vector of note sentences
#' @keywords internal
#' @noRd
nbsp_comparisons <- function(x) {
  gsub(
    " ([=<>\u2264\u2265\u2260\u2248]) ",
    "\u00A0\\1\u00A0",
    x,
    perl = TRUE
  )
}

#' Write *R\u0302* as math in LaTeX, whose text fonts misplace the hat
#' @param x character vector of note sentences
#' @keywords internal
#' @noRd
latex_hats <- function(x) {
  if (!knitr::is_latex_output()) {
    return(x)
  }
  gsub("*R\u0302*", "$\\hat{R}$", x, fixed = TRUE)
}

#' The sample-size sentence of a model note: "*N* = 66." or, with details,
#' "*N* = 228, with 165 events." or "*N* = 2,148 observations in 537
#' clusters (4 per cluster)."
#' @param n number of observations
#' @param details text placed after the number (e.g., ", with 165 events")
#' @keywords internal
#' @noRd
n_sentence <- function(n, details = "") {
  paste0("*N* = ", format(n, big.mark = ","), details, ".")
}

#' The sample-size sentence of a model whose method writes no model
#' sentences: "*N* = 32." or, for mixed models, "*N* = 180 observations
#' (Subject: 18 clusters)."
#' @keywords internal
#' @noRd
model_n_sentence <- function(fit, formatter = the$variable_name_formatter) {
  # Meta-analyses: studies, or effect sizes, which may be several per study
  if (inherits(fit, "rma")) {
    return(paste0(
      "*k* = ", fit$k,
      if (inherits(fit, "rma.mv")) " effect sizes." else " studies."
    ))
  }
  # Pooled models: that of the analyses, if they have the same cases
  if (inherits(fit, "mira")) {
    n <- unique(purrr::map(fit$analyses, model_n_sentence, formatter = formatter))
    return(if (length(n) == 1) n[[1]])
  }
  # nobs() of survival models is the number of events
  if (inherits(fit, c("coxph", "survreg", "coxme")) && !inherits(fit, "svycoxph")) {
    return(survival_n_sentence(fit))
  }
  # nobs() of logistf models is the sum of the weights
  if (inherits(fit, "logistf")) {
    return(logistf_n_sentences(fit)[1])
  }
  n <- tryCatch(stats::nobs(fit), error = function(e) insight::n_obs(fit))
  if (length(n) != 1 || is.na(n)) {
    return(NULL)
  }
  clusters <- model_cluster_sizes(fit)
  if (length(clusters) == 0) {
    return(n_sentence(n))
  }
  labels <- purrr::map_chr(names(clusters), \(g) cluster_label(g, formatter))
  n_sentence(
    n,
    paste0(
      " observations (",
      paste0(labels, ": ", format(clusters, big.mark = ",", trim = TRUE), " clusters", collapse = "; "),
      ")"
    )
  )
}

#' Number of clusters of each grouping factor of a mixed model, named by
#' the grouping factor (outermost first for nlme), or NULL
#' @keywords internal
#' @noRd
model_cluster_sizes <- function(fit) {
  sizes <- if (inherits(fit, "merMod")) {
    lme4::ngrps(fit)
  } else if (inherits(fit, "rlmerMod")) {
    vapply(fit@flist, nlevels, integer(1))
  } else if (inherits(fit, "glmmTMB")) {
    vapply(fit$modelInfo$reTrms$cond$flist, nlevels, integer(1))
  } else if (inherits(fit, "lme")) {
    rev(fit$dims$ngrps[seq_len(fit$dims$Q)])
  } else if (inherits(fit, "clmm")) {
    fit$dims$nlev.gf
  } else if (inherits(fit, "stanreg") && !is.null(fit$glmod)) {
    vapply(fit$glmod$reTrms$flist, nlevels, integer(1))
  } else if (inherits(fit, "brmsfit") && NROW(fit$ranef) > 0) {
    # brms names nested clusters "outer:inner", and lme4 "inner:outer"
    n <- unlist(brms::ngrps(fit))
    names(n) <- purrr::map_chr(names(n), \(g) paste(rev(strsplit(g, ":", fixed = TRUE)[[1]]), collapse = ":"))
    n
  }
  if (length(sizes) == 0) {
    return(NULL)
  }
  stats::setNames(as.integer(sizes), names(sizes))
}
