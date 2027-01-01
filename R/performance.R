# Performance tables ----

#' format model performance metrics in APA style
#'
#' @param fit a fitted model of any class that [apa_parameters()] accepts
#'   (except `aov`, `aovlist`, `afex_aov`, and `mixed`), or a named list of models
#' @param metrics fit statistics to display, named as in
#'   [performance::model_performance()] (e.g., `"R2"`, `"R2_adjusted"`,
#'   `"AIC"`, `"BIC"`, `"RMSE"`, `"Sigma"`). The defaults depend on the
#'   model: `R2` and `Sigma` for `lm`; `R2` (a pseudo-*R*^2^) and `AIC` for
#'   `glm`, ordinal, multinomial, zero-inflated, and hurdle models;
#'   `R2_marginal`, `R2_conditional`, and `ICC` for mixed models;
#'   `R2_adjusted`, `Deviance_explained`, and `AIC` for generalized additive
#'   models; and the fit indices listed under `apa_performance.lavaan()` for
#'   `lavaan` models. For meta-analyses and lists, `NULL` (default) chooses
#'   them.
#' @param column_formats column_formats object to format columns. If NULL, the default column_formats is used.
#' @param labels named character vector of variable labels, named by the
#'   variables (e.g., `c(education = "Years of education")`), for the tables
#'   that name variables: the outcomes of multivariate linear models and the
#'   instrumented predictors in the tests of instrumental-variable models.
#'   They are added to the default labels set with [apa7_defaults()] (and the
#'   `labels` of `column_formats`), and replace them for the variables they
#'   name. For lists of models, they apply to every model.
#'
#' @references
#' McFadden, D. (1974). Conditional logit analysis of qualitative choice
#' behavior. In P. Zarembka (Ed.), *Frontiers in econometrics* (pp. 105--142).
#' Academic Press.
#'
#' Nagelkerke, N. J. D. (1991). A note on a general definition of the
#' coefficient of determination. *Biometrika, 78*(3), 691--692.
#' \doi{10.1093/biomet/78.3.691}
#'
#' Nakagawa, S., & Schielzeth, H. (2013). A general and simple method for
#' obtaining \eqn{R^2} from generalized linear mixed-effects models. *Methods
#' in Ecology and Evolution, 4*(2), 133--142.
#' \doi{10.1111/j.2041-210x.2012.00261.x}
#'
#' Satorra, A., & Bentler, P. M. (1994). Corrections to test statistics
#' and standard errors in covariance structure analysis. In A. von Eye & C. C.
#' Clogg (Eds.), *Latent variables analysis: Applications for developmental
#' research* (pp. 399--419). Sage.
#'
#' Tjur, T. (2009). Coefficients of determination in logistic regression
#' models---A new proposal: The coefficient of discrimination. *The American
#' Statistician, 63*(4), 366--372. \doi{10.1198/tast.2009.08210}
#'
#' Yuan, K.-H., & Bentler, P. M. (2000). Three likelihood-based methods
#' for mean and covariance structure analysis with nonnormal missing data.
#' *Sociological Methodology, 30*(1), 165--200. \doi{10.1111/0081-1750.00078}
#' @return `apa7_tbl` (tibble)
#' @export
#'
#' @examples
#' lm(mpg ~ cyl + wt, data = mtcars) |>
#'    apa_performance() |>
#'    apa_flextable()
#' @section Other models:
#' Each method was built and tested for particular kinds of models. A model
#' of another class that inherits a method (e.g., a model that is also a
#' `glm`) gets that method's table with a warning, once per session, because
#' its labels, tests, or note may not fit the model; check the table before
#' reporting it. Objects that no method handles give an error. When the
#' easystats packages support the model, the error suggests a basic table
#' without an apa7 note (`performance::model_performance(fit) |> apa_format_columns() |>
#' apa_flextable()`). To ask for support of a model, open an issue at
#' <https://github.com/wjschne/apa7/issues>.
#' @order 1
apa_performance <- function(
  fit,
  metrics = c("R2", "Sigma"),
  column_formats = NULL,
  labels = NULL
) {
  check_unknown_columns(
    # (These models have an error of their own)
    metrics = if (!missing(metrics) && !inherits(fit, c("lavaan", "rma", "gam"))) metrics,
    column_formats = column_formats
  )
  UseMethod("apa_performance")
}

#' @export
#' @rdname apa_performance
apa_performance.lm <- function(
  fit,
  metrics = c("R2", "Sigma"),
  column_formats = NULL,
  labels = NULL
) {
  local_call_labels(labels, column_formats, fit)
  check_model_class(fit, "apa_performance", "lm")
  performance_table(fit, metrics = metrics, column_formats = column_formats, text = has_fit_text(fit))
}

#' @details
#' For `glm` objects, `R2` is the pseudo-*R*^2^ that [performance::r2()] selects for the model family (e.g., Tjur's *R*^2^ for logistic regression and Nagelkerke's *R*^2^ for count models). The header names the pseudo-*R*^2^ that was used. Because the residual standard deviation is not meaningful for most GLMs, the default metrics are `R2` and `AIC`.
#' @export
#' @rdname apa_performance
apa_performance.glm <- function(
  fit,
  metrics = c("R2", "AIC"),
  column_formats = NULL,
  labels = NULL
) {
  local_call_labels(labels, column_formats, fit)
  check_model_class(fit, "apa_performance", "glm")
  performance_table(fit, metrics = metrics, column_formats = column_formats, text = has_fit_text(fit))
}

#' @export
#' @rdname apa_performance
apa_performance.polr <- apa_performance.glm

#' @export
#' @rdname apa_performance
apa_performance.clm <- apa_performance.glm

#' @details
#' For mixed models (`lme4::lmer`, `lme4::glmer`, `glmmTMB::glmmTMB`, and `nlme::lme`), the default metrics are the marginal *R*^2^ (variance explained by the fixed effects), the conditional *R*^2^ (fixed and random effects), and the intraclass correlation (ICC), as computed by [performance::model_performance()].
#' @export
#' @rdname apa_performance
apa_performance.merMod <- function(
  fit,
  metrics = c("R2_marginal", "R2_conditional", "ICC"),
  column_formats = NULL,
  labels = NULL
) {
  local_call_labels(labels, column_formats, fit)
  check_model_class(fit, "apa_performance", "merMod")
  performance_table(fit, metrics = metrics, column_formats = column_formats, text = is_mixed_model(fit))
}

#' @export
#' @rdname apa_performance
apa_performance.glmmTMB <- apa_performance.merMod

#' @export
#' @rdname apa_performance
apa_performance.lme <- apa_performance.merMod

#' @details
#' For a list of models, each model's metrics are displayed in a row, labeled in a `Model` column by the list's names (or "Model 1", "Model 2", ... for unnamed elements). If `metrics` is `NULL` (default), each model's default metrics are used.
#' @export
#' @rdname apa_performance
#' @examples
#' list(
#'   `Cylinders` = lm(mpg ~ cyl, data = mtcars),
#'   `Cylinders and weight` = lm(mpg ~ cyl + wt, data = mtcars)
#' ) |>
#'   apa_performance()
apa_performance.list <- function(
  fit,
  metrics = NULL,
  column_formats = NULL,
  labels = NULL
) {
  local_call_labels(labels, column_formats, fit)
  Model <- NULL
  names(fit) <- model_names(fit)
  tables <- purrr::map(
    fit,
    \(f1) {
      args <- list(f1, column_formats = column_formats)
      if (!is.null(metrics)) {
        args$metrics <- metrics
      }
      do.call(apa_performance, args)
    }
  )
  records <- purrr::map(tables, \(x) attr(x, "apa_note", exact = TRUE))
  is_meta <- length(records) > 0 && all(purrr::map_lgl(records, \(r) identical(r$table, "meta_fit")))
  d <- (if (is_meta) align_meta_fit(tables) else purrr::map(tables, tibble::as_tibble)) |>
    dplyr::bind_rows(.id = "Model")
  # bind_rows() keeps the first model's values, which are not the list's (RET-3)
  fits <- purrr::map(tables, \(x) attr(x, "apa7_text", exact = TRUE))
  kinds <- unique(purrr::map_chr(fits, \(x) x$kind %||% "none"))
  attr(d, "apa7_text") <- if (identical(kinds, "htest")) {
    # Tests of instruments, named after the model
    text_parts(names(fit), fits, nrow(d))
  } else if (identical(kinds, "fit") && all(lengths(purrr::map(fits, "parameters")) == 1)) {
    # (Models with a row for each outcome or quantile have no single fit)
    text_parts(names(fit), NULL, nrow(d), fit = purrr::map(unname(fits), \(x) list(text = x, i = 1L)))
  }

  # Each model was aligned separately; re-align values across models
  value_columns <- setdiff(colnames(d), "Model")
  ci_columns <- value_columns[purrr::map_lgl(d[value_columns], is_ci_md)]
  d <- d |>
    dplyr::mutate(
      dplyr::across(dplyr::all_of(ci_columns), realign_ci),
      dplyr::across(
        dplyr::all_of(setdiff(value_columns, ci_columns)) & dplyr::where(is.character),
        align_chr
      )
    )

  # Fit-index tables of lavaan models keep their note
  if (length(records) > 0 && all(purrr::map_lgl(records, \(r) identical(r$table, "fit")))) {
    attr(d, "apa_note") <- merge_fit_note_records(records)
  }
  if (is_meta) {
    attr(d, "apa_note") <- note_record("meta_fit", records = unname(records), labels = names(fit))
  }
  as_apa7_tbl(d)
}

# Fit-index tables from the performance package ----

#' Evaluate an expression without what it prints
#'
#' performance prints (not as a message) that it cannot compute a statistic
#' (e.g., "Can't calculate log-loss."), which the table does not show.
#' @keywords internal
#' @noRd
quiet_output <- function(expr) {
  utils::capture.output(out <- expr)
  out
}

#' The metrics to ask performance for
#'
#' All of them, except for hurdle models, whose proper scoring rules (which
#' apa7 does not show) take the logarithm of negative numbers, with a warning.
#' @param models list of fitted models
#' @keywords internal
#' @noRd
metrics_to_compute <- function(models) {
  if (any(purrr::map_lgl(models, \(m) inherits(m, "hurdle")))) {
    return(c("AIC", "AICc", "BIC", "R2", "R2_adj", "RMSE", "SIGMA"))
  }
  "all"
}

#' The fit-index table of apa_performance.lm(), which other methods share
#'
#' Called by the methods directly (not through apa_performance()), so that
#' only the method that R dispatched to checks the model's class (TAB-9).
#' @param text store the values that `apa_text()` reads (RET-3)?
#' @keywords internal
#' @noRd
performance_table <- function(
  fit,
  metrics = c("R2", "Sigma"),
  column_formats = NULL,
  text = FALSE
) {
  if (any(metrics == "all")) {
    metrics <- c("AIC", "AICc", "BIC", "R2", "R2_adjusted", "RMSE", "Sigma")
  }

  header <- name <- NULL

  if (is.null(column_formats)) {
    column_formats <- the$column_formats
  }

  names(metrics) <- NULL

  d <- quiet_output(muffle_backtick_warning(performance::model_performance(fit, metrics = metrics_to_compute(list(fit))))) |>
    tibble::as_tibble() |>
    correct_criteria(list(fit))
  # Multinomial models report McFadden's R2 as R2
  if (inherits(fit, "multinom") && "R2" %in% colnames(d)) {
    d <- dplyr::rename(d, R2_McFadden = "R2")
  }

  out <- format_performance(d, metrics, column_formats)
  if (text) {
    attr(out, "apa7_text") <- fit_text(fit, d, column_formats)
  }
  out
}

# Formatting performance tables ----

#' Format a one-row tibble of model performance metrics
#' @param d tibble of metrics (e.g., from [performance::model_performance()])
#' @param metrics names of the metrics to show, in order
#' @keywords internal
#' @noRd
format_performance <- function(d, metrics, column_formats) {
  header <- name <- NULL
  # GLMs report a pseudo-R2 under its own name
  pr2 <- use_pseudo_r2(d, column_formats)
  d <- pr2$data
  column_formats <- pr2$column_formats

  prs <- column_formats@get_tibble

  d_new <- d

  for (pr in metrics) {
    if (!is.null(column_formats[[pr]])) {
      d_new <- dplyr::mutate(
        d_new,
        dplyr::across(dplyr::any_of(pr), column_formats[[pr]]@formatter)
      )
    }
  }

  pr_selector <- tibble::tibble(name = metrics) |>
    dplyr::left_join(prs, by = "name") |>
    dplyr::select(header, name) |>
    dplyr::mutate(
      header = ifelse(
        is.na(header),
        name,
        header
      )
    ) |>
    tibble::deframe()

  d_new |>
    dplyr::select(dplyr::any_of(pr_selector)) |>
    as_apa7_tbl()
}

#' Use a pseudo-R2 as the R2 column
#'
#' `performance` names pseudo-R2 columns by type (e.g., `R2_Tjur`). Copies the
#' first one found into `R2` and labels the `R2` and `deltaR2` headers with the
#' type, unless `R2` already exists or the headers were customized.
#' @param marginal whether the marginal *R*^2^ can be the `R2` column
#' @keywords internal
#' @noRd
use_pseudo_r2 <- function(data, column_formats, marginal = TRUE) {
  pseudo <- c(
    R2_Tjur = "Tjur",
    R2_Nagelkerke = "Nagelkerke",
    R2_McFadden = "McFadden",
    R2_CoxSnell = "Cox\u2013Snell",
    # Beta regression: Ferrari and Cribari-Neto's pseudo-R2
    R2_pseudo = "pseudo",
    # Robust regression (lmrob): Renaud and Victoria-Feser's robust R2
    R2_robust = "robust",
    # Mixed models: variance explained by the fixed effects
    R2_marginal = "marginal"
  )
  if (!marginal) {
    pseudo <- pseudo[names(pseudo) != "R2_marginal"]
  }
  found <- intersect(names(pseudo), colnames(data))
  if ("R2" %in% colnames(data) || length(found) == 0) {
    return(list(data = data, column_formats = column_formats))
  }
  found <- found[1]
  data$R2 <- data[[found]]
  label <- pseudo[[found]]
  for (cl in c("R2", "deltaR2")) {
    if (
      !is.null(column_formats[[cl]]) &&
        identical(column_formats[[cl]]@header, the$columns[[cl]]@header)
    ) {
      column_formats[[cl]]@header <- paste0(
        column_formats[[cl]]@header,
        "~",
        label,
        "~"
      )
      column_formats[[cl]]@latex <- sub(
        "\\$$",
        paste0("_{\\\\text{", label, "}}$"),
        column_formats[[cl]]@latex
      )
    }
  }
  # Define the pseudo-R2 in table notes, unless a definition was given
  definitions <- c(
    R2_Tjur = paste0("Tjur's coefficient of discrimination ", cite("tjurCoefficientsDeterminationLogistic2009")),
    R2_Nagelkerke = paste0("Nagelkerke's pseudo-*R*^2^ ", cite("nagelkerkeNoteGeneralDefinition1991")),
    R2_McFadden = paste0("McFadden's pseudo-*R*^2^ ", cite("mcfaddenConditionalLogitAnalysis1974")),
    R2_pseudo = paste0(
      "pseudo-*R*^2^, the squared correlation of the linear predictor and the link-transformed outcome ",
      cite("ferrariBetaRegressionModelling2004")
    ),
    R2_robust = paste0("robust *R*^2^ ", cite("renaudRobustCoefficientDetermination2010")),
    R2_marginal = marginal_r2_definition()
  )
  if (
    found %in% names(definitions) &&
      !is.null(column_formats$R2) &&
      length(column_formats$R2@abbreviation) == 0
  ) {
    column_formats$R2@abbreviation <- definitions[[found]]
  }
  # The change in R2 names the same pseudo-R2
  if (
    !is.null(column_formats$deltaR2) && !is.null(column_formats$R2) &&
      identical(column_formats$deltaR2@abbreviation, the$columns$deltaR2@abbreviation)
  ) {
    column_formats$deltaR2@abbreviation <- paste0("change in ", column_formats$R2@header)
  }
  list(data = data, column_formats = column_formats)
}

#' Definition of the marginal R2 in table notes
#' @keywords internal
#' @noRd
marginal_r2_definition <- function() {
  paste0("variance explained by fixed effects ", cite("nakagawaGeneralSimpleMethod2013"))
}

# Muffling insight warnings ----

#' Evaluate an expression without insight's warning about backticked names
#'
#' insight warns about variable names that must be quoted in backticks (e.g.,
#' `` `SAT-V` ``) whenever performance checks a model's formula. Tables are
#' easier to read with such names, and the performance metrics and tests
#' that apa7 uses give the same results with them, so this warning (and only
#' this one) is muffled. Other warnings pass through.
#' @param expr expression to evaluate
#' @returns the value of `expr`
#' @keywords internal
#' @noRd
muffle_backtick_warning <- function(expr) {
  withCallingHandlers(
    expr,
    warning = function(w) {
      # (The second is of Cox models without predictors)
      if (grepl("syntactically invalid variable names|Model has zero degrees of freedom", conditionMessage(w))) {
        invokeRestart("muffleWarning")
      }
    }
  )
}
