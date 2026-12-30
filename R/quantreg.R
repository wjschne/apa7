# Quantile regression tables ----

#' @param se for quantile regression models, the method of computing standard
#'   errors, passed to `quantreg::summary.rq()`: `"nid"` (default) for
#'   Hendricks-Koenker sandwich estimates, which allow the errors to differ
#'   across cases, `"iid"` for estimates that assume independent and
#'   identically distributed errors, `"ker"` for Powell kernel estimates, or
#'   `"boot"` for bootstrap estimates. (quantreg's own default for fewer than
#'   1,000 cases, `"rank"`, gives confidence intervals without standard
#'   errors.) For generalized estimating equations fit with `gee::gee()`,
#'   `"robust"` (default) for the sandwich estimates or `"naive"` for the
#'   model-based estimates. In lists of models, the Wald tests of the change
#'   in fit use the same kind of standard errors.
#' @param ci for quantile regression (`quantreg::rq`), `lavaan`,
#'   generalized estimating equation (`geepack::geeglm`), robust linear
#'   (`estimatr::lm_robust`), panel (`plm::plm`), `gee::gee`, survey-weighted
#'   ordinal (`survey::svyolr`), WeightIt, and
#'   pooled (`mice`: `mira` and `mipo`) models, the confidence level of the intervals shown when `predictor_parameters`
#'   includes `"CI"` (default: .95, or the level set with
#'   `apa7_defaults(ci = )`). For `mediation` objects, the level is set
#'   by `conf.level` in `mediation::mediate()`, and for Firth logistic
#'   regressions, by `alpha` in `logistf::logistf()`. For other models, pass `ci` in
#'   `...` to [parameters::model_parameters()].
#' @param quantiles for quantile regression models with several quantiles
#'   (`quantreg::rq(tau = c(.25, .5, .75))`), `"columns"` (default) to show
#'   each quantile's estimates side by side under a column spanner (e.g.,
#'   "\eqn{\tau}{tau} = .25"), or `"rows"` to stack them under heading rows
#' @details
#' For quantile regression models (`quantreg::rq`), coefficients are the
#' change in a quantile of the outcome (e.g., the median, with `tau = .5`)
#' per unit of the predictor, tested with *t* tests of the coefficient
#' divided by its standard error (see `se`). [apa_note()] names the quantile
#' and the kind of standard errors. Models with several quantiles show the
#' estimates of each quantile side by side (see `quantiles`).
#' @references
#' Hendricks, W., & Koenker, R. (1992). Hierarchical spline models for
#' conditional quantiles and the demand for electricity. *Journal of the
#' American Statistical Association, 87*(417), 58--68.
#' \doi{10.1080/01621459.1992.10475175}
#'
#' Koenker, R., & Bassett, G. (1978). Regression quantiles. *Econometrica,
#' 46*(1), 33--50. \doi{10.2307/1913643}
#'
#' Koenker, R., & Machado, J. A. F. (1999). Goodness of fit and related
#' inference processes for quantile regression. *Journal of the American
#' Statistical Association, 94*(448), 1296--1310.
#' \doi{10.1080/01621459.1999.10473882}
#' @export
#' @rdname apa_parameters
#' @examples
#' \donttest{
#' if (requireNamespace("quantreg", quietly = TRUE) &&
#'     requireNamespace("psych", quietly = TRUE)) {
#'   d <- psych::sat.act
#'   d$female <- as.integer(d$gender == 2)
#'   # ACT scores at the 25th, 50th, and 75th percentiles
#'   quantreg::rq(ACT ~ education + female, tau = c(.25, .5, .75), data = d) |>
#'     suppressWarnings() |>
#'     apa_parameters()
#' }
#' }
apa_parameters.rq <- function(
  fit,
  predictor_parameters = c("Parameter", "Coefficient", "SE", "t", "df_error", "p"),
  starred = NA,
  bolded = NA,
  column_formats = NULL,
  t_with_df = TRUE,
  se = c("nid", "iid", "ker", "boot"),
  ci = getOption("apa7.ci", .95),
  ...,
  labels = NULL
) {
  local_call_labels(labels, column_formats, fit)
  check_model_class(fit, "apa_parameters", "rq")
  rlang::check_installed("quantreg", reason = "for quantile regression tables.")
  se <- match.arg(se)
  if (is.null(column_formats)) {
    column_formats <- the$column_formats
  }
  names(predictor_parameters) <- NULL
  s <- summary(fit, se = se, ...)
  d_b <- rq_coefficients(s, fit, ci)
  format_apa_parameters(
    d_b,
    predictor_parameters = predictor_parameters,
    starred = starred,
    bolded = bolded,
    column_formats = column_formats,
    t_with_df = t_with_df,
    note = list(model_sentences = rq_note_sentences(fit, fit$tau, se)),
    text = list(kind = "coefficients", names = rownames(s$coefficients))
  )
}

#' @export
#' @rdname apa_parameters
apa_parameters.rqs <- function(
  fit,
  predictor_parameters = c("Parameter", "Coefficient", "SE", "t", "df_error", "p"),
  starred = NA,
  bolded = NA,
  column_formats = NULL,
  t_with_df = TRUE,
  se = c("nid", "iid", "ker", "boot"),
  ci = getOption("apa7.ci", .95),
  quantiles = c("columns", "rows"),
  ...,
  labels = NULL
) {
  local_call_labels(labels, column_formats, fit)
  check_model_class(fit, "apa_parameters", "rqs")
  rlang::check_installed("quantreg", reason = "for quantile regression tables.")
  se <- match.arg(se)
  quantiles <- match.arg(quantiles)
  if (is.null(column_formats)) {
    column_formats <- the$column_formats
  }
  names(predictor_parameters) <- NULL
  summaries <- summary(fit, se = se, ...)
  taus <- fit$tau
  labels <- paste0("*&tau;* = ", tau_text(taus))
  note <- list(model_sentences = rq_note_sentences(fit, taus, se))
  text <- purrr::map(seq_along(taus), \(i) {
    block <- rq_coefficients(summaries[[i]], fit, ci)
    block$raw <- rownames(summaries[[i]]$coefficients)
    block$Parameter <- column_formats$Parameter@formatter(block$Parameter)
    block$part <- i
    block
  }) |>
    dplyr::bind_rows()
  text <- parts_text(text, column_formats, headings = labels, heading_names = tau_text(taus))

  if (quantiles == "rows") {
    # Each quantile's estimates under a heading row, with the names formatted
    # here because the headings are added below
    name_formatter <- column_formats$Parameter@formatter
    pieces <- purrr::map(seq_along(taus), \(i) {
      block <- rq_coefficients(summaries[[i]], fit, ci)
      block$Parameter <- paste0("\u2003", name_formatter(block$Parameter))
      dplyr::bind_rows(tibble::tibble(Parameter = labels[i]), block)
    })
    column_formats$Parameter@formatter <- \(x, ...) x
    return(
      format_apa_parameters(
        dplyr::bind_rows(pieces),
        predictor_parameters = predictor_parameters,
        starred = starred,
        bolded = bolded,
        column_formats = column_formats,
        t_with_df = t_with_df,
        note = note
      ) |>
        labels_formatted() |>
        set_text(text)
    )
  }

  # Side by side: one table per quantile, joined under column spanners
  tables <- purrr::map(seq_along(taus), \(i) {
    format_apa_parameters(
      rq_coefficients(summaries[[i]], fit, ci),
      predictor_parameters = predictor_parameters,
      starred = starred,
      bolded = bolded,
      column_formats = column_formats,
      t_with_df = t_with_df,
      note = note
    )
  })
  record <- attr(tables[[1]], "apa_note", exact = TRUE)
  first <- colnames(tables[[1]])[1]
  pieces <- purrr::map(seq_along(tables), \(i) {
    tb <- tibble::as_tibble(tables[[i]])
    stats <- setdiff(colnames(tb), first)
    tb <- tb[stats]
    colnames(tb) <- paste0(labels[i], "_", stats)
    tb
  })
  out <- dplyr::bind_cols(tibble::as_tibble(tables[[1]])[first], pieces)
  attr(out, "apa_note") <- record
  set_text(as_apa7_tbl(out), text)
}

#' @details
#' For quantile regression models (`quantreg::rq`), `R1` is the
#' Koenker-Machado goodness of fit, *R*^1^: the proportional reduction in the
#' sum of weighted absolute residuals from the model with only an intercept
#' at the same quantile. It is the quantile regression counterpart of
#' *R*^2^, and it is usually smaller. The default metrics are `R1` and `AIC`.
#' Models with several quantiles get a row for each quantile. Lists of
#' nested models with the same quantile are compared in
#' [apa_performance_comparison()] by *R*^1^, *AIC*, and Wald *F* tests of the
#' added coefficients ([quantreg::anova.rq()], with Hendricks-Koenker
#' sandwich standard errors). Lists of models with several quantiles give an
#' error: fit each quantile separately.
#' @export
#' @rdname apa_performance
apa_performance.rq <- function(
  fit,
  metrics = c("R1", "AIC"),
  column_formats = NULL,
  labels = NULL
) {
  local_call_labels(labels, column_formats, fit)
  check_model_class(fit, "apa_performance", "rq")
  if (is.null(column_formats)) {
    column_formats <- the$column_formats
  }
  names(metrics) <- NULL
  if (any(metrics == "all")) {
    metrics <- c("R1", "AIC", "BIC")
  }
  d <- rq_performance(fit)
  format_performance(d, metrics, column_formats) |>
    add_fit_text(fit, d, column_formats)
}

#' @export
#' @rdname apa_performance
apa_performance.rqs <- function(
  fit,
  metrics = c("R1", "AIC"),
  column_formats = NULL,
  labels = NULL
) {
  local_call_labels(labels, column_formats, fit)
  check_model_class(fit, "apa_performance", "rqs")
  if (is.null(column_formats)) {
    column_formats <- the$column_formats
  }
  names(metrics) <- NULL
  if (any(metrics == "all")) {
    metrics <- c("R1", "AIC", "BIC")
  }
  d <- rq_performance(fit)
  text <- fit_rows_text(d, column_formats, labels = tau_text(fit$tau))
  format_performance(d, metrics, column_formats) |>
    tibble::add_column(Quantile = tau_text(fit$tau), .before = 1) |>
    as_apa7_tbl() |>
    set_text(text)
}

# Coefficients and fit statistics ----

#' Coefficients of a quantile regression model
#' @param s a `summary.rq` object
#' @keywords internal
#' @noRd
rq_coefficients <- function(s, fit, ci) {
  co <- s$coefficients
  df <- s$rdf
  half <- stats::qt(1 - (1 - ci) / 2, df) * co[, 2]
  tibble::tibble(
    Parameter = pretty_parameter_names(fit, rownames(co)),
    Coefficient = co[, 1],
    SE = co[, 2],
    CI = ci,
    CI_low = co[, 1] - half,
    CI_high = co[, 1] + half,
    t = co[, 3],
    df_error = df,
    p = co[, 4]
  )
}

#' Readable parameter names from parameters (e.g., Gender with its level)
#'
#' Names are matched without backticks, which parameters keeps for some
#' models (e.g., `coxph`) when variable names have spaces.
#' @param raw parameter names as the model or parameters gives them
#' @keywords internal
#' @noRd
pretty_parameter_names <- function(fit, raw) {
  pretty <- format_model_terms(fit)
  names(pretty) <- gsub("`", "", names(pretty), fixed = TRUE)
  out <- unname(pretty[gsub("`", "", raw, fixed = TRUE)])
  out[is.na(out)] <- raw[is.na(out)]
  out
}

#' Readable names of a model's terms
#'
#' parameters (0.32.0) reads every colon in the name of a coefficient as an
#' interaction, even one in a factor level (e.g., "No: other").
#' @param raw names of the coefficients in the table, if they may be fewer than
#'   those of the model (coefficients of redundant predictors are missing)
#' @returns character vector named by the coefficients
#' @keywords internal
#' @noRd
format_model_terms <- function(fit, raw = NULL) {
  pretty <- repair_colon_levels(parameters::format_parameters(fit), fit)
  if (is.null(raw) || length(raw) == length(pretty)) {
    return(pretty)
  }
  pretty_parameter_names(fit, raw)
}

#' Write terms that have a factor level with a colon as `g [No: other]`
#' @param pretty readable names, named by the coefficients
#' @keywords internal
#' @noRd
repair_colon_levels <- function(pretty, fit) {
  if (is.null(names(pretty)) || !any(grepl(":", names(pretty), fixed = TRUE))) {
    return(pretty)
  }
  frame <- tryCatch(as.list(stats::model.frame(fit)), error = function(e) NULL)
  factors <- purrr::keep(frame, \(x) is.factor(x) || is.character(x))
  levels_of <- purrr::map(factors, \(x) if (is.factor(x)) levels(x) else unique(x[!is.na(x)]))
  if (!any(grepl(":", unlist(levels_of), fixed = TRUE))) {
    return(pretty)
  }
  # The coefficient of each level, and how it is written
  known <- purrr::imap(levels_of, \(values, variable) {
    shown <- if (grepl("^(as[.])?(factor|ordered)[(]", variable)) all.vars(str2lang(variable))[1] else variable
    stats::setNames(paste0(shown, " [", values, "]"), paste0(variable, values))
  })
  known <- unlist(unname(known))
  known <- known[order(-nchar(names(known)))]
  has_colon <- which(grepl(":", names(known), fixed = TRUE))
  raw <- gsub("`", "", names(pretty), fixed = TRUE)
  raw <- sub("^(count|zero)_", "", raw)
  for (i in which(purrr::map_lgl(raw, \(r) any(purrr::map_lgl(names(known)[has_colon], grepl, r, fixed = TRUE))))) {
    parts <- term_parts(raw[i], known)
    if (all(is.na(parts$known))) {
      next
    }
    pretty[i] <- paste(dplyr::coalesce(parts$known, unname(pretty[match(parts$raw, raw)]), parts$raw), collapse = " \u00d7 ")
  }
  pretty
}

#' Split the name of a coefficient at its colons, except those in factor
#' levels
#' @param term name of a coefficient (e.g., "gNo: other:x")
#' @param known how terms are written, named by their coefficients, with the
#'   longest names first
#' @returns list with the parts as they are in the name (`raw`) and as they
#'   are written (`known`, `NA` if not in `known`)
#' @keywords internal
#' @noRd
term_parts <- function(term, known) {
  known <- known[purrr::map_lgl(names(known), \(x) grepl(x, term, fixed = TRUE))]
  # Private characters stand for the terms while the name is split
  marks <- if (length(known) > 0) intToUtf8(0xE000 + seq_along(known), multiple = TRUE)
  for (j in seq_along(known)) {
    term <- sub(paste0("(^|:)\\Q", names(known)[j], "\\E(?=:|$)"), paste0("\\1", marks[j]), term, perl = TRUE)
  }
  parts <- strsplit(term, ":", fixed = TRUE)[[1]]
  k <- match(parts, marks)
  list(raw = dplyr::coalesce(names(known)[k], parts), known = unname(known)[k])
}

#' Standardized coefficients (each times the standard deviation of its column
#' of the design matrix, divided by that of the outcome of a linear model)
#'
#' effectsize (1.0.3) stops if a factor level has a colon, so they are
#' computed here for those models.
#' @returns tibble with `Parameter` and `Std_Coefficient`
#' @keywords internal
#' @noRd
basic_standardized <- function(fit) {
  tryCatch(
    tibble::as_tibble(parameters::standardise_parameters(fit, method = "basic")),
    error = function(e) {
      b <- stats::coef(fit)
      x <- stats::model.matrix(fit)
      w <- stats::weights(fit) %||% rep(1, nrow(x))
      sd_of <- \(v) sqrt(sum(w * (v - stats::weighted.mean(v, w))^2) / (sum(w) - sum(w) / sum(w > 0)))
      sd_y <- if (isTRUE(insight::model_info(fit, verbose = FALSE)$is_linear)) sd_of(stats::model.response(stats::model.frame(fit))) else 1
      tibble::tibble(
        Parameter = names(b),
        Std_Coefficient = unname(b * apply(x, 2, sd_of)[names(b)] / sd_y)
      )
    }
  )
}

#' Fit statistics of a quantile regression model, one row per quantile
#' @keywords internal
#' @noRd
rq_performance <- function(fit) {
  taus <- fit$tau
  y <- fit$y
  if (is.null(y)) {
    y <- stats::model.response(stats::model.frame(fit))
  }
  res <- as.matrix(stats::residuals(fit))
  check_loss <- function(u, tau) sum(u * (tau - (u < 0)))
  r1 <- purrr::map_dbl(seq_along(taus), \(i) {
    # The intercept-only model at a quantile is the sample quantile
    q <- stats::quantile(y, taus[i], type = 1, names = FALSE)
    1 - check_loss(res[, i], taus[i]) / check_loss(y - q, taus[i])
  })
  tibble::tibble(
    R1 = r1,
    AIC = as.numeric(stats::AIC(fit)),
    BIC = as.numeric(stats::AIC(fit, k = log(length(y))))
  )
}

#' Wald tests of nested quantile regressions, each against the one before it
#'
#' From `quantreg::anova.rq()`, which tests the coefficients added to the
#' smaller model with an *F* statistic, using standard errors of the kind
#' given by `se` (Hendricks-Koenker sandwich estimates by default, as in the
#' tables). Models must have the same single quantile.
#' @param se kind of standard errors, as in `apa_parameters.rq()`
#' @returns tibble with `F`, `df_diff`, `df`, and `p` (missing for the first
#'   model and for pairs that cannot be tested)
#' @keywords internal
#' @noRd
rq_wald_tests <- function(models, se = "nid") {
  rows <- purrr::map(seq_along(models), \(i) {
    empty <- tibble::tibble(F = NA_real_, df_diff = NA_real_, df = NA_real_, p = NA_real_)
    if (i == 1) {
      return(empty)
    }
    # (anova() gives an error for models with the same coefficients)
    b <- lapply(models[c(i - 1, i)], \(m) names(stats::coef(m)))
    if (length(added_coefficients(b[[2]], b[[1]])) == 0 && length(added_coefficients(b[[1]], b[[2]])) == 0) {
      return(empty)
    }
    # quantreg warns that solutions with integer outcomes may be nonunique
    a <- run_test(suppressWarnings(stats::anova(models[[i - 1]], models[[i]], se = se))$table)
    if (is.null(a) || nrow(a) != 1) {
      return(empty)
    }
    tibble::tibble(F = a$Tn, df_diff = a$ndf, df = a$ddf, p = a$pvalue)
  })
  dplyr::bind_rows(rows)
}

#' Lists of quantile regressions with several quantiles give an error
#'
#' Their tables would need a spanner for each quantile of each model, and
#' quantreg's tests of two `rqs` fits are tests of equal slopes across
#' quantiles, not of nested models.
#' @keywords internal
#' @noRd
stop_rqs_list <- function(models, call = rlang::caller_env()) {
  if (length(models) < 2 || !any(purrr::map_lgl(models, \(m) inherits(m, "rqs")))) {
    return(invisible(NULL))
  }
  cli::cli_abort(
    c(
      "Lists of quantile regressions with several quantiles are not supported.",
      i = "Fit each quantile separately (e.g., {.code quantreg::rq(y ~ x, tau = .25)}) and compare the models of each quantile."
    ),
    call = call
  )
}

# Note sentences ----

#' Quantiles as text without leading zeros (e.g., .25 and .50)
#' @keywords internal
#' @noRd
tau_text <- function(tau) {
  vapply(tau, \(x) {
    # At least two decimals (.50), and more if needed (.333)
    digits <- max(2, nchar(sub("^[^.]*[.]?", "", as.character(x))))
    sub("^0", "", formatC(x, format = "f", digits = digits))
  }, character(1))
}

#' Note sentences for quantile regression models
#' @keywords internal
#' @noRd
rq_note_sentences <- function(fit, taus, se) {
  response <- variable_name_formatter(insight::find_response(fit))
  koenker <- cite("koenkerRegressionQuantiles1978")
  model_text <- if (length(taus) > 1) {
    paste0("quantile regressions ", koenker, " of ", response, " at *&tau;* = ", and_list(tau_text(taus)))
  } else if (taus == .5) {
    paste0("a quantile regression ", koenker, " of the median of ", response, " (*&tau;* = .50)")
  } else {
    paste0(
      "a quantile regression ", koenker, " of the ", tau_text(taus), " quantile of ",
      response, " (*&tau;* = ", tau_text(taus), ")"
    )
  }
  se_text <- c(
    nid = paste0("Hendricks", intToUtf8(8211), "Koenker sandwich estimates ", cite("hendricksHierarchicalSplineModels1992")),
    iid = "estimates that assume independent and identically distributed errors",
    ker = "Powell kernel estimates",
    boot = "bootstrap estimates"
  )
  c(
    paste0("Estimates are from ", model_text, "."),
    paste0("Standard errors are ", se_text[[se]], "."),
    n_sentence(NROW(fit$residuals))
  )
}
