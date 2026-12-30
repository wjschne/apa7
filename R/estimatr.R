# Robust regression tables of estimatr models ----

#' @details
#' For linear models with robust standard errors fit with
#' `estimatr::lm_robust()`, the table shows the coefficients with the
#' standard errors, degrees of freedom, and *p*-values that estimatr
#' computed, and confidence intervals at the level of `ci` (`0.95` by
#' default). The type of standard errors is set when
#' fitting the model (`se_type`), so `vcov` is ignored. With clustered
#' standard errors of type CR2 (estimatr's default for clustered data), each
#' coefficient's *t* test has its own Bell-McCaffrey degrees of freedom, so
#' the *df* are shown in a column. [apa_note()] names the type of standard
#' errors, the clustering variable and its number of clusters, the absorbed
#' fixed effects, and the weights. In lists of models, the change in *R*^2^
#' is tested with a robust Wald *F* test of the added coefficients, from
#' each model's covariance matrix, with the number of clusters minus 1 as
#' its denominator degrees of freedom when standard errors are clustered.
#' @references
#' Pustejovsky, J. E., & Tipton, E. (2018). Small-sample methods for
#' cluster-robust variance estimation and hypothesis testing in fixed
#' effects models. *Journal of Business & Economic Statistics, 36*(4),
#' 672--683. \doi{10.1080/07350015.2016.1247004}
#' @export
#' @rdname apa_parameters
apa_parameters.lm_robust <- function(
  fit,
  predictor_parameters = c(
    "Parameter",
    "Coefficient",
    "SE",
    "Std_Coefficient",
    "t",
    "df_error",
    "p"
  ),
  starred = NA,
  bolded = NA,
  column_formats = NULL,
  t_with_df = TRUE,
  ci = getOption("apa7.ci", .95),
  ...,
  labels = NULL
) {
  local_call_labels(labels, column_formats, fit)
  check_model_class(fit, "apa_parameters", "lm_robust")
  # Prevent warnings
  Parameter <- Std_Coefficient <- NULL
  names(predictor_parameters) <- NULL
  dots <- list(...)
  if (!is.null(dots[["vcov"]])) {
    cli::cli_warn(c(
      "{.arg vcov} is ignored for {.cls lm_robust} models.",
      i = "Set the type of standard errors when fitting the model (e.g., {.code estimatr::lm_robust(se_type = \"HC3\")})."
    ))
  }

  d_b <- lm_robust_parameters(fit, ci)
  text <- list(kind = "coefficients", names = d_b$Parameter)
  pretty <- format_model_terms(fit)
  d_b$Parameter <- pretty_or_raw(pretty, d_b$Parameter)

  # Standardized coefficients ("basic"), as for lm models
  if (wants_standardized(predictor_parameters)) {
    d_std <- parameters::standardise_parameters(fit, method = "basic") |>
      tibble::as_tibble() |>
      # The constant's beta is 0 by construction, so it is left blank (FMT-10)
      dplyr::mutate(Std_Coefficient = dplyr::if_else(
        Parameter == "(Intercept)", NA_real_, Std_Coefficient
      ))
    d_std$Parameter <- pretty_or_raw(pretty, d_std$Parameter)
    d_b <- d_b |>
      dplyr::left_join(
        dplyr::select(d_std, "Parameter", "Std_Coefficient"),
        by = "Parameter"
      )
  }

  format_apa_parameters(
    d_b,
    predictor_parameters = predictor_parameters,
    starred = starred,
    bolded = bolded,
    column_formats = column_formats,
    t_with_df = t_with_df,
    note = list(
      model_sentences = lm_robust_note_sentences(fit)
    ),
    text = text
  )
}

#' @details
#' For `estimatr::lm_robust()` models, the default metrics are `R2` and
#' `Sigma`, as for `lm` models, and `"all"` adds the adjusted *R*^2^ and
#' the information criteria (from the least-squares likelihood).
#' @export
#' @rdname apa_performance
apa_performance.lm_robust <- function(
  fit,
  metrics = c("R2", "Sigma"),
  column_formats = NULL,
  labels = NULL
) {
  local_call_labels(labels, column_formats, fit)
  check_model_class(fit, "apa_performance", "lm_robust")
  if (is.null(column_formats)) {
    column_formats <- the$column_formats
  }
  names(metrics) <- NULL
  if (any(metrics == "all")) {
    metrics <- c("R2", "R2_adjusted", "Sigma", "AIC", "AICc", "BIC")
  }
  d <- muffle_backtick_warning(
    performance::model_performance(fit, metrics = c("AIC", "AICc", "BIC"))
  ) |>
    tibble::as_tibble()
  d <- dplyr::bind_cols(d, lm_robust_performance(fit))
  format_performance(d, metrics, column_formats) |>
    add_fit_text(fit, d, column_formats)
}

# Parameters and fit statistics of estimatr models ----

#' Coefficients of an lm_robust model, with estimatr's standard errors,
#' degrees of freedom, and p-values, and intervals at level `ci`
#' @keywords internal
#' @noRd
lm_robust_parameters <- function(fit, ci = getOption("apa7.ci", .95)) {
  est <- unname(fit$coefficients)
  se <- unname(fit$std.error)
  df <- unname(fit$df)
  crit <- stats::qt(1 - (1 - ci) / 2, df)
  tibble::tibble(
    Parameter = fit$term,
    Coefficient = est,
    SE = se,
    CI = ci,
    CI_low = est - crit * se,
    CI_high = est + crit * se,
    t = unname(fit$statistic),
    df_error = df,
    p = unname(fit$p.value)
  )
}

#' R2, adjusted R2, and residual SD of an lm_robust model
#' @keywords internal
#' @noRd
lm_robust_performance <- function(fit) {
  tibble::tibble(
    R2 = fit$r.squared,
    R2_adjusted = fit$adj.r.squared,
    Sigma = sqrt(fit$res_var)
  )
}

#' Pretty names of parameters, or their raw names where there is none
#' @keywords internal
#' @noRd
pretty_or_raw <- function(pretty, raw) {
  out <- unname(pretty[raw])
  out[is.na(out)] <- raw[is.na(out)]
  out
}

# Note sentences of estimatr models ----

#' Note sentences of an lm_robust model: the standard errors, clusters,
#' fixed effects, weights, and N
#' @keywords internal
#' @noRd
lm_robust_note_sentences <- function(fit) {
  labels <- active_labels()
  call_name <- function(arg) {
    x <- fit$call[[arg]]
    if (is.null(x)) {
      return(NULL)
    }
    if (inherits(x, "formula")) {
      x <- x[[length(x)]]
    }
    vars <- all.vars(x)
    if (length(vars) == 0) {
      return(NULL)
    }
    and_list(display_names(vars, labels))
  }
  clusters <- if (isTRUE(fit$clustered)) {
    paste0(
      ", clustered by ",
      call_name("clusters") %||% "cluster",
      if (!is.null(fit$nclusters)) {
        paste0(" (", format(fit$nclusters, big.mark = ",", trim = TRUE), " clusters)")
      }
    )
  }
  se <- lm_robust_se_text(fit$se_type)
  c(
    if (!is.null(se)) paste0("Standard errors are ", se, clusters, "."),
    if (identical(fit$se_type, "CR2")) {
      paste0(
        "*t* tests have Bell", intToUtf8(8211), "McCaffrey degrees of freedom ",
        cite("pustejovskySmallsampleMethodsClusterrobust2018"),
        "."
      )
    },
    if (isTRUE(fit$fes)) {
      paste0("The model includes fixed effects of ", call_name("fixed_effects"), ".")
    },
    if (isTRUE(fit$weighted)) {
      weights <- call_name("weights")
      if (is.null(weights)) "Estimates are weighted." else paste0("Estimates are weighted by ", weights, ".")
    },
    n_sentence(fit$nobs)
  )
}

#' "heteroskedasticity-consistent (HC2)" and the like, or NULL for classical
#' standard errors
#' @keywords internal
#' @noRd
lm_robust_se_text <- function(se_type) {
  if (is.null(se_type) || identical(se_type, "classical")) {
    return(NULL)
  }
  if (grepl("^HC[0-9]$", se_type)) {
    return(paste0("heteroskedasticity-consistent (", se_type, ")"))
  }
  if (grepl("^CR[0-9]$", se_type)) {
    return(paste0("cluster-robust (", se_type, ")"))
  }
  if (identical(se_type, "stata")) {
    return("cluster-robust (CR1, as in Stata)")
  }
  paste0("robust (", se_type, ")")
}
