# Panel regression tables (plm) ----

#' @param vcov for panel models (`plm::plm`), the covariance matrix of the
#'   coefficients behind the standard errors, tests, and intervals of the
#'   table and of the tests of lists of models: `NULL` (default), plm's
#'   ordinary estimate; a character string, `"HC0"` to `"HC4"` (cluster-robust
#'   estimates of that type, from `plm::vcovHC()`), `"vcovHC"`, `"vcovBK"`,
#'   `"vcovSCC"`, `"vcovNW"`, or `"vcovDC"` (the plm function of that name); a
#'   function that takes the model (e.g., `plm::vcovHC`); or a matrix. For
#'   other models, `vcov` is passed to [parameters::model_parameters()]
#'   through `...`.
#' @param vcov_args for panel models (`plm::plm`), a list of arguments passed
#'   to the function that `vcov` names (e.g., `list(cluster = "time")`).
#'   Default: `NULL` (none).
#' @details
#' For panel regressions fit with `plm::plm()` (fixed-effects or within,
#' random-effects, pooled, first-difference, and between models), the table
#' has the layout of `lm` tables, with *t* tests, or *z* tests for
#' random-effects models, as plm computes them. The fixed effects of within
#' models are not estimated, so they have no rows; [apa_note()] names them,
#' the estimator, and the numbers of units and periods. Robust standard errors
#' are requested with `vcov` and `vcov_args` (e.g., `vcov = "HC1"` for
#' cluster-robust standard errors clustered by unit, plm's default, or
#' `vcov_args = list(cluster = "time")` to cluster by period), and the note
#' says how they were computed. Standardized coefficients are not available.
#' Lists of models are compared with Wald *F* tests of the coefficients each
#' model adds to the previous one, from the covariance matrix that `vcov`
#' gives, with the number of clusters minus 1 as the denominator degrees of
#' freedom when standard errors are clustered. Models with instruments
#' (`y ~ x | z`) are not supported.
#' @references
#' Croissant, Y., & Millo, G. (2008). Panel data econometrics in R: The plm
#' package. *Journal of Statistical Software, 27*(2), 1--43.
#' \doi{10.18637/jss.v027.i02}
#' @export
#' @rdname apa_parameters
#' @examples
#' # Panel regression: investment by 10 firms over 20 years, with firm fixed
#' # effects and standard errors clustered by firm
#' if (requireNamespace("plm", quietly = TRUE)) {
#'   data("Grunfeld", package = "plm")
#'   plm::plm(
#'     inv ~ value + capital,
#'     data = Grunfeld,
#'     index = c("firm", "year"),
#'     model = "within"
#'   ) |>
#'     apa_parameters(
#'       vcov = "HC1",
#'       labels = c(inv = "Investment", value = "Market value", capital = "Capital stock")
#'     )
#' }
apa_parameters.plm <- function(
  fit,
  predictor_parameters = c(
    "Parameter",
    "Coefficient",
    "SE",
    "t",
    "z",
    "df_error",
    "p"
  ),
  starred = NA,
  bolded = NA,
  column_formats = NULL,
  t_with_df = TRUE,
  ci = getOption("apa7.ci", .95),
  vcov = NULL,
  vcov_args = NULL,
  ...,
  labels = NULL
) {
  local_call_labels(labels, column_formats, fit)
  check_model_class(fit, "apa_parameters", "plm")
  rlang::check_installed("plm", reason = "for tables of panel regressions.")
  if (is.null(column_formats)) {
    column_formats <- the$column_formats
  }
  names(predictor_parameters) <- NULL
  stop_iv_standardized(predictor_parameters)
  stop_plm_unsupported(fit)

  v <- plm_vcov(fit, vcov, vcov_args)
  d_b <- plm_parameters(fit, v, ci)
  text <- list(kind = "coefficients", names = d_b$Parameter)
  d_b$Parameter <- pretty_parameter_names(fit, d_b$Parameter)

  format_apa_parameters(
    d_b,
    predictor_parameters = predictor_parameters,
    starred = starred,
    bolded = bolded,
    column_formats = column_formats,
    t_with_df = t_with_df,
    note = list(model_sentences = plm_note_sentences(fit, v)),
    text = text
  )
}

# Panel regression fit statistics ----

#' @details
#' For panel regressions (`plm::plm`), the default metrics (`metrics =
#' NULL`) are *R*^2^ and the residual *SD*, and, for fixed-effects (within)
#' models, the within *R*^2^ (`R2_within`, the variance within units or
#' periods explained by the predictors, which is the *R*^2^ that plm
#' reports). The *R*^2^ of within models is that of the model with the fixed
#' effects, as for `fixest` models; for the other models, it is the *R*^2^
#' that plm reports, of the transformed data that each estimator fits (e.g.,
#' the first differences of first-difference models). `"all"` adds the
#' adjusted values. There is no *AIC*, because plm models have no likelihood.
#' @export
#' @rdname apa_performance
apa_performance.plm <- function(
  fit,
  metrics = NULL,
  column_formats = NULL,
  labels = NULL
) {
  local_call_labels(labels, column_formats, fit)
  check_model_class(fit, "apa_performance", "plm")
  rlang::check_installed("plm", reason = "for the fit of panel regressions.")
  stop_plm_unsupported(fit)
  if (is.null(column_formats)) {
    column_formats <- the$column_formats
  }
  names(metrics) <- NULL
  within <- plm_is_within(fit)
  if (is.null(metrics)) {
    metrics <- plm_default_metrics(list(fit))
  } else if (any(metrics == "all")) {
    metrics <- c("R2", "R2_adjusted", if (within) c("R2_within", "R2_within_adjusted"), "Sigma")
  }
  d <- plm_performance(fit)
  format_performance(d, metrics, column_formats) |>
    add_fit_text(fit, d, column_formats)
}

# Coefficients and covariance matrices of panel regressions ----

#' Stop for plm models that the tables do not support (instrumental-variable
#' and Hausman-Taylor models)
#' @keywords internal
#' @noRd
stop_plm_unsupported <- function(fit, call = rlang::caller_env()) {
  # plm formulas are Formula objects, whose length() is the numbers of parts
  # on each side (c(1, 2) with instruments)
  parts <- length(stats::formula(fit))
  iv <- length(parts) == 2 && parts[2] > 1
  if (iv || identical(fit$args$model, "ht")) {
    cli::cli_abort(
      c(
        "Panel regressions with instruments are not supported yet.",
        i = "{.fn parameters::model_parameters} supports them, and its output can be passed to {.fn apa_flextable}."
      ),
      call = call
    )
  }
  invisible(TRUE)
}

#' The covariance matrix of a plm model's coefficients
#'
#' @param vcov `NULL`, a character string ("HC0" to "HC4", or the name of a
#'   plm covariance function), a function of the model, or a matrix
#' @param vcov_args list of arguments passed to the function
#' @returns the matrix, with attributes `apa7_vcov` (the name of the plm
#'   function, "matrix", "function", or `NULL` for plm's ordinary estimate),
#'   `apa7_vcov_args` (the arguments), and plm's own attributes (e.g.,
#'   `cluster`)
#' @keywords internal
#' @noRd
plm_vcov <- function(fit, vcov = NULL, vcov_args = NULL, call = rlang::caller_env()) {
  vcov_args <- vcov_args %||% list()
  plm_functions <- c("vcovHC", "vcovBK", "vcovSCC", "vcovNW", "vcovDC")
  if (is.null(vcov)) {
    v <- stats::vcov(fit)
    kind <- NULL
  } else if (is.matrix(vcov)) {
    v <- vcov
    kind <- "matrix"
  } else if (is.function(vcov)) {
    # A plm function passed as a function is named as it would be as a string
    kind <- "function"
    for (name in plm_functions) {
      if (identical(vcov, getExportedValue("plm", name))) {
        kind <- name
      }
    }
    v <- do.call(vcov, c(list(fit), vcov_args))
  } else if (is.character(vcov) && length(vcov) == 1 && grepl("^HC[0-4]$", vcov)) {
    kind <- "vcovHC"
    vcov_args$type <- vcov
    v <- do.call(plm::vcovHC, c(list(fit), vcov_args))
  } else if (is.character(vcov) && length(vcov) == 1 && vcov %in% plm_functions) {
    kind <- vcov
    v <- do.call(getExportedValue("plm", vcov), c(list(fit), vcov_args))
  } else {
    cli::cli_abort(
      c(
        "{.arg vcov} must be {.val HC0} to {.val HC4}, the name of a plm covariance function, a function, or a matrix.",
        i = "The plm functions are {.val {plm_functions}}."
      ),
      call = call
    )
  }
  attr(v, "apa7_vcov") <- kind
  attr(v, "apa7_vcov_args") <- vcov_args
  v
}

#' Coefficients of a plm model, with plm's tests (t or z) from the covariance
#' matrix `v`, and intervals at level `ci`
#' @keywords internal
#' @noRd
plm_parameters <- function(fit, v, ci = getOption("apa7.ci", .95)) {
  # plm's own estimate needs no vcov (with one, summary() treats it as robust)
  co <- if (is.null(attr(v, "apa7_vcov", exact = TRUE))) {
    summary(fit)$coefficients
  } else {
    summary(fit, vcov = v)$coefficients
  }
  z <- colnames(co)[3] == "z-value"
  df <- if (z) Inf else stats::df.residual(fit)
  crit <- if (z) stats::qnorm(1 - (1 - ci) / 2) else stats::qt(1 - (1 - ci) / 2, df)
  est <- unname(co[, 1])
  se <- unname(co[, 2])
  out <- tibble::tibble(
    Parameter = rownames(co),
    Coefficient = est,
    SE = se,
    CI = ci,
    CI_low = est - crit * se,
    CI_high = est + crit * se
  )
  if (z) {
    out$z <- unname(co[, 3])
  } else {
    out$t <- unname(co[, 3])
    out$df_error <- df
  }
  out$p <- unname(co[, 4])
  out
}

# Fit statistics of panel regressions ----

#' Is a plm model a fixed-effects (within) model?
#' @keywords internal
#' @noRd
plm_is_within <- function(fit) {
  inherits(fit, "plm") && identical(fit$args$model, "within")
}

#' Default fit statistics of plm models, alone or in lists
#' @keywords internal
#' @noRd
plm_default_metrics <- function(models) {
  within <- all(purrr::map_lgl(models, plm_is_within))
  c("R2", if (within) "R2_within", "Sigma")
}

#' R2, adjusted R2, within R2 (for within models), and residual SD of a plm
#' model
#'
#' The R2 of within models is that of the model with the fixed effects (from
#' the residuals of the within model and the variance of the outcome), as
#' fixest reports it; plm's R2 of within models is the within R2.
#' @keywords internal
#' @noRd
plm_performance <- function(fit) {
  r2 <- summary(fit)$r.squared
  rss <- sum(stats::residuals(fit)^2)
  df_res <- stats::df.residual(fit)
  sigma <- sqrt(rss / df_res)
  if (!plm_is_within(fit)) {
    return(tibble::tibble(
      R2 = unname(r2[["rsq"]]),
      R2_adjusted = unname(r2[["adjrsq"]]),
      Sigma = sigma
    ))
  }
  y <- as.numeric(plm::pmodel.response(fit, model = "pooling"))
  n <- length(y)
  r2_total <- 1 - rss / sum((y - mean(y))^2)
  tibble::tibble(
    R2 = r2_total,
    R2_adjusted = 1 - (1 - r2_total) * (n - 1) / df_res,
    R2_within = unname(r2[["rsq"]]),
    R2_within_adjusted = unname(r2[["adjrsq"]]),
    Sigma = sigma
  )
}

# Wald tests of panel regressions ----

#' Wald F test of all the slopes of a plm model (against a model with only a
#' constant, or with only the fixed effects of within models), from the
#' covariance matrix `v`
#' @keywords internal
#' @noRd
plm_null_test <- function(fit, v) {
  slopes <- setdiff(names(stats::coef(fit)), "(Intercept)")
  if (length(slopes) == 0) {
    return(NULL)
  }
  w <- coef_wald(fit, slopes, df2 = plm_wald_df(fit, v), v = v)
  tibble::tibble(statistic = w$F, df1 = w$df_diff, df2 = w$df, p = w$p)
}

#' Denominator degrees of freedom of the Wald F tests of a plm model: the
#' number of clusters minus 1 when standard errors are clustered (as in
#' plm::pwaldtest()), the residual df otherwise
#' @keywords internal
#' @noRd
plm_wald_df <- function(fit, v) {
  kind <- attr(v, "apa7_vcov", exact = TRUE)
  cluster <- attr(v, "cluster", exact = TRUE)
  clustered <- identical(kind, "vcovHC") &&
    !identical(attr(v, "apa7_vcov_args", exact = TRUE)$method, "white1") &&
    !identical(attr(v, "apa7_vcov_args", exact = TRUE)$method, "white2")
  if (clustered && !is.null(cluster)) {
    d <- plm::pdim(fit)$nT
    return(if (cluster == "time") d$T - 1 else d$n - 1)
  }
  stats::df.residual(fit)
}

# Note sentences of panel regressions ----

#' Note sentences of a plm model: the estimator and its effects, the
#' standard errors, and N
#' @param v the covariance matrix from plm_vcov()
#' @keywords internal
#' @noRd
plm_note_sentences <- function(fit, v = NULL) {
  index <- names(plm::index(fit))
  d <- plm::pdim(fit)
  names_shown <- display_names(index[1:2], active_labels())
  effect <- fit$args$effect %||% "individual"
  effect_vars <- switch(
    effect,
    individual = 1,
    time = 2,
    twoways = 1:2,
    nested = 1:2
  )
  sizes <- c(d$nT$n, d$nT$T)
  effect_text <- and_list(paste0(
    names_shown[effect_vars],
    " (",
    format(sizes[effect_vars], big.mark = ",", trim = TRUE),
    " levels)"
  ))
  model <- fit$args$model
  estimator <- switch(
    model,
    within = paste0("a fixed-effects (within) panel regression with fixed effects for ", effect_text),
    random = paste0(
      "a random-effects panel regression with random effects for ",
      effect_text,
      plm_random_text(fit)
    ),
    pooling = "a pooled ordinary least squares regression of panel data",
    fd = "a first-difference panel regression",
    between = paste0(
      "a between panel regression of the means of each level of ",
      names_shown[if (effect == "time") 2 else 1]
    ),
    paste0("a panel regression (", model, ")")
  )
  c(
    paste0(
      "Estimates are from ", estimator,
      ", fit with the plm package ",
      cite("croissantPanelDataEconometrics2008"), "."
    ),
    plm_se_sentence(fit, v),
    n_sentence(
      d$nT$N,
      paste0(
        " observations in ",
        if (isTRUE(d$balanced)) "a balanced" else "an unbalanced",
        " panel (",
        paste0(names_shown, ": ", format(sizes, big.mark = ",", trim = TRUE), " levels", collapse = "; "),
        ")"
      )
    )
  )
}

#' ", estimated by the Swamy\u2013Arora method (theta = .86)" for
#' random-effects models
#' @keywords internal
#' @noRd
plm_random_text <- function(fit) {
  method <- fit$args$random.method %||% "swar"
  method_text <- switch(
    method,
    swar = "Swamy\u2013Arora",
    walhus = "Wallace\u2013Hussain",
    amemiya = "Amemiya",
    nerlove = "Nerlove",
    method
  )
  theta <- tryCatch(plm::ercomp(fit)$theta, error = function(e) NULL)
  theta_text <- if (is.numeric(theta) && !is.list(theta) && length(theta) > 0) {
    # Unbalanced panels have a theta for each unit, shown as a range unless
    # they round to the same value
    rng <- the$trim_leading_zero(range(theta))
    if (rng[1] == rng[2]) {
      paste0(" (*&theta;* = ", rng[1], ")")
    } else {
      paste0(" (*&theta;* from ", rng[1], " to ", rng[2], ")")
    }
  } else {
    ""
  }
  paste0(", estimated by the ", method_text, " method", theta_text)
}

#' How the standard errors of a plm model were computed, or NULL for plm's
#' ordinary estimate
#' @keywords internal
#' @noRd
plm_se_sentence <- function(fit, v) {
  kind <- attr(v, "apa7_vcov", exact = TRUE)
  if (is.null(kind)) {
    return(NULL)
  }
  args <- attr(v, "apa7_vcov_args", exact = TRUE) %||% list()
  index <- names(plm::index(fit))
  names_shown <- display_names(index[1:2], active_labels())
  d <- plm::pdim(fit)$nT
  cluster <- attr(v, "cluster", exact = TRUE) %||% "group"
  cluster_var <- if (cluster == "time") names_shown[2] else names_shown[1]
  n_clusters <- if (cluster == "time") d$T else d$n
  type <- args$type %||% "HC0"
  text <- switch(
    kind,
    vcovHC = if ((args$method %||% "arellano") %in% c("white1", "white2")) {
      paste0("heteroskedasticity-consistent (", type, ")")
    } else {
      paste0(
        "cluster-robust (", type, "), clustered by ", cluster_var,
        " (", format(n_clusters, big.mark = ",", trim = TRUE), " clusters)"
      )
    },
    vcovBK = paste0("panel-corrected (Beck", "\u2013", "Katz), clustered by ", cluster_var),
    vcovSCC = paste0("Driscoll", "\u2013", "Kraay estimates, robust to correlation across levels of ", names_shown[1]),
    vcovNW = "Newey\u2013West estimates (heteroskedasticity- and autocorrelation-consistent)",
    vcovDC = paste0("double-clustered by ", and_list(names_shown)),
    matrix = "from a user-supplied covariance matrix",
    "from a user-supplied covariance function"
  )
  paste0("Standard errors are ", text, ".")
}
