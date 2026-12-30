# Clustered standard errors from a formula ----

#' Models whose standard errors the sandwich package can cluster, for
#' `vcov = ~cluster`
#' @keywords internal
#' @noRd
sandwich_cluster_classes <- c(
  "lm", "glm", "negbin", "mlm", "polr", "clm", "ivreg", "zeroinfl", "hurdle",
  # Refit as the models above
  "ols", "lrm", "orm"
)

#' Models whose methods read `vcov` themselves (e.g., fixest takes a formula),
#' or explain where their standard errors are chosen
#' @keywords internal
#' @noRd
own_vcov_classes <- c(
  "fixest", "fixest_multi", "plm", "lm_robust", "logistf", "flic", "flac", "rlmerMod",
  "glm_weightit", "ordinal_weightit", "multinom_weightit", "coxph_weightit",
  "aov", "aovlist", "afex_aov", "mixed", "manova"
)

#' Stop if `vcov` is a list
#'
#' parameters (0.32.0) ignores a list without a warning, so that a table would
#' have ordinary standard errors and a note about others.
#' @keywords internal
#' @noRd
check_vcov <- function(vcov, call = rlang::caller_env()) {
  if (is.list(vcov)) {
    cli::cli_abort(
      c(
        "{.arg vcov} cannot be a list.",
        i = "Give one kind of standard errors (e.g., {.code vcov = \"HC3\"} or {.code vcov = ~school}), which is used for every model, or a covariance matrix for a table of one model."
      ),
      call = call
    )
  }
  invisible(NULL)
}

#' Turn `vcov = ~cluster` into arguments that easystats understands
#'
#' parameters (0.32.0) ignores a formula without a warning, so that a table
#' would have ordinary standard errors. The same request, as the sandwich
#' function `vcovCL()` and its `cluster`, works.
#' @param models list of models
#' @param vcov,vcov_args the arguments of the user
#' @returns list with `vcov` and `vcov_args`, or `NULL` if they need no change
#' @keywords internal
#' @noRd
cluster_vcov <- function(models, vcov, vcov_args = NULL, call = rlang::caller_env()) {
  check_vcov(vcov, call = call)
  if (!inherits(vcov, "formula")) {
    return(NULL)
  }
  own <- purrr::map_lgl(models, \(m) inherits(m, own_vcov_classes) && !inherits(m, "mlm"))
  if (any(own)) {
    # In a list with other models, the table of each model reads the formula
    return(NULL)
  }
  supported <- purrr::map_lgl(models, \(m) class(m)[1] %in% sandwich_cluster_classes)
  if (!all(supported)) {
    unsupported <- class(models[[which(!supported)[1]]])[1]
    cli::cli_abort(
      c(
        "Standard errors cannot be clustered with a formula in {.arg vcov} for {.cls {unsupported}} models.",
        i = "Give {.arg vcov} a covariance matrix, or a function that computes one from the model, if the model's table can use it.",
        i = "Mixed models (e.g., {.fn lme4::lmer}) account for clusters with random effects."
      ),
      call = call
    )
  }
  list(
    vcov = "vcovCL",
    vcov_args = c(list(cluster = vcov), vcov_args[setdiff(names(vcov_args), "cluster")])
  )
}

#' Warn that `vcov` is ignored, for models whose tables cannot use it, and with
#' which parameters (0.32.0) ignores it without a warning
#' @keywords internal
#' @noRd
warn_vcov_ignored <- function(fit, vcov, call = rlang::caller_env()) {
  is_pooled <- inherits(fit, c("mira", "mipo"))
  is_bayesian <- inherits(fit, c("stanreg", "brmsfit"))
  if (is.null(vcov) || !(is_pooled || is_bayesian || inherits(fit, c("rq", "rqs", "gam", "geeglm", "gee")))) {
    return(invisible())
  }
  why <- if (is_pooled) {
    "The standard errors are pooled from those of the analyses."
  } else if (is_bayesian) {
    "The credible intervals are those of the posterior distribution."
  } else {
    "The standard errors are those of the model."
  }
  cli::cli_warn(
    c("{.arg vcov} is ignored for {.cls {class(fit)[1]}} models.", i = why),
    call = call
  )
}

#' The clusters of `vcov = "vcovCL"`, for the note (e.g., "School and Year")
#' @returns string, or `NULL` if the clusters are not given as a formula
#' @keywords internal
#' @noRd
cluster_names <- function(vcov_args) {
  cluster <- if (is.list(vcov_args)) vcov_args[["cluster"]]
  if (!inherits(cluster, "formula")) {
    return(NULL)
  }
  and_list(display_names(all.vars(cluster), active_labels()))
}
