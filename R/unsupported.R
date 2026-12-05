# Model classes that inherit an apa7 method that does not fit them. Without
# these methods, they would get a table with wrong labels or notes, without
# an error.

# Methods that stop for unsupported models ----

#' @export
#' @noRd
apa_parameters.clogit <- function(fit, ...) stop_unsupported(fit)

#' @export
#' @noRd
apa_parameters.tobit <- function(fit, ...) stop_unsupported(fit)

#' @export
#' @noRd
apa_parameters.svyglm <- function(fit, ...) stop_unsupported(fit)

#' @export
#' @noRd
apa_performance.clogit <- function(fit, ...) stop_unsupported(fit)

#' @export
#' @noRd
apa_performance.tobit <- function(fit, ...) stop_unsupported(fit)

#' @export
#' @noRd
apa_performance.svyglm <- function(fit, ...) stop_unsupported(fit)

# Models that are not supported ----

#' Why a model class is not supported
#' @keywords internal
#' @noRd
unsupported_reasons <- list(
  clogit = c(
    "Conditional logistic regression models ({.cls clogit}) are not supported yet.",
    i = "They inherit from Cox models, but their exponentiated coefficients are odds ratios, not hazard ratios."
  ),
  tobit = c(
    "Tobit models ({.cls tobit}) are not supported yet.",
    i = "They inherit from parametric survival models, but their coefficients are effects on a censored outcome, not changes in log survival time."
  ),
  svyglm = c(
    "Survey-weighted generalized linear models ({.cls svyglm}) are not supported yet.",
    i = "Their standard errors and tests depend on the survey design, which the table and its note would not describe."
  )
)

#' Stop for a model class that is not supported
#' @param fit a model
#' @keywords internal
#' @noRd
stop_unsupported <- function(fit, call = rlang::caller_env()) {
  class_name <- intersect(class(fit), names(unsupported_reasons))[1]
  reason <- unsupported_reasons[[class_name]]
  cli::cli_abort(
    c(
      reason,
      i = "{.fn parameters::model_parameters} and {.fn performance::model_performance} support them, and their output can be passed to {.fn apa_flextable}."
    ),
    call = call
  )
}

#' Is a model of a class that is not supported?
#' @keywords internal
#' @noRd
is_unsupported_model <- function(fit) {
  inherits(fit, names(unsupported_reasons))
}

# Classes each method was built and tested for ----

#' Model classes that each table method was built and tested for (TAB-9)
#'
#' Keyed by generic, then by the class of the method that holds the code
#' (aliases such as `apa_parameters.bam <- apa_parameters.gam` share their
#' entry). Each entry lists the first classes (`class(fit)[1]`) of the models
#' the method is known to make the right table for. A model whose class is not
#' listed but that inherits the method (e.g., a `gamlss` model, which is also a
#' `gam`) gets the table with a warning. A new method, or a new class that a
#' method supports, is added here with a test.
#' @keywords internal
#' @noRd
checked_model_classes <- list(
  apa_parameters = list(
    aov = c("aov", "aovlist", "afex_aov", "manova"),
    betareg = "betareg",
    clm = "clm",
    clmm = "clmm",
    coxph = "coxph",
    gam = c("gam", "bam"),
    geeglm = "geeglm",
    glm = c("glm", "negbin"),
    glmmTMB = "glmmTMB",
    gls = "gls",
    lavaan = "lavaan",
    lm = "lm",
    lme = "lme",
    mediate = "mediate",
    medsens = "medsens",
    merMod = c("lmerMod", "glmerMod", "lmerModLmerTest"),
    mlm = "mlm",
    multinom = "multinom",
    polr = "polr",
    rlm = c("rlm", "lmrob"),
    rma = c("rma.uni", "rma.mv"),
    rq = "rq",
    rqs = "rqs",
    stanreg = "stanreg",
    brmsfit = "brmsfit",
    survreg = "survreg",
    zeroinfl = c("zeroinfl", "hurdle")
  ),
  apa_performance = list(
    betareg = "betareg",
    clmm = "clmm",
    coxph = "coxph",
    gam = c("gam", "bam"),
    geeglm = "geeglm",
    glm = c("glm", "negbin", "polr", "clm"),
    gls = "gls",
    lavaan = "lavaan",
    lm = c("lm", "aov"),
    lmrob = "lmrob",
    merMod = c("lmerMod", "glmerMod", "lmerModLmerTest", "glmmTMB", "lme"),
    mlm = "mlm",
    multinom = "multinom",
    rlm = "rlm",
    rma = c("rma.uni", "rma.mv"),
    rq = "rq",
    rqs = "rqs",
    stanreg = "stanreg",
    brmsfit = "brmsfit",
    survreg = "survreg",
    zeroinfl = c("zeroinfl", "hurdle")
  ),
  apa_anova = list(
    afex_aov = "afex_aov",
    anova = "anova",
    Anova.mlm = "Anova.mlm",
    aovlist = "aovlist",
    # glm models reach the lm method, which stops with its own error
    lm = c("lm", "aov", "glm", "negbin"),
    merMod = c("lmerMod", "lmerModLmerTest", "glmerMod"),
    mlm = c("mlm", "manova")
  )
)

#' Warn when a model inherits a method that was not checked for its class
#'
#' Warns once per session for each class and method (TAB-9).
#' @param fit model given to the method
#' @param generic name of the generic (e.g., `"apa_parameters"`)
#' @param method class of the method that holds the code (e.g., `"gam"`)
#' @keywords internal
#' @noRd
check_model_class <- function(fit, generic, method) {
  checked <- checked_model_classes[[generic]][[method]] %||% method
  cls <- class(fit)[1]
  if (cls %in% checked) {
    return(invisible(TRUE))
  }
  cli::cli_warn(
    c(
      "{.fn {generic}} has not been checked for models of class {.cls {cls}}.",
      i = "They get the table for {.cls {method}} models, whose labels, tests, or note may not fit them. Check the table before reporting it.",
      i = "To ask for support, open an issue at {.url https://github.com/wjschne/apa7/issues}."
    ),
    .frequency = "once",
    .frequency_id = paste("apa7_unchecked", generic, method, cls, sep = "_")
  )
  invisible(FALSE)
}

# Models without a table method ----

#' @export
#' @noRd
apa_parameters.default <- function(fit, ...) stop_no_method(fit, "apa_parameters")

#' @export
#' @noRd
apa_performance.default <- function(fit, ...) stop_no_method(fit, "apa_performance")

#' Stop for an object that no table method handles
#'
#' When the parameters (or performance) package supports the model, the
#' error gives a basic table made from its output, without an apa7 note.
#' @param fit the object given to the generic
#' @param generic name of the generic
#' @keywords internal
#' @noRd
stop_no_method <- function(fit, generic, call = rlang::caller_env()) {
  cls <- class(fit)[1]
  # The easystats function that the fallback uses works for the model (this
  # runs only when apa7 has no table, so trying it costs nothing otherwise)
  easystats_fun <- switch(
    generic,
    apa_parameters = parameters::model_parameters,
    apa_performance = performance::model_performance
  )
  supported <- !is.null(tryCatch(
    suppressMessages(suppressWarnings(easystats_fun(fit))),
    error = function(e) NULL
  ))
  fallback <- switch(
    generic,
    apa_parameters = "parameters::model_parameters(fit) |> apa_format_columns() |> apa_flextable()",
    apa_performance = "performance::model_performance(fit) |> apa_format_columns() |> apa_flextable()"
  )
  cli::cli_abort(
    c(
      "{.fn {generic}} has no table for objects of class {.cls {cls}}.",
      if (supported) {
        c(i = "The easystats packages support this model. For a basic table, without an apa7 note: {.code {fallback}}")
      },
      i = "{.fn {generic}} lists the models it supports in its help ({.code ?{generic}}).",
      i = "To ask for support, open an issue at {.url https://github.com/wjschne/apa7/issues}."
    ),
    call = call
  )
}
