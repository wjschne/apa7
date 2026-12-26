# Model classes that inherit an apa7 method that does not fit them. Without
# these methods, they would get a table with wrong labels or notes, without
# an error.

# Methods that stop for unsupported models ----

# Models without a table method ----

#' @export
#' @noRd
apa_parameters.default <- function(fit, ...) stop_no_method(fit, "apa_parameters")

#' @export
#' @noRd
apa_performance.default <- function(fit, ...) stop_no_method(fit, "apa_performance")

# Models that are not supported ----

#' Why a model class is not supported
#' @keywords internal
#' @noRd
unsupported_reasons <- list()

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
  length(unsupported_reasons) > 0 && inherits(fit, names(unsupported_reasons))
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
    aov = c("aov", "aovlist", "afex_aov", "manova", "mixed"),
    betareg = "betareg",
    clm = "clm",
    clmm = "clmm",
    clogit = "clogit",
    coxph = "coxph",
    coxph.penal = "coxph.penal",
    coxme = "coxme",
    fixest = "fixest",
    fixest_multi = "fixest_multi",
    gam = c("gam", "bam"),
    gee = "gee",
    geeglm = "geeglm",
    glm = c("glm", "negbin"),
    # Weighted for covariate balance (R/weightit.R)
    glm_weightit = "glm_weightit",
    ordinal_weightit = "ordinal_weightit",
    multinom_weightit = "multinom_weightit",
    coxph_weightit = "coxph_weightit",
    glmmTMB = "glmmTMB",
    # Firth logistic regression (R/logistf.R)
    logistf = "logistf",
    gls = "gls",
    ivreg = "ivreg",
    lavaan = "lavaan",
    lm = "lm",
    lme = "lme",
    mediate = "mediate",
    medsens = "medsens",
    merMod = c("lmerMod", "glmerMod", "lmerModLmerTest"),
    mipo = "mipo",
    mira = "mira",
    mlm = "mlm",
    multinom = "multinom",
    plm = "plm",
    polr = "polr",
    rlm = c("rlm", "lmrob"),
    # Robust linear mixed models (R/rlmer.R)
    rlmerMod = "rlmerMod",
    glmrob = "glmrob",
    rma = c("rma.uni", "rma.mv"),
    rq = "rq",
    rqs = "rqs",
    stanreg = "stanreg",
    brmsfit = "brmsfit",
    survreg = "survreg",
    psm = "psm",
    # rms models are refit as lm, glm, or clm models (R/rms.R)
    ols = c("ols", "lrm", "orm"),
    tobit = "tobit",
    lm_robust = "lm_robust",
    censReg = "censReg",
    vglm = "vglm",
    svyglm = c("svyglm", "svrepglm"),
    svyolr = "svyolr",
    svycoxph = c("svycoxph", "svrepcoxph"),
    zeroinfl = c("zeroinfl", "hurdle")
  ),
  apa_performance = list(
    betareg = "betareg",
    clmm = "clmm",
    # Conditional logistic and penalized Cox models: from the conditional or
    # penalized partial likelihood (AIC with the effective df)
    coxph = c("coxph", "clogit", "coxph.penal"),
    # Mixed-effects Cox models: from the integrated partial likelihood
    coxme = "coxme",
    fixest = "fixest",
    fixest_multi = "fixest_multi",
    gam = c("gam", "bam"),
    gee = "gee",
    geeglm = "geeglm",
    glm = c("glm", "negbin", "polr", "clm"),
    gls = "gls",
    ivreg = "ivreg",
    lavaan = "lavaan",
    lm = c("lm", "aov"),
    lmrob = "lmrob",
    # (Stops: they have no fit statistics)
    glm_weightit = c("glm_weightit", "ordinal_weightit", "multinom_weightit", "coxph_weightit"),
    glmrob = "glmrob",
    logistf = "logistf",
    merMod = c("lmerMod", "glmerMod", "lmerModLmerTest", "glmmTMB", "lme"),
    mira = "mira",
    mlm = "mlm",
    multinom = "multinom",
    plm = "plm",
    rlm = "rlm",
    rlmerMod = "rlmerMod",
    rma = c("rma.uni", "rma.mv"),
    rq = "rq",
    rqs = "rqs",
    stanreg = "stanreg",
    brmsfit = "brmsfit",
    survreg = c("survreg", "psm"),
    ols = c("ols", "lrm", "orm"),
    tobit = "tobit",
    lm_robust = "lm_robust",
    censReg = "censReg",
    vglm = "vglm",
    svyglm = c("svyglm", "svrepglm"),
    svyolr = "svyolr",
    svycoxph = c("svycoxph", "svrepcoxph"),
    zeroinfl = c("zeroinfl", "hurdle")
  ),
  apa_anova = list(
    afex_aov = "afex_aov",
    anova = "anova",
    Anova.mlm = "Anova.mlm",
    aovlist = "aovlist",
    # glm models reach the lm method, which stops with its own error
    lm = c("lm", "aov", "glm", "negbin"),
    mixed = "mixed",
    merMod = c("lmerMod", "lmerModLmerTest", "glmerMod"),
    mlm = c("mlm", "manova"),
    rlmerMod = "rlmerMod",
    svyglm = c("svyglm", "svrepglm", "svyolr")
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
check_model_class <- function(fit, generic, method, call = rlang::caller_env()) {
  checked <- checked_model_classes[[generic]][[method]] %||% method
  # (A Cox model without predictors is a "coxph.null" and a "coxph")
  cls <- setdiff(class(fit), "coxph.null")[1]
  if (cls %in% checked) {
    return(invisible(TRUE))
  }
  cli::cli_warn(
    c(
      "{.fn {generic}} has not been checked for models of class {.cls {cls}}.",
      i = "They get the table for {.cls {method}} models, whose labels, tests, or note may not fit them. Check the table before reporting it.",
      i = "To ask for support, open an issue at {.url https://github.com/wjschne/apa7/issues}."
    ),
    call = call,
    .frequency = "once",
    .frequency_id = paste("apa7_unchecked", generic, method, cls, sep = "_")
  )
  invisible(FALSE)
}

# Errors for objects without a table method ----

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
  # (Models with corrected predictions are not of class logistf)
  stop_flic(fit, call = call)
  if (is_emmeans_output(fit)) {
    cli::cli_abort(
      c(
        "{.fn {generic}} has no table for objects of class {.cls {cls}}.",
        i = "Use {.fn apa_means} for means and {.fn apa_contrasts} for contrasts from {.pkg emmeans}."
      ),
      call = call
    )
  }
  if (is_marginaleffects_output(fit)) {
    cli::cli_abort(
      c(
        "{.fn {generic}} has no table for objects of class {.cls {cls}}.",
        i = "Use {.fn apa_slopes} for slopes, {.fn apa_means} for predictions, and {.fn apa_contrasts} for comparisons and tests of hypotheses from {.pkg marginaleffects}."
      ),
      call = call
    )
  }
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
      i = "{.fn apa_supported_models} lists the classes apa7 makes tables for.",
      i = "To ask for support, open an issue at {.url https://github.com/wjschne/apa7/issues}."
    ),
    call = call
  )
}

#' Stop for a comparison of models that apa_performance() has no table for
#'
#' Without a fit-statistics table, the class's tests in
#' apa_performance_comparison() have not been checked and may not be valid
#' (e.g., *F* tests from changes in *R*^2^ for instrumental-variable models).
#' @param models list of models
#' @keywords internal
#' @noRd
stop_no_comparison <- function(models, call = rlang::caller_env()) {
  has_method <- function(fit) {
    # S4 models (e.g., lmerMod) dispatch on their superclasses too (merMod)
    classes <- .class2(fit)
    any(vapply(
      setdiff(classes, "default"),
      \(cl) !is.null(utils::getS3method("apa_performance", cl, optional = TRUE)),
      NA
    ))
  }
  without <- purrr::detect(models, \(m) !has_method(m))
  if (is.null(without)) {
    return(invisible(NULL))
  }
  cli::cli_abort(
    c(
      "{.fn apa_performance_comparison} cannot compare models of class {.cls {class(without)[1]}}.",
      i = "{.fn apa_performance} has no table for them, so their fit statistics and tests have not been checked.",
      i = "To ask for support, open an issue at {.url https://github.com/wjschne/apa7/issues}."
    ),
    call = call
  )
}
