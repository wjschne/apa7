# Classes apa7 makes tables for ----

#' Model classes and other objects that apa7 makes tables for
#'
#' Lists the classes of models and other objects that apa7's table functions
#' accept, as [insight::supported_models()] does for the easystats packages.
#' Use it to check whether apa7 makes a table for a model before reporting
#' it.
#'
#' The list of models comes from the record of the classes each table
#' method was checked for, so it changes with the code:
#'
#' 1. Each [apa_parameters()], [apa_performance()], and [apa_anova()] method
#'    lists the classes it was tested with. A model of another class that
#'    inherits a method still gets a table, with a warning that its class
#'    has not been checked; those classes are not listed.
#' 2. Classes that a method was checked for but that stop with an error
#'    pointing to another function (e.g., `glm` models in [apa_anova()]),
#'    and classes known to get a wrong table from a method they inherit,
#'    are listed with `supported = FALSE` and the reason in `note`.
#' 3. Objects that are not models but that table functions take (e.g.,
#'    `htest` objects in [apa_htest()], `psych::fa()` results in
#'    [apa_loadings()], and `modelbased::estimate_means()` or
#'    `emmeans::emmeans()` output in [apa_means()]) are added with `method = NA`.
#'
#' Lists of models are accepted wherever their models are
#' ([apa_parameters()] and [apa_performance_comparison()]).
#' [apa_performance_comparison()] compares models of the classes listed for
#' [apa_performance()]. [apa_means()], [apa_contrasts()], and [apa_slopes()]
#' take the models that the modelbased package supports, apart from Bayesian
#' models; [apa_collinearity()] takes the models that
#' [performance::check_collinearity()] supports. Data frames, which
#' [apa_descriptives()], [apa_cor()], [apa_chisq()], [apa_htest()],
#' [apa_reliability()], and [apa_n_factors()] take, are not listed.
#'
#' @returns a tibble with one row for each class and function:
#' * `class`: the first class of the object (`class(fit)[1]`)
#' * `apa_function`: the apa7 function that takes it
#' * `method`: the class of the method that makes the table (e.g., `merMod`
#'   for `lmerMod` models), or `NA` for objects that are not models
#' * `supported`: `TRUE` if the function makes a table, `FALSE` if it stops
#'   with an error
#' * `note`: limits of the support, or why a class is not supported
#' @seealso [insight::supported_models()] and [parameters::supported_models()]
#'   for the easystats packages, whose output [apa_format_columns()] and
#'   [apa_flextable()] can display.
#' @export
#' @examples
#' models <- apa_supported_models()
#' models
#'
#' # Is a class supported, and by which functions?
#' models[models$class == "lmerMod", ]
#'
#' # Classes with a coefficient table
#' unique(models$class[models$apa_function == "apa_parameters" & models$supported])
apa_supported_models <- function() {
  registered <- purrr::imap(checked_model_classes, \(methods, generic) {
    purrr::imap(methods, \(classes, method) {
      tibble::tibble(apa_function = generic, method = method, class = classes)
    }) |>
      purrr::list_rbind()
  }) |>
    purrr::list_rbind()

  refused <- purrr::imap(model_class_limits, \(limits, generic) {
    tibble::tibble(
      apa_function = generic,
      class = names(limits),
      limit_note = unname(limits)
    )
  }) |>
    purrr::list_rbind()

  models <- registered |>
    dplyr::left_join(refused, by = c("apa_function", "class")) |>
    dplyr::mutate(
      supported = is.na(.data$limit_note) | !startsWith(.data$limit_note, "Not supported"),
      note = sub("^Not supported: ", "", .data$limit_note)
    ) |>
    dplyr::select(-"limit_note")

  # Classes that stop with their own error (TAB-9)
  unsupported <- purrr::imap(unsupported_reasons, \(reason, cls) {
    text <- paste(
      vapply(reason, \(r) cli::ansi_strip(cli::format_inline(r)), character(1)),
      collapse = " "
    )
    generics <- c("apa_parameters", "apa_performance")
    tibble::tibble(
      class = cls,
      apa_function = generics,
      method = NA_character_,
      supported = FALSE,
      note = text
    )
  }) |>
    purrr::list_rbind()

  dplyr::bind_rows(models, unsupported, other_supported_inputs) |>
    dplyr::distinct(.data$class, .data$apa_function, .keep_all = TRUE) |>
    dplyr::select("class", "apa_function", "method", "supported", "note") |>
    dplyr::arrange(tolower(.data$class), .data$apa_function)
}

# Classes with limits on their support ----

#' Limits on the classes in `checked_model_classes`
#'
#' Keyed by generic, then by first class. A note that starts with "Not
#' supported: " marks a class that the method was checked for but that stops
#' with an error pointing to another function; other notes describe limits
#' of a class that is supported.
#' @keywords internal
#' @noRd
model_class_limits <- list(
  apa_parameters = c(
    censReg = "Not panel (random-effects) models, and not lists of models.",
    vglm = "Only models with the `VGAM::tobit()` family and a constant standard deviation, and not lists of models."
  ),
  apa_performance = c(
    censReg = "Not panel (random-effects) models, and not lists of models.",
    vglm = "Only models with the `VGAM::tobit()` family and a constant standard deviation, and not lists of models.",
    glm_weightit = "Not supported: Models fit with WeightIt have no ordinary likelihood, so they have no fit statistics. Use `apa_performance_comparison()` for Wald tests.",
    ordinal_weightit = "Not supported: Models fit with WeightIt have no ordinary likelihood, so they have no fit statistics. Use `apa_performance_comparison()` for Wald tests.",
    multinom_weightit = "Not supported: Models fit with WeightIt have no ordinary likelihood, so they have no fit statistics. Use `apa_performance_comparison()` for Wald tests.",
    coxph_weightit = "Not supported: Models fit with WeightIt have no ordinary likelihood, so they have no fit statistics. Use `apa_performance_comparison()` for Wald tests."
  ),
  apa_anova = c(
    glm = "Not supported: Generalized linear models have no F tests. Use `apa_parameters()` or `apa_performance_comparison()`.",
    negbin = "Not supported: Generalized linear models have no F tests. Use `apa_parameters()` or `apa_performance_comparison()`.",
    glmerMod = "Not supported: Generalized linear mixed models have no F tests. Use `apa_parameters()`.",
    rlmerMod = "Not supported: Use `apa_parameters()` or `apa_performance_comparison()` for robust mixed models."
  )
)

# Objects other than models that table functions take ----

#' Classes of objects that are not models, by table function
#' @keywords internal
#' @noRd
other_supported_inputs <- tibble::tribble(
  ~class, ~apa_function, ~note,
  "htest", "apa_htest", "t, Wilcoxon, correlation, chi-squared, Fisher's exact, McNemar's, one-way analysis of variance, Kruskal-Wallis, and Friedman tests.",
  "BFBayesFactor", "apa_htest", "From BayesFactor: t, correlation, proportion, and contingency table tests.",
  "estimate_means", "apa_means", "From `modelbased::estimate_means()`.",
  "estimate_contrasts", "apa_contrasts", "From `modelbased::estimate_contrasts()`.",
  "estimate_slopes", "apa_slopes", "From `modelbased::estimate_slopes()`.",
  "slopes", "apa_slopes", "From `marginaleffects::avg_slopes()` or `marginaleffects::slopes()`.",
  "comparisons", "apa_contrasts", "From `marginaleffects::avg_comparisons()` or `marginaleffects::comparisons()`: differences, ratios, and odds ratios.",
  "predictions", "apa_means", "From `marginaleffects::avg_predictions()` or `marginaleffects::predictions()`.",
  "predictions", "apa_contrasts", "Only with a `hypothesis` (e.g., `hypothesis = ~pairwise`).",
  "hypotheses", "apa_contrasts", "From `marginaleffects::hypotheses()`; not joint tests.",
  "emmGrid", "apa_means", "From `emmeans::emmeans()`.",
  "emmGrid", "apa_contrasts", "From `pairs()` or `emmeans::contrast()`, not `emmeans::emtrends()` or `emmeans::eff_size()`.",
  "emm_list", "apa_means", "The means from `emmeans::emmeans(fit, pairwise ~ x)`.",
  "emm_list", "apa_contrasts", "The contrasts from `emmeans::emmeans(fit, pairwise ~ x)`.",
  "easycorrelation", "apa_cor", "From `correlation::correlation()`.",
  "fa", "apa_loadings", "From `psych::fa()`.",
  "fa", "apa_factor_cor", "From `psych::fa()`.",
  "principal", "apa_loadings", "From `psych::principal()`.",
  "principal", "apa_factor_cor", "From `psych::principal()`.",
  "parameters_efa", "apa_loadings", "From `parameters::factor_analysis()`.",
  "parameters_efa", "apa_factor_cor", "From `parameters::factor_analysis()`.",
  "parameters_pca", "apa_loadings", "From `parameters::principal_components()`.",
  "parameters_pca", "apa_factor_cor", "From `parameters::principal_components()`.",
  "lavaan", "apa_loadings", "Confirmatory factor analyses.",
  "lavaan", "apa_factor_cor", "Confirmatory factor analyses.",
  "weightit", "apa_balance", "From `WeightIt::weightit()`, not longitudinal weights.",
  "matchit", "apa_balance", "From `MatchIt::matchit()`.",
  "n_factors", "apa_n_factors", "From `parameters::n_factors()`.",
  "parameters_clusters", "apa_clusters", "From `parameters::cluster_analysis()`, or `parameters::model_parameters()` of a `kmeans()` or `cluster::pam()` model.",
  "rma.uni", "apa_subgroups", "Meta-analyses without moderators.",
  "rma.uni", "apa_publication_bias", "Meta-analyses without moderators."
) |>
  dplyr::mutate(
    note = dplyr::if_else(
      .data$apa_function == "apa_factor_cor",
      paste(.data$note, "Only solutions with more than one correlated factor."),
      .data$note
    ),
    method = NA_character_,
    supported = TRUE
  )
