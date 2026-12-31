# Default degrees of freedom of linear mixed models ----

# Kenward-Roger works with matrices that have a row and a column for each
# row of the data, so its time grows with about the cube of the rows (2 s for
# 1,000 rows, 13 s for 2,000, and 45 s for 3,000)
kenward_max_rows <- 2000

#' Default method of approximating the degrees of freedom
#' @param n number of rows of the data
#' @param instead code that asks for Kenward-Roger, for the message
#' @returns `"kenward"`, or `"satterthwaite"` for large data sets, with a
#'   message (once per session)
#' @keywords internal
#' @noRd
default_mixed_df_method <- function(n, instead) {
  if (n <= kenward_max_rows) {
    return("kenward")
  }
  rlang::check_installed(
    "lmerTest",
    reason = paste0("for Satterthwaite degrees of freedom (or use `", instead, "`).")
  )
  cli::cli_inform(
    c(
      i = "Degrees of freedom are Satterthwaite approximations, because Kenward-Roger is slow with more than {format(kenward_max_rows, big.mark = ',')} rows.",
      i = "Use {.code {instead}} for Kenward-Roger."
    ),
    .frequency = "regularly",
    .frequency_id = "apa7_satterthwaite_default"
  )
  "satterthwaite"
}

# Parameter tables of lme4 and glmmTMB models ----

#' @param random for mixed models, if `TRUE` (default), random-effect standard deviations and correlations (and the residual standard deviation, for linear mixed models) are displayed below the fixed effects.
#' @param effect_headings for mixed models, if `TRUE` (default), the fixed and random effects are introduced by heading rows ("Fixed effects" and "Random effects"), with the effects indented below them. Headings are added only when random effects are displayed. The random-effects heading names the statistic of the *SD* (or variance) rows (e.g., "Random effects (*SD*)"), and each cluster (grouping factor) gets a subheading with its terms indented below it; correlation (or covariance) rows name their own statistic (e.g., "*r* (Constant, Days)"). Without headings, each random-effect label names its cluster and statistic (e.g., "Subject: *SD* (Days)").
#' @param random_scale for mixed models, `"sd"` (default) displays random effects as standard deviations (*SD*) and correlations (*r*), and `"variance"` displays them as variances (*Var*) and covariances (*Cov*).
#' @details
#' For mixed models fit with `lme4` (`lmer` and `glmer`), fixed effects are displayed as for `lm` and `glm` models. For linear mixed models, *t* tests and confidence intervals use Kenward-Roger degrees of freedom by default (`ci_method = "kenward"`, which requires the pbkrtest package), or Satterthwaite's with more than 2,000 rows of data, for which Kenward-Roger is slow; pass another `ci_method` (e.g., `"satterthwaite"`, which requires lmerTest, or `"wald"`) to change this. When the degrees of freedom differ across fixed effects, they are shown in a *df* column rather than in the *t* column header. Random-effect rows show only the estimated standard deviation (*SD*) or correlation (*r*), or with `random_scale = "variance"`, the variance (*Var*) or covariance (*Cov*), grouped by cluster (grouping factor) under a subheading for each cluster, with nested clusters named, e.g., "Classroom in School". The fixed and random effects are introduced by heading rows (`effect_headings = TRUE`). The random-effects heading names the statistic of the *SD* or variance rows (e.g., "Random effects (*SD*)"), and correlation or covariance rows name their own (e.g., "*r* (Constant, Days)"). [apa_note()] defines the symbols.
#' @export
#' @rdname apa_parameters
#' @examples
#' \donttest{
#' if (requireNamespace("lme4", quietly = TRUE) &&
#'     requireNamespace("pbkrtest", quietly = TRUE)) {
#'   lme4::lmer(Reaction ~ Days + (Days | Subject), data = lme4::sleepstudy) |>
#'     apa_parameters()
#' }
#' }
apa_parameters.merMod <- function(
  fit,
  predictor_parameters = c(
    "Parameter",
    "Coefficient",
    "SE",
    "Exp_Coefficient",
    "t",
    "z",
    "df_error",
    "p"
  ),
  starred = NA,
  bolded = NA,
  column_formats = NULL,
  t_with_df = TRUE,
  exponentiate = NULL,
  random = TRUE,
  effect_headings = TRUE,
  random_scale = c("sd", "variance"),
  equivalence = NULL,
  ...,
  labels = NULL
) {
  local_call_labels(labels, column_formats, fit)
  check_model_class(fit, "apa_parameters", "merMod")
  if (is.null(column_formats)) {
    column_formats <- the$column_formats
  }
  names(predictor_parameters) <- NULL
  random_scale <- match.arg(random_scale)

  dots <- list(...)
  is_glmm <- inherits(fit, "glmerMod")
  if (!is_glmm && is.null(dots$ci_method)) {
    dots$ci_method <- default_mixed_df_method(stats::nobs(fit), "ci_method = \"kenward\"")
  }

  d_b <- do.call(
    model_parameters,
    c(list(fit, effects = "fixed"), dots)
  ) |>
    tibble::as_tibble()

  # Format variable names here, because random-effect labels are built below
  name_formatter <- column_formats$Parameter@formatter
  original_names <- d_b$Parameter
  d_b$Parameter <- name_formatter(format_model_terms(fit))

  if (is_glmm && is.null(exponentiate)) {
    exponentiate <- stats::family(fit)$link %in% c("logit", "log")
  }
  equivalence_note <- ratio <- NULL
  if (!is.null(equivalence)) {
    if (is_glmm && exponentiate && any(c("Exp_Coefficient", "Exp_CI") %in% predictor_parameters)) {
      ratio <- ratio_name(fit)
    }
    shown_formats <- column_formats
    shown_formats$Parameter@formatter <- \(x, ...) x
    added <- add_coefficient_equivalence(
      d_b,
      fit,
      original_names,
      equivalence,
      predictor_parameters = predictor_parameters,
      column_formats = shown_formats,
      df = d_b$df_error %||% Inf,
      ci = dots[["ci"]],
      ratio = ratio
    )
    d_b <- added$d_b
    predictor_parameters <- added$predictor_parameters
    equivalence_note <- added$note
  }

  if (is_glmm) {
    if (exponentiate) {
      d_b <- add_exp_columns(d_b, predictor_parameters)
      column_formats <- label_exp_columns(
        column_formats,
        exp_coefficient_label(fit)
      )
    }
  }

  # z tests have infinite df, which should not be displayed
  if ("df_error" %in% colnames(d_b) && all(is.infinite(d_b$df_error))) {
    d_b$df_error <- NULL
  }
  # Before the rows of random effects, which have no tests, are added
  text <- fixed_effects_text(d_b, original_names, column_formats)
  if (!is.null(ratio)) text$default <- ratio_text_statistics

  random_abbreviations <- NULL
  if (random) {
    d_r <- parameters::model_parameters(fit, effects = "random", ci = NULL) |>
      tibble::as_tibble()
    random_rows <- random_effect_rows(
      d_r,
      name_formatter,
      column_accuracy(column_formats, "Coefficient"),
      scale = random_scale,
      symbols_in_labels = !effect_headings
    )
    kinds <- attr(random_rows, "kinds")
    text$random <- attr(random_rows, "text")
    random_abbreviations <- random_effect_abbreviations(random_scale, kinds)
    d_b$Coefficient <- signs::signs(d_b$Coefficient, accuracy = column_accuracy(column_formats, "Coefficient"))
    d_b <- mixed_effect_sections(
      d_b,
      random_rows,
      headings = effect_headings,
      random_heading = random_effects_heading(random_scale, kinds)
    )
  }

  # Names were formatted above
  column_formats$Parameter@formatter <- \(x, ...) x

  format_apa_parameters(
    d_b,
    predictor_parameters = predictor_parameters,
    starred = starred,
    bolded = bolded,
    column_formats = column_formats,
    t_with_df = t_with_df,
    note = list(
      n = model_n_sentence(fit),
      vcov = used_vcov_sentence(fit, ...),
      df_method = if (!is_glmm) dots$ci_method,
      random_abbreviations = random_abbreviations,
      equivalence = equivalence_note
    )
  ) |>
    labels_formatted() |>
    set_text(text)
}

#' @details
#' For mixed models fit with `glmmTMB::glmmTMB()`, fixed effects are tested with *z* tests, and random effects are displayed as for `lme4` models. Coefficients of log and logit links are exponentiated by default (e.g., *IRR* for Poisson and negative binomial models). When the model has a zero-inflation part (`ziformula`) or a dispersion part (`dispformula`), each part is introduced by a heading row ("Conditional model", "Zero-inflation model", or "Dispersion model"), and only the conditional model's coefficients are exponentiated. A dispersion parameter that is not modeled (i.e., without a `dispformula`) is not displayed.
#' @export
#' @rdname apa_parameters
#' @examples
#' \donttest{
#' if (requireNamespace("glmmTMB", quietly = TRUE)) {
#'   data(Salamanders, package = "glmmTMB")
#'   glmmTMB::glmmTMB(
#'     count ~ mined + (1 | site),
#'     ziformula = ~ mined,
#'     family = poisson,
#'     data = Salamanders
#'   ) |>
#'     apa_parameters()
#' }
#' }
apa_parameters.glmmTMB <- function(
  fit,
  predictor_parameters = c(
    "Parameter",
    "Coefficient",
    "SE",
    "Exp_Coefficient",
    "t",
    "z",
    "df_error",
    "p"
  ),
  starred = NA,
  bolded = NA,
  column_formats = NULL,
  t_with_df = TRUE,
  exponentiate = NULL,
  random = TRUE,
  effect_headings = TRUE,
  random_scale = c("sd", "variance"),
  ...,
  labels = NULL
) {
  local_call_labels(labels, column_formats, fit)
  check_model_class(fit, "apa_parameters", "glmmTMB")
  if (is.null(column_formats)) {
    column_formats <- the$column_formats
  }
  names(predictor_parameters) <- NULL

  random_scale <- match.arg(random_scale)
  mp <- model_parameters(fit, effects = "fixed", ...)
  d_b <- tibble::as_tibble(mp)
  if (!("Component" %in% colnames(d_b))) {
    d_b$Component <- "conditional"
  }
  # A dispersion parameter that is not modeled has no standard error
  d_b <- d_b[!(d_b$Component == "dispersion" & is.na(d_b$SE)), ]

  # Format variable names here, because headings and random-effect labels are
  # built below
  name_formatter <- column_formats$Parameter@formatter
  pretty <- repair_colon_levels(attr(mp, "pretty_names"), fit)
  labels <- unname(pretty[d_b$Parameter])
  labels[is.na(labels)] <- d_b$Parameter[is.na(labels)]
  original_names <- d_b$Parameter
  d_b$Parameter <- name_formatter(labels)

  # Only the conditional model is exponentiated (e.g., IRR), because the
  # zero-inflation and dispersion parts have other links and meanings
  if (is.null(exponentiate)) {
    exponentiate <- stats::family(fit)$link %in% c("logit", "log")
  }
  if (exponentiate) {
    d_b <- add_exp_columns(d_b, predictor_parameters)
    not_conditional <- d_b$Component != "conditional"
    for (col in intersect(c("Exp_Coefficient", "Exp_CI_low", "Exp_CI_high"), colnames(d_b))) {
      d_b[[col]][not_conditional] <- NA
    }
    column_formats <- label_exp_columns(
      column_formats,
      exp_coefficient_label(fit)
    )
  }

  # z tests have infinite df, which should not be displayed
  if ("df_error" %in% colnames(d_b) && all(is.infinite(d_b$df_error))) {
    d_b$df_error <- NULL
  }
  component_headings <- c(
    conditional = "Conditional model",
    zero_inflated = "Zero-inflation model",
    dispersion = "Dispersion model"
  )
  # Before the rows of random effects, which have no tests, are added
  text <- fixed_effects_text(d_b, original_names, column_formats, headings = component_headings)

  d_r <- NULL
  random_abbreviations <- NULL
  # Models without random effects (e.g., a beta regression with a dispersion
  # formula) have no random-effect rows
  if (random && length(insight::find_random(fit, flatten = TRUE)) == 0) {
    random <- FALSE
  }
  if (random) {
    d_r <- parameters::model_parameters(fit, effects = "random", ci = NULL) |>
      tibble::as_tibble()
    if (!("Component" %in% colnames(d_r))) {
      d_r$Component <- "conditional"
    }
    d_b$Coefficient <- signs::signs(d_b$Coefficient, accuracy = column_accuracy(column_formats, "Coefficient"))
    # Rows are made for each part, because covariances use the SDs of the
    # same part
    d_r <- purrr::map(unique(d_r$Component), \(component) {
      part <- d_r[d_r$Component == component, ]
      rows <- random_effect_rows(
        part,
        name_formatter,
        column_accuracy(column_formats, "Coefficient"),
        scale = random_scale,
        symbols_in_labels = !effect_headings
      )
      kinds <- attr(rows, "kinds")
      rows$Component <- component
      rows$.kinds <- paste(kinds, collapse = " ")
      rows
    })
    text$random <- random_parts_text(
      purrr::map(d_r, \(rows) attr(rows, "text")),
      component = purrr::map_chr(d_r, \(rows) rows$Component[1]),
      headings = component_headings
    )
    d_r <- dplyr::bind_rows(d_r)
    random_abbreviations <- random_effect_abbreviations(
      random_scale,
      unlist(strsplit(unique(d_r$.kinds), " ", fixed = TRUE))
    )
  }

  # Each part of the model: fixed effects, then random effects
  components <- intersect(
    c("conditional", "zero_inflated", "dispersion"),
    c(d_b$Component, d_r$Component)
  )
  # Fixed and random effects get headings in every part when any part has
  # random effects
  any_random <- !is.null(d_r) && nrow(d_r) > 0
  pieces <- purrr::map(components, \(component) {
    fixed <- d_b[d_b$Component == component, ]
    fixed$Component <- NULL
    random_rows <- if (is.null(d_r)) NULL else d_r[d_r$Component == component, ]
    kinds <- character(0)
    if (!is.null(random_rows)) {
      kinds <- unlist(strsplit(unique(random_rows$.kinds), " ", fixed = TRUE))
      random_rows$Component <- NULL
      random_rows$.kinds <- NULL
    }
    mixed_effect_sections(
      fixed,
      random_rows,
      headings = effect_headings && any_random,
      always = TRUE,
      random_heading = random_effects_heading(random_scale, kinds)
    )
  })
  if (length(components) > 1) {
    pieces <- purrr::map2(pieces, components, \(piece, component) {
      piece$Parameter <- paste0("\u2003", piece$Parameter)
      dplyr::bind_rows(
        tibble::tibble(Parameter = component_headings[[component]]),
        piece
      )
    })
  }
  d_b <- dplyr::bind_rows(pieces)

  # Names were formatted above
  column_formats$Parameter@formatter <- \(x, ...) x

  format_apa_parameters(
    d_b,
    predictor_parameters = predictor_parameters,
    starred = starred,
    bolded = bolded,
    column_formats = column_formats,
    t_with_df = t_with_df,
    note = list(
      n = model_n_sentence(fit),
      vcov = used_vcov_sentence(fit, ...),
      components = setdiff(components, "conditional"),
      random_abbreviations = random_abbreviations
    )
  ) |>
    labels_formatted() |>
    set_text(text)
}

# Parameter tables of nlme models ----

#' @details
#' For linear mixed models fit with `nlme::lme()`, fixed effects are tested with *t* tests whose degrees of freedom are computed by nlme from the grouping levels at which each effect varies, and random effects are displayed as for `lme4` models. Parameters of residual correlation structures (`correlation`, e.g., `nlme::corAR1()`) and variance functions (`weights`, e.g., `nlme::varIdent()`) are displayed below the residual *SD*, and [apa_note()] names the structures.
#' @export
#' @rdname apa_parameters
#' @examples
#' \donttest{
#' if (requireNamespace("nlme", quietly = TRUE)) {
#'   nlme::lme(
#'     distance ~ age + Sex,
#'     random = ~ 1 | Subject,
#'     correlation = nlme::corAR1(),
#'     data = nlme::Orthodont
#'   ) |>
#'     apa_parameters()
#' }
#' }
apa_parameters.lme <- function(
  fit,
  predictor_parameters = c(
    "Parameter",
    "Coefficient",
    "SE",
    "t",
    "df_error",
    "p"
  ),
  starred = NA,
  bolded = NA,
  column_formats = NULL,
  t_with_df = TRUE,
  random = TRUE,
  effect_headings = TRUE,
  random_scale = c("sd", "variance"),
  ...,
  labels = NULL
) {
  local_call_labels(labels, column_formats, fit)
  if (inherits(fit, "glmmPQL")) {
    cli::cli_abort(c(
      "{.fn apa_parameters} does not support {.cls glmmPQL} models.",
      i = "Fit generalized linear mixed models with {.fn lme4::glmer} or {.fn glmmTMB::glmmTMB}."
    ))
  }
  check_model_class(fit, "apa_parameters", "lme")
  if (is.null(column_formats)) {
    column_formats <- the$column_formats
  }
  names(predictor_parameters) <- NULL

  random_scale <- match.arg(random_scale)
  d_b <- model_parameters(fit, effects = "fixed", ...) |>
    tibble::as_tibble()

  # Format variable names here, because random-effect labels are built below
  name_formatter <- column_formats$Parameter@formatter
  original_names <- d_b$Parameter
  d_b$Parameter <- name_formatter(format_model_terms(fit))

  # Before the rows of random effects, which have no tests, are added
  text <- fixed_effects_text(d_b, original_names, column_formats)

  residual <- lme_residual_structures(
    fit,
    name_formatter,
    column_accuracy(column_formats, "Coefficient"),
    scale = random_scale
  )

  random_abbreviations <- NULL
  if (random) {
    d_r <- parameters::model_parameters(fit, effects = "random", ci = NULL) |>
      tibble::as_tibble() |>
      lme_correlations(fit)
    d_b$Coefficient <- signs::signs(d_b$Coefficient, accuracy = column_accuracy(column_formats, "Coefficient"))
    random_rows <- random_effect_rows(
      d_r,
      name_formatter,
      column_accuracy(column_formats, "Coefficient"),
      scale = random_scale,
      symbols_in_labels = !effect_headings
    )
    kinds <- attr(random_rows, "kinds")
    text$random <- attr(random_rows, "text")
    random_abbreviations <- random_effect_abbreviations(random_scale, kinds)
    # Residual correlations and variance functions are random-effect
    # parameters, too
    d_b <- mixed_effect_sections(
      d_b,
      dplyr::bind_rows(random_rows, residual$rows),
      headings = effect_headings,
      random_heading = random_effects_heading(random_scale, kinds)
    )
  }

  # Names were formatted above
  column_formats$Parameter@formatter <- \(x, ...) x

  format_apa_parameters(
    d_b,
    predictor_parameters = predictor_parameters,
    starred = starred,
    bolded = bolded,
    column_formats = column_formats,
    t_with_df = t_with_df,
    note = list(
      n = model_n_sentence(fit),
      vcov = used_vcov_sentence(fit, ...),
      df_method = "nlme",
      residual = residual$note,
      random_abbreviations = random_abbreviations
    )
  ) |>
    labels_formatted() |>
    set_text(text)
}

#' Correlations of the random effects of an lme model
#'
#' parameters (0.32.0) reads only the first column of nlme's correlations, and
#' takes the first random effect for the intercept. So correlations between
#' slopes were missing, or were named as those of the intercept
#' (easystats/parameters#1389). The model has all of them.
#' @param d_r random-effect parameters from parameters::model_parameters()
#' @param fit lme model
#' @returns `d_r`, with every correlation that the model estimates
#' @keywords internal
#' @noRd
lme_correlations <- function(d_r, fit) {
  # Effects in different blocks are not correlated, nor are those of diagonal
  # matrices
  correlations <- function(s) {
    if (inherits(s, "pdBlocked")) {
      return(dplyr::bind_rows(lapply(s, correlations)))
    }
    covariance <- as.matrix(s)
    if (inherits(s, c("pdDiag", "pdIdent")) || nrow(covariance) < 2) {
      return(NULL)
    }
    # (An effect without variance has no correlations)
    r <- suppressWarnings(stats::cov2cor(covariance))
    r[!is.finite(r)] <- NA
    at <- which(lower.tri(r), arr.ind = TRUE)
    terms <- sub("^\\(Intercept\\)$", "Intercept", rownames(covariance))
    tibble::tibble(
      Parameter = paste0("Cor (", terms[at[, "col"]], "~", terms[at[, "row"]], ")"),
      Coefficient = r[at]
    )
  }
  structures <- fit$modelStruct$reStruct
  groups <- unique(d_r$Group[d_r$Group != "Residual"])
  if (!all(groups %in% names(structures))) {
    return(d_r) # nocov
  }
  rows <- lapply(groups, \(g) {
    r <- correlations(structures[[g]])
    if (!is.null(r)) r$Group <- g
    r
  })
  is_cor <- startsWith(d_r$Parameter, "Cor (")
  is_residual <- d_r$Group == "Residual"
  dplyr::bind_rows(c(list(d_r[!is_cor & !is_residual, ]), rows, list(d_r[is_residual, ])))
}

# Fixed and random effect rows ----

#' Fixed effects, then random effects, each under a heading row
#'
#' @param fixed rows of fixed effects
#' @param random rows of random effects (or NULL)
#' @param headings add "Fixed effects" and "Random effects" heading rows, with
#'   the effects indented below them
#' @param random_heading heading of the random effects (e.g., "Random effects
#'   (*SD*)")
#' @param always if `TRUE`, the fixed effects get their heading even when
#'   there are no random effects (for model parts without random effects in a
#'   table whose other parts have them)
#' @keywords internal
#' @noRd
mixed_effect_sections <- function(
  fixed,
  random = NULL,
  headings = TRUE,
  always = FALSE,
  random_heading = "Random effects"
) {
  has_random <- !is.null(random) && nrow(random) > 0
  if (!headings || (!has_random && !always)) {
    return(dplyr::bind_rows(fixed, random))
  }
  indent <- function(d) {
    d$Parameter <- paste0("\u2003", d$Parameter)
    d
  }
  pieces <- list(
    tibble::tibble(Parameter = "Fixed effects"),
    indent(fixed)
  )
  if (has_random) {
    pieces <- c(pieces, list(
      tibble::tibble(Parameter = random_heading),
      indent(random)
    ))
  }
  dplyr::bind_rows(pieces)
}

#' Rows for the random effects of a mixed model
#'
#' Converts `parameters` random-effect estimates (e.g., "SD (Days)" and
#' "Cor (Intercept~Days)" for group Subject, and "SD (Observations)" for the
#' residual) into labeled rows on the standard deviation or variance scale.
#' @param d_r random-effect parameters from parameters::model_parameters()
#' @param formatter formats term names (e.g., "(Intercept)" to "Constant")
#' @param accuracy accuracy of the coefficients
#' @param scale `"sd"` (standard deviations and correlations) or `"variance"`
#'   (variances and covariances)
#' @param symbols_in_labels if `TRUE` (no headings), each row is labeled with
#'   its cluster and statistic (e.g., "Subject: *SD* (Days)"). If `FALSE`,
#'   each cluster gets a subheading row with its terms indented below it
#'   (e.g., "Subject", then "Days"), and the heading above names the SD (or
#'   variance). Correlations (or covariances) always name their statistic
#'   (e.g., "*r* (Constant, Days)").
#' @returns tibble with `Parameter` and `Coefficient` (formatted), with
#'   `CI_low` and `CI_high` on the same scale when `d_r` has them (e.g.,
#'   credible intervals of Bayesian models; covariances only from draws), and a
#'   `kinds` attribute: the kinds of statistics in the rows (`"spread"` for
#'   SDs or variances, `"association"` for correlations or covariances)
#' @keywords internal
#' @noRd
random_effect_rows <- function(d_r, formatter, accuracy, scale = "sd", symbols_in_labels = FALSE) {
  terms <- stringr::str_match(d_r$Parameter, "^(SD|Cor) \\((.*)\\)$")
  type <- terms[, 2]
  inner <- terms[, 3]
  group <- d_r$Group
  value <- d_r$Coefficient
  is_cor <- !is.na(type) & type == "Cor"
  is_residual <- group == "Residual"
  symbols <- random_effect_symbols(scale)

  # parameters drops the parentheses around Intercept in these labels
  term_label <- function(x) {
    x[x == "Intercept"] <- "(Intercept)"
    formatter(x)
  }

  # Values on the requested scale: variances are squared SDs, and
  # covariances are correlations times the two SDs in the same cluster
  out_value <- value
  if (scale == "variance") {
    for (i in seq_len(nrow(d_r))) {
      if (is.na(type[i])) next # nocov
      if (is_cor[i]) {
        parts <- strsplit(inner[i], "~", fixed = TRUE)[[1]]
        sd_of <- function(term) {
          k <- which(!is_cor & group == group[i] & inner == term)
          if (length(k) == 0) NA_real_ else value[k[1]]
        }
        # (Bayesian models have the covariance's own median)
        out_value[i] <- if (is.null(d_r[["Covariance"]])) {
          value[i] * sd_of(parts[1]) * sd_of(parts[2])
        } else {
          d_r[["Covariance"]][i]
        }
      } else {
        out_value[i] <- value[i]^2
      }
    }
  }

  # Interval limits on the same scale. Squaring keeps the limits of an SD's
  # interval (SDs are positive), but a covariance's limits cannot be found
  # from those of the correlation and SDs, only from posterior draws.
  has_ci <- all(c("CI_low", "CI_high") %in% colnames(d_r))
  if (has_ci) {
    ci_low <- d_r$CI_low
    ci_high <- d_r$CI_high
    if (scale == "variance") {
      ci_low <- ifelse(is_cor, d_r[["Covariance_low"]] %||% NA_real_, ci_low^2)
      ci_high <- ifelse(is_cor, d_r[["Covariance_high"]] %||% NA_real_, ci_high^2)
    }
  }

  # Labels without the cluster: "Days", "*r* (Constant, Days)", "Residual"
  term_text <- purrr::map_chr(seq_len(nrow(d_r)), \(i) {
    if (is.na(type[i])) {
      return(d_r$Parameter[i]) # nocov
    }
    if (is_residual[i]) {
      return(if (symbols_in_labels) paste0("Residual ", symbols[["spread"]]) else "Residual")
    }
    parts <- term_label(strsplit(inner[i], "~", fixed = TRUE)[[1]])
    if (is_cor[i]) {
      paste0(symbols[["association"]], " (", paste(parts, collapse = ", "), ")")
    } else if (symbols_in_labels) {
      paste0(symbols[["spread"]], " (", parts, ")")
    } else {
      parts
    }
  })

  # Correlations have no leading zero; the others are formatted like
  # coefficients
  coef_chr <- character(nrow(d_r))
  bounded <- is_cor & scale == "sd"
  coef_chr[bounded] <- signs::signs(out_value[bounded], accuracy = accuracy, trim_leading_zeros = TRUE)
  coef_chr[!bounded] <- signs::signs(out_value[!bounded], accuracy = accuracy)

  cluster <- purrr::map_chr(group, \(g) cluster_label(g, formatter))
  if (symbols_in_labels) {
    labels <- ifelse(is_residual, term_text, paste0(cluster, ": ", term_text))
    rows <- tibble::tibble(Parameter = labels, Coefficient = coef_chr)
    if (has_ci) {
      rows$CI_low <- ci_low
      rows$CI_high <- ci_high
    }
  } else {
    # A subheading for each cluster, in order of appearance, with its terms
    # indented below it. The residual (and any residual structure added
    # later) is at the level of the clusters.
    clusters <- unique(group[!is_residual])
    pieces <- purrr::map(clusters, \(g) {
      k <- which(group == g & !is_residual)
      piece <- tibble::tibble(
        Parameter = c(cluster[k[1]], paste0("\u2003", term_text[k])),
        Coefficient = c(NA_character_, coef_chr[k])
      )
      if (has_ci) {
        piece$CI_low <- c(NA_real_, ci_low[k])
        piece$CI_high <- c(NA_real_, ci_high[k])
      }
      piece
    })
    residual_rows <- tibble::tibble(
      Parameter = term_text[is_residual],
      Coefficient = coef_chr[is_residual]
    )
    if (has_ci) {
      residual_rows$CI_low <- ci_low[is_residual]
      residual_rows$CI_high <- ci_high[is_residual]
    }
    rows <- dplyr::bind_rows(c(pieces, list(residual_rows)))
  }
  attr(rows, "kinds") <- c(if (any(!is_cor)) "spread", if (any(is_cor)) "association")
  names_in_model <- purrr::map_chr(strsplit(inner, "~", fixed = TRUE), \(x) {
    paste(ifelse(x == "Intercept", "(Intercept)", x), collapse = "~")
  })
  # (For the intervals in the text of Bayesian models)
  if (has_ci) {
    attr(rows, "limits") <- list(low = ci_low, high = ci_high, is_correlation = bounded)
  }
  attr(rows, "text") <- random_effects_text(
    coef_chr,
    is_cor = is_cor,
    symbols = symbols,
    cluster = ifelse(is_residual, NA, cluster),
    group = group,
    term = term_text,
    name = ifelse(is_residual, "Residual", names_in_model)
  )
  rows
}

#' Name of a cluster (grouping factor), with nesting spelled out
#'
#' lme4 names nested clusters "inner:outer" (e.g., "Classroom:School" for
#' `(1 | School/Classroom)`), which becomes "Classroom in School".
#' @keywords internal
#' @noRd
cluster_label <- function(group, formatter) {
  parts <- strsplit(group, ":", fixed = TRUE)[[1]]
  paste(formatter(parts), collapse = " in ")
}

#' Symbols of random-effect statistics on each scale
#' @keywords internal
#' @noRd
random_effect_symbols <- function(scale = "sd") {
  if (scale == "variance") {
    c(spread = "*Var*", association = "*Cov*")
  } else {
    c(spread = "*SD*", association = "*r*")
  }
}

#' Definitions of the random-effect symbols in a table
#' @param kinds kinds of statistics shown (see random_effect_rows())
#' @keywords internal
#' @noRd
random_effect_abbreviations <- function(scale = "sd", kinds = c("spread", "association")) {
  symbols <- random_effect_symbols(scale)
  meanings <- if (scale == "variance") {
    c(spread = "variance", association = "covariance")
  } else {
    c(spread = "standard deviation", association = "correlation")
  }
  kinds <- intersect(c("spread", "association"), kinds)
  stats::setNames(unname(meanings[kinds]), unname(symbols[kinds]))
}

#' "Random effects (*SD*)"
#'
#' The heading names the statistic of the SD (or variance) rows. Correlation
#' (or covariance) rows name their own statistic.
#' @keywords internal
#' @noRd
random_effects_heading <- function(scale = "sd", kinds = c("spread", "association")) {
  if (!("spread" %in% kinds)) {
    return("Random effects") # nocov
  }
  paste0("Random effects (", random_effect_symbols(scale)[["spread"]], ")")
}

# Residual structures of nlme models ----

#' Rows and note sentences for the residual structures of an lme model
#'
#' @returns list with `rows` (a tibble of Parameter and formatted Coefficient)
#'   and `note` (character vector of sentences)
#' @keywords internal
#' @noRd
lme_residual_structures <- function(fit, formatter, accuracy, scale = "sd") {
  on_variance <- identical(scale, "variance")
  rows <- tibble::tibble(Parameter = character(0), Coefficient = character(0))
  note <- character(0)
  groups_text <- function(struct) {
    g <- nlme::getGroupsFormula(struct)
    if (is.null(g)) NULL else formatter(all.vars(g))
  }
  covariate_text <- function(struct) {
    v <- all.vars(nlme::getCovariateFormula(struct))
    if (length(v) == 0) "the fitted values" else paste(formatter(v), collapse = " and ")
  }

  # Correlation structure
  cs <- fit$modelStruct$corStruct
  if (!is.null(cs)) {
    cls <- class(cs)[1]
    values <- stats::coef(cs, unconstrained = FALSE)
    labels <- switch(
      cls,
      corAR1 = ,
      corCAR1 = "Residual autocorrelation (*\u03C6*)",
      corCompSymm = "Residual correlation (*\u03C1*)",
      paste0("Residual correlation: ", names(values))
    )
    rows <- dplyr::bind_rows(
      rows,
      tibble::tibble(
        Parameter = labels,
        Coefficient = signs::signs(values, accuracy = accuracy, trim_leading_zeros = TRUE)
      )
    )
    structure_name <- switch(
      cls,
      corAR1 = "a first-order autoregressive (AR(1))",
      corCAR1 = "a continuous-time first-order autoregressive (CAR(1))",
      corARMA = "an autoregressive moving-average (ARMA)",
      corCompSymm = "a compound-symmetric",
      corSymm = "an unstructured",
      corExp = "an exponential spatial",
      corGaus = "a Gaussian spatial",
      corLin = "a linear spatial",
      corRatio = "a rational quadratic spatial",
      corSpher = "a spherical spatial",
      paste0("a ", cls)
    )
    groups <- groups_text(cs)
    note <- c(
      note,
      paste0(
        "Residuals",
        if (length(groups) > 0) paste0(" within ", paste(groups, collapse = " and ")),
        " have ",
        structure_name,
        " correlation structure."
      )
    )
  }

  # Variance function
  vs <- fit$modelStruct$varStruct
  if (!is.null(vs)) {
    cls <- class(vs)[1]
    values <- stats::coef(vs, unconstrained = FALSE)
    if (cls == "varIdent") {
      all_values <- stats::coef(vs, unconstrained = FALSE, allCoef = TRUE)
      reference <- names(all_values)[!(names(all_values) %in% names(values))][1]
      rows <- dplyr::bind_rows(
        rows,
        tibble::tibble(
          Parameter = paste0(
            if (on_variance) "Residual variance ratio: " else "Residual *SD* ratio: ",
            names(values)
          ),
          Coefficient = signs::signs(if (on_variance) values^2 else values, accuracy = accuracy)
        )
      )
      groups <- groups_text(vs)
      what <- if (on_variance) "variance" else "*SD*"
      note <- c(
        note,
        paste0(
          "Each level of ",
          paste(groups, collapse = " and "),
          " has its own residual ", what, ". The residual ", what, " is that of ",
          reference,
          ", and the others are shown as ratios to it."
        )
      )
    } else if (length(values) > 0) {
      # On the variance scale, the power and exponent of the SD double
      labels <- switch(
        cls,
        varPower = if (on_variance) "Residual variance power (2*\u03B4*)" else "Residual *SD* power (*\u03B4*)",
        varExp = if (on_variance) "Residual variance exponent (2*\u03B4*)" else "Residual *SD* exponent (*\u03B4*)",
        paste0("Residual variance: ", names(values))
      )
      shown <- if (on_variance && cls %in% c("varPower", "varExp")) 2 * values else values
      rows <- dplyr::bind_rows(
        rows,
        tibble::tibble(
          Parameter = labels,
          Coefficient = signs::signs(shown, accuracy = accuracy)
        )
      )
    }
    note <- c(
      note,
      switch(
        cls,
        varIdent = NULL,
        varPower = paste0("Residual *SD*s are proportional to a power (*\u03B4*) of ", covariate_text(vs), "."),
        varExp = paste0("Residual *SD*s are an exponential function of ", covariate_text(vs), "."),
        varConstPower = paste0("Residual *SD*s are a constant plus a power of ", covariate_text(vs), "."),
        varFixed = paste0("Residual variances are proportional to ", covariate_text(vs), "."),
        paste0("Residual variances follow a ", cls, " variance function.")
      )
    )
  }
  list(rows = rows, note = note)
}
