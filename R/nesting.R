# Which models can be tested against each other ----

# Every test of the change in fit relies on these functions to decide whether
# two models are nested (TAB-7), so that all classes follow the same rule.

#' Is each model nested with the one before it?
#'
#' A model grows if it has all the fixed effects of the previous one, and
#' shrinks if the previous one has all of its. The fixed effects are compared
#' by name and then by what the predictors can produce, so that `poly(x, 2)`
#' has the fixed effects of `x`. A mixed model that grows cannot have fewer
#' parameters of random effects or lack a grouping variable.
#' @returns data frame with the logical columns `grows` and `shrinks`, and a
#'   row for each model (both `TRUE` for the first model, for models with the
#'   same terms, and for models whose coefficients cannot be read)
#' @keywords internal
#' @noRd
compare_nesting <- function(models) {
  models <- lapply(unname(models), \(m) if (inherits(m, "mira")) m$analyses[[1]] else m)
  terms <- lapply(models, fixed_effect_names)
  out <- data.frame(grows = rep(TRUE, length(models)), shrinks = TRUE)
  for (i in seq_along(models)[-1]) {
    a <- terms[[i - 1]]
    b <- terms[[i]]
    if (is.null(a) || is.null(b)) {
      next
    }
    fixed <- list(grows = has_terms(b, a), shrinks = has_terms(a, b))
    if (!fixed$grows && !fixed$shrinks) {
      fixed <- compare_designs(models[[i - 1]], models[[i]], a, b)
    }
    random <- compare_random_effects(models[[i - 1]], models[[i]], nrow(a), nrow(b))
    out$grows[i] <- fixed$grows && random$grows
    out$shrinks[i] <- fixed$shrinks && random$shrinks
  }
  out
}

#' @returns logical vector, `TRUE` for the first model
#' @rdname compare_nesting
#' @keywords internal
#' @noRd
nested_with_previous <- function(models) {
  nesting <- compare_nesting(models)
  nesting$grows | nesting$shrinks
}

#' Empty the tests of models that are not nested
#'
#' The last check of every table, whatever computed the tests: some packages
#' test any two models.
#' @param tests data frame with a row for each model
#' @param columns the columns of the tests
#' @keywords internal
#' @noRd
drop_invalid_tests <- function(tests, models, columns = c("statistic", "F", "Chi2", "Pillai", "df1", "df2", "df", "df_diff", "p")) {
  columns <- intersect(columns, colnames(tests))
  if (length(models) < 2 || length(columns) == 0 || nrow(tests) != length(models)) {
    return(tests)
  }
  tests[!nested_with_previous(models), columns] <- NA
  tests
}

#' The estimated fixed effects of a model
#' @returns data frame with `term` and `main` (is it of the main part of the
#'   model, and not, e.g., a threshold or of the zero-inflation part?), or
#'   `NULL` if they cannot be read
#' @keywords internal
#' @noRd
fixed_effect_names <- function(fit) {
  if (inherits(fit, "coxme")) {
    return(data.frame(term = sort_interactions(names(fit$coefficients)), main = rep(TRUE, length(fit$coefficients))))
  }
  if (inherits(fit, "rma")) {
    return(data.frame(term = colnames(fit$X), main = TRUE))
  }
  d <- tryCatch(insight::get_parameters(fit, effects = "fixed"), error = function(e) NULL)
  if (is.null(d$Parameter)) {
    return(NULL)
  }
  if (is.numeric(d[["Estimate"]])) {
    # (Redundant predictors have no estimate)
    d <- d[!is.na(d$Estimate), ]
  }
  part <- d[["Component"]] %||% rep("conditional", nrow(d))
  data.frame(
    term = paste(part, sort_interactions(d$Parameter)),
    main = part %in% c("conditional", "location", "count", "mean")
  )
}

has_terms <- function(larger, smaller) {
  # The constants of the other parts of a model change their names when the
  # part gets predictors (e.g., the precision of betareg models is `(phi)`, and
  # then `(Intercept)`; thresholds are `1|2`, and then `1|2.(Intercept)`)
  constant <- !smaller$main &
    grepl("[(]Intercept[)]$|[(]phi[)]$|[|][^.|]*$|(threshold|spacing)[.0-9]*$|Log[(]scale[)]$", smaller$term)
  all(smaller$term[!constant] %in% larger$term)
}

#' Compare the predictors of two models by what they can produce
#' @param terms_a,terms_b from `fixed_effect_names()`. The other parts of the
#'   models are compared by name.
#' @returns list with `grows` and `shrinks`
#' @keywords internal
#' @noRd
compare_designs <- function(a, b, terms_a, terms_b) {
  neither <- list(grows = FALSE, shrinks = FALSE)
  xa <- design_matrix(a)
  xb <- design_matrix(b)
  if (is.null(xa) || is.null(xb) || nrow(xa) != nrow(xb)) {
    return(neither)
  }
  other <- \(terms) terms[!terms$main, ]
  list(
    grows = has_terms(other(terms_b), other(terms_a)) && produces(xb, xa),
    shrinks = has_terms(other(terms_a), other(terms_b)) && produces(xa, xb)
  )
}

#' @returns numeric matrix, or `NULL` if it cannot be computed
#' @keywords internal
#' @noRd
design_matrix <- function(fit) {
  if (inherits(fit, "rma")) {
    return(fit$X)
  }
  x <- tryCatch(stats::model.matrix(fit), error = function(e) NULL)
  if (!is.numeric(x) || !is.matrix(x)) {
    x <- tryCatch(
      stats::model.matrix(
        stats::delete.response(stats::terms(insight::find_formula(fit)$conditional)),
        insight::get_data(fit, verbose = FALSE)
      ),
      error = function(e) NULL
    )
  }
  # (The baseline hazard of Cox models takes the place of the constant)
  if (!is.null(x) && inherits(fit, c("coxph", "coxme"))) {
    x <- cbind(1, x)
  }
  x
}

#' Can the columns of one design matrix produce those of another?
#' @param x,x0 numeric matrices with the same rows
#' @keywords internal
#' @noRd
produces <- function(x, x0) {
  # Columns of a common size, so that the tolerance suits them all
  scaled <- \(m) sweep(m, 2, pmax(sqrt(colSums(m^2)), .Machine$double.eps), "/")
  ncol(x0) == 0 || (ncol(x) > 0 && all(abs(qr.resid(qr(scaled(x)), scaled(x0))) <= 1e-7))
}

#' Could the random effects of one model be part of those of the other?
#' @param n_a,n_b numbers of fixed effects
#' @returns list with `grows` and `shrinks` (both `TRUE` for models without
#'   random effects)
#' @keywords internal
#' @noRd
compare_random_effects <- function(a, b, n_a, n_b) {
  has_random <- \(m) is_mixed_model(m) || inherits(m, "clmm")
  if (!has_random(a) || !has_random(b)) {
    return(list(grows = TRUE, shrinks = TRUE))
  }
  count <- \(m, n) attr(stats::logLik(m), "df") - n
  more <- tryCatch(count(b, n_b) - count(a, n_a), error = function(e) 0)
  groups <- \(m) tryCatch(insight::find_random(m, split_nested = TRUE, flatten = TRUE), error = function(e) NULL)
  ga <- groups(a)
  gb <- groups(b)
  list(
    grows = more >= 0 && all(ga %in% gb),
    shrinks = more <= 0 && all(gb %in% ga)
  )
}

#' Stretches of models that only grow, or only shrink
#'
#' The *F* tests of a stretch divide by the mean square of its largest model,
#' which has the predictors of all the others.
#' @returns list with the positions of the models of each stretch. A model can
#'   end one stretch and start the next.
#' @keywords internal
#' @noRd
nested_stretches <- function(models) {
  nesting <- compare_nesting(models)
  stretches <- list()
  current <- 1
  direction <- c(TRUE, TRUE)
  for (i in seq_along(models)[-1]) {
    now <- c(nesting$grows[i], nesting$shrinks[i])
    if (any(direction & now)) {
      current <- c(current, i)
      direction <- direction & now
      next
    }
    stretches <- c(stretches, list(current))
    current <- if (any(now)) c(i - 1, i) else i
    direction <- if (any(now)) now else c(TRUE, TRUE)
  }
  c(stretches, list(current))
}

# Tests from the fit of the models ----

#' *F* tests of nested linear models and GLMs, as stats::anova() computes them
#'
#' Not computed with performance::test_wald(), which decides whether models are
#' nested by the names of the terms alone (so it stops for `x` and
#' `poly(x, 2)`) and does not test sequences by stretches (TAB-7). Its tests
#' of GLMs also differ from those of anova() through version 0.20.0.
#' @returns tibble with `df`, `df_diff`, `F`, and `p`, one row per model
#' @keywords internal
#' @noRd
mean_square_change <- function(models) {
  models <- unname(models)
  df <- purrr::map_dbl(models, stats::df.residual)
  deviance <- purrr::map_dbl(models, stats::deviance)
  out <- tibble::tibble(df = df, df_diff = NA_real_, F = NA_real_, p = NA_real_)
  for (stretch in nested_stretches(models)) {
    largest <- stretch[which.min(df[stretch])]
    fit <- summary(models[[largest]])
    dispersion <- if (inherits(models[[largest]], "glm")) fit$dispersion else fit$sigma^2
    out$df[stretch] <- df[largest]
    for (i in stretch[-1]) {
      df_diff <- df[i - 1] - df[i]
      if (df_diff != 0) {
        f <- (deviance[i - 1] - deviance[i]) / df_diff / dispersion
        out$df_diff[i] <- df_diff
        out$F[i] <- f
        out$p[i] <- stats::pf(f, abs(df_diff), df[largest], lower.tail = FALSE)
      }
    }
  }
  out
}

mean_square_tests <- function(models) {
  t <- mean_square_change(models)
  t$df_diff <- abs(t$df_diff)
  f_change(t)
}

#' Likelihood ratio tests of nested models of one kind
#'
#' From each model's own `logLik()`: insight (1.8.0) gets the likelihood of a
#' GLM wrong when the outcome is computed in the formula (e.g.,
#' `status == 2`, `factor(status)`, or `cbind(k, 8 - k)`), because it reads
#' the variable instead of the outcome.
#' @keywords internal
#' @noRd
likelihood_ratio_tests <- function(models) {
  all_of_class <- \(cls) all(purrr::map_lgl(models, \(m) inherits(m, cls)))
  t <- if (all_of_class("gls")) {
    gls_lr_tests(models)
  } else if (all_of_class("coxme")) {
    coxme_lr_tests(models)
  } else if (all_of_class("rma")) {
    # The table of fit statistics has given any warnings
    suppressWarnings(meta_lr_tests(models))
  } else if (is_reml_list(models)) {
    mixed_lr_tests(models)
  } else {
    likelihood_tests(unname(models))
  }
  chi2_change(t, df = abs(t$df_diff))
}
