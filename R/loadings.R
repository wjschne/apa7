# Loading and factor correlation tables ----

#' Factor loadings table
#'
#' Makes an APA-style table of factor loadings from an exploratory factor
#' analysis, a principal components analysis, or a confirmatory factor
#' analysis fit with `lavaan`.
#'
#' `fit` can be a [psych::fa()] or [psych::principal()] object, or the output
#' of [parameters::factor_analysis()] or [parameters::principal_components()].
#' For the parameters functions, the loadings come from the underlying model,
#' so their `sort` and `threshold` settings do not matter: use `sort_loading`
#' and `min_loading` instead. Unrotated [parameters::principal_components()]
#' output wraps a [stats::prcomp()] model. Its loadings are the correlations
#' between the variables and the components when the variables are
#' standardized (the default, `standardize = TRUE`).
#'
#' For a [lavaan::cfa()] or [lavaan::sem()] model, the loadings are the fully
#' standardized estimates (as in [lavaan::standardizedSolution()]), and loadings
#' fixed at 0 are left blank. As for exploratory analyses, the rows are sorted
#' by the factor with each variable's largest loading and by the size of that
#' loading (use `sort_loading = FALSE` to keep the order of the model syntax).
#' Every estimated loading is shown, unless `min_loading` is set. The
#' communality is the proportion of an indicator's variance explained
#' by the factors (\eqn{R^2}{R^2}), and the uniqueness is its standardized
#' residual variance. Variable and factor names are shown as written in the
#' model, with the first letter capitalized and underscores replaced by
#' spaces. Loadings of higher-order factors (regressions among latent
#' variables) are not part of this table; see [apa_parameters()].
#'
#' For a multiple-group `lavaan` model (e.g., `group = "school"`), the groups
#' are side by side, each with its standardized loadings (\eqn{\lambda}{lambda}) and their
#' standard errors under a column spanner. The variables are under a heading
#' for each factor, so a variable that loads on two factors has a row under
#' each. They keep the order of the model syntax unless `sort_loading = TRUE`,
#' which sorts them within each factor by the size of their loadings,
#' averaged across the groups. [apa_note()] gives the size of each group and
#' names the kinds of parameters that `group.equal` constrained to be equal.
#' Equal loadings can differ once they are standardized, because the groups'
#' variances differ.
#'
#' Loadings smaller in absolute value than `min_loading` are left blank. With
#' `bold_max = TRUE`, the largest displayed loading in each row is bolded.
#'
#' Rows for variance explained (`variance = TRUE`) are added below the
#' loadings: the variance that each factor explains (the sum of its squared
#' loadings when the factors are uncorrelated), the proportion of total variance,
#' and the cumulative proportion (the last only when there is more than one
#' factor). [apa_flextable()] draws a rule above these rows. With an oblique
#' rotation the factors are correlated, and sums of squared loadings do not add
#' up to the variance explained. The variance of each factor is then the sum of
#' the products of its pattern and structure coefficients, as in psych, and the
#' first row is named "Variance explained" instead of "Sum of squared loadings".
#' Report the factor correlations with [apa_factor_cor()].
#'
#' Code-like variable names are formatted (e.g., `reading_comp` becomes
#' "Reading comp") when
#' `format_variable_names = TRUE`. Either way, [apa_flextable()] leaves the
#' `Variable` column as it is, so item text is never changed again when the
#' table is rendered.
#'
#' @param fit a `psych::fa`, `psych::principal`, `parameters::factor_analysis`, `parameters::principal_components`, or `lavaan` object
#' @param sort_loading sort the rows so that variables are grouped by the factor with their largest loading, and by the size of that loading within each factor (as in [psych::fa.sort()]). If `FALSE`, the rows keep the order of the model (for `lavaan` models, the order of the model syntax). Defaults to `TRUE`, except for multiple-group models.
#' @param min_loading minimum absolute loading to display. Use `NA` or 0 to show all loadings. Defaults to .2, except for `lavaan` models, whose estimated loadings are all shown.
#' @param factor_names names for the factors. Either an unnamed character vector in the order the factors appear in the table (psych orders factors by variance explained), or a named vector that maps the original names to new names (e.g., `c(PA1 = "Verbal")`). The unnamed form is safer: after an oblimin rotation, the labels psych assigns (PA1, PA2, ...) can change from one run to the next, but the order of the factors does not.
#' @param variance if `TRUE`, rows are added for the variance explained by
#'   each factor (its amount, proportion, and cumulative
#'   proportion). Not available for multiple-group models. Not to be confused with the `variances` argument of
#'   [apa_parameters()] for `lavaan` models, which adds residual variances.
#' @param communality add a communality (*h*^2^) column
#' @param uniqueness add a uniqueness (*u*^2^) column
#' @param complexity add a column with Hofmann's complexity index
#' @param bold_max bold the largest displayed loading (in absolute value) in each row
#' @param format_variable_names format the variable names with the `Variable` column format. Set to `FALSE` to keep item text exactly as it is.
#' @param labels named character vector of labels for the items, and for the
#'   latent variables of `lavaan` models, named by the variables (e.g.,
#'   `c(x1 = "Visual perception")`), used as written. They are added to the
#'   default labels set with [apa7_defaults()] (`labels`), and replace them
#'   for the variables they name. `factor_names` takes precedence for factors.
#' @param digits number of decimal places for loadings (unaffected by
#'   `apa7_defaults(accuracy = )`)
#'
#' @returns `apa7_tbl` (tibble)
#' @export
#' @examples
#' fit <- psych::fa(Harman74.cor$cov, 4, fm = "pa", rotate = "varimax")
#' apa_loadings(
#'   fit,
#'   factor_names = c("Verbal", "Spatial", "Speed", "Memory")
#' )
#'
#' # With rows for variance explained and bolded primary loadings
#' apa_loadings(fit, variance = TRUE, communality = TRUE, bold_max = TRUE)
#'
#' # Principal components
#' psych::principal(Harman74.cor$cov, 4) |>
#'   apa_loadings()
#'
#' # parameters output
#' parameters::principal_components(mtcars[, 1:7], n = 2) |>
#'   apa_loadings()
#'
#' # Confirmatory factor analysis
#' if (requireNamespace("lavaan", quietly = TRUE)) {
#'   hs_model <- "visual =~ x1 + x2 + x3
#'                textual =~ x4 + x5 + x6
#'                speed =~ x7 + x8 + x9"
#'   fit_cfa <- lavaan::cfa(hs_model, data = lavaan::HolzingerSwineford1939)
#'   apa_loadings(fit_cfa, communality = TRUE)
#'   apa_factor_cor(fit_cfa)
#'
#'   # Loadings of several groups, side by side
#'   lavaan::cfa(
#'     hs_model,
#'     data = lavaan::HolzingerSwineford1939,
#'     group = "school",
#'     group.equal = "loadings"
#'   ) |>
#'     apa_loadings()
#' }
apa_loadings <- function(
  fit,
  sort_loading = TRUE,
  min_loading = 0.2,
  factor_names = NULL,
  variance = FALSE,
  communality = FALSE,
  uniqueness = FALSE,
  complexity = FALSE,
  bold_max = FALSE,
  format_variable_names = TRUE,
  digits = 2,
  labels = NULL
) {
  parts <- fa_parts(fit, by_group = TRUE)
  is_cfa <- identical(parts$method, "lavaan")
  labels <- resolve_labels(labels, data = model_data(fit))
  if (is_cfa && missing(min_loading)) {
    # Every loading estimated in a confirmatory model is shown
    min_loading <- NA
  }
  if (!is.null(parts$groups)) {
    if (variance) {
      cli::cli_abort(c(
        "{.arg variance} is not available for multiple-group models.",
        i = "Use {.code communality = TRUE} to show how much of each indicator's variance the factors explain."
      ))
    }
    return(group_loadings(
      parts,
      sort_loading = sort_loading && !missing(sort_loading),
      min_loading = min_loading,
      factor_names = factor_names,
      extra = c(h2 = communality, u2 = uniqueness, Complexity = complexity),
      bold_max = bold_max,
      format_variable_names = format_variable_names,
      digits = digits,
      labels = labels
    ))
  }
  L <- parts$loadings
  factor_columns <- colnames(L)
  new_names <- fa_factor_names(factor_columns, factor_names, is_cfa, labels)

  ord <- seq_len(nrow(L))
  if (sort_loading) {
    ord <- fa_sort_order(L)
  }
  L <- L[ord, , drop = FALSE]
  u2 <- parts$uniqueness[ord]

  show <- matrix(TRUE, nrow(L), ncol(L))
  if (!is.na(min_loading) && min_loading > 0) {
    show <- abs(L) >= min_loading
  }
  if (is_cfa) {
    # Loadings fixed at 0 are not part of the model
    show <- show & parts$estimated[ord, , drop = FALSE]
  }

  loadings_chr <- vapply(
    seq_len(ncol(L)),
    \(j) {
      v <- align_chr(L[, j], accuracy = .1^digits, trim_leading_zeros = TRUE)
      v[!show[, j]] <- ""
      v
    },
    character(nrow(L))
  ) |>
    matrix(nrow = nrow(L))

  if (bold_max) {
    is_max <- abs(L) == apply(abs(L), 1, max) & show
    loadings_chr[is_max] <- bold_padded(loadings_chr[is_max])
  }

  colnames(loadings_chr) <- factor_columns

  # Items are named by their labels (FMT-9) or formatted names (FMT-8)
  variable <- display_names(rownames(L), labels, format_variable_names)

  d <- tibble::tibble(Variable = variable) |>
    dplyr::bind_cols(tibble::as_tibble(loadings_chr))

  cf <- the$column_formats
  extra_header <- function(name, default) {
    if (is.null(cf[[name]])) default else cf[[name]]@header
  }
  extra_columns <- c(h2 = communality, u2 = uniqueness, Complexity = complexity)
  extra_columns <- names(extra_columns)[extra_columns]

  if (communality) {
    d[[extra_header("h2", "*h*^2^")]] <- align_chr(
      1 - u2,
      accuracy = .1^digits,
      trim_leading_zeros = TRUE
    )
  }

  if (uniqueness) {
    d[[extra_header("u2", "*u*^2^")]] <- align_chr(
      u2,
      accuracy = .1^digits,
      trim_leading_zeros = TRUE
    )
  }

  if (complexity) {
    d[[extra_header("Complexity", "Complexity")]] <- align_chr(
      rowSums(L^2)^2 / rowSums(L^4),
      accuracy = .1^digits
    )
  }

  if (variance) {
    d <- dplyr::bind_rows(d, fa_variance_rows(parts, digits))
    d <- dplyr::mutate(
      d,
      dplyr::across(dplyr::everything(), \(v) ifelse(is.na(v), "", v))
    )
    attr(d, "rule_above") <- fa_variance_label(parts)
  }

  colnames(d)[match(factor_columns, colnames(d))] <- new_names

  attr(d, "no_format_columns") <- "Variable"
  attr(d, "apa_note") <- note_record(
    "loadings",
    method = parts$method,
    rotation = parts$rotation,
    oblique = !is.null(parts$Phi),
    nfactors = length(factor_columns),
    min_loading = if (!is.na(min_loading) && min_loading > 0) min_loading else NA,
    bold_max = bold_max,
    abbreviations = column_abbreviations(extra_columns, cf),
    variance = variance && fa_shares_variance(parts),
    n = parts$n,
    estimator = parts$estimator,
    missing = parts$missing,
    fixed_zero = is_cfa && any(!parts$estimated)
  )
  attr(d, "apa7_text") <- c(
    loadings_text(
      L,
      estimated = if (is_cfa) parts$estimated[ord, , drop = FALSE],
      items = variable,
      factors = new_names,
      digits = digits
    ),
    n_rows = nrow(d)
  )
  as_apa7_tbl(d)
}

#' Values of a table of loadings, for `apa_text()`
#'
#' Each loading is a result, named by its factor and its item.
#' @param L matrix of loadings, with the original names
#' @param estimated which loadings are in the model (`NULL` for all)
#' @param items,factors names as shown
#' @keywords internal
#' @noRd
loadings_text <- function(L, estimated, items, factors, digits) {
  cells <- which(estimated %||% matrix(TRUE, nrow(L), ncol(L)), arr.ind = TRUE)
  header <- the$column_formats$Std_Loading@header %||% "&lambda;"
  list(
    kind = "loadings",
    values = list(Std_Loading = text_clean(
      align_chr(L[cells], accuracy = .1^digits, trim_leading_zeros = TRUE, format_integers = TRUE),
      missing = is.na(L[cells])
    )),
    headers = c(Std_Loading = header),
    effect_size = NA_character_,
    parameters = unname(items)[cells[, 1]],
    names = rownames(L)[cells[, 1]],
    labels = text_clean(unname(items)[cells[, 1]]),
    heading = unname(factors)[cells[, 2]],
    heading_names = colnames(L)[cells[, 2]]
  )
}

#' Factor correlation table
#'
#' Makes an APA-style table of the correlations among factors (or
#' components) from an obliquely rotated solution: a [psych::fa()] or
#' [psych::principal()] object, or the output of
#' [parameters::factor_analysis()] or [parameters::principal_components()].
#' For a `lavaan` model, the table shows the correlations among the latent
#' variables in the fully standardized solution. When latent variables are
#' linked by regression paths, these correlations are implied by the model.
#' Multiple-group models are not yet supported: [apa_parameters()] shows the
#' correlations of each group.
#'
#' The factors are numbered in the first column, and the numbers are used as
#' column headers. Only the lower triangle is shown. The factors are in the
#' same order as in [apa_loadings()].
#'
#' @inheritParams apa_loadings
#' @param digits number of decimal places (unaffected by
#'   `apa7_defaults(accuracy = )`)
#' @param labels named character vector of labels for the latent variables of
#'   `lavaan` models (e.g., `c(visual = "Visual ability")`), used as written.
#'   They are added to the default labels set with [apa7_defaults()]
#'   (`labels`), and replace them for the variables they name. `factor_names`
#'   takes precedence.
#'
#' @returns `apa7_tbl` (tibble)
#' @export
#' @examples
#' fit <- psych::fa(Harman74.cor$cov, 4, fm = "pa", rotate = "oblimin")
#' apa_factor_cor(
#'   fit,
#'   factor_names = c("Verbal", "Spatial", "Speed", "Memory")
#' )
apa_factor_cor <- function(
  fit,
  factor_names = NULL,
  digits = 2,
  labels = NULL
) {
  parts <- fa_parts(fit)
  factor_columns <- colnames(parts$loadings)
  k <- length(factor_columns)

  Phi <- parts$Phi
  if (is.null(Phi)) {
    if (k == 1) {
      cli::cli_abort("A one-factor solution has no factor correlations.")
    }
    cli::cli_abort(c(
      "{.arg fit} has no factor correlations.",
      i = "Factors from an orthogonal rotation (here, {.val {parts$rotation}}) are uncorrelated. Use an oblique rotation such as {.val oblimin} or {.val promax}."
    ))
  }

  new_names <- fa_factor_names(
    factor_columns,
    factor_names,
    identical(parts$method, "lavaan"),
    resolve_labels(labels, data = model_data(fit))
  )
  Phi <- Phi[factor_columns, factor_columns, drop = FALSE]

  R <- matrix(
    align_chr(c(Phi), accuracy = .1^digits, trim_leading_zeros = TRUE),
    nrow = k
  )
  R[upper.tri(R)] <- ""
  diag(R) <- intToUtf8(8212)
  colnames(R) <- as.character(seq_len(k))

  d <- tibble::tibble(Factor = paste0(seq_len(k), ". ", new_names)) |>
    dplyr::bind_cols(tibble::as_tibble(R))

  attr(d, "no_format_columns") <- "Factor"
  attr(d, "apa_note") <- note_record(
    "factor_cor",
    method = parts$method,
    nfactors = k,
    rotation = parts$rotation,
    n = parts$n,
    estimator = parts$estimator,
    missing = parts$missing,
    structural = isTRUE(parts$structural)
  )
  as_apa7_tbl(d)
}

# Loadings of several groups ----

#' Loadings of each group of a lavaan model, side by side
#'
#' The indicators go under a heading for each factor, so an indicator that
#' loads on two factors has a row under each.
#' @param parts from `lavaan_group_parts()`
#' @param extra named logical: the `h2`, `u2`, and `Complexity` columns
#' @keywords internal
#' @noRd
group_loadings <- function(
  parts,
  sort_loading,
  min_loading,
  factor_names,
  extra,
  bold_max,
  format_variable_names,
  digits,
  labels,
  call = rlang::caller_env()
) {
  groups <- parts$groups
  factors <- colnames(groups[[1]]$loadings)
  items <- rownames(groups[[1]]$loadings)
  factor_labels <- fa_factor_names(factors, factor_names, TRUE, labels, call = call)
  item_labels <- display_names(items, labels, format_variable_names)
  cutoff <- if (!is.na(min_loading) && min_loading > 0) min_loading else NA

  shown <- purrr::map(groups, \(g) {
    g$estimated & (is.na(cutoff) | abs(g$loadings) >= cutoff)
  })
  in_any_group <- Reduce(`|`, shown)
  size <- Reduce(`+`, purrr::map(groups, \(g) abs(g$loadings)))
  # One row for each loading that any group shows, under its factor
  rows <- purrr::map(seq_along(factors), \(j) {
    i <- which(in_any_group[, j])
    i <- i[order(if (sort_loading) -size[i, j] else parts$place[i, j])]
    cbind(i, rep(j, length(i)))
  })
  rows <- rows[purrr::map_int(rows, nrow) > 0]
  cells <- do.call(rbind, rows)
  # The place of each cell in the table, after the headings
  heading_at <- cumsum(c(1, purrr::map_int(rows, nrow) + 1))[seq_along(rows)]
  n_rows <- nrow(cells) + length(rows)
  cell_at <- setdiff(seq_len(n_rows), heading_at)

  variable <- character(n_rows)
  variable[heading_at] <- factor_labels[purrr::map_int(rows, \(r) r[1, 2])]
  variable[cell_at] <- paste0("\u2003", item_labels[cells[, 1]])

  column <- function(values, keep, trim, bold = FALSE) {
    out <- character(n_rows)
    keep <- keep & !is.na(values)
    # Decimals are kept when every value is whole, as they can be in one group
    text <- align_chr(
      values[keep],
      accuracy = .1^digits,
      trim_leading_zeros = trim,
      format_integers = TRUE
    )
    bold <- rep_len(bold, length(values))[keep]
    text[bold] <- bold_padded(text[bold])
    out[cell_at[keep]] <- text
    out
  }
  cf <- the$column_formats
  header <- function(name, default) {
    if (is.null(cf[[name]])) default else cf[[name]]@header
  }
  extra <- names(extra)[extra]

  d <- tibble::tibble(Variable = variable)
  for (k in seq_along(groups)) {
    g <- groups[[k]]
    L <- g$loadings
    show <- shown[[k]][cells]
    is_max <- abs(L) == apply(abs(L), 1, max)
    in_group <- rowSums(g$estimated)[cells[, 1]] > 0
    values <- list()
    values[[header("Std_Loading", "&lambda;")]] <- column(
      L[cells], show, TRUE, bold = bold_max & is_max[cells]
    )
    if (!is.null(g$se)) {
      values[[header("SE", "*SE*")]] <- column(g$se[cells], show, FALSE)
    }
    for (name in extra) {
      item_values <- switch(
        name,
        h2 = 1 - g$uniqueness,
        u2 = g$uniqueness,
        Complexity = rowSums(L^2)^2 / rowSums(L^4)
      )
      values[[header(name, name)]] <- column(
        item_values[cells[, 1]], in_group, name != "Complexity"
      )
    }
    spanner <- gsub("_", " ", names(groups)[k], fixed = TRUE)
    names(values) <- paste0(spanner, "_", names(values))
    d <- dplyr::bind_cols(d, tibble::as_tibble(values))
  }

  attr(d, "no_format_columns") <- "Variable"
  attr(d, "apa_note") <- note_record(
    "loadings",
    method = parts$method,
    rotation = "none",
    oblique = FALSE,
    nfactors = length(factors),
    min_loading = cutoff,
    bold_max = bold_max,
    abbreviations = column_abbreviations(c("Std_Loading", extra), cf),
    n = parts$n,
    estimator = parts$estimator,
    missing = parts$missing,
    # Loadings that only some groups have
    fixed_zero = any(purrr::map_lgl(groups, \(g) {
      any(!g$estimated[in_any_group])
    })),
    group_n = parts$group_n,
    group_equal = parts$group_equal,
    # Labeled now, while the call's labels are in effect (FMT-9)
    group_partial = lavaan_partial_label(parts$group_partial),
    standardize = TRUE,
    se = parts$se,
    bootstrap = parts$bootstrap
  )
  text <- text_parts(
    gsub("_", " ", names(groups), fixed = TRUE),
    purrr::map(groups, \(g) loadings_text(g$loadings, g$estimated, item_labels, factor_labels, digits)),
    n_rows = n_rows,
    names = names(groups)
  )
  text$part_kind <- "group"
  attr(d, "apa7_text") <- text
  as_apa7_tbl(d)
}

# Extracting factor solutions ----

#' Extract what the loadings tables need from a supported fit object
#'
#' @param by_group for multiple-group lavaan models, return the parts of each
#'   group (see `lavaan_group_parts()`) instead of an error
#' @returns list with `loadings` (matrix, variables by factors, in the model's
#'   factor order), `uniqueness`, `ss` and `prop` (variance explained and
#'   proportion of variance per factor), `Phi` (factor correlations or NULL),
#'   and `rotation`
#' @keywords internal
#' @noRd
fa_parts <- function(fit, by_group = FALSE, call = rlang::caller_env()) {
  if (inherits(fit, "lavaan")) {
    return(lavaan_fa_parts(fit, by_group = by_group, call = call))
  }
  if (inherits(fit, c("parameters_efa", "parameters_pca"))) {
    model <- attr(fit, "model")
    if (inherits(model, "psych")) {
      return(fa_parts(model, call = call))
    }
    if (inherits(model, "prcomp")) {
      n <- length(attr(fit, "loadings_columns"))
      L <- model$rotation[, seq_len(n), drop = FALSE] %*%
        diag(model$sdev[seq_len(n)], nrow = n)
      colnames(L) <- colnames(model$rotation)[seq_len(n)]
      ss <- colSums(L^2)
      return(list(
        loadings = L,
        uniqueness = 1 - rowSums(L^2),
        ss = ss,
        prop = ss / nrow(L),
        Phi = NULL,
        rotation = "none",
        method = "pca",
        n = nrow(model$x)
      ))
    }
    cli::cli_abort( # nocov start
      "Cannot find the model behind {.arg fit} (a {.cls {class(model)}} object).",
      call = call
    ) # nocov end
  }

  if (!(inherits(fit, "psych") && inherits(fit, c("fa", "principal")))) {
    cli::cli_abort(
      "{.arg fit} must be a {.fn psych::fa}, {.fn psych::principal}, {.fn parameters::factor_analysis}, {.fn parameters::principal_components}, or {.pkg lavaan} object, not {.obj_type_friendly {fit}}.",
      call = call
    )
  }

  L <- unclass(fit$loadings)
  attr(L, "class") <- NULL
  V <- fit$Vaccounted
  if (is.null(V)) {
    # nocov start
    ss <- colSums(L^2)
    V <- rbind(`SS loadings` = ss, `Proportion Var` = ss / nrow(L))
    # nocov end
  }
  V <- V[, colnames(L), drop = FALSE]

  # One factor cannot be rotated, although psych reports the rotation it was
  # asked for
  rotation <- if (ncol(L) == 1 || is.null(fit$rotation)) "none" else fit$rotation

  list(
    loadings = L,
    uniqueness = fit$uniquenesses,
    ss = V["SS loadings", ],
    prop = V["Proportion Var", ],
    Phi = fit$Phi,
    rotation = rotation,
    method = if (inherits(fit, "principal")) "pca" else fit$fm,
    # (NA for a correlation matrix without its sample size)
    n = if (isTRUE(is.finite(fit$n.obs))) fit$n.obs
  )
}

#' Row order grouping variables by their largest loading (as psych::fa.sort)
#' @keywords internal
#' @noRd
fa_sort_order <- function(L) {
  if (ncol(L) == 1) {
    return(order(-abs(L[, 1])))
  }
  primary <- apply(abs(L), 1, which.max)
  primary_loading <- abs(L)[cbind(seq_len(nrow(L)), primary)]
  order(primary, -primary_loading)
}

# Formatting loading tables ----

#' Bold aligned strings, keeping the padding outside the markdown
#' @keywords internal
#' @noRd
bold_padded <- function(x) {
  pad <- regmatches(
    x,
    regexpr(paste0("^[ ", intToUtf8(8199), "]*"), x)
  )
  paste0(pad, "**", substring(x, nchar(pad) + 1), "**")
}

#' @keywords internal
#' @noRd
fa_factor_names <- function(factor_columns, factor_names = NULL, lavaan = FALSE, labels = NULL, call = rlang::caller_env()) {
  # The latent variables of lavaan models are named like other variables
  # (FMT-9); exploratory factors (e.g., PA1) keep their names
  defaults <- if (lavaan) display_names(factor_columns, labels) else factor_columns
  if (is.null(factor_names)) {
    return(defaults)
  }

  if (is.null(names(factor_names))) {
    if (length(factor_names) != length(factor_columns)) {
      cli::cli_abort(
        "{.arg factor_names} has {length(factor_names)} name{?s}, but the solution has {length(factor_columns)} factor{?s}.",
        call = call
      )
    }
    return(as.character(factor_names))
  }

  unknown <- setdiff(names(factor_names), factor_columns)
  if (length(unknown) > 0) {
    cli::cli_abort(c(
      "Unknown factor{?s} in {.arg factor_names}: {.val {unknown}}.",
      i = "The factors are {.val {factor_columns}}."
    ), call = call)
  }

  new_names <- defaults
  new_names[match(names(factor_names), factor_columns)] <- factor_names
  new_names
}

#' Whether the variance that factors explain differs from their sums of squared
#' loadings
#'
#' psych gives the sum of the products of pattern and structure coefficients
#' for correlated factors.
#' @param parts output of `fa_parts()`
#' @keywords internal
#' @noRd
fa_shares_variance <- function(parts) {
  !is.null(parts$Phi) && any(abs(parts$ss - colSums(parts$loadings^2)) > 1e-8)
}

#' @keywords internal
#' @noRd
fa_variance_label <- function(parts) {
  if (fa_shares_variance(parts)) "Variance explained" else "Sum of squared loadings"
}

#' @keywords internal
#' @noRd
fa_variance_rows <- function(parts, digits = 2) {
  factor_columns <- colnames(parts$loadings)

  rows <- list(
    align_chr(parts$ss, accuracy = .1^digits),
    `Proportion of variance` = align_chr(
      parts$prop,
      accuracy = .1^digits,
      trim_leading_zeros = TRUE
    )
  )
  names(rows)[1] <- fa_variance_label(parts)

  if (length(factor_columns) > 1) {
    rows[["Cumulative proportion"]] <- align_chr(
      cumsum(parts$prop),
      accuracy = .1^digits,
      trim_leading_zeros = TRUE
    )
  }

  d <- do.call(rbind, rows)
  colnames(d) <- factor_columns
  tibble::tibble(Variable = names(rows)) |>
    dplyr::bind_cols(tibble::as_tibble(d))
}

#' @keywords internal
#' @noRd
add_rule_above <- function(ft, rows, border_color = "black", border_width = 0.5) {
  if (length(rows) == 0) {
    return(ft)
  }
  first_column <- as.character(ft$body$dataset[[ft$col_keys[1]]])
  i <- which(first_column %in% rows)
  i <- i[i > 1]
  if (length(i) == 0) {
    return(ft)
  }
  flextable::hline(
    ft,
    i = i[1] - 1,
    border = flextable::fp_border_default(
      color = border_color,
      width = border_width
    ),
    part = "body"
  )
}
