# Reading emmeans objects ----

#' Is an object output of the emmeans package?
#' @keywords internal
#' @noRd
is_emmeans_output <- function(x) {
  inherits(x, c("emmGrid", "emm_list", "summary_emm"))
}

#' emmeans output in the form of modelbased output
#'
#' `modelbased_table()` makes the table, so this function returns what it reads
#' from modelbased output: a data frame of estimates with the attributes that
#' describe them. Attributes that only emmeans output has start with
#' `emmeans_`.
#'
#' The adjustment methods are read from the messages of the summary, which name
#' the methods that were used. They can differ from the method that was asked
#' for (e.g., Tukey's method becomes the Sidak correction for a subset of the
#' comparisons, and intervals get the Bonferroni correction when *p*-values
#' are adjusted with Holm's method).
#' @param x an `emmGrid` or `emm_list` object
#' @param fun name of the modelbased function that `x` stands in for
#' @returns data frame with attributes
#' @keywords internal
#' @noRd
emmeans_estimates <- function(x, fun, call = rlang::caller_env()) {
  kind <- c(
    estimate_means = "means",
    estimate_contrasts = "contrasts",
    estimate_slopes = "slopes"
  )[[fun]]
  if (inherits(x, "summary_emm")) {
    cli::cli_abort(
      c(
        "{.arg fit} is a summary of {.pkg emmeans} output.",
        i = "Use the {.cls emmGrid} object itself (e.g., the output of {.fn emmeans::emmeans} or {.fn pairs})."
      ),
      call = call
    )
  }
  rlang::check_installed("emmeans", reason = "to read its output.", call = call)
  loadNamespace("emmeans")
  if (kind == "slopes") {
    cli::cli_abort(
      c(
        "{.fn apa_slopes} does not take {.pkg emmeans} output.",
        i = "Use it with the model (e.g., {.code apa_slopes(fit, trend = \"x\", by = \"group\")})."
      ),
      call = call
    )
  }
  if (inherits(x, "emm_list")) {
    x <- emmeans_list_element(x, kind, call = call)
  }
  check_emmeans_kind(x, kind, call = call)

  misc <- x@misc
  s <- summary(x, infer = c(TRUE, kind == "contrasts"))
  if (!identical(as.numeric(attr(s, "side")), 0) || !identical(as.numeric(attr(s, "delta")), 0) ||
    any(misc$null != 0)) {
    cli::cli_abort(
      c(
        "One-sided tests, equivalence tests, and tests against values other than 0 are not supported for {.pkg emmeans} output.",
        i = "For equivalence tests, use {.arg equivalence} in {.fn apa_contrasts} instead."
      ),
      call = call
    )
  }
  estimates <- as.numeric(s[[attr(s, "estName")]])
  limits <- attr(s, "clNames")
  variables <- intersect(names(x@levels), names(s))
  d <- as.data.frame(s)[variables]
  d[] <- lapply(d, \(v) if (is.factor(v)) as.character(v) else v)
  statistics <- list(
    SE = s$SE,
    df = s$df,
    CI_low = s[[limits[1]]],
    CI_high = s[[limits[2]]]
  )
  if (kind == "contrasts") {
    statistics$t <- if (is.null(s$t.ratio)) s$z.ratio else s$t.ratio
    statistics$p <- s$p.value
  }
  statistics <- lapply(Filter(Negate(is.null), statistics), as.numeric)

  # Back-transformed estimates have the name of the link in the summary
  link <- emmeans_link(misc)
  back_transformed <- identical(attr(s, "type"), "response") && !is.null(attr(s, "linkname"))
  averaged <- setdiff(c(misc$avgd.over, x@roles$nuisance), "")

  if (kind == "means") {
    coef_name <- if (grepl("prob", attr(s, "estName"), fixed = TRUE)) "Probability" else "Mean"
    # The first variable labels the rows, as when emmeans prints them
    by <- intersect(misc$by.vars, variables)
    focal <- c(by, rev(setdiff(variables, by)))
    if (identical(focal, "1")) {
      # emmeans(fit, ~ 1)
      d <- data.frame(Mean = "Overall")
      focal <- "Mean"
      coef_name <- "Estimate"
    }
    contrast <- NULL
  } else {
    contrast <- emmeans_contrast_labels(x, s)
    coef_name <- contrast$coef_name
    if (back_transformed) {
      coef_name <- if (identical(attr(s, "estName"), "odds.ratio")) "Odds ratio" else "Ratio"
    }
    focal <- setdiff(variables, contrast$columns)
    d$Level1 <- contrast$level1
    d$Level2 <- contrast$level2
  }
  d <- data.frame(d, statistics, check.names = FALSE)
  # A name of its own, in case a variable is named like the estimate
  d$apa7_estimate <- estimates
  if (identical(coef_name, "Difference")) {
    # contrast_effect_sizes() reads this column
    d$Difference <- estimates
  }
  rownames(d) <- NULL

  adjustment <- emmeans_adjustment(attr(s, "mesg"))
  structure(
    d,
    coef_name = coef_name,
    focal_terms = focal,
    contrast = contrast$variables,
    ci = misc$level,
    response = emmeans_response(x),
    adjusted_for = averaged,
    predict = if (back_transformed) "response" else "link",
    p_adjust = adjustment$p,
    model_info = list(
      link_function = if (is.null(link)) "identity" else link,
      is_binomial = identical(coef_name, "Probability")
    ),
    emmeans = list(
      row_label = contrast$label,
      pairwise = isTRUE(contrast$pairwise),
      covariates = emmeans_covariates(x, c(variables, averaged)),
      ci_adjust = adjustment$ci,
      cross_adjust = adjustment$cross,
      by = if (kind == "contrasts") intersect(misc$by.vars, variables),
      # regrid() drops the link, so its name is not known
      regrid = is.null(link) && isTRUE(misc$regrid.flag)
    )
  )
}

#' The means or contrasts in a list of emmeans objects (e.g., from
#' `emmeans(fit, pairwise ~ group)`)
#' @keywords internal
#' @noRd
emmeans_list_element <- function(x, kind, call = rlang::caller_env()) {
  # as.list() would take the objects apart, so they are extracted by position
  is_contrast <- vapply(seq_along(x), \(i) is_emmeans_contrast(x[[i]]), logical(1))
  found <- which(is_contrast == (kind == "contrasts"))
  if (length(found) == 1) {
    return(x[[found]])
  }
  if (length(found) == 0) {
    # check_emmeans_kind() says what the object is instead
    return(x[[1]])
  }
  cli::cli_abort(
    c(
      "{.arg fit} has {length(found)} sets of {kind}.",
      i = "Give one of them (e.g., {.code fit[[{found[1]}]]})."
    ),
    call = call
  )
}

#' @keywords internal
#' @noRd
is_emmeans_contrast <- function(x) {
  identical(x@misc$estName, "estimate")
}

#' Stop if an emmeans object does not hold means or contrasts of means
#' @keywords internal
#' @noRd
check_emmeans_kind <- function(x, kind, call = rlang::caller_env()) {
  if (length(x@roles$trend) > 0) {
    cli::cli_abort(
      c(
        "Output of {.fn emmeans::emtrends} is not supported.",
        i = "Use {.fn apa_slopes} with the model."
      ),
      call = call
    )
  }
  if (identical(x@misc$estName, "effect.size")) {
    cli::cli_abort(
      c(
        "Output of {.fn emmeans::eff_size} is not supported.",
        i = "Give {.fn apa_contrasts} the contrasts, and the standard deviation in {.arg sd}."
      ),
      call = call
    )
  }
  if (!all(is.na(x@post.beta))) {
    cli::cli_abort("Estimates from Bayesian models are not yet supported.", call = call)
  }
  is_contrast <- is_emmeans_contrast(x)
  if (is_contrast != (kind == "contrasts")) {
    holds <- if (is_contrast) "contrasts" else "means"
    cli::cli_abort(
      c(
        "{.arg fit} holds {holds}, not {kind}.",
        i = if (is_contrast) {
          "Use {.fn apa_contrasts} instead."
        } else {
          "Use {.fn apa_means}, or give {.fn apa_contrasts} the output of {.fn pairs} or {.fn emmeans::contrast}."
        }
      ),
      call = call
    )
  }
  invisible(NULL)
}

# Describing emmeans estimates ----

#' Name of the link function or transformation, or `NULL`
#'
#' Contrasts keep the link of the means they compare in `orig.tran`.
#' @keywords internal
#' @noRd
emmeans_link <- function(misc) {
  link <- if (is.null(misc$orig.tran)) misc$tran else misc$orig.tran
  if (is.list(link)) {
    link <- link$name
  }
  if (!is.character(link) || length(link) != 1) {
    return(NULL)
  }
  # Responses standardized with scale() (e.g., "scale(28.1, 13.2)")
  if (startsWith(link, "scale(")) "standardized" else link
}

#' Row labels of contrasts
#'
#' emmeans labels pairwise comparisons with text (e.g., "cyl4 - cyl6"). Where
#' the contrast coefficients are stored, the labels are made from the levels
#' compared, so that they look like those of `apa_contrasts()` with a model.
#' @param x `emmGrid` object of contrasts
#' @param s its summary
#' @returns list with `label` (or `level1`, `level2`, and the `variables`
#'   compared), the `columns` that identify the contrasts, whether they are
#'   `pairwise` comparisons of means, and `coef_name`
#' @keywords internal
#' @noRd
emmeans_contrast_labels <- function(x, s) {
  misc <- x@misc
  columns <- if ("contrast" %in% names(x@levels)) "contrast" else setdiff(misc$pri.vars, misc$by.vars)
  parts <- lapply(s[columns], as.character)
  label <- if (length(parts) == 1) {
    parts[[1]]
  } else {
    # Interaction contrasts
    do.call(paste, c(lapply(parts, \(p) paste0("(", p, ")")), sep = " \u00d7 "))
  }
  out <- list(
    label = gsub(" - ", " \u2212 ", label, fixed = TRUE),
    columns = columns,
    pairwise = FALSE,
    coef_name = "Estimate"
  )
  named_pairs <- length(columns) == 1 && all(grepl("^[^()]+ [-/] [^()]+$", label))

  coefs <- misc$con.coef
  grid <- misc$orig.grid
  if (!is.null(misc$display) && !is.null(coefs) && nrow(coefs) == length(misc$display)) {
    coefs <- coefs[misc$display, , drop = FALSE]
  }
  if (is.null(coefs) || is.null(grid) || nrow(coefs) != nrow(s) || ncol(coefs) != nrow(grid)) {
    # The coefficients are not kept for subsets and combined sets
    out$pairwise <- named_pairs
    out$coef_name <- if (named_pairs) "Difference" else "Estimate"
    return(out)
  }

  variables <- setdiff(names(grid), c(misc$by.vars, ".wgt.", ".offset."))
  if (any(variables == "contrast" | grepl("_(pairwise|revpairwise|consec|trt\\.vs\\.ctrl)", variables))) {
    # Contrasts of contrasts
    return(out)
  }
  balanced <- apply(coefs, 1, \(w) {
    isTRUE(all.equal(sum(w[w > 0]), 1)) && isTRUE(all.equal(sum(w[w < 0]), -1))
  })
  if (all(balanced)) {
    out$coef_name <- "Difference"
  }
  # Labels that the user wrote (contrasts given as a list) are kept
  if (!all(balanced) || !all(rowSums(coefs != 0) == 2) || !named_pairs || is.null(misc$methDesc)) {
    return(out)
  }
  levels <- do.call(paste, c(lapply(grid[variables], modelbased_values), sep = ", "))
  out$level1 <- levels[apply(coefs, 1, which.max)]
  out$level2 <- levels[apply(coefs, 1, which.min)]
  out$variables <- variables
  out$pairwise <- TRUE
  out$label <- NULL
  out
}

#' Adjustment methods named in the messages of an emmeans summary
#' @param messages character vector
#' @returns list with the methods for `p`-values and for `ci`s, and the method
#'   used `cross` groups (`NULL` if none)
#' @keywords internal
#' @noRd
emmeans_adjustment <- function(messages) {
  method <- function(pattern) {
    pattern <- paste0("^", pattern, " adjustment: (\\S+) method.*$")
    found <- grep(pattern, messages, value = TRUE)
    if (length(found) == 0) "none" else sub(pattern, "\\1", found[1])
  }
  cross <- method("Cross-group P-value")
  list(
    p = method("P value"),
    ci = method("Conf-level"),
    cross = if (cross == "none") NULL else cross
  )
}

#' Name of the model's response, or `NULL` if it is not a single variable
#'
#' The model itself is not kept, so the name comes from its call. A
#' transformed response is named only when emmeans knows the transformation,
#' which the note then gives.
#' @keywords internal
#' @noRd
emmeans_response <- function(x) {
  model_call <- x@model.info$call
  if (!is.call(model_call)) {
    return(NULL)
  }
  is_formula <- vapply(
    as.list(model_call),
    \(a) is.call(a) && identical(a[[1]], quote(`~`)) && length(a) == 3,
    logical(1)
  )
  if (!any(is_formula)) {
    return(NULL)
  }
  response <- as.list(model_call)[[which(is_formula)[1]]][[2]]
  name <- all.vars(response)
  if (length(name) != 1 || (!is.name(response) && is.null(emmeans_link(x@misc)))) {
    return(NULL)
  }
  name
}

#' Covariates that the estimates are adjusted for
#' @param x `emmGrid` object
#' @param shown variables in the table or averaged over
#' @returns numeric vector named by the covariates, with the values they are
#'   held at, or `NA` where the object does not keep the value (e.g., in
#'   contrasts)
#' @keywords internal
#' @noRd
emmeans_covariates <- function(x, shown) {
  terms <- x@model.info$terms
  original <- x@misc$orig.grid
  # Without the original grid, the variables compared cannot be told apart
  # from the covariates
  if (is.null(terms) || (is_emmeans_contrast(x) && (is.null(original) || "contrast" %in% names(original)))) {
    return(numeric(0))
  }
  labels <- attr(terms, "term.labels")
  if (length(labels) == 0 || any(grepl("$", labels, fixed = TRUE))) {
    return(numeric(0))
  }
  variables <- unique(unlist(lapply(labels, \(l) all.vars(str2lang(l)))))
  covariates <- setdiff(variables, c(shown, names(original), x@roles$multresp))
  vapply(
    covariates,
    \(v) {
      if (is_emmeans_contrast(x) || !v %in% colnames(x@linfct)) {
        return(NA_real_)
      }
      value <- unique(round(x@linfct[, v], 10))
      if (length(value) == 1) value else NA_real_
    },
    numeric(1)
  )
}

# Headings and note sentences for emmeans output ----

#' Heading rows of combined sets of contrasts, in which variables that do not
#' apply to a contrast have the level "."
#' @param keys list of headings, one vector per variable
#' @param levels data frame of the variables' levels
#' @keywords internal
#' @noRd
emmeans_heading_keys <- function(keys, levels) {
  vapply(
    seq_len(nrow(levels)),
    \(i) {
      applies <- vapply(levels, \(v) !identical(as.character(v[i]), "."), logical(1))
      if (!any(applies)) {
        return("Overall")
      }
      paste(vapply(keys[applies], \(k) k[i], character(1)), collapse = ", ")
    },
    character(1)
  )
}

#' What the values of a table of emmeans contrasts are
#' @param record note record
#' @param estimates what is compared (e.g., "estimated marginal means")
#' @param of " of " and the response, or ""
#' @keywords internal
#' @noRd
emmeans_contrast_sentence <- function(record, estimates, of) {
  pairwise <- record$emmeans$pairwise
  if (record$coef_name == "Odds ratio" && pairwise) {
    return(paste0(
      "Values are odds ratios", sub("^ of", " for", of),
      " (the odds at the first level divided by the odds at the second)."
    ))
  }
  if (record$coef_name == "Ratio" && pairwise) {
    return(paste0("Values are ratios of ", estimates, of, " (the first level divided by the second)."))
  }
  if (record$coef_name %in% c("Odds ratio", "Ratio")) {
    return(paste0("Values are exponentiated contrasts of ", estimates, of, "."))
  }
  if (pairwise) {
    return(paste0("Values are differences between ", estimates, of, " (the first level minus the second)."))
  }
  paste0("Values are contrasts of ", estimates, of, ".")
}

#' @param covariates numeric vector named by the covariates
#' @keywords internal
#' @noRd
emmeans_covariate_sentence <- function(covariates) {
  if (length(covariates) == 0) {
    return(NULL)
  }
  if (anyNA(covariates)) {
    return(paste0("Estimates are adjusted for ", and_list(names(covariates)), "."))
  }
  values <- trimws(align_chr(unname(covariates), accuracy = the$accuracy), whitespace = "[\\h\\v]")
  paste0(
    and_list(names(covariates)),
    if (length(covariates) == 1) " is held at " else " are held at ",
    and_list(values),
    if (length(covariates) == 1) "." else ", respectively."
  )
}

#' How p-values and confidence intervals were adjusted
#' @keywords internal
#' @noRd
emmeans_adjustment_sentence <- function(record) {
  p <- record$p_adjust
  ci <- record$emmeans$ci_adjust
  cross <- record$emmeans$cross_adjust
  by <- record$emmeans$by
  if (record$kind == "means") {
    if (ci == "none") {
      return(NULL)
    }
    return(paste0("Confidence intervals are adjusted for multiple comparisons with ", p_adjust_name(ci), "."))
  }
  if (is.null(p) || p == "none") {
    out <- "*p*-values are not adjusted for multiple comparisons."
  } else {
    same <- p == ci
    out <- paste0(
      if (same) "*p*-values and confidence intervals" else "*p*-values",
      " are adjusted for multiple comparisons with ", p_adjust_name(p),
      if (length(by) > 0) paste0(", separately for each level of ", and_list(by)),
      "."
    )
    if (!same) {
      out <- c(
        out,
        if (ci == "none") {
          "Confidence intervals are not adjusted."
        } else {
          paste0("Confidence intervals are adjusted with ", p_adjust_name(ci), ".")
        }
      )
    }
  }
  if (length(record$effect_size) > 0 && ci != "none") {
    out <- c(out, "Confidence intervals for *d* are not adjusted.")
  }
  if (!is.null(cross)) {
    out <- c(
      out,
      paste0("*p*-values are also adjusted across the levels of ", and_list(by), " with ", p_adjust_name(cross), ".")
    )
  }
  out
}
