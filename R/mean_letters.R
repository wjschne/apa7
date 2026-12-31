# Letters that mark which means differ ----

#' Contrasts of the means in a table, for the letters that mark them
#'
#' The contrasts are those of `apa_contrasts()`: the levels of the variable
#' that labels the rows are compared within the levels of the other variables.
#' @param means modelbased output of the means
#' @param fit the model
#' @param args quosures of the arguments in `...`, and `p_adjust`
#' @keywords internal
#' @noRd
mean_letter_contrasts <- function(means, fit, args, call = rlang::caller_env()) {
  a <- attributes(means)
  specs <- as.character(a$by)
  spec_names <- trimws(sub("=.*$", "", specs))
  focal <- intersect(a$focal_terms, colnames(means))
  row_var <- focal[length(focal)]
  original <- a$apa7_original_names
  shown <- if (row_var %in% names(original)) original[[row_var]] else row_var
  # Several rows for each combination of levels: one for each category of the
  # outcome
  if (anyDuplicated(mean_keys(means, focal)) > 0) {
    cli::cli_abort(
      "{.code letters = TRUE} is not available for models with outcome categories (e.g., ordinal and multinomial models).",
      call = call
    )
  }
  if (!is.null(modelbased_shortcut(row_var, specs)) || is_continuous_spec(means[[row_var]], row_var, specs)) {
    cli::cli_abort(
      c(
        "{.code letters = TRUE} compares groups, but {.val {shown}} is a continuous variable.",
        i = "If its values are groups, make it a factor and fit the model again. If not, see {.fn apa_slopes}."
      ),
      call = call
    )
  }
  if (!is.null(original)) {
    specs <- modelbased_rename_specs(specs, original)
  }
  row <- match(row_var, spec_names)
  by <- specs[-row]
  rlang::inject(modelbased_call(
    fit,
    "estimate_contrasts",
    list(
      contrast = rlang::new_quosure(specs[row]),
      by = rlang::new_quosure(if (length(by) > 0) by)
    ),
    !!!args,
    call = call
  ))
}

#' Whether a numeric variable was given values (e.g., `"x=c(1, 2.5)"`)
#' @keywords internal
#' @noRd
is_continuous_spec <- function(values, var, specs) {
  given <- grepl("=", specs, fixed = TRUE) & trimws(sub("=.*$", "", specs)) == var
  is.numeric(values) && any(given)
}

#' One string for the levels in each row, to match rows of means and contrasts
#' @keywords internal
#' @noRd
mean_keys <- function(d, variables) {
  if (length(variables) == 0) {
    return(rep("", nrow(d)))
  }
  columns <- lapply(variables, \(v) {
    x <- d[[v]]
    as.character(if (is.numeric(x)) signif(x, 8) else x)
  })
  do.call(paste, c(columns, sep = "\r"))
}

#' Letters of the means in a table
#'
#' Two means in the same block (the same levels of the other variables) share a
#' letter if and only if their difference is not significant.
#' @param means data frame of modelbased means
#' @param estimates the means themselves
#' @param contrasts modelbased output from `mean_letter_contrasts()`
#' @param row_var variable that labels the rows
#' @param block_vars the other variables
#' @param alpha significance level of the tests
#' @returns character vector with the letters of each row
#' @keywords internal
#' @noRd
mean_letters <- function(means, estimates, contrasts, row_var, block_vars, alpha = .05, call = rlang::caller_env()) {
  contrasts <- as.data.frame(contrasts)
  blocks <- mean_keys(means, block_vars)
  contrast_blocks <- mean_keys(contrasts, block_vars)
  levels <- mean_keys(means, row_var)
  level1 <- as.character(contrasts$Level1)
  level2 <- as.character(contrasts$Level2)
  out <- character(nrow(means))
  for (block in unique(blocks)) {
    # Means that could not be estimated have no letters
    rows <- which(blocks == block & !is.na(estimates))
    pairs <- which(contrast_blocks == block)
    n <- length(rows)
    p <- matrix(NA_real_, n, n)
    i <- match(level1[pairs], levels[rows])
    j <- match(level2[pairs], levels[rows])
    found <- !is.na(i) & !is.na(j)
    p[cbind(i, j)[found, , drop = FALSE]] <- contrasts$p[pairs][found]
    p[cbind(j, i)[found, , drop = FALSE]] <- contrasts$p[pairs][found]
    if (anyNA(p[upper.tri(p)])) {
      cli::cli_abort(
        c(
          "Some of the means could not be compared, so {.code letters = TRUE} cannot mark which ones differ.",
          i = "See the comparisons with {.fn apa_contrasts}."
        ),
        call = call
      )
    }
    out[rows] <- compact_letters(p <= alpha, call = call)
  }
  out
}

#' Letters from a matrix of differences
#'
#' The insert-and-absorb algorithm of Piepho (2004): start with one letter for
#' all, split each letter at each significant pair, and drop letters contained
#' in others. Letters that add nothing are then removed.
#' @param differs logical matrix: whether each pair differs (the diagonal is
#'   ignored)
#' @returns character vector of letters, in the order of the rows
#' @keywords internal
#' @noRd
compact_letters <- function(differs, call = rlang::caller_env()) {
  n <- nrow(differs)
  if (n == 0) {
    return(character(0))
  }
  # Each column is a letter: which means have it
  sets <- list(rep(TRUE, n))
  absorb <- function(sets) {
    sets <- unique(sets)
    contained <- vapply(seq_along(sets), \(i) {
      any(vapply(sets[-i], \(s) all(s[sets[[i]]]), logical(1)))
    }, logical(1))
    sets[!contained]
  }
  for (j in seq_len(n)[-1]) {
    for (i in seq_len(j - 1)) {
      if (differs[i, j]) {
        both <- vapply(sets, \(s) s[i] && s[j], logical(1))
        split <- lapply(sets[both], \(s) list(replace(s, i, FALSE), replace(s, j, FALSE)))
        sets <- absorb(c(sets[!both], unlist(split, recursive = FALSE)))
      }
    }
  }
  # Remove letters whose means and pairs all have another letter in common
  shared <- function(sets) Reduce(`|`, lapply(sets, \(s) outer(s, s, `&`)))
  full <- shared(sets)
  for (i in rev(seq_along(sets))) {
    if (length(sets) > 1 && identical(shared(sets[-i]), full)) {
      sets <- sets[-i]
    }
  }
  # In the order of the first means that have them
  m <- do.call(cbind, sets)
  m <- m[, do.call(order, lapply(seq_len(n), \(i) !m[i, ])), drop = FALSE]
  symbols <- c(base::letters, base::LETTERS)
  if (ncol(m) > length(symbols)) {
    cli::cli_abort("The means need more than {length(symbols)} letters, which are too many to read.", call = call)
  }
  apply(m, 1, \(row) paste(symbols[which(row)], collapse = ""))
}

#' Superscript letters after estimates, with the decimals aligned (as
#' `format_apa_parameters()` does with stars)
#' @keywords internal
#' @noRd
add_mean_letters <- function(x, letters) {
  align_chr(paste0(x, ifelse(nzchar(letters), paste0("^", letters, "^"), "")))
}

#' Note sentence that explains the letters
#' @param record note record
#' @keywords internal
#' @noRd
mean_letters_sentence <- function(record) {
  if (is.null(record$letters)) {
    return(NULL)
  }
  what <- switch(record$coef_name, Mean = "means", Probability = "probabilities", "estimates")
  within <- record$letters$within
  within <- c(
    if (isTRUE(record$within_outcome)) "outcome",
    if (length(within) == 1) paste("level of", within),
    if (length(within) > 1) paste("combination of the levels of", and_list(within))
  )
  start <- if (length(within) == 0) {
    paste0(toupper(substring(what, 1, 1)), substring(what, 2))
  } else {
    paste0("Within each ", paste(within, collapse = " and each "), ", ", what)
  }
  mark_note_kind(
    "probability",
    paste0(start, " that do not share a superscript letter differ at *p* \u2264 ", sub("^0", "", format(record$letters$alpha)), ".")
  )
}
