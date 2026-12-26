# p-values and stars ----

#' p-value in APA format
#'
#' @param p probability (numeric, or text such as `".04"` and `"<.001"`). Text with an inequality keeps it (e.g., `"<.05"` stays <.05).
#' @param inline if `TRUE`, the symbol and relation are included (e.g., *p* = .04 or *p* < .001), for use in running text (one *p*-value at a time). If `FALSE` (default), only the number is returned (e.g., .04 or <.001), for use in tables.
#' @param markdown if `TRUE` (default), the output is markdown (e.g., `*p*` in italics). If `FALSE`, it is plain text, which can be used in LaTeX.
#' @param min_digits minimum number of digits to round to. Default is 2.
#' @param max_digits maximum number of digits to round to. Default is 3.
#' @param align decimal alignment if `TRUE`
#'
#' @return character vector
#' @export
#'
#' @examples
#' # Values less than .001 are <.001
#' apa_p(.0002)
#' # Values between .001 and .01 are rounded to 3 digits
#' apa_p(.002)
#' # Values between .01 and .995 are rounded to 2 digits
#' apa_p(.02)
#' apa_p(.22)
#' apa_p(.994)
#' # Values above .995 are >.99
#' apa_p(.999)
#' # Rounding to 3 digits
#' apa_p(.2341, min_digits = 3)
#' apa_p(.0123, min_digits = 3)
#' apa_p(.00123, min_digits = 3)
#' apa_p(.000123, min_digits = 3)
#' apa_p(.991, min_digits = 3)
#' apa_p(.9991, min_digits = 3)
#' apa_p(.9995, min_digits = 3)
apa_p <- function(
  p,
  inline = FALSE,
  markdown = TRUE,
  min_digits = 2,
  max_digits = 3,
  align = FALSE
) {
  if (length(p) == 0) {
    return(character(0))
  }
  max_digits <- max(max_digits, min_digits)
  min_p <- 10^(-max_digits)
  min_p_chr <- signs::signs(
    min_p,
    trim_leading_zeros = TRUE,
    accuracy = min_p
  )

  # Text with an inequality (e.g., "<.05") says only that p is below (or above)
  # a bound
  bound <- rep(NA_character_, length(p))
  relation <- bound
  if (is.character(p)) {
    parsed <- parse_p_text(p)
    p <- parsed$p
    relation <- parsed$relation
    bound <- parsed$bound
  }

  if (inline) {
    if (length(p) > 1) {
      cli::cli_abort("With {.code inline = TRUE}, {.arg p} must be a single value.")
    }
    if (is.na(p)) {
      return(NA_character_)
    }

    if (p < min_p) {
      if (markdown) {
        return(paste0("*p*\u00A0<\u00A0", min_p_chr))
      } else {
        return(paste0("p < ", min_p_chr))
      }
    }
  }

  max_p <- 10^(-min_digits)
  max_p_chr <- signs::signs(
    1 - max_p,
    trim_leading_zeros = TRUE,
    accuracy = max_p
  )
  p_threshold <- max_p - max_p * 0.05
  max_p_threshold <- 1 - max_p * 0.5

  digit <- ifelse(p < p_threshold, max_digits, min_digits)
  p_formatted <- purrr::map2_chr(p, digit, function(pp, dd) {
    if (is.na(pp)) {
      return(NA)
    }
    # Rounded once, with halves up (e.g., .0025 is .003). formatC() alone rounds
    # halves differently on Windows than on other platforms. The small number
    # keeps a half that is stored as slightly less (e.g., .285) a half.
    formatC(floor(pp * 10^dd + 0.5 + 1e-9) / 10^dd, digits = dd, format = "f")
  })

  p_formatted <- sub(x = p_formatted, pattern = "^0\\.", replacement = ".")

  gt_symbol <- ifelse(markdown, "\\>", ">")
  p_symbol <- ifelse(markdown, "*p*", "p")

  operator <- ifelse(
    p < min_p,
    "<",
    ifelse(p >= max_p_threshold, gt_symbol, "=")
  )
  sep <- ifelse(markdown, "\u00A0", " ")

  # Bounds that are within the range of p-values shown as numbers
  bounded <- !is.na(relation) & !is.na(p) & p >= min_p & p < max_p_threshold
  operator[bounded] <- ifelse(relation[bounded] == "<", "<", gt_symbol)
  p_formatted[bounded] <- paste0(if (inline) "" else operator[bounded], bound[bounded])

  prefix <- paste0(p_symbol, sep, operator, sep)
  if (inline) {
    p_formatted[p < min_p] <- min_p_chr
    p_formatted[p >= max_p_threshold] <- max_p_chr
  } else {
    p_formatted[p < min_p] <- paste0("<", min_p_chr)
    p_formatted[p >= max_p_threshold] <- paste0(gt_symbol, max_p_chr)
  }

  pv <- paste0(ifelse(inline, prefix, ""), p_formatted)
  pv[is.na(p)] <- NA
  if (align) {
    pv <- align_chr(pv, format_numeric_character = FALSE)
  }
  pv
}

#' Numbers from the text of p-values
#'
#' @param p character vector (e.g., ".04", "<.001", "> .99", as `apa_p()`
#'   writes them)
#' @returns list of `p` (numbers; just below or above the bound for text with
#'   an inequality), `relation` (`"<"`, `">"`, or `NA`), and `bound` (its text,
#'   without a leading zero)
#' @keywords internal
#' @noRd
parse_p_text <- function(p) {
  text <- stringr::str_remove_all(p, "[\\\\\\s]")
  text[text %in% c("", "NA")] <- NA_character_
  relation <- stringr::str_extract(text, "^[<>]")
  bound <- stringr::str_remove(text, "^[<>]")
  value <- as.numeric(bound)
  shift <- ifelse(is.na(relation), 0, ifelse(relation == "<", -1, 1))
  # (Above a bound such as .99, p is taken to be at least .995)
  value <- ifelse(
    shift > 0 & value >= .99,
    (1 + value) / 2,
    value * (1 + shift * 1e-6)
  )
  list(p = value, relation = relation, bound = sub("^0\\.", ".", bound))
}

#' Make star notes for p-values
#'
#' @param alpha vector of alpha values (*p*-value thresholds), from largest to
#'   smallest. Each gets one more star.
#' @param x deprecated; use `alpha`
#' @inheritParams p2stars
#'
#' @return character vector
#' @export
#'
#' @examples
#' apa_p_star_note()
#' apa_p_star_note(alpha = c(0.10, 0.05, 0.01, 0.001),
#'                 first_alpha_marginal = TRUE)
apa_p_star_note <- function(
  alpha = c(0.05, 0.01, 0.001),
  first_alpha_marginal = FALSE,
  x
) {
  if (!missing(x)) {
    warn_renamed_arg("x", "alpha", "apa_p_star_note")
    alpha <- x
  }
  x <- alpha
  paste0(
    p2stars(
      x,
      alpha = x,
      superscript = TRUE,
      first_alpha_marginal = first_alpha_marginal,
      add_trailing_space = TRUE
    ),
    "*p*\u00A0\u2264\u00A0",
    # With as many decimals as each threshold needs
    sub("^0\\.", ".", format_each(x)),
    collapse = ". "
  )
}

#' Numbers as text, each with the decimals it needs, not in scientific notation
#' @keywords internal
#' @noRd
format_each <- function(x) {
  vapply(x, \(v) format(v, scientific = FALSE, digits = 7, trim = TRUE), "", USE.NAMES = FALSE)
}

#' Convert p-values to stars
#'
#' @param p vector of *p*-values: numbers, or text as [apa_p()] writes it (e.g., `".04"` and `"<.001"`)
#' @param alpha vector of thresholds
#' @param first_alpha_marginal if TRUE, the first alpha value is treated as marginal and gets a dagger instead of a star
#' @param prefix usually backslashes to prevent markdown from interpreting asterisks as bullets or italics
#' @param superscript make as superscript
#' @param add_trailing_space if TRUE, adds a trailing space after the stars (default: FALSE)
#'
#' @return character vector
#' @export
#'
#' @examples
#' p2stars(c(.32, .02, .005),
#'         alpha = c(.05, .01))
p2stars <- function(
  p,
  alpha = c(0.05, .01, .001),
  first_alpha_marginal = FALSE,
  superscript = FALSE,
  add_trailing_space = FALSE,
  prefix = "\\"
) {
  # Text would be compared with the thresholds alphabetically
  if (is.factor(p)) {
    p <- as.character(p)
  }
  if (is.character(p)) {
    p <- parse_p_text(p)$p
  }
  pstars <- purrr::map_chr(p, \(pp) {
    if (is.na(pp)) {
      return("")
    }
    paste0(rep(paste0(prefix, "*"), sum((pp <= alpha) * 1L)), collapse = "")
  })
  if (first_alpha_marginal) {
    # if the first value is marginal, we don't want to add a star
    pstars[pstars == paste0(prefix, "*")] <- "\u2020"
    # Remove initial star
    if (prefix == "\\") {
      pstars <- stringr::str_remove(pstars, "\\\\\\*")
    } else {
      pstars <- stringr::str_remove(pstars, paste0(prefix, "\\*"))
    }
  }
  trailing_space <- ifelse(add_trailing_space, "\u2009", "")
  if (superscript) {
    pstars[nchar(pstars) > 0] <- paste0(
      "^",
      pstars[nchar(pstars) > 0],
      trailing_space,
      "^"
    )
  } else {
    pstars[nchar(pstars) > 0] <- paste0(
      pstars[nchar(pstars) > 0],
      trailing_space
    )
  }
  pstars
}
# p2stars(.10, alpha = c(.10, .05, .01, .001), first_alpha_marginal = FALSE)

#' Prefix text with figure spaces to balance star text
#'
#' @param x character vector
#' @param star star text
#' @param superscript Place superscript text if `TRUE`
#'
#' @return character vector
#' @export
#'
#' @examples
#' # Starred values get one figure space per star on the left,
#' # so that the numbers line up when the column is centered
#' star_balance(c(".32", ".04^\\*^", ".005^\\*\\*^"))
star_balance <- function(x, star = "\\*", superscript = TRUE) {
  k <- stringr::str_count(x, star)
  ss <- strrep(ifelse(superscript, "^", ""), (k > 0) * 1)
  ss <- paste0(ss, strrep("&numsp;", k), ss, x)
  ss[is.na(x)] <- NA
  ss
}
