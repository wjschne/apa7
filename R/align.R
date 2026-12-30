# Aligning text ----

#' Align text on center text (default is decimal)
#'
#' `align_chr()` formats numbers and pads them on both sides of the decimal
#' point (or another `center` character) so that every value has the same
#' width. When the column is centered, the decimal points line up.
#'
#' @details
#' With a few minor details omitted, `align_chr()` does roughly this:
#'
#' 1. If `format_numeric_character = TRUE`, converts text made only of digits,
#'    minus signs, and periods to numbers.
#' 2. Formats numbers with [signs::signs()]: rounds them to `accuracy`, replaces
#'    hyphens with true minus signs, and adds commas to large numbers. Plus
#'    signs are added if `add_plusses = TRUE`, leading zeros are removed if
#'    `trim_leading_zeros = TRUE`, and trailing zeros are dropped if
#'    `drop0trailing = TRUE`. Whole numbers are not given decimals unless
#'    `format_integers = TRUE`.
#' 3. Splits each value at the first `center` character, then pads the part
#'    before it on the left and the part after it on the right (`side` limits
#'    the padding to one side), so that every value has the same width on each
#'    side of the center.
#'
#' By default, values are padded with figure spaces, which are as wide as a
#' digit. With this default, if `width_aware_padding = TRUE` in
#' [apa7_defaults()] (the default) and the default font is installed, values
#' are instead padded to the same *rendered* width in that font (see
#' [num_pad()]), so that values with minus signs, commas, or markdown still
#' line up. Other `padding_character` values are counted in characters.
#'
#' The padded values line up only if every cell in the column is aligned the
#' same way. [apa_flextable()] centers the columns of numbers and lines up
#' padded values (see its Details).
#'
#' @param x vector (numeric or character)
#' @param accuracy number to round to. If NULL, the current default accuracy set with [apa7_defaults()] will be used.
#' @param trim_leading_zeros if `TRUE`, leading zeros are removed (e.g., .45 instead of 0.45), as APA style requires for values that cannot exceed 1 (correlations, proportions, *p*-values). If `FALSE` (default), they are kept.
#' @param drop0trailing Drop trailing zeros
#' @param add_plusses if `TRUE`, positive numbers get a plus sign. If `FALSE` (default), they do not.
#' @param padding_character character to use for padding, default is `&numsp;` (figure space). With the default, text is padded to equal rendered width in the default font family (see [num_pad()] and the `width_aware_padding` argument of [apa7_defaults()]).
#' @param center text on which to align text. Center on decimal by default, but can be any text.
#' @param format_integers If TRUE, integers will be formatted with digits
#' @param side side on which to make text of equal width
#' @param NA_value value to replace NA
#' @param format_numeric_character format character variables with numeric content
#' @param ... additional arguments passed to `signs::signs()`
#'
#' @return character vector
#' @export
#'
#' @examples
#' align_chr(c(1, 10, 100))
align_chr <- function(
  x,
  accuracy = NULL,
  trim_leading_zeros = FALSE,
  drop0trailing = FALSE,
  add_plusses = FALSE,
  padding_character = NULL, # figure space
  center = ".",
  format_integers = FALSE,
  side = c("both", "left", "right"),
  NA_value = "",
  format_numeric_character = FALSE,
  ...
) {
  if (is.null(padding_character)) {
    # Default padding character is a figure space
    padding_character <- "\u2007"
  }

  # With figure-space padding, pad to equal rendered width in the default font
  pad_font <- NA
  if (
    isTRUE(the$width_aware_padding) &&
      padding_character %in% c("\u2007", "&numsp;")
  ) {
    pad_font <- the$font_family
  }
  if (is.null(accuracy)) {
    accuracy <- the$accuracy
  }

  if (length(x) == 0) {
    return(character(0))
  }

  # Use xx to make changes, keep x pristine
  xx <- x

  # Trim spaces
  if (is.character(x)) {
    xx <- stringr::str_trim(xx)
  }

  # On which side to align
  side <- match.arg(side, c("both", "left", "right"))

  # If character text is all numbers, make numeric
  if (is.character(xx) && format_numeric_character) {
    if (all(grepl("^[-0-9.]+$", xx))) {
      xx <- as.numeric(xx)
    }
  }

  # If x is all integers, then do not add decimals
  if (
    (rlang::is_integerish(x) || rlang::is_integerish(xx)) && !format_integers
  ) {
    xx <- num_pad(
      signs::signs(
        xx,
        add_plusses = add_plusses,
        big.mark = ","
      ),
      padding_character = padding_character,
      font_family = pad_font
    )
  } else {
    if (is.numeric(xx)) {
      xx <- signs::signs(
        xx,
        accuracy = accuracy,
        add_plusses = add_plusses,
        big.mark = ",",
        trim_leading_zeros = trim_leading_zeros,
        drop0trailing = drop0trailing,
        ...
      )
    }

    # Make split on only on the first instance of center
    splitter <- "apa7replacecharacter"
    xx <- stringr::str_replace(xx, stringr::fixed(center), splitter)

    left_x <- stringr::str_split_i(
      xx,
      pattern = splitter,
      i = 1
    )

    right_x <- stringr::str_split_i(
      xx,
      pattern = splitter,
      i = 2
    )

    # The center goes with the text after it, so that values without it (e.g.,
    # "10" in a column with "11.5") are padded for its width, too
    has_center <- stringr::str_detect(xx, stringr::fixed(splitter)) %in% TRUE
    right_x <- ifelse(has_center, paste0(center, right_x), "")

    if (side != "right") {
      left_x <- num_pad(
        left_x,
        padding_character = padding_character,
        NA_value = "",
        font_family = pad_font
      )
    }

    if (side != "left") {
      right_x <- num_pad(
        right_x,
        pad_left = FALSE,
        padding_character = padding_character,
        NA_value = "",
        font_family = pad_font
      )
    }

    # Combine the text before and after the center
    left_x[is.na(left_x)] <- ""
    xx <- paste0(left_x, right_x)
  }

  # Make NA if original x is NA, zero-length, or empty
  xx[is.na(x) | nchar(x) == 0 | x == ""] <- NA_value

  xx
}

# Padding numbers ----

#' Tests if a character vector contains numeric-like values
#'
#' @param x character vector
#' @param elementwise if `TRUE`, returns a logical vector for each element, otherwise returns a single logical value indicating if all elements are numeric-like (default: `FALSE`)
#' @return logical vector
#' @export
#'
#' @examples
#' is_numeric_like(c("-9", " 2.0", "-1.0 "))
#' is_numeric_like(c("9-", -1, "10"))
#' is_numeric_like(c("9", -1.2, "10"))
is_numeric_like <- function(x, elementwise = FALSE) {
  x <- as.character(x) |>
    stringr::str_trim()

  test_x <- grepl("^-?[0-9.]+$", x) | is.na(x) | !nzchar(x)
  if (elementwise) {
    test_x
  } else {
    all(test_x)
  }
}

#' Pads text on the left or right so that the width is the same for each element of the vector
#'
#' `num_pad()` adds spaces to the left or right of each element of a text
#' vector so that all elements have the same width, counted in characters or
#' measured in a font. [align_chr()] uses it to line up numbers.
#'
#' @details
#' By default, text is padded with one `padding_character` per missing visible character. Markdown markup (e.g., `**`, `*`, `^`, `~`, and backslash escapes) is not counted. If `font_family` names an installed font, text is instead padded to equal *rendered* width in that font, using a combination of figure, punctuation, thin, and hair spaces (`padding_character` is then ignored). Superscripts and subscripts are measured at 2/3 of the font size.
#'
#' @param x vector of text
#' @param pad_left if TRUE (default), pads on the left, otherwise pads on the right
#' @param padding_character character to use for padding, default is `&numsp;` (figure space)
#' @param NA_value value to replace NA
#' @param font_family font in which to measure text widths. If `NULL` (default) or `NA`, or if the font is not installed, widths are counted in characters.
#'
#' @return character vector
#' @export
#'
#' @examples
#' num_pad(c("a", "bb"))
#' # A minus sign (U+2212) and a figure-space-padded 1 have the same width
#' num_pad(c("\u22121", "1"), font_family = "Times New Roman")
num_pad <- function(
  x,
  pad_left = TRUE,
  padding_character = "&numsp;",
  NA_value = "",
  font_family = NULL
) {
  width_aware <- !is.null(font_family) &&
    !is.na(font_family) &&
    font_available(font_family)

  if (width_aware) {
    w <- md_text_width(x, font_family)
    pad_chr <- space_fill(max(w, 0) - w, font_family)
  } else {
    nch <- nchar(md_visible_text(x))
    nch[is.na(x)] <- 0
    pad_chr <- strrep(padding_character, max(nch, 0) - nch)
  }

  x[is.na(x)] <- NA_value

  if (pad_left) {
    paste0(pad_chr, x)
  } else {
    paste0(x, pad_chr)
  }
}

# Width-aware padding ----

# Spaces used to fill padding, widest first
padding_spaces <- c(
  figure = "\u2007",
  punctuation = "\u2008",
  thin = "\u2009",
  hair = "\u200a"
)

md_entities <- c(
  "&numsp;" = "\u2007",
  "&puncsp;" = "\u2008",
  "&thinsp;" = "\u2009",
  "&hairsp;" = "\u200a",
  "&nbsp;" = "\u00a0",
  "&minus;" = "\u2212",
  "&times;" = "\u00d7",
  "&lt;" = "<",
  "&gt;" = ">",
  "&amp;" = "&"
)

#' Visible text of markdown, with scripts marked
#'
#' Removes emphasis markers and backslash escapes and converts common HTML
#' entities. Superscripts (`^x^`) and subscripts (`~x~`) are kept with their
#' delimiters so callers can measure them separately.
#' @keywords internal
#' @noRd
md_strip <- function(x) {
  x <- as.character(x)
  x[is.na(x)] <- ""
  x <- stringr::str_replace_all(x, stringr::fixed(md_entities))
  # Other entities (e.g., &sigma;) are one glyph; approximate with "x"
  x <- stringr::str_replace_all(x, "&[A-Za-z0-9#]+;", "x")
  # Protect escaped characters, then drop unescaped emphasis markers
  x <- stringr::str_replace_all(x, "\\\\\\*", "\u0001")
  x <- stringr::str_remove_all(x, "\\*")
  x <- stringr::str_replace_all(x, "\\\\(.)", "\\1")
  stringr::str_replace_all(x, "\u0001", "*")
}

#' Visible text of markdown (scripts flattened)
#' @keywords internal
#' @noRd
md_visible_text <- function(x) {
  out <- stringr::str_remove_all(md_strip(x), "[\\^~]")
  out[is.na(x)] <- NA
  out
}

#' Width of text in em
#'
#' Sums the advance widths of individual characters, ignoring kerning. Word
#' does not kern body text by default, and Times New Roman kerns some digit
#' pairs (e.g., "11"), so kerned widths would misalign Word tables.
#' @keywords internal
#' @noRd
string_width_em <- function(x, font_family) {
  out <- numeric(length(x))
  has_text <- !is.na(x) & nzchar(x)
  if (any(has_text)) {
    size <- 1000
    chars <- strsplit(x[has_text], "")
    glyphs <- unique(unlist(chars))
    glyph_width <- systemfonts::string_width(
      glyphs,
      family = font_family,
      size = size,
      res = 72
    ) / size
    names(glyph_width) <- glyphs
    out[has_text] <- vapply(chars, \(g) sum(glyph_width[g]), numeric(1))
  }
  out
}

#' Rendered width of markdown text in em
#'
#' Superscripts and subscripts are measured at `script_scale` times the font size.
#' @keywords internal
#' @noRd
md_text_width <- function(
  x,
  font_family = the$font_family,
  script_scale = the$script_scale
) {
  script_re <- "\\^[^\\^]*\\^|~[^~]*~"
  s <- md_strip(x)
  scripts <- stringr::str_extract_all(s, script_re) |>
    purrr::map_chr(\(p) stringr::str_remove_all(paste0(p, collapse = ""), "[\\^~]"))
  base <- stringr::str_remove_all(s, script_re)
  string_width_em(base, font_family) +
    script_scale * string_width_em(scripts, font_family)
}

#' Is a font installed?
#' @keywords internal
#' @noRd
font_available <- function(font_family) {
  if (is.null(the$font_available)) {
    the$font_available <- list()
  }
  if (is.null(the$font_available[[font_family]])) {
    families <- c(
      systemfonts::system_fonts()$family,
      systemfonts::registry_fonts()$family
    )
    the$font_available[[font_family]] <- tolower(font_family) %in%
      tolower(families)
  }
  the$font_available[[font_family]]
}

#' Spaces that fill a width
#'
#' Uses as many figure spaces as fit, then the combination of punctuation,
#' thin, and hair spaces that best fills the remainder.
#' @param deficit width to fill, in em
#' @keywords internal
#' @noRd
space_fill <- function(deficit, font_family) {
  w <- string_width_em(padding_spaces, font_family)
  names(w) <- names(padding_spaces)
  combos <- expand.grid(punctuation = 0:1, thin = 0:2, hair = 0:5)
  combos$width <- as.matrix(combos) %*% w[names(combos)]
  combos$n <- rowSums(combos[, c("punctuation", "thin", "hair")])
  # Fewest characters among the most accurate combinations
  combos <- combos[order(combos$n), ]

  purrr::map_chr(deficit, \(d) {
    if (is.na(d) || d <= 0) {
      return("")
    }
    n_figure <- floor(d / w[["figure"]] + 1e-6)
    remainder <- d - n_figure * w[["figure"]]
    best <- combos[which.min(round(abs(remainder - combos$width), 4)), ]
    paste0(
      strrep(padding_spaces[["figure"]], n_figure),
      strrep(padding_spaces[["punctuation"]], best$punctuation),
      strrep(padding_spaces[["thin"]], best$thin),
      strrep(padding_spaces[["hair"]], best$hair)
    )
  })
}

# Scientific notation ----

#' Scientific notation for markdown
#'
#' @param x numeric vector
#' @param digits number of decimal places (of the mantissa, for numbers in scientific notation)
#' @param lb,ub numbers whose size (ignoring the sign) is at or below `lb` or at or above `ub` are written in scientific notation (e.g., 2.46 × 10^7^); 0 and numbers between them are written as usual
#' @param align if `TRUE`, the numbers are aligned on the decimal point with [align_chr()]
#'
#' @returns A character vector
#' @export
#'
#' @examples
#' sci_md(c(.0045,1.44, 24567857.45))
sci_md <- function(x, digits = 2, lb = 0.0095, ub = 99.5, align = FALSE) {
  x_sci <- formatC(x, digits = digits, format = "e")
  x_sci_left <- stringr::str_split_i(x_sci, pattern = "e", i = 1)
  x_sci_right <- stringr::str_split_i(x_sci, pattern = "e", i = 2) |>
    as.numeric() |>
    signs::signs()

  x_md <- trimws(formatC(x, digits = digits, format = "f"))

  # By size, so that negative numbers are written like positive ones
  out_range <- which(abs(x) >= ub | abs(x) <= lb)
  x_sci_right[out_range] <- paste0("\u00D7", "10^", x_sci_right[out_range], "^")

  # Values within the bounds use fixed notation, not the mantissa alone
  in_range <- !is.na(x) & ((abs(x) > lb & abs(x) < ub) | x == 0 | is.infinite(x))
  x_sci_md <- paste0(x_sci_left, x_sci_right)
  x_sci_md[in_range] <- x_md[in_range]
  x_sci_md <- sub("^-", "\u2212", x_sci_md)
  x_sci_md[is.na(x)] <- NA

  if (align) {
    x_sci_md <- align_chr(x_sci_md)
  }

  x_sci_md
}

# Confidence intervals ----

#' Combine formatted interval bounds into "\[LL, UL\]"
#'
#' `l` and `u` are already formatted and aligned. Rows flagged in `missing`
#' are blank. Intervals with a limit in scientific notation are not lined up
#' with the others, which would put wide gaps inside the brackets.
#' @keywords internal
#' @noRd
ci_md <- function(l, u, missing = FALSE) {
  scientific <- (grepl("\u00D710", l, fixed = TRUE) | grepl("\u00D710", u, fixed = TRUE)) & !missing
  if (any(scientific)) {
    bare <- \(x) trimws(x, whitespace = "[\\h\\v]")
    out <- character(length(l))
    out[scientific] <- paste0("[", bare(l[scientific]), ", ", bare(u[scientific]), "]")
    if (!all(scientific)) {
      others <- !scientific
      out[others] <- ci_md(
        align_chr(bare(l[others])),
        align_chr(bare(u[others])),
        missing = rep_len(missing, length(l))[others]
      )
    }
    return(out)
  }
  middle <- rep(", ", length(l))
  middle[missing] <- ""
  l[missing] <- ""
  u[missing] <- ""
  align_chr(paste0(l, middle, u), center = ", ") |>
    tagger("[", "]")
}

#' Re-align formatted "\[LL, UL\]" intervals
#'
#' Used when intervals formatted separately (e.g., one table per model) are
#' stacked into one column.
#' @keywords internal
#' @noRd
realign_ci <- function(x) {
  missing <- is.na(x) | !nzchar(stringr::str_trim(x))
  inner <- stringr::str_remove_all(x, "^\\[|\\]$")
  ci_md(
    align_chr(stringr::str_split_i(inner, ", ", 1)),
    align_chr(stringr::str_split_i(inner, ", ", 2)),
    missing = missing
  )
}

#' Estimates and standard errors in one cell, e.g., "0.06 (0.01)"
#'
#' Estimates without a standard error (e.g., the *SD*s of random effects) are
#' shown alone.
#' @param estimate,se formatted values
#' @param stars markdown to put after each estimate
#' @keywords internal
#' @noRd
estimate_se <- function(estimate, se, stars = "") {
  is_blank <- \(x) is.na(x) | !nzchar(trimws(x))
  no_estimate <- is_blank(estimate)
  no_se <- is_blank(se) | no_estimate
  estimate <- ifelse(no_estimate, NA_character_, paste0(estimate, stars))
  se[no_se] <- NA_character_
  # The spaces that align the standard errors go after the parentheses, which
  # would look empty at the start with them, e.g., "( 0.46)"
  se <- align_chr(se)
  digits <- trimws(se, whitespace = "[\\h\\v]")
  se <- paste0("(", digits, ")", strrep("\u2007", nchar(se) - nchar(digits)))
  estimate <- align_estimates(estimate, alone = no_se)
  out <- paste0(estimate, " ", se)
  out[no_se] <- estimate[no_se]
  out[no_estimate] <- ""
  out
}

#' Align estimates that share a cell with something after them
#'
#' The stars of values that are alone in their cells (e.g., an *F*) do not leave
#' room after the other estimates.
#' @param estimate formatted values
#' @param alone logical vector: is nothing after the value?
#' @keywords internal
#' @noRd
align_estimates <- function(estimate, alone) {
  pattern <- "\\^(\\\\\\*)+\\^$"
  has_stars <- alone & grepl(pattern, trimws(estimate, whitespace = "[\\h\\v]"), perl = TRUE)
  if (!any(has_stars)) {
    return(align_chr(estimate))
  }
  starred <- trimws(estimate[has_stars], whitespace = "[\\h\\v]")
  estimate[has_stars] <- sub(pattern, "", starred, perl = TRUE)
  out <- align_chr(estimate)
  out[has_stars] <- paste0(
    trimws(out[has_stars], "right", whitespace = "[\\h\\v]"),
    stringr::str_extract(starred, pattern)
  )
  out
}

#' Estimates and confidence intervals in one cell, e.g., "0.82 \[0.57, 1.07\]"
#'
#' Estimates without an interval are shown alone.
#' @param estimate formatted values
#' @param interval formatted intervals, e.g., "\[0.57, 1.07\]"
#' @param stars markdown to put after each estimate
#' @keywords internal
#' @noRd
estimate_ci <- function(estimate, interval, stars = "") {
  is_blank <- \(x) is.na(x) | !nzchar(trimws(x, whitespace = "[\\h\\v]"))
  no_estimate <- is_blank(estimate)
  # (An interval without limits is made of brackets and spaces)
  no_interval <- is_blank(gsub("[][,]", "", interval)) | no_estimate
  estimate <- ifelse(no_estimate, NA_character_, paste0(estimate, stars))
  estimate <- align_estimates(estimate, alone = no_interval)
  out <- estimate
  out[!no_interval] <- paste(estimate[!no_interval], realign_ci(interval[!no_interval]))
  out[no_estimate] <- ""
  out
}

#' Re-align formatted values that were formatted separately (e.g., one table
#' per model)
#' @param x character vector of numbers, intervals, or estimates with standard
#'   errors or intervals
#' @keywords internal
#' @noRd
realign_values <- function(x) {
  if (is_ci_md(x)) {
    return(realign_ci(x))
  }
  # Pairs of degrees of freedom (e.g., "1, 30" or "(1, 30)") have no decimal
  # to align
  pairs <- grepl("^[^\\[(]+, |^\\([^()]+, [^()]+\\)\\h*$", x, perl = TRUE)
  if (any(pairs)) {
    x[pairs] <- trimws(x[pairs], whitespace = "[\\h\\v]")
    x[!pairs] <- realign_values(x[!pairs])
    return(x)
  }
  # (Perl patterns, because \s does not match the figure spaces of align_chr())
  pattern <- "^([^()]+) \\(([^()]+)\\)\\h*$"
  bold <- grepl("^\\*\\*[^*].*\\)\\h*\\*\\*$", x, perl = TRUE)
  plain <- ifelse(bold, substr(x, 3, nchar(x) - 2), x)
  combined <- grepl(pattern, plain, perl = TRUE)
  # Estimates with intervals (e.g., "0.82 [0.57, 1.07]")
  ci_pattern <- "^([^\\[]+) (\\[[^]]+, [^]]+\\])\\h*$"
  ci_bold <- grepl("^\\*\\*[^*].*\\]\\h*\\*\\*$", x, perl = TRUE)
  ci_plain <- ifelse(ci_bold, substr(x, 3, nchar(x) - 2), x)
  with_ci <- grepl(ci_pattern, ci_plain, perl = TRUE)
  if (any(with_ci)) {
    interval <- rep(NA_character_, length(x))
    interval[with_ci] <- sub(ci_pattern, "\\2", ci_plain[with_ci], perl = TRUE)
    ci_plain[with_ci] <- trimws(sub(ci_pattern, "\\1", ci_plain[with_ci], perl = TRUE), whitespace = "[\\h\\v]")
    return(tagger(estimate_ci(ci_plain, interval), ifelse(ci_bold, "**", "")))
  }
  if (!any(combined)) {
    return(align_chr(x))
  }
  se <- rep(NA_character_, length(x))
  se[combined] <- trimws(sub(pattern, "\\2", plain[combined], perl = TRUE), whitespace = "[\\h\\v]")
  plain[combined] <- trimws(sub(pattern, "\\1", plain[combined], perl = TRUE), whitespace = "[\\h\\v]")
  tagger(estimate_se(plain, se), ifelse(bold, "**", ""))
}

#' Is a character vector made of formatted "\[LL, UL\]" intervals?
#' @keywords internal
#' @noRd
is_ci_md <- function(x) {
  x <- x[!is.na(x) & nzchar(stringr::str_trim(x))]
  is.character(x) && length(x) > 0 && all(grepl("^\\[.+, .+\\]$", x))
}
