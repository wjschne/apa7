library(apa7)
library(testthat)

# is_numeric_like ----

test_that("is_numeric_like returns TRUE for numeric-like strings", {
  expect_true(is_numeric_like(c("1", "2.5", "-3")))
  expect_true(is_numeric_like(c("-9", " 2.0", "-1.0 ")))
  expect_true(is_numeric_like(c("9", -1.2, "10")))
})

test_that("is_numeric_like returns FALSE when any element is non-numeric", {
  expect_false(is_numeric_like(c("9-", -1, "10")))
  expect_false(is_numeric_like(c("abc", "1")))
})

test_that("is_numeric_like elementwise returns per-element result", {
  result <- is_numeric_like(c("1", "abc", "3.0"), elementwise = TRUE)
  expect_equal(result, c(TRUE, FALSE, TRUE))
})

test_that("is_numeric_like treats NA as acceptable (non-disqualifying)", {
  expect_true(is_numeric_like(c("1", NA)))
})

test_that("is_numeric_like treats empty string as acceptable", {
  expect_true(is_numeric_like(c("1", "")))
})

# variable_name_formatter ----

test_that("variable_name_formatter renders exponents as superscripts", {
  skip_on_cran()
  vnf <- apa7:::variable_name_formatter
  # I(x^2) terms are labeled "x^2" by parameters
  expect_equal(vnf(c("Days^2", "x^3", "x^2^", "x^12")), c("Days^2^", "X^3^", "X^2^", "X^12^"))
  # poly() terms
  expect_equal(
    vnf(c("hp [1st degree]", "hp [2nd degree]", "hp [3rd degree]", "hp [4th degree]")),
    c("Hp", "Hp^2^", "Hp^3^", "Hp^4^")
  )
  expect_equal(vnf(c("x [linear]", "x [quadratic]")), c("X", "X^2^"))

  fit <- lm(mpg ~ wt + I(wt^2), data = mtcars)
  expect_equal(apa_parameters(fit)$Variable, c("Constant", "Wt", "Wt^2^"))
})

test_that("code-like names are put in sentence case and display names are kept (FMT-8)", {
  vnf <- apa7:::variable_name_formatter
  # Code-like names
  expect_equal(
    vnf(c("reading_comp", "parental.income", "readingComp", "ReadingComp", "age_years")),
    c("Reading comp", "Parental income", "Reading comp", "Reading comp", "Age years")
  )
  # Words in capitals are kept, and letters and digits stay together
  expect_equal(vnf(c("SAT_V", "SAT-V", "ACT", "self_esteem_T1", "x1")), c("SAT V", "SAT-V", "ACT", "Self esteem T1", "X1"))
  # Display names keep their case, apart from a capital first letter
  expect_equal(
    vnf(c("Reading comprehension", "reading comprehension", "Weight (1000 lbs)", "Partner Status", "pre-test")),
    c("Reading comprehension", "Reading comprehension", "Weight (1000 lbs)", "Partner Status", "Pre-test")
  )
  # Surnames and abbreviations with periods are not split
  expect_equal(vnf(c("McDonald", "U.S.")), c("McDonald", "U.S."))
  # Model terms: factor levels, interactions, and labels that were already formatted
  expect_equal(
    vnf(c("protest [Individual]", "sexism × protest [Individual]", "level [very_high]", "wt:hp", "Subject: r (Constant, Days)")),
    c("Protest–Individual", "Sexism × Protest–Individual", "Level–Very high", "Wt:Hp", "Subject: r (Constant, Days)")
  )
})

test_that("labels replace variable names in terms, as written (FMT-9)", {
  vnf <- apa7:::variable_name_formatter
  lab <- c(ses = "Socioeconomic status", ph = "pH", x.1 = "X (one)")
  expect_equal(
    vnf(c("ses [High]", "ses × grade", "ses^2", "(Intercept)"), labels = lab),
    c("Socioeconomic status–High", "Socioeconomic status × Grade", "Socioeconomic status^2^", "Constant")
  )
  # Labels are not reformatted, even when they begin with a lowercase letter
  expect_equal(vnf(c("ph", "x.1"), labels = lab), c("pH", "X (one)"))
  # Only whole names outside the brackets of factor levels are replaced
  expect_equal(vnf(c("ses_total", "group [ses]"), labels = lab), c("Ses total", "Group–Ses"))
  # Longer names are replaced before names they contain
  expect_equal(
    vnf("ses:ses.cat", labels = c(ses = "SES", ses.cat = "SES category")),
    "SES:SES category"
  )
  expect_equal(vnf(c("ses", NA), labels = lab), c("Socioeconomic status", NA))
})

test_that("display_names() uses labels, then formatted names, then names (FMT-9)", {
  dn <- apa7:::display_names
  lab <- c(ses = "Socioeconomic status")
  expect_equal(dn(c("ses", "read_comp"), lab), c("Socioeconomic status", "Read comp"))
  expect_equal(dn(c("ses", "read_comp"), lab, format = FALSE), c("Socioeconomic status", "read_comp"))
  expect_equal(dn("read_comp"), "Read comp")
})

test_that("resolve_labels() merges the call's labels over the defaults (FMT-9)", {
  rl <- apa7:::resolve_labels
  cf <- column_formats(labels = c(ses = "SES", age = "Age (years)"))
  expect_equal(
    rl(c(ses = "Socioeconomic status", grade = "Grade level"), cf),
    c(ses = "Socioeconomic status", age = "Age (years)", grade = "Grade level")
  )
  expect_equal(rl(NULL, cf), c(ses = "SES", age = "Age (years)"))
  expect_error(rl(c("Socioeconomic status"), cf), "named by the variables")
  expect_error(rl(c(ses = "A", ses = "B"), cf), "more than one label")
})

test_that("apa7_defaults(labels = ) sets the default labels and restores them", {
  old <- apa7_defaults(labels = c(ses = "Socioeconomic status"))
  on.exit(do.call(apa7_defaults, old), add = TRUE)
  expect_equal(old$labels, character(0))
  expect_equal(apa7:::resolve_labels(), c(ses = "Socioeconomic status"))
  previous <- apa7_defaults(labels = character(0))
  expect_equal(previous$labels, c(ses = "Socioeconomic status"))
  expect_length(apa7:::resolve_labels(), 0)
  expect_error(apa7_defaults(labels = "Socioeconomic status"), "named by the variables")
})

test_that("apa_cor() formats code-like names unless format_variable_names = FALSE", {
  d <- data.frame(reading_comp = mtcars$mpg, `Weight (1000 lbs)` = mtcars$wt, check.names = FALSE)
  expect_equal(apa_cor(d)$Variable, c("Reading comp", "Weight (1000 lbs)"))
  expect_equal(apa_cor(d, format_variable_names = FALSE)$Variable, c("reading_comp", "Weight (1000 lbs)"))
})

# sci_md ----

test_that("sci_md uses fixed notation within bounds and scientific outside", {
  expect_equal(
    sci_md(c(0.8, 1.04, 0.991, 24567857.45, .0045)),
    c("0.80", "1.04", "0.99", "2.46×10^7^", "4.50×10^−3^")
  )
  expect_equal(sci_md(c(NA, 0.8)), c(NA, "0.80"))
})

test_that("Exp_Coefficient shows odds ratios below 1 correctly", {
  fit <- glm(am ~ wt, data = mtcars, family = binomial)
  or <- apa_parameters(
    fit,
    predictor_parameters = c("Parameter", "Exp_Coefficient")
  )[["*OR*"]]
  expect_equal(
    as.numeric(sub("×.*$", "", gsub("[ -  ]", "", or[2]))),
    round(exp(coef(fit)[["wt"]]), 2)
  )
})

# num_pad ----

test_that("num_pad prepends padding character to shorter string on left", {
  result <- num_pad(c("a", "bb"))
  expect_true(startsWith(result[1], "&numsp;"))
  expect_false(startsWith(result[2], "&numsp;"))
})

test_that("num_pad appends padding character to shorter string on right", {
  result <- num_pad(c("a", "bb"), pad_left = FALSE)
  expect_true(endsWith(result[1], "&numsp;"))
  expect_false(endsWith(result[2], "&numsp;"))
})

test_that("num_pad pads every element to the same visual length", {
  x <- c("1", "22", "333")
  result <- num_pad(x)
  # Each result should start with as many &numsp; entities as needed
  pad_counts <- nchar(result) - nchar(x)
  # The longest string should have no padding; others should have some
  expect_equal(pad_counts[3], 0L)
  expect_gt(pad_counts[1], 0L)
  expect_gt(pad_counts[2], 0L)
})

test_that("num_pad replaces NA with empty string and still pads", {
  # num_pad replaces NA with NA_value before padding, so the padded slot
  # ends up as pad_character(s) prepended to NA_value
  result <- num_pad(c("a", NA), NA_value = "")
  expect_true(grepl("^(&numsp;)*$", result[2]))
})

test_that("num_pad counts visible characters, not markdown markup", {
  # Superscript stars: ^\*\*^ renders as two characters
  result <- num_pad(c("1^\\*\\*^", "123"), padding_character = "_")
  expect_equal(result, c("1^\\*\\*^", "123"))
  # Bold markers are not counted
  expect_equal(num_pad(c("**1**", "12"), padding_character = "_"), c("_**1**", "12"))
  # Word endings are not subtracted (old "\\>" regex bug)
  expect_equal(num_pad(c("1,234", "5"), padding_character = "_"), c("1,234", "____5"))
  # Entities count as one character
  expect_equal(num_pad(c("&minus;1", "12"), padding_character = "_"), c("&minus;1", "12"))
})

test_that("num_pad pads to equal rendered width in an installed font", {
  skip_if_not(apa7:::font_available("Times New Roman"))
  tnr <- "Times New Roman"
  w <- \(x) apa7:::md_text_width(x, tnr)

  # Minus sign (0.564 em) is wider than a figure space (0.5 em)
  result <- num_pad(c("−1", "1"), font_family = tnr)
  expect_true(startsWith(result[2], " "))
  expect_lt(abs(diff(w(result))), 0.025)

  # Superscripts are measured at reduced size
  result <- num_pad(c("1^\\*^", "1^\\*\\*^", "1"), pad_left = FALSE, font_family = tnr)
  expect_lt(diff(range(w(result))), 0.05)

  # Commas are narrower than digits
  result <- num_pad(c("1,234", "5"), font_family = tnr)
  expect_lt(abs(diff(w(result))), 0.025)

  # Unknown fonts fall back to character counts
  expect_equal(
    num_pad(c("a", "bb"), padding_character = "_", font_family = "No Such Font apa7"),
    c("_a", "bb")
  )
})

test_that("align_chr aligns decimals by rendered width", {
  skip_if_not(apa7:::font_available("Times New Roman"))
  apa7_defaults(font_family = "Times New Roman", width_aware_padding = TRUE)
  x <- align_chr(c(-2.63, 2.53, 18.87))
  left <- sub("\\..*$", "", x)
  w <- apa7:::md_text_width(left, "Times New Roman")
  expect_lt(diff(range(w)), 0.025)

  # Turning width-aware padding off restores figure-space padding
  apa7_defaults(width_aware_padding = FALSE)
  withr::defer(apa7_defaults(width_aware_padding = TRUE))
  expect_equal(align_chr(c(-.01, .51)), c("−0.01", " 0.51"))
})

# hanging_indent ----

test_that("hanging_indent returns a character string", {
  result <- hanging_indent(
    "Hello Darkness, my old friend. I've come to talk with you again."
  )
  expect_type(result, "character")
  expect_length(result, 1L)
})

test_that("hanging_indent returns a character string", {
  result <- hanging_indent(
    "Hello Darkness, my old friend. I've come to talk with you again.",
    wrap_equal_width = TRUE
  )
  expect_type(result, "character")
  expect_length(result, 1L)
})

test_that("hanging_indent contains newline continuation", {
  result <- hanging_indent(
    "Hello Darkness, my old friend.",
    width = 10
  )
  expect_true(grepl("\n", result))
})

test_that("hanging_indent handles NA", {
  result <- hanging_indent(NA_character_)
  expect_true(is.na(result) || nchar(result) == 0 || result == "NA")
})

# str_wrap_equal ----

test_that("str_wrap_equal returns a character string", {
  result <- str_wrap_equal("This is a long sentence that should be wrapped.")
  expect_type(result, "character")
  expect_length(result, 1L)
})

test_that("str_wrap_equal wraps at max_width", {
  result <- str_wrap_equal(
    "word1 word2 word3 word4 word5 word6",
    max_width = 10
  )
  lines <- strsplit(result, "\n")[[1]]
  expect_equal(nchar(lines), rep(5, 6))
})

test_that("str_wrap_equal handles NA", {
  expect_equal(str_wrap_equal(NA_character_), NA_character_)
})

test_that("str_wrap_equal handles short strings without wrapping", {
  result <- str_wrap_equal("Short", max_width = 40)
  expect_false(grepl("\n", result))
})

test_that("str_wrap_equal is vectorized", {
  result <- str_wrap_equal(
    c("Hello world.", "A much longer sentence that needs wrapping."),
    max_width = 15
  )
  expect_length(result, 2L)
})

test_that("str_wrap_equal makes the most equal lines, in the fewest lines", {
  expect_equal(
    str_wrap_equal("club awful strike perhaps thirty offer mind photograph fun"),
    "club awful strike\nperhaps thirty offer\nmind photograph fun"
  )
  # Every way to break texts of 10 words into lines
  set.seed(1)
  breaks <- as.matrix(expand.grid(rep(list(c(FALSE, TRUE)), 9)))
  for (max_width in c(12, 20, 35)) {
    words <- strrep("a", sample(1:11, 10, replace = TRUE))
    widths <- apply(breaks, 1, \(b) {
      line <- cumsum(c(TRUE, b))
      unname(tapply(nchar(words), line, \(w) sum(w) + length(w) - 1))
    })
    widths <- widths[vapply(widths, max, 1) <= max_width]
    n_lines <- lengths(widths)
    best <- min(vapply(widths[n_lines == min(n_lines)], \(w) sum(w^2), 1))
    lines <- strsplit(str_wrap_equal(paste(words, collapse = " "), max_width), "\n")[[1]]
    expect_equal(paste(lines, collapse = " "), paste(words, collapse = " "))
    expect_length(lines, min(n_lines))
    expect_lte(max(nchar(lines)), max_width)
    expect_equal(sum(nchar(lines)^2), best)
  }
})

test_that("str_wrap_equal handles empty text, white space, and long words", {
  expect_equal(str_wrap_equal(c("", " \n ", "a b", NA)), c("", "", "a b", NA))
  expect_equal(str_wrap_equal(character(0)), character(0))
  expect_equal(str_wrap_equal("one\ntwo\r\nthree\n\nfour  five"), "one two three four five")
  expect_equal(str_wrap_equal("a\u00a0b c", max_width = 3), "a\u00a0b\nc")
  long <- rep("abcdefghijk", 40)
  expect_equal(str_wrap_equal(paste(long, collapse = " "), 20), paste(long, collapse = "\n"))
  expect_equal(str_wrap_equal("are Counterrevolutionaries here", 10), "are\nCounterrevolutionaries\nhere")
  expect_equal(str_wrap_equal("aaaa bbbb cccc dddd", 9, sep = "<br>"), "aaaa bbbb<br>cccc dddd")
  expect_error(str_wrap_equal("a b", max_width = 0), "max_width")
})

test_that("str_wrap_equal breaks after slashes between words only", {
  expect_equal(
    str_wrap_equal("reading/writing/arithmetic/spelling", 18),
    "reading/writing/\narithmetic/\nspelling"
  )
  expect_equal(str_wrap_equal("reading/writing", 30), "reading/writing")
  expect_equal(str_wrap_equal("pass / fail rates"), "pass / fail rates")
  for (kept in c("https://doi.org/10.1000/xyz/abc", "10.1037/abcde/fghij", "www.site.org/page/name", "1/2", "n/a")) {
    expect_equal(str_wrap_equal(paste("See", kept, "now"), 5), paste0("See\n", kept, "\nnow"))
  }
})

test_that("str_wrap_equal breaks after dashes between words, but not hyphens", {
  expect_equal(
    str_wrap_equal("African American\u2013White difference in test-taking", 20),
    "African American\u2013\nWhite difference\nin test-taking"
  )
  expect_equal(str_wrap_equal("anxiety\u2014depression", 12), "anxiety\u2014\ndepression")
  expect_equal(str_wrap_equal("ages 10\u201312", 5), "ages\n10\u201312")
  expect_equal(str_wrap_equal("problem-solving", 8), "problem-solving")
  # Words can have accents
  expect_equal(str_wrap_equal("sant\u00e9/\u00e9ducation", 8), "sant\u00e9/\n\u00e9ducation")
})

test_that("str_wrap_equal breaks after the characters in break_after", {
  expect_equal(str_wrap_equal("parental_income_percentile_rank", 20, break_after = "_"), "parental_income_\npercentile_rank")
  expect_equal(str_wrap_equal("problem-solving", 8, break_after = "-"), "problem-\nsolving")
  # Only those, and only between words
  expect_equal(str_wrap_equal("reading/writing", 8, break_after = "-"), "reading/writing")
  expect_equal(str_wrap_equal("p-value", 3, break_after = "-"), "p-value")
  expect_equal(str_wrap_equal("https://my-site.org/one-page", 5, break_after = "-"), "https://my-site.org/one-page")
  # Characters that mean something in regular expressions
  for (character in c(".", "+", "|", "\\", "^", "&", ")")) {
    expect_equal(
      str_wrap_equal(paste0("one", character, "two"), 4, break_after = character),
      paste0("one", character, "\ntwo"),
      label = character
    )
  }
  expect_equal(str_wrap_equal("one&nbsp;two", 4, break_after = "&"), "one&nbsp;two")
  # Spaces only
  expect_equal(str_wrap_equal("reading/writing skills", 8, break_after = NULL), "reading/writing\nskills")
  expect_equal(str_wrap_equal("reading/writing skills", 8, break_after = character(0)), "reading/writing\nskills")
  expect_error(str_wrap_equal("a b", break_after = "ab"), "break_after")
  expect_error(str_wrap_equal("a b", break_after = 1), "break_after")
  expect_error(str_wrap_equal("a b", break_after = NA_character_), "break_after")
})

test_that("hanging_indent passes on where equal lines can break", {
  wrap <- function(...) {
    hanging_indent("reading/problem-solving", width = 10, indent = 0, newline = "\n", wrap_equal_width = TRUE, ...)
  }
  expect_equal(wrap(), "reading/\nproblem-solving")
  expect_equal(wrap(break_after = c("/", "-")), "reading/\nproblem-\nsolving")
  expect_equal(wrap(whitespace_only = TRUE), "reading/problem-solving")
})

# star_balance ----

test_that("star_balance prepends padding for starred strings", {
  result <- star_balance(".05^\\*\\*^")
  expect_type(result, "character")
  expect_true(nchar(result) > nchar(".05^\\*\\*^"))
})

test_that("star_balance leaves non-starred strings unchanged in content", {
  x <- "no stars here"
  result <- star_balance(x)
  expect_equal(result, x)
})

test_that("star_balance preserves NA", {
  expect_equal(star_balance(NA_character_), NA_character_)
})

test_that("star_balance works without superscript", {
  result <- star_balance("\\*\\*", superscript = FALSE)
  expect_false(grepl("\\^", result))
})

# column_format ----
test_that("methods for column_format", {
  R2 <- column_format(
    "R2",
    header = "*R*^2^",
    latex = "$R^2$",
    formatter = \(x, accuracy = the$accuracy, ...) {
      align_chr(x, accuracy = accuracy, trim_leading_zeros = TRUE, ...)
    }
  )

  expect_equal(
    colnames(tibble::as_tibble(R2)),
    c("name", "header", "latex", "formatter", "abbreviation")
  )
  # str() prints to stdout and uses cli for headers; capture both to keep
  # the test console clean while still verifying the return value.
  invisible(capture.output(suppressMessages(sR2 <- str(R2))))
  expect_identical(sR2, R2)

  my_formatter <- column_formats()
  expect_equal(class(my_formatter@get_header_rename), "character")
  expect_equal(class(my_formatter@get_header_rename_latex), "character")
  expect_error(
    column_formats(custom_columns = c(4)),
    "must be a named list"
  )
  expect_no_error(
    column_formats(
      custom_columns = list(x = column_format("x", "x", "x", mean))
    )
  )
  expect_no_error(
    invisible(capture.output(suppressMessages(str(column_formats()))))
  )
  expect_no_error(tibble::as_tibble(column_formats()))
  invisible(
    capture.output(
      suppressMessages(
        expect_equal(print(column_formats()), column_formats())
      )
    )
  )
})

# apa7_defaults ----

test_that("apa7_defaults", {
  expect_no_error(
    apa7_defaults(
      accuracy = .001,
      font_family = "Arial",
      intercept_text = "b0",
      column_formats = column_formats(),
      number_formatter = align_chr,
      trim_leading_zero = \(x, ...) align_chr(x, trim_leading_zeros = TRUE, ...)
    )
  )
  expect_no_error(apa7_defaults(reset = TRUE))
})

test_that("apa7_defaults(number_formatter, trim_leading_zero) reach tables", {
  withr::defer(apa7_defaults(reset = TRUE))
  fit <- lm(mpg ~ wt, mtcars)
  apa7_defaults(
    number_formatter = function(x, ...) paste0("<", round(x, 3), ">"),
    trim_leading_zero = function(x, ...) rep("tz", length(x))
  )
  tbl <- apa_parameters(fit)
  expect_equal(tbl[["*B*"]], c("<37.285>", "<-5.344>"))
  expect_equal(tbl[["&beta;"]], c("tz", "tz"))
  expect_equal(column_formats()$B@formatter(2.5), "<2.5>")

  # The accuracy setting is passed on to the formatter
  apa7_defaults(number_formatter = function(x, accuracy, ...) as.character(accuracy))
  apa7_defaults(accuracy = .001)
  expect_equal(unique(apa_parameters(fit)[["*B*"]]), "0.001")

  apa7_defaults(reset = TRUE)
  expect_equal(trimws(apa_parameters(fit)[["*B*"]], whitespace = "[\\h\\v]"), c("37.29", "\u22125.34"))
})

# apa_format_columns ----
test_that("apa_format_columns", {
  d <- tibble::tibble(`t(45)` = 2, `CI` = .95, `CI_low` = 45, `CI_high` = 89) |>
    apa_format_columns()
  expect_equal(colnames(d), c("*t*(45)", "95% CI"))

  cf <- column_formats()
  cf$CI_percent <- NULL

  d <- tibble::tibble(
    `95% CI` = "[0,0.001]",
    t = 2,
    df_error = 45,
    p = ".04"
  )

  d1 <- apa_format_columns(
    d,
    accuracy = 0.1,
    column_formats = cf,
    no_format_columns = "p"
  )
  expect_equal(colnames(d1), c("95% CI", "*t*(45)", "*p*"))
  cf$t@latex <- "t"
  d2 <- apa_format_columns(
    d,
    accuracy = 0.1,
    column_formats = cf,
    latex_headers = TRUE,
    rename_headers = TRUE
  )

  expect_equal(colnames(d2), c("95% CI", "t(45)", "$p$"))
  # Commands keep their backslashes, also under column spanners
  d3 <- data.frame(Std_Coefficient = .5, Chi2 = 3.2, `A_eta2` = .1)
  expect_equal(colnames(apa_format_columns(d3, latex_headers = TRUE)), c("$\\beta$", "$\\chi^2$", "A_$\\eta^2$"))
})

test_that("simple settings are R options, which apa7_defaults() sets", {
  withr::defer(apa7_defaults(reset = TRUE))
  apa7_defaults(reset = TRUE)
  expect_true(bindingIsActive("accuracy", apa7:::the))

  # Options set directly (e.g., in .Rprofile) are used
  withr::local_options(apa7.page_width = "a4", apa7.intercept_text = "Intercept")
  expect_equal(apa7:::the$page_width, 210 / 25.4 - 2)
  expect_equal(apa7:::the$intercept_text, "Intercept")
  expect_equal(apa_parameters(lm(mpg ~ wt, data = mtcars))$Variable[1], "Intercept")

  # apa7_defaults() writes the options
  apa7_defaults(page_width = 6, print = "tibble", citations = "text", font_family = "Arial")
  expect_equal(getOption("apa7.page_width"), 6)
  expect_equal(getOption("apa7.print"), "tibble")
  expect_equal(getOption("apa7.citations"), "text")
  expect_equal(apa7:::the$font_family, "Arial")

  # reset removes them, so the package defaults apply
  apa7_defaults(reset = TRUE)
  expect_null(getOption("apa7.page_width"))
  expect_null(getOption("apa7.print"))
  expect_equal(apa7:::the$page_width, 6.5)
  expect_equal(apa7:::the$font_family, "Times New Roman")
  expect_identical(apa7:::the$pvalue_formatter, apa7:::default_pvalue_formatter)
})

test_that("apa7_defaults() returns the previous values, which restore them", {
  withr::defer(apa7_defaults(reset = TRUE))
  apa7_defaults(reset = TRUE)
  old <- apa7_defaults(accuracy = .001, page_width = "a4", print = "flextable")
  expect_equal(old, list(accuracy = .01, page_width = structure(6.5, not_set = TRUE), print = "auto"))
  expect_equal(apa7:::the$accuracy, .001)

  second <- apa7_defaults(page_width = "us-letter")
  expect_equal(second, list(page_width = "a4"))

  do.call(apa7_defaults, old)
  expect_equal(apa7:::the$accuracy, .01)
  expect_equal(apa7:::the$page_width, 6.5)
  expect_equal(getOption("apa7.print"), "auto")

  all_old <- apa7_defaults(reset = TRUE)
  expect_setequal(
    names(all_old),
    c("accuracy", "font_family", "font_size", "line_spacing", "intercept_text", "column_formats", "number_formatter",
      "trim_leading_zero", "width_aware_padding", "page_width", "landscape_width", "column_width",
      "table_width", "print", "citations", "labels", "label_attributes", "note_exclude", "ci")
  )
  expect_true(S7::S7_inherits(all_old$column_formats, column_formats))
})

test_that("settings that the document supplies are unset again when they are restored", {
  withr::defer(apa7_defaults(reset = TRUE))
  apa7_defaults(reset = TRUE)
  old <- apa7_defaults(font_size = 11, page_width = "a4", table_width = .5)
  do.call(apa7_defaults, old)
  expect_null(getOption("apa7.font_size"))
  expect_null(getOption("apa7.page_width"))
  expect_null(getOption("apa7.table_width"))
  expect_false(any(apa7_settings()$changed))

  # Set to its default is not the same
  apa7_defaults(font_size = 12)
  expect_equal(apa7_defaults(font_size = 11), list(font_size = 12))
  # Changed values, and those saved by earlier versions, are used
  apa7_defaults(font_size = old$font_size + 1)
  expect_identical(getOption("apa7.font_size"), 13)
  apa7_defaults(page_width = 6.5)
  expect_equal(getOption("apa7.page_width"), 6.5)
})

test_that("objects that no table can use are refused, and nothing changes", {
  withr::defer(apa7_defaults(reset = TRUE))
  apa7_defaults(reset = TRUE)
  expect_error(apa7_defaults(column_formats = column_format("p"), accuracy = .1), "column_formats()", fixed = TRUE)
  expect_error(apa7_defaults(column_formats = list()), "column_formats()", fixed = TRUE)
  expect_error(apa7_defaults(number_formatter = "round"), "must be a function")
  expect_error(apa7_defaults(trim_leading_zero = TRUE), "must be a function")
  expect_false(any(apa7_settings()$changed))
})

test_that("apa7_defaults() checks its values before changing anything", {
  withr::defer(apa7_defaults(reset = TRUE))
  apa7_defaults(reset = TRUE)
  expect_error(apa7_defaults(accuracy = .001, print = "html"), "print")
  expect_equal(apa7:::the$accuracy, .01)
  expect_error(apa7_defaults(citations = "bib"), "citations")
  expect_error(apa7_defaults(accuracy = -1), "positive number")
  expect_error(apa7_defaults(font_family = 3), "character string")
  expect_error(apa7_defaults(width_aware_padding = "yes"), "TRUE")
})

test_that("the default column formats follow the accuracy setting", {
  skip_on_cran()
  withr::defer(apa7_defaults(reset = TRUE))
  apa7_defaults(reset = TRUE)
  fit <- lm(mpg ~ wt, data = mtcars)
  b <- coef(fit)[["wt"]]
  b_text <- function() gsub("[\u2002-\u200a ]", "", apa_parameters(fit)$`*B*`[2])
  minus <- function(x) sub("-", "\u2212", x)

  expect_equal(b_text(), minus(sprintf("%.2f", b)))
  apa7_defaults(accuracy = .001)
  expect_equal(b_text(), minus(sprintf("%.3f", b)))
  expect_equal(apa7:::the$column_formats@accuracy, .001)

  # Set directly as an option
  withr::with_options(list(apa7.accuracy = .1), {
    expect_equal(b_text(), minus(sprintf("%.1f", b)))
  })

  # Column formats set without accuracy keep their own accuracy
  apa7_defaults(column_formats = column_formats(accuracy = .0001))
  expect_equal(getOption("apa7.accuracy"), .0001)
  expect_equal(b_text(), minus(sprintf("%.4f", b)))

  # With both, accuracy wins
  apa7_defaults(column_formats = column_formats(accuracy = .0001), accuracy = .01)
  expect_equal(b_text(), minus(sprintf("%.2f", b)))

  # A column_formats argument is used as it is
  apa7_defaults(reset = TRUE)
  explicit <- apa_parameters(fit, column_formats = column_formats(accuracy = .001))
  expect_equal(gsub("[\u2002-\u200a ]", "", explicit$`*B*`[2]), minus(sprintf("%.3f", b)))
})

test_that("font_size sets the font size of all tables", {
  skip_on_cran()
  withr::defer(apa7_defaults(reset = TRUE))
  apa7_defaults(reset = TRUE)
  fit <- lm(mpg ~ wt, data = mtcars)
  size_of <- function(ft) unique(as.vector(ft$body$styles$text$font.size$data))

  expect_equal(size_of(apa_flextable(apa_parameters(fit))), 12)

  old <- apa7_defaults(font_size = 10)
  expect_equal(old, list(font_size = structure(12, not_set = TRUE)))
  expect_equal(getOption("apa7.font_size"), 10)
  ft <- apa_flextable(apa_parameters(fit), note = TRUE)
  expect_equal(size_of(ft), 10)
  expect_equal(unique(as.vector(ft$footer$styles$text$font.size$data)), 10)
  expect_equal(size_of(apa_flextable(apa_cor(mtcars[, c("mpg", "wt", "hp")]))), 10)
  expect_equal(size_of(apa_flextable(apa_chisq(data.frame(a = mtcars$am, b = mtcars$vs)))), 10)

  # An explicit argument is used instead
  expect_equal(size_of(apa_flextable(apa_parameters(fit), font_size = 11)), 11)

  # Set directly as an option
  withr::with_options(list(apa7.font_size = 14), {
    expect_equal(size_of(apa_flextable(apa_parameters(fit))), 14)
  })

  apa7_defaults(reset = TRUE)
  expect_equal(size_of(apa_flextable(apa_parameters(fit))), 12)
  expect_error(apa7_defaults(font_size = "big"), "positive number")
})

test_that("line_spacing sets the spacing of all tables, but not of notes", {
  skip_on_cran()
  withr::defer(apa7_defaults(reset = TRUE))
  apa7_defaults(reset = TRUE)
  fit <- lm(mpg ~ wt, data = mtcars)
  # Spacing is drawn with vertical padding: (line_spacing - 1) * font_size * 2/3
  pad <- function(ft, part = "body") unique(as.vector(ft[[part]]$styles$pars$padding.top$data))

  ft <- apa_flextable(apa_parameters(fit), note = TRUE)
  expect_equal(pad(ft), 8)
  footer_padding <- pad(ft, "footer")

  old <- apa7_defaults(line_spacing = 1)
  expect_equal(old, list(line_spacing = 2))
  ft <- apa_flextable(apa_parameters(fit), note = TRUE)
  expect_equal(pad(ft), 0)
  expect_equal(pad(ft, "header"), 0)
  expect_equal(pad(ft, "footer"), footer_padding)
  expect_equal(pad(apa_flextable(apa_cor(mtcars[, c("mpg", "wt", "hp")]))), 0)
  expect_equal(pad(apa_flextable(apa_chisq(data.frame(a = mtcars$am, b = mtcars$vs)))), 0)

  # An explicit argument is used instead
  expect_equal(pad(apa_flextable(apa_parameters(fit), line_spacing = 1.5)), 4)

  withr::with_options(list(apa7.line_spacing = 1.5), {
    expect_equal(pad(apa_flextable(apa_parameters(fit))), 4)
  })

  apa7_defaults(reset = TRUE)
  expect_equal(pad(apa_flextable(apa_parameters(fit))), 8)
  expect_error(apa7_defaults(line_spacing = .5), "at least 1")
})

test_that("apa_format_columns combines prefixed CI columns", {
  d <- data.frame(
    Parameter = c("a", "b"),
    `Model 1_CI` = .95, `Model 1_CI_low` = c(.1, .2), `Model 1_CI_high` = c(.5, .6),
    `Model 2_CI` = .90, `Model 2_CI_low` = c(.3, .4), `Model 2_CI_high` = c(.7, .8),
    check.names = FALSE
  )
  f <- apa_format_columns(d)
  expect_equal(colnames(f), c("Variable", "Model 1_95% CI", "Model 2_90% CI"))
  expect_equal(f$`Model 1_95% CI`, c("[0.10, 0.50]", "[0.20, 0.60]"))
  # A CI column without its bounds is left as it is
  expect_equal(apa_format_columns(data.frame(Parameter = "a", CI = .95))$CI, .95)
})

test_that("apa_format_columns puts the degrees of freedom in the t header", {
  d <- data.frame(Parameter = c("a", "b"), t = c(2.1, 3.3), df_error = 28, p = c(.04, .002))
  expect_equal(colnames(apa_format_columns(d)), c("Variable", "*t*(28)", "*p*"))
  expect_equal(colnames(apa_format_columns(d, latex_headers = TRUE))[2], "$t(28)$")
})

test_that("apa_flextable handles columns that formatting combines or drops", {
  skip_on_cran()
  d_ci <- data.frame(Parameter = c("a", "b"), CI = .95, CI_low = c(.1, .2), CI_high = c(.5, .6))
  expect_equal(apa_flextable(d_ci)$col_keys, c("Variable", "95% CI"))
  d_t <- data.frame(Parameter = c("a", "b"), t = c(2.1, 3.3), df_error = 28, p = c(.04, .002))
  expect_equal(apa_flextable(d_t)$col_keys, c("Variable", "*t*(28)", "*p*"))
  skip_if_not_installed("parameters")
  ft <- apa_flextable(parameters::parameters(lm(mpg ~ wt, data = mtcars)))
  expect_equal(ft$col_keys, c("Variable", "*B*", "*SE*", "95% CI", "*t*(30)", "*p*"))
})

test_that("column_formats takes labels named by the variables", {
  cf <- column_formats(labels = c(n_siblings = "Number of Siblings"))
  expect_equal(cf@labels, c(n_siblings = "Number of Siblings"))
  withr::local_options(rlib_warning_verbosity = "verbose")
  expect_warning(
    old <- column_formats(variable_labels = c("Number of Siblings" = "n_siblings")),
    "deprecated"
  )
  expect_equal(old@labels, cf@labels)
})

test_that("column_formats warns that intercept_text and starred_columns have no effect", {
  withr::local_options(rlib_warning_verbosity = "verbose")
  expect_warning(cf <- column_formats(intercept_text = "Intercept"), "no effect")
  expect_s3_class(cf, "apa7::column_formats")
  expect_warning(column_formats(starred_columns = "p"), "no effect")
  expect_false(any(c("intercept_text", "starred_columns") %in% S7::prop_names(column_formats())))
})

# Unusual input ----

test_that("p-values written as text get the right stars", {
  p <- c(.04, .2, .0001, .6, .999, NA, .01)
  expect_equal(p2stars(apa_p(p)), p2stars(p))
  expect_equal(p2stars(apa_p(p, align = TRUE)), p2stars(p))
  expect_equal(p2stars(factor(c(".04", "0.20"))), p2stars(c(.04, .20)))
  expect_equal(p2stars(c("<.05", "< .01", ">.05")), c("\\*", "\\*\\*", ""))
  d <- data.frame(b = 1:3, p = c(.04, .2, .0001))
  text <- transform(d, p = apa_p(p))
  expect_equal(add_star_column(text, b)$bapa7starcolumn, add_star_column(d, b)$bapa7starcolumn)
})

test_that("apa_p() keeps the bounds of p-values written as text", {
  expect_equal(
    apa_p(c("<.05", "< 0.01", "<.001", "<.0001", ">.05", "\\>.99", ".04", "", NA)),
    c("<.05", "<.01", "<.001", "<.001", "\\>.05", "\\>.99", ".04", NA, NA)
  )
  expect_equal(apa_p("<.05", inline = TRUE), "*p*\u00a0<\u00a0.05")
  expect_equal(apa_p(NA, inline = TRUE), NA_character_)
  expect_equal(apa_p(c(.0123, .00042), min_digits = 4), c(".0123", ".0004"))
})

test_that("apa_p_star_note() shows small thresholds", {
  note <- apa_p_star_note(c(.1, .05, .0025, .0001))
  for (a in c(".1.", ".05.", ".0025.", ".0001")) {
    expect_match(note, paste0("\u2264\u00a0", a), fixed = TRUE)
  }
})

test_that("align_chr() pads for a missing center, which can be any text", {
  old <- apa7_defaults(width_aware_padding = FALSE)
  withr::defer(options(apa7.width_aware_padding = NULL))
  sp <- "\u2007"
  expect_equal(align_chr(c("10", "1.5")), c(paste0("10", sp, sp), paste0(sp, "1.5")))
  expect_equal(align_chr(c("1 (2)", "10 (20)"), center = "("), c(paste0(sp, "1 (2)", sp), "10 (20)"))
  expect_equal(align_chr(c("a|b", "aa|b"), center = "|"), c(paste0(sp, "a|b"), "aa|b"))
})

test_that("text functions return nothing for empty input", {
  expect_no_warning({
    expect_length(align_chr(character(0)), 0)
    expect_length(align_chr(numeric(0)), 0)
    expect_length(num_pad(character(0)), 0)
    expect_length(num_pad(character(0), font_family = "Times New Roman"), 0)
    expect_length(apa_p(numeric(0)), 0)
    expect_length(bold_md(character(0)), 0)
  })
  expect_equal(bold_md(factor(c("a", ""))), c("**a**", ""))
})

test_that("sci_md() handles negative numbers, zero, and infinity", {
  expect_equal(
    sci_md(c(-5, 0, Inf, -Inf, -1e6, -.001, 5)),
    c("\u22125.00", "0.00", "Inf", "\u2212Inf", "\u22121.00\u00d710^6^", "\u22121.00\u00d710^\u22123^", "5.00")
  )
})

test_that("star columns follow the order of the data and keep empty cells empty", {
  d <- data.frame(a = c(1, NA), p = c(.04, .001), b = 1:2)
  out <- add_star_column(d, b, a)
  expect_equal(colnames(out), c("a", "aapa7starcolumn", "p", "b", "bapa7starcolumn"))
  expect_equal(out$aapa7starcolumn, c("^\\*^", ""))
  merged <- add_star_column(d, a, merge = TRUE)
  expect_equal(merged$a, c("^&numsp;^1^\\*^", NA))
  expect_equal(add_star_column(d, b, merge = TRUE, superscript = FALSE)$b[1], "&numsp;1\\*")
  expect_equal(add_star_column(d, b, star = "+")$bapa7starcolumn, c("^+^", "^+++^"))
})

test_that("add_break_columns() can be used more than once", {
  skip_on_cran()
  d <- add_break_columns(add_break_columns(data.frame(a = 1, b = 2, c = 3), a), b)
  expect_equal(colnames(d), c("a", "apa7breakcolumn1", "b", "apa7breakcolumn2", "c"))
  expect_s3_class(apa_flextable(d), "flextable")
})

test_that("separate_star_column() takes several columns", {
  d <- data.frame(x = c("1*", "2"), y = c("3", "4**"), z = 1:2)
  expect_equal(separate_star_column(d, x, y), separate_star_column(d, c(x, y)))
})

test_that("matrix_display() without names or brackets is valid LaTeX", {
  tex <- unclass(matrix_display(diag(2), include_names = FALSE))
  expect_match(tex, "\\left[\n\\begin{array}", fixed = TRUE)
  expect_match(tex, "\\end{array}\n\\right]", fixed = TRUE)
  tex <- unclass(matrix_display(diag(2), bracket = ""))
  expect_match(tex, "\\left.", fixed = TRUE)
  expect_match(tex, "\\right.", fixed = TRUE)
})

test_that("ratios are in scientific notation only if very large or if they would round to 0", {
  expect_equal(
    trimws(ratio_md(c(292.4, 999.4, 1234, .00913, .0049, 0, NA)), whitespace = "[\\h\\v]"),
    c("292.40", "999.40", "1.23\u00D710^3^", "0.01", "4.90\u00D710^\u22123^", "0.00", "")
  )
  fit <- glm(am ~ wt + factor(cyl), data = mtcars, family = binomial)
  result <- apa_parameters(fit, predictor_parameters = c("Exp_Coefficient", "Exp_CI"))
  odds_ratio <- exp(coef(fit)[["factor(cyl)8"]])
  expect_true(odds_ratio > 100 && odds_ratio < 999)
  expect_equal(
    trimws(result[["*OR*"]][4], whitespace = "[\\h\\v]"),
    formatC(odds_ratio, digits = 2, format = "f")
  )
  # Bayes factors keep their own rule
  expect_match(sci_md(292.4), "10^2^", fixed = TRUE)
})

test_that("degrees of freedom that differ stay in a column after t", {
  d <- data.frame(Parameter = c("a", "b"), df_error = c(10, 20.5), p = c(.01, .5), t = c(2, 3.5))
  f <- apa_format_columns(d)
  expect_equal(colnames(f), c("Variable", "*p*", "*t*", "*df*"))
  expect_equal(gsub("[\u2002-\u200a ]", "", f$`*df*`), c("10.00", "20.50"))
  expect_equal(apa_flextable(d)$col_keys, colnames(f))
  # The same but for a missing one, or rounding error
  d$df_error <- c(10, NA)
  expect_equal(colnames(apa_format_columns(d)), c("Variable", "*p*", "*t*(10)"))
  d$df_error <- c(10, 10 + 1e-10)
  expect_equal(colnames(apa_format_columns(d)), c("Variable", "*p*", "*t*(10)"))
  # None
  d$df_error <- NA_real_
  expect_no_warning(f <- apa_format_columns(d))
  expect_equal(colnames(f), c("Variable", "*p*", "*t*"))
})

test_that("headers have no templates", {
  d <- data.frame(Variable = "Age", x = "[0.10, 0.90]")
  header <- function(column, ...) {
    names(d)[2] <- column
    colnames(apa_format_columns(d, no_format_columns = column, ...))[2]
  }
  expect_equal(header("CI"), "CI")
  expect_equal(header("CI_percent"), "CI")
  expect_equal(header("t_df"), "*t*")
  expect_equal(header("Exp_CI"), "CI for Exp(*B*)")
  interval <- data.frame(CI = .9, CI_low = 1, CI_high = 2)
  expect_equal(colnames(apa_format_columns(interval)), "90% CI")
  expect_no_match(colnames(apa_format_columns(interval, latex_headers = TRUE)), "{", fixed = TRUE)
})

test_that("columns with the same header are told apart or named in the error", {
  f <- apa_format_columns(data.frame(df = 1, df_error = 20, M1_df = 1, M1_df_error = 20))
  expect_equal(colnames(f), c("*df*", "*df*~error~", "M1_*df*", "M1_*df*~error~"))
  d <- data.frame(Variable = "a", beta = .1, Std_Coefficient = .2)
  error <- expect_error(apa_format_columns(d), "\"beta\" and \"Std_Coefficient\"")
  expect_equal(as.character(error$call[[1]]), "apa_format_columns")
  error <- expect_error(apa_flextable(d), "same header")
  expect_equal(as.character(error$call[[1]]), "apa_flextable")
})
