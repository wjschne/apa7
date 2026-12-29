library(apa7)
library(testthat)

guided <- apa7:::guided_settings
stored <- apa7:::apa7_option_settings
option_names <- vapply(stored, \(s) s$option, character(1), USE.NAMES = FALSE)

# Every setting at its default, for one test
local_defaults <- function(env = parent.frame()) {
  old <- stats::setNames(lapply(option_names, getOption), option_names)
  formats <- apa7:::the$column_formats
  withr::defer(
    {
      apa7_defaults(reset = TRUE, column_formats = formats)
      options(old)
    },
    envir = env
  )
  apa7_defaults(reset = TRUE)
}

# choose_options(), with answers given in advance ("" for the rest)
answer_settings <- function(answers = character(0), preview = FALSE) {
  shown <- 0
  local_mocked_bindings(
    read_answer = function(prompt) {
      answer <- if (length(answers) > 0) answers[[1]] else ""
      answers <<- answers[-1]
      answer
    },
    show_sample_table = function() shown <<- shown + 1,
    .package = "apa7"
  )
  rlang::local_interactive(TRUE)
  code <- choose_options(preview = preview)
  structure(code, shown = shown)
}

test_that("apa7_settings() lists every setting and what is changed", {
  local_defaults()
  s <- apa7_settings()
  expect_equal(s$setting, setdiff(names(formals(apa7_defaults)), "reset"))
  expect_false(any(s$changed))
  expect_equal(s$value, s$default)

  formats <- column_formats()
  formats$SE@header <- "SE"
  apa7_defaults(
    font_size = 11,
    # The default, so not changed
    line_spacing = 2,
    # Set to their defaults, widths override the document
    page_width = 6.5,
    column_formats = formats,
    number_formatter = \(x, ...) as.character(x),
    labels = c(ses = "Socioeconomic status"),
    note_exclude = c("n", "citations")
  )
  s <- apa7_settings()
  expect_equal(
    s$setting[s$changed],
    c("font_size", "column_formats", "number_formatter", "page_width", "labels", "note_exclude")
  )
  expect_equal(
    s$value[s$changed],
    c("11", "(custom)", "(custom)", "6.5", "c(ses = \"Socioeconomic status\")", "c(\"n\", \"citations\")")
  )
  # Changing the accuracy or the labels does not change the column formats
  apa7_defaults(reset = TRUE)
  apa7_defaults(accuracy = .001, labels = stats::setNames(letters, LETTERS))
  s <- apa7_settings()
  expect_equal(s$setting[s$changed], c("accuracy", "labels"))
  expect_equal(s$value[s$setting == "labels"], "(26 labels)")
})

test_that("every choice can be used, and one is the default", {
  local_defaults()
  expect_true(all(names(guided) %in% names(stored)))
  for (n in names(guided)) {
    about <- guided[[n]]
    expect_true(rlang::is_string(about$about))
    expect_false(is.null(about$choices) && is.null(about$typed))
    values <- lapply(names(about$choices), apa7:::eval_setting)
    for (v in values) expect_null(apa7:::set_setting(n, v), label = n)
    apa7_defaults(reset = TRUE)
    if (length(values) > 0) {
      default <- if ("NULL" %in% names(about$choices)) NULL else stored[[n]]$default
      expect_equal(sum(vapply(values, identical, logical(1), default)), 1, label = n)
    }
  }
})

test_that("choose_options() gives the code for what is chosen", {
  local_defaults()
  expect_output(
    code <- answer_settings(c(
      "2", # Calibri
      "0", "11", # a size that cannot be used, and one that can
      "1.5",
      "2.5", "3", # decimals must be whole
      "(Intercept)",
      "a4",
      "9", ".8", # not a proportion
      "7", "3", # no such choice
      "1 3", "3, 2", # nothing cannot go with something
      "n"
    )),
    "9 of 9: What to leave out"
  )
  expect_equal(
    as.character(code),
    paste(
      "apa7_defaults(",
      "  accuracy = 0.001,",
      "  font_family = \"Calibri\",",
      "  font_size = 11,",
      "  line_spacing = 1.5,",
      "  intercept_text = \"(Intercept)\",",
      "  page_width = \"a4\",",
      "  table_width = 0.8,",
      "  citations = \"text\",",
      "  note_exclude = c(\"n\", \"abbreviations\")",
      ")",
      sep = "\n"
    )
  )
  # The session is as it was
  expect_false(any(apa7_settings()$changed))
  # The code does what it says
  eval(str2lang(code))
  expect_equal(apa7:::settings_code(), as.character(code))
})

test_that("choose_options() keeps, restores, stops, and sets", {
  local_defaults()
  apa7_defaults(font_size = 14, line_spacing = 1, labels = c(ses = "Status"))
  # Keep all
  expect_output(code <- answer_settings(), "Now: 14")
  expect_equal(
    as.character(code),
    "apa7_defaults(\n  font_size = 14,\n  line_spacing = 1,\n  labels = c(ses = \"Status\")\n)"
  )
  # The default for one, skip the rest, and use them
  expect_output(code <- answer_settings(c("", "d", "q", "y")), "They are set")
  expect_match(code, "line_spacing")
  expect_no_match(code, "font_size")
  expect_null(getOption("apa7.font_size"))
  apa7_defaults(reset = TRUE)
  expect_output(code <- answer_settings("q"), "nothing to set")
  expect_equal(as.character(code), "")
  # Why an answer cannot be used
  expect_output(answer_settings(c("", "-1", "", "q")), "That is not a number from 4 to 72. Try again", fixed = TRUE)
  # A value without code
  apa7_defaults(number_formatter = \(x, ...) as.character(x))
  expect_output(code <- answer_settings("q"), "value of your own")
  expect_match(code, "^# number_formatter")
})

test_that("a width can be set to its default, which overrides the document", {
  local_defaults()
  expect_output(code <- answer_settings(c(rep("", 5), "2", "2", "q", "n")), "automatic")
  expect_equal(as.character(code), "apa7_defaults(\n  page_width = \"us-letter\",\n  table_width = \"page\"\n)")
  # And unset again
  apa7_defaults(page_width = 6.5)
  expect_output(code <- answer_settings(c(rep("", 5), "1", "q", "n")), "Now: 6.5")
  expect_equal(as.character(code), "")
})

test_that("choose_options() shows a sample after each change", {
  local_defaults()
  # At the start, and after the one change
  expect_output(code <- answer_settings(c("2", "", "d", "q", "n"), preview = TRUE))
  expect_equal(attr(code, "shown"), 2)
  expect_error(choose_options(preview = "yes"), "must be `TRUE` or `FALSE`")
  rlang::local_interactive(FALSE)
  expect_error(choose_options(), "interactive session")
})

test_that("the sample table has something for each setting to change", {
  skip_on_cran()
  local_defaults()
  expect_s3_class(apa7:::sample_table(), "flextable")
  text <- \() {
    chunks <- flextable::information_data_chunk(apa7:::sample_table())
    paste(chunks$txt, collapse = "")
  }
  plain <- text()
  expect_match(plain, "Constant")
  expect_match(plain, "1987")
  for (kind in names(guided$note_exclude$choices)[-1]) {
    apa7_defaults(note_exclude = apa7:::eval_setting(kind))
    expect_lt(nchar(text()), nchar(plain))
  }
  apa7_defaults(note_exclude = NA, citations = "keys")
  expect_match(text(), "@schuirmann")
})

test_that("settings that no table can use are refused", {
  withr::local_options(apa7.font_size = NULL, apa7.page_width = NULL, apa7.line_spacing = NULL)
  for (setting in c("font_size", "page_width", "line_spacing", "accuracy", "landscape_width", "column_width")) {
    expect_error(do.call(apa7_defaults, stats::setNames(list(Inf), setting)), setting)
  }
  # What is typed must be a likely value, too
  expect_null(read_setting("1000", guided_settings$font_size, character(0)))
  expect_equal(read_setting("11", guided_settings$font_size, character(0)), list(11))
  expect_null(read_setting("12", guided_settings$line_spacing, character(0)))
  expect_null(read_setting("600", guided_settings$page_width, character(0)))
  expect_equal(read_setting("a5", guided_settings$page_width, character(0)), list("a5"))
})

test_that("saved settings can be restored after number_formatter is changed", {
  old <- apa7_defaults(number_formatter = \(x, ...) "changed")
  withr::defer(apa7_defaults(reset = TRUE))
  do.call(apa7_defaults, old)
  tbl <- apa_parameters(stats::lm(mpg ~ wt, mtcars))
  expect_match(tbl[["*B*"]][1], "37.29", fixed = TRUE)
})
