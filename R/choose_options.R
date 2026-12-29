# The settings now ----

#' List the settings of apa7 and their values
#'
#' Shows what each setting of [apa7_defaults()] is now, and which differ from
#' apa7's defaults. It helps when a table looks different on another computer
#' or in another session.
#' @returns a tibble with a row for each setting: its name (an argument of
#'   [apa7_defaults()]), its `value` and `default` (as code), and whether it is
#'   `changed`. A value that cannot be written as short code (e.g., a function)
#'   is `"(custom)"`, and the default of such a setting is `"(apa7's own)"`.
#'   `page_width` and `table_width` are `changed` whenever they are set, even to
#'   their defaults, because they then override the width of the document being
#'   rendered.
#' @seealso [apa7_defaults()] for what each setting does, and
#'   [choose_options()] to be asked about them
#' @export
#' @examples
#' old <- apa7_defaults(font_size = 11)
#' apa7_settings()
#' do.call(apa7_defaults, old)
apa7_settings <- function() {
  # In the order of the arguments of apa7_defaults()
  names <- setdiff(names(formals(apa7_defaults)), "reset")
  now <- apa7_current_defaults()
  objects <- setdiff(names, names(apa7_option_settings))
  value <- vapply(names, \(n) {
    if (n %in% objects && !is_changed_setting(n)) {
      if (n == "labels") "character(0)" else "(apa7's own)"
    } else {
      short_setting_code(n, now[[n]])
    }
  }, character(1))
  default <- vapply(names, \(n) {
    if (n == "labels") {
      "character(0)"
    } else if (n %in% objects) {
      "(apa7's own)"
    } else {
      setting_code(apa7_option_settings[[n]]$default)
    }
  }, character(1))
  tibble::tibble(
    setting = names,
    value = unname(value),
    default = unname(default),
    changed = vapply(names, is_changed_setting, logical(1), USE.NAMES = FALSE)
  )
}

#' Does a setting differ from its default?
#' @param name an argument of `apa7_defaults()`
#' @keywords internal
#' @noRd
is_changed_setting <- function(name) {
  if (name %in% names(apa7_option_settings)) {
    setting <- apa7_option_settings[[name]]
    value <- getOption(setting$option)
    # Set to their defaults, these override the document
    if (name %in% c("page_width", "table_width")) {
      return(!is.null(value))
    }
    return(!is.null(value) && !isTRUE(all.equal(value, setting$default)))
  }
  same <- \(x, y) identical(x, y, ignore.bytecode = TRUE, ignore.environment = TRUE, ignore.srcref = TRUE)
  switch(
    name,
    labels = length(the$column_formats@labels) > 0,
    number_formatter = !same(the$number_formatter, default_number_formatter),
    trim_leading_zero = !same(the$trim_leading_zero, default_trim_leading_zero),
    column_formats = {
      # The accuracy and the labels are settings of their own
      own <- column_formats()
      own@accuracy <- the$accuracy
      now <- the$column_formats
      !same(
        lapply(S7::S7_data(own), format_parts),
        lapply(S7::S7_data(now), format_parts)
      )
    }
  )
}

#' The parts of a column format
#' @keywords internal
#' @noRd
format_parts <- function(x) {
  S7::props(x)
}

#' The code that makes a value, or `NA` for functions and other objects
#' @keywords internal
#' @noRd
setting_code <- function(value) {
  if (is.null(value) || (is.atomic(value) && !is.object(value))) {
    return(paste(trimws(deparse(value)), collapse = " "))
  }
  NA_character_
}

#' The code of a value, if it fits in a table
#' @keywords internal
#' @noRd
short_setting_code <- function(name, value) {
  code <- setting_code(value)
  if (is.na(code)) {
    return("(custom)")
  }
  if (name == "labels" && nchar(code) > 60) {
    return(paste0("(", length(value), " label", if (length(value) != 1) "s", ")"))
  }
  code
}

# A guide to the settings ----

# The settings that choose_options() asks about, in order: what each sets, and
# the choices to offer (R code, with a note on each), what else can be typed,
# or both. `text` is for settings that are always text, `several` for those that
# take more than one choice, and `read` and `show` turn what is typed into a
# value (or NULL, if it cannot be used) and back. A setting whose values are
# small whole numbers has no numbered choices, which could be mistaken for them.
# apa7_defaults() checks the values.
guided_settings <- list(
  font_family = list(
    about = "The font of tables",
    choices = c('"Times New Roman"' = "", '"Calibri"' = "", '"Arial"' = ""),
    typed = "the name of a font",
    text = TRUE
  ),
  font_size = list(
    about = "The font size of tables and their notes, in points",
    typed = "a number from 4 to 72",
    read = \(x) if (is.numeric(x) && x >= 4 && x <= 72) x
  ),
  line_spacing = list(
    about = "The spacing between the lines of tables (notes are always single-spaced)",
    typed = "a number from 1 to 4 (1 is single spacing, and 2 is double)",
    read = \(x) if (is.numeric(x) && x >= 1 && x <= 4) x
  ),
  accuracy = list(
    about = "The number of decimals in model tables",
    typed = "a whole number (e.g., 3)",
    read = \(x) if (is.numeric(x) && x == round(x) && x >= 0 && x <= 10) 10^-x,
    show = \(x) {
      decimals <- -log10(x)
      if (isTRUE(all.equal(decimals, round(decimals)))) format(round(decimals)) else paste0("accuracy = ", x)
    }
  ),
  intercept_text = list(
    about = "The name of the intercept's row in regression tables",
    choices = c('"Constant"' = "", '"Intercept"' = "", '"(Intercept)"' = "as in R"),
    typed = "another name",
    text = TRUE
  ),
  page_width = list(
    about = "The width of the text on a page, which tables fill",
    choices = c(
      "NULL" = "from the document being rendered, or 6.5 inches, for letter-size paper",
      '"us-letter"' = "6.5 inches, whatever the document",
      '"a4"' = "6.27 inches"
    ),
    typed = "a width in inches (e.g., 7), or a paper size (e.g., a5)",
    read = \(x) if (is.character(x) || (x >= 1 && x <= 50)) x
  ),
  table_width = list(
    about = "The width of tables",
    choices = c(
      "NULL" = "the width of the text, or of a column in a two-column document",
      '"page"' = "the width of the text, whatever the document",
      '"column"' = "one column of a two-column page",
      '"landscape"' = "the text of a landscape page"
    ),
    typed = "a proportion of the width of the text (e.g., .8)",
    read = \(x) if (is.numeric(x) && x > 0 && x <= 1) x
  ),
  citations = list(
    about = "How table notes cite articles",
    choices = c(
      '"auto"' = "keys for the bibliography in documents that have one, and text elsewhere",
      '"keys"' = "always keys, such as [@cohen1988]",
      '"text"' = "always text, such as (Cohen, 1988)",
      '"none"' = "no citations"
    )
  ),
  note_exclude = list(
    about = "What to leave out of table notes",
    choices = c(
      "NA" = "",
      '"n"' = "the sample size",
      '"abbreviations"' = "definitions of abbreviations",
      '"probability"' = "what stars and bold mean",
      '"methods"' = "how the values were computed",
      '"citations"' = "citations"
    ),
    several = TRUE
  )
)

#' Choose apa7's settings one at a time
#'
#' Asks about the main settings of [apa7_defaults()] in the console: what each
#' sets, its value now, and the choices. A sample table shows the effect of each
#' change. At the end, it gives the code that sets what you chose, to put at the
#' top of a script or document.
#'
#' For each setting, type the number of a choice, or a value where one is asked
#' for. Press Enter to keep the setting as it is, or type `d` for apa7's
#' default, or `q` to skip the rest. The settings are the font, font size, line
#' spacing, number of decimals, name of the intercept, page width, table width,
#' citations in notes, and parts left out of notes. The others (e.g., variable
#' labels and column formats) are set with [apa7_defaults()].
#'
#' No file is changed. The choices last for the rest of the session only if you
#' say so at the end.
#' @param preview if `TRUE` (default), a sample table is shown (in the Viewer
#'   of RStudio or Positron, or in a browser) at the start and after each change
#' @returns the code, as a string, invisibly (`""` if every setting has its
#'   default)
#' @seealso [apa7_defaults()] for all of the settings, and [apa7_settings()] to
#'   list their values
#' @export
#' @examplesIf interactive()
#' choose_options()
choose_options <- function(preview = TRUE) {
  if (!isTRUE(preview) && !isFALSE(preview)) {
    cli::cli_abort("{.arg preview} must be {.code TRUE} or {.code FALSE}.")
  }
  if (!rlang::is_interactive()) {
    cli::cli_abort(c(
      "{.fn choose_options} asks questions, so it needs an interactive session.",
      i = "Set the defaults with {.fn apa7_defaults}."
    ))
  }
  full <- vapply(apa7_option_settings, \(s) s$option, character(1), USE.NAMES = FALSE)
  current <- \() stats::setNames(lapply(full, getOption), full)
  before <- current()
  apply_choices <- FALSE
  # The sample is made with the choices so far
  on.exit(if (!apply_choices) options(before))

  cat("Press Enter to keep a setting as it is. Type d for the default, or q to skip the rest.\n")
  if (preview) {
    show_sample_table()
  }
  names <- names(guided_settings)
  for (i in seq_along(names)) {
    cat("\n", i, " of ", length(names), ": ", guided_settings[[i]]$about, "\n", sep = "")
    answer <- ask_setting(names[i])
    if (identical(answer, "quit")) {
      break
    }
    if (identical(answer, "changed") && preview) {
      show_sample_table()
    }
  }

  code <- settings_code()
  cat("\n")
  if (!nzchar(code)) {
    cat("These are apa7's defaults, so there is nothing to set.\n")
  } else {
    cat("Put this at the top of your script or document, after library(apa7):\n\n")
    cat(code, "\n\n", sep = "")
  }
  cat("For the other settings, see ?apa7_defaults.\n")
  if (!identical(before, current())) {
    yes <- read_answer("Use these settings for the rest of this session? (y/n) ")
    apply_choices <- tolower(yes) %in% c("y", "yes")
    cat(if (apply_choices) "They are set for this session.\n" else "This session is as it was.\n")
  }
  invisible(code)
}

#' Read what is typed (a function of its own, so that tests can answer)
#' @keywords internal
#' @noRd
read_answer <- function(prompt) {
  # nocov start
  trimws(readline(prompt))
} # nocov end

#' Ask about one setting until the answer can be used, and set it
#' @param name a name of `guided_settings`
#' @returns `"kept"`, `"changed"`, or `"quit"`
#' @keywords internal
#' @noRd
ask_setting <- function(name) {
  about <- guided_settings[[name]]
  option <- apa7_option_settings[[name]]$option
  codes <- names(about$choices)
  stored <- getOption(option)
  # Not set and set to the default are the same, unless one of the choices is
  # not to set it
  default <- if ("NULL" %in% codes) NULL else apa7_option_settings[[name]]$default
  now <- stored %||% default
  show <- about$show %||% setting_code
  same <- \(code, value) isTRUE(all.equal(eval_setting(code), value))
  is_now <- vapply(codes, same, logical(1), value = now)
  if (length(codes) > 0) {
    marks <- vapply(seq_along(codes), \(i) {
      x <- c(about$choices[[i]], if (same(codes[i], default)) "default", if (is_now[i]) "now")
      x <- x[nzchar(x)]
      if (length(x) > 0) paste0("  (", paste(x, collapse = "; "), ")") else ""
    }, character(1))
    shown <- ifelse(codes == "NULL", "automatic", ifelse(codes == "NA", "nothing", codes))
    cat(paste0("  ", seq_along(codes), ": ", shown, marks, "\n"), sep = "")
  }
  if (!any(is_now)) {
    cat("  Now: ", show(now), if (isTRUE(all.equal(now, default))) " (default)", "\n", sep = "")
  }
  can_type <- c(
    if (length(codes) > 0) {
      if (isTRUE(about$several)) "one or more numbers from the list (e.g., 2 3)" else "a number from the list"
    },
    about$typed
  )
  prompt <- paste0(paste(can_type, collapse = ", or "), ": ")
  prompt <- paste0(toupper(substr(prompt, 1, 1)), substring(prompt, 2))
  repeat {
    answer <- gsub("^[\"']|[\"']$", "", read_answer(prompt))
    if (!nzchar(answer)) {
      return("kept")
    }
    if (tolower(answer) == "q") {
      return("quit")
    }
    value <- if (tolower(answer) == "d") list(NULL) else read_setting(answer, about, codes)
    problem <- if (!is.null(value)) {
      set_setting(name, value[[1]])
    } else if (length(codes) == 0 && !is.null(about$typed)) {
      paste0("That is not ", about$typed, ".")
    } else {
      "That cannot be used here."
    }
    if (is.null(problem)) {
      return(if (identical(getOption(option), stored)) "kept" else "changed")
    }
    cat(problem, " Try again, or press Enter to keep it as it is.\n", sep = "")
  }
}

#' The value that an answer stands for
#' @param answer what was typed
#' @param about an element of `guided_settings`
#' @param codes the code of its choices
#' @returns a list with the value, or `NULL` if the answer cannot be used
#' @keywords internal
#' @noRd
read_setting <- function(answer, about, codes) {
  if (isTRUE(about$several)) {
    numbers <- suppressWarnings(as.numeric(strsplit(answer, "[ ,]+")[[1]]))
    if (length(numbers) == 0 || !all(numbers %in% seq_along(codes))) {
      return(NULL)
    }
    values <- unlist(lapply(codes[sort(unique(numbers))], eval_setting))
    # "Nothing" cannot go with something
    if (length(values) > 1 && anyNA(values)) {
      return(NULL)
    }
    return(list(values))
  }
  number <- suppressWarnings(as.numeric(answer))
  if (number %in% seq_along(codes)) {
    return(list(eval_setting(codes[number])))
  }
  if (is.null(about$typed)) {
    return(NULL)
  }
  if (isTRUE(about$text)) {
    # A number here is a mistyped choice
    return(if (is.na(number)) list(answer))
  }
  value <- if (is.na(number)) answer else number
  if (!is.null(about$read)) {
    value <- about$read(value)
    if (is.null(value)) {
      return(NULL)
    }
  }
  list(value)
}

#' The value of a choice, given as code in `guided_settings`
#' @keywords internal
#' @noRd
eval_setting <- function(code) {
  eval(str2lang(code), baseenv())
}

#' Set a setting, or remove it, which restores the default
#' @returns `NULL`, or why the value cannot be used
#' @keywords internal
#' @noRd
set_setting <- function(name, value) {
  if (is.null(value)) {
    options(stats::setNames(list(NULL), apa7_option_settings[[name]]$option))
    return(NULL)
  }
  tryCatch(
    {
      do.call(apa7_defaults, stats::setNames(list(value), name))
      NULL
    },
    # The first line says what is wrong
    error = \(e) strsplit(cli::ansi_strip(conditionMessage(e)), "\n", fixed = TRUE)[[1]][1]
  )
}

#' The code that sets what differs from the defaults
#' @keywords internal
#' @noRd
settings_code <- function() {
  names <- setdiff(names(formals(apa7_defaults)), "reset")
  names <- names[vapply(names, is_changed_setting, logical(1))]
  if (length(names) == 0) {
    return("")
  }
  now <- apa7_current_defaults()
  codes <- vapply(names, \(n) setting_code(now[[n]]), character(1))
  known <- !is.na(codes)
  lines <- if (any(known)) {
    c(
      "apa7_defaults(",
      paste0("  ", names[known], " = ", codes[known], c(rep(",", sum(known) - 1), "")),
      ")"
    )
  }
  custom <- if (any(!known)) {
    paste0("# ", names[!known], " has a value of your own: add the code that made it")
  }
  paste(c(lines, custom), collapse = "\n")
}

#' A small table that shows what the settings do
#'
#' Its note has something of each kind that `note_exclude` can leave out. The
#' equivalence test is there for its citations.
#' @keywords internal
#' @noRd
sample_table <- function() {
  d <- data.frame(
    Mileage = datasets::mtcars$mpg,
    Weight = datasets::mtcars$wt,
    Horsepower = datasets::mtcars$hp
  )
  fit <- stats::lm(Mileage ~ Weight + Horsepower, data = d)
  apa_flextable(apa_parameters(fit, starred = "Coefficient", equivalence = list(Weight = 2)), note = TRUE)
}

#' @keywords internal
#' @noRd
show_sample_table <- function() {
  # It can take a while where pandoc is slow to start
  cat("Making the sample table...\n")
  tryCatch(
    print(sample_table()),
    error = \(e) cat("The sample could not be shown: ", conditionMessage(e), "\n", sep = "")
  )
}
